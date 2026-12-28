;;; emureader-history.el --- Reading history and last-position restore -*- lexical-binding: t; -*-

;; Copyright (C) 2025-2026 Free Software Foundation, Inc.
;; Copyright (C) 2026 EssenMoon

;; Author: EssenMoon <yueqrgg@gmail.com>
;; Keywords: lisp, files, tools

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; EmuReader history follows the behavior of Sioyek's opened-books
;; database while using Emacs-native storage.  Each visited document
;; keeps its most recent view state, including page, window-relative
;; anchor, scale and rotation.  Reopening a document restores that
;; state unless an explicit target (for example a bookmark) overrides
;; it.
;
;; Settings are stored in a versioned local file.  Entries are keyed by
;; canonical file name and validated with a content digest, so a file
;; whose contents changed is opened normally rather than jumping to a
;; stale position.  Files are never pruned automatically; the history
;; can be cleared or individual entries forgotten explicitly.
;;
;; The mode is a global minor mode and is off by default:
;;
;;   (emureader-history-mode 1)
;
;; Extensions can participate in the saved state through
;; `emureader-history-extra-save-functions' and
;; `emureader-history-extra-restore-functions'.

;;; Code:

(require 'emureader)

(declare-function emureader-dyn--window-rotation "ext:emureader-dyn.so" t t)
(declare-function emureader-dyn--rotate-page "ext:emureader-dyn.so" (degree) t)

(defgroup emureader-history nil
  "Reading history for EmuReader."
  :group 'emureader
  :prefix "emureader-history-")

(defcustom emureader-history-file
  (locate-user-emacs-file "emureader-history.eld")
  "File used to store EmuReader reading history.
It is a Lisp data file owned by the current user and is never committed
to a document repository."
  :type 'file
  :group 'emureader-history)

(defcustom emureader-history-auto-restore t
  "Restore a document's saved view when it is opened normally.
Set this to nil to keep recording history without jumping to saved
positions.  Explicit jumps such as bookmarks always take precedence."
  :type 'boolean
  :group 'emureader-history)

(defcustom emureader-history-idle-delay 0.75
  "Seconds of idle time before saving the current EmuReader view."
  :type 'number
  :group 'emureader-history)

(defcustom emureader-history-anchor-settle-delay 0.25
  "Seconds to wait before reapplying a restored anchor.
Redisplay can call EmuReader's centering code just after a window is
shown.  The restored anchor is applied once more after that settling
period unless the user has issued another command."
  :type 'number
  :group 'emureader-history)

(defcustom emureader-history-lock-timeout 2.0
  "Seconds to wait for the history file lock before giving up."
  :type 'number
  :group 'emureader-history)

(defcustom emureader-history-lock-stale-time 30.0
  "Seconds after which an abandoned history lock may be removed."
  :type 'number
  :group 'emureader-history)

(defcustom emureader-history-digest-cache-size 256
  "Maximum number of cached file digests.
When the cache exceeds this number, the least recently used entries
are discarded.  A value of 0 disables caching and nil means no limit."
  :type '(choice (const :tag "Unlimited" nil) integer)
  :group 'emureader-history)

(defconst emureader-history--schema-version 1
  "Schema version written to the history file.")

(defvar emureader-history--digest-cache (make-hash-table :test #'equal)
  "Cache of file digests keyed by file, size, and modification time.")

(defvar emureader-history--digest-cache-order nil
  "Digest cache keys ordered from least to most recently used.")

(defvar emureader-history--restoring nil
  "Non-nil while a stored view is being restored.
Explicit-jump advice must not mark the restore as an explicit target
while this is bound.")

(defvar-local emureader-history--restored nil
  "Non-nil once this buffer's initial history restore was attempted.")

(defvar-local emureader-history--save-timer nil
  "Pending idle timer for saving this buffer's view, or nil.")

(defvar-local emureader-history--save-target-window nil
  "Window whose view should be saved by the pending timer.")

(defvar-local emureader-history--view-generation 0
  "Generation counter used to cancel stale anchor settlement.")

(defvar-local emureader-history--pending-restore nil
  "Deferred history entry waiting for an idle digest verification, or nil.")

(defvar emureader-history-mode nil
  "Non-nil when EmuReader reading history is enabled.")

(defvar emureader-history-extra-save-functions nil
  "Functions returning extension view state for the history file.
Each function is called with one argument, a window showing an EmuReader
buffer, and should return a plist.  The returned plists are merged into
the entry's :extra field.")

(defvar emureader-history-extra-restore-functions nil
  "Functions restoring extension view state from the history file.
Each function is called with the window and the entry's :extra plist.
They run after the page, scale and rotation are applied, but before the
final anchor position is restored.")

;;; File identity and fingerprints

(defun emureader-history--file ()
  "Return the canonical readable file of the current buffer, or nil."
  (when (and buffer-file-name
             (file-readable-p buffer-file-name)
             (file-regular-p buffer-file-name))
    (condition-case nil
        (expand-file-name (file-truename buffer-file-name))
      (error nil))))

(defun emureader-history--valid-buffer-file-p ()
  "Return non-nil when the current buffer visits a readable regular file."
  (and buffer-file-name
       (file-readable-p buffer-file-name)
       (file-regular-p buffer-file-name)))

(defun emureader-history--file-digest (file)
  "Return a SHA-256 content digest for FILE, or nil.
The digest is cached for unchanged size and modification time."
  (let ((key (emureader-history--file-digest-key file)))
    (when key
      (or (emureader-history--digest-cache-get key)
          (let ((digest
                 (condition-case error
                     (with-temp-buffer
                       (set-buffer-multibyte nil)
                       (insert-file-contents-literally file)
                       (concat "sha256:"
                               (secure-hash 'sha256 (current-buffer))))
                   (error
                    (message "EmuReader history: cannot hash %s: %s"
                             file (error-message-string error))
                    nil))))
            (when digest
              (emureader-history--digest-cache-put key digest))
            digest)))))

(defun emureader-history--file-digest-key (file)
  "Return the digest cache key for FILE, or nil when it cannot be read."
  (let ((attributes (file-attributes file)))
    (and attributes
         (list file (nth 7 attributes) (nth 5 attributes)))))

(defun emureader-history--digest-cache-trim ()
  "Discard least recently used digests above the cache size limit."
  (when emureader-history-digest-cache-size
    (let ((limit (max 0 emureader-history-digest-cache-size)))
      (while (> (hash-table-count emureader-history--digest-cache) limit)
        (let ((oldest (pop emureader-history--digest-cache-order)))
          (if oldest
              (remhash oldest emureader-history--digest-cache)
            (let (keys)
              (maphash (lambda (key _value) (push key keys))
                       emureader-history--digest-cache)
              (dolist (key keys)
                (remhash key emureader-history--digest-cache)))
            (setq emureader-history--digest-cache-order nil)))))))

(defun emureader-history--digest-cache-touch (key)
  "Mark KEY as the most recently used digest cache entry."
  (setq emureader-history--digest-cache-order
        (append (delete key emureader-history--digest-cache-order)
                (list key)))
  (emureader-history--digest-cache-trim))

(defun emureader-history--digest-cache-get (key)
  "Return the digest cached under KEY, or nil."
  (let ((value (gethash key emureader-history--digest-cache)))
    (when value
      (emureader-history--digest-cache-touch key))
    value))

(defun emureader-history--digest-cache-put (key digest)
  "Store DIGEST under KEY and enforce the digest cache limit."
  (puthash key digest emureader-history--digest-cache)
  (emureader-history--digest-cache-touch key))

(defun emureader-history--cached-file-digest (file)
  "Return a previously computed digest for FILE, or nil.
This does not read or hash the file."
  (let ((key (emureader-history--file-digest-key file)))
    (and key (emureader-history--digest-cache-get key))))

(defun emureader-history--entry-metadata-current-p (entry file)
  "Return non-nil when ENTRY's stored metadata still matches FILE."
  (let ((attributes (file-attributes file)))
    (and attributes
         (or (null (plist-get entry :size))
             (equal (plist-get entry :size) (nth 7 attributes)))
         (or (null (plist-get entry :mtime))
             (equal (plist-get entry :mtime) (nth 5 attributes))))))

(defun emureader-history--entry-current-p (entry file)
  "Return non-nil when ENTRY still matches FILE's current contents."
  (and (stringp (plist-get entry :fingerprint))
       (emureader-history--entry-metadata-current-p entry file)
       (equal (plist-get entry :fingerprint)
              (emureader-history--file-digest file))))

;;; Locking and storage

(defun emureader-history--absolute-file ()
  "Return the expanded history file name."
  (expand-file-name emureader-history-file))

(defun emureader-history--lock-directory ()
  "Return the lock directory for the history file."
  (concat (emureader-history--absolute-file) ".lock"))

(defun emureader-history--acquire-lock ()
  "Acquire the history lock and return its directory name.
Signal an error when the lock cannot be acquired before
`emureader-history-lock-timeout' expires.  A lock older than
`emureader-history-lock-stale-time' is removed first."
  (let ((lock (emureader-history--lock-directory))
        (deadline (+ (float-time) emureader-history-lock-timeout))
        acquired)
    (make-directory (file-name-directory
                     (emureader-history--absolute-file))
                    t)
    (while (not acquired)
      (setq acquired (condition-case nil
                         (progn (make-directory lock) t)
                       (file-already-exists nil)
                       (error nil)))
      (unless acquired
        (let ((attributes (file-attributes lock)))
          (when (and attributes
                     (> (- (float-time)
                           (float-time (nth 5 attributes)))
                        emureader-history-lock-stale-time))
            (ignore-errors (delete-directory lock t))))
        (when (> (float-time) deadline)
          (error "Timed out waiting for EmuReader history lock %s"
                 lock))
        (unless (sit-for 0.05)
          (error "Interrupted waiting for EmuReader history lock %s"
                 lock))))
    lock))

(defun emureader-history--with-lock (function)
  "Call FUNCTION while holding the history lock."
  (let ((lock (emureader-history--acquire-lock)))
    (unwind-protect
        (funcall function)
      (ignore-errors (delete-directory lock t)))))

(defun emureader-history--valid-anchor-p (anchor)
  "Return non-nil when ANCHOR is a normalized two-element vector."
  (and (vectorp anchor)
       (= (length anchor) 2)
       (numberp (aref anchor 0))
       (numberp (aref anchor 1))
       (<= 0.0 (aref anchor 0) 1.0)
       (<= 0.0 (aref anchor 1) 1.0)))

(defun emureader-history--valid-entry-p (entry)
  "Return non-nil when ENTRY has the required history fields."
  (and (listp entry)
       (let ((page (plist-get entry :page))
             (scale (plist-get entry :scale))
             (rotation (plist-get entry :rotation))
             (anchor (plist-get entry :anchor)))
         (and (stringp (plist-get entry :path))
              (integerp page)
              (> page 0)
              (numberp (plist-get entry :last-access))
              (or (null scale)
                  (and (numberp scale) (> scale 0.0)))
              (or (null rotation)
                  (integerp rotation))
              (or (null anchor)
                  (emureader-history--valid-anchor-p anchor))))))

(defun emureader-history--read-store ()
  "Read and validate the history store from disk.
Return nil when the file does not exist or cannot be read as a
supported history file."
  (let ((file (emureader-history--absolute-file)))
    (when (file-exists-p file)
      (condition-case error
          (with-temp-buffer
            (let ((coding-system-for-read 'utf-8-unix))
              (insert-file-contents file))
            (goto-char (point-min))
            (let ((store (let ((read-circle nil))
                           (read (current-buffer)))))
              (cond
               ((not (listp store))
                (message "EmuReader history: %s is not a history store"
                         file)
                nil)
               ((not (eql (plist-get store :version)
                          emureader-history--schema-version))
                (message "EmuReader history: unsupported history version in %s"
                         file)
                nil)
               (t
                (let (entries)
                  (dolist (entry (plist-get store :entries))
                    (when (emureader-history--valid-entry-p entry)
                      (push entry entries)))
                  (list :version emureader-history--schema-version
                        :entries (nreverse entries)))))))
        (error
         (message "EmuReader history: cannot read %s: %s"
                  file (error-message-string error))
         nil)))))

(defun emureader-history--write-store (store)
  "Write STORE atomically to `emureader-history-file'."
  (let* ((file (emureader-history--absolute-file))
         (directory (file-name-directory file)))
    (make-directory directory t)
    (let ((temporary (make-temp-file
                      (expand-file-name "emureader-history-" directory)
                      nil ".eld")))
      (unwind-protect
          (progn
            (let ((coding-system-for-write 'utf-8-unix)
                  (print-length nil)
                  (print-level nil)
                  (print-circle nil))
              (with-temp-file temporary
                (insert ";;; EmuReader reading history; generated automatically.\n")
                (prin1 store (current-buffer))
                (insert "\n")))
            (set-file-modes temporary #o600)
            (rename-file temporary file t))
        (when (file-exists-p temporary)
          (delete-file temporary))))))

(defun emureader-history--empty-store ()
  "Return a fresh empty history store."
  (list :version emureader-history--schema-version :entries nil))

(defun emureader-history--remove-path (entries path)
  "Return ENTRIES without an entry for PATH."
  (let (result)
    (dolist (entry entries)
      (unless (equal (plist-get entry :path) path)
        (push entry result)))
    (nreverse result)))

(defun emureader-history--find-entry (path store)
  "Return the history entry for PATH in STORE, or nil."
  (catch 'found
    (dolist (entry (plist-get store :entries))
      (when (equal (plist-get entry :path) path)
        (throw 'found entry)))
    nil))

(defun emureader-history--store-entry (entry)
  "Merge ENTRY into the on-disk history store.
An existing entry with a later access time wins over ENTRY.  All other
entries are preserved."
  (emureader-history--with-lock
   (lambda ()
     (let* ((store (or (emureader-history--read-store)
                       (emureader-history--empty-store)))
            (path (plist-get entry :path))
            (old (emureader-history--find-entry path store)))
       (when (and old
                  (>= (or (plist-get old :last-access) 0.0)
                      (or (plist-get entry :last-access) 0.0)))
         (setq entry old))
       (emureader-history--write-store
        (list :version emureader-history--schema-version
              :entries (cons entry
                             (emureader-history--remove-path
                              (plist-get store :entries)
                              path))))))))

(defun emureader-history--forget-path (path)
  "Remove PATH from the on-disk history store."
  (emureader-history--with-lock
   (lambda ()
     (let ((store (emureader-history--read-store)))
       (when store
         (emureader-history--write-store
          (list :version emureader-history--schema-version
                :entries (emureader-history--remove-path
                          (plist-get store :entries)
                          path))))))))

(defun emureader-history--clear-store ()
  "Replace the on-disk history with an empty store."
  (emureader-history--with-lock
   (lambda ()
     (emureader-history--write-store
      (emureader-history--empty-store)))))

;;; View state

(defun emureader-history--window-rotation (window)
  "Return WINDOW's page rotation in degrees."
  (with-selected-window window
    (if (fboundp 'emureader-dyn--window-rotation)
        (or (ignore-errors (emureader-dyn--window-rotation)) 0)
      (or (window-parameter window 'emureader-history--rotation) 0))))

(defun emureader-history--set-window-rotation (window rotation)
  "Set WINDOW's page rotation to ROTATION degrees."
  (when (integerp rotation)
    (let ((current (emureader-history--window-rotation window))
          (target (mod rotation 360)))
      (when (and (integerp current) (not (eql current target)))
        (with-selected-window window
          (emureader-dyn--rotate-page (- target current)))))))

(defun emureader-history--image-size (window)
  "Return the current page image size for WINDOW as (WIDTH . HEIGHT)."
  (let ((size (ignore-errors
                (if (fboundp 'emureader--get-current-page-image-size)
                    (emureader--get-current-page-image-size window)
                  (emureader--get-current-doc-image-size window)))))
    (when (and (consp size)
               (numberp (car size))
               (numberp (cdr size))
               (> (car size) 0)
               (> (cdr size) 0))
      size)))

(defun emureader-history--window-anchor (window image)
  "Return the normalized viewport-center anchor for WINDOW and IMAGE."
  (let* ((info (ignore-errors
                 (and (fboundp 'emureader--get-current-page-info)
                      (emureader--get-current-page-info window))))
         (image-width (float (car image)))
         (image-height (float (cdr image)))
         (page-offset-x (if info (float (nth 2 info)) 0.0))
         (page-offset-y (if info (float (nth 3 info)) 0.0))
         (window-width (window-body-width window t))
         (window-height (window-body-height window t))
         (prefix (or (ignore-errors
                       (emureader--get-prefix-width window))
                     0))
         (pixel-per-column (or (ignore-errors
                                 (emureader--get-pixel-per-col window))
                               1.0))
         (hscroll (window-hscroll window))
         (vscroll (window-vscroll window t)))
    (when (and (> window-width 0)
               (> window-height 0)
               (> pixel-per-column 0))
      (let ((x (/ (+ (- (/ window-width 2.0) prefix)
                     (* hscroll pixel-per-column)
                     (- page-offset-x))
                  image-width))
            (y (/ (+ vscroll (/ window-height 2.0) (- page-offset-y))
                  image-height)))
        (vector (max 0.0 (min 1.0 x))
                (max 0.0 (min 1.0 y)))))))

(defun emureader-history--extra-state (window)
  "Return extension state for WINDOW as a plist."
  (let (extra)
    (dolist (function emureader-history-extra-save-functions)
      (when (functionp function)
        (let ((value (ignore-errors (funcall function window))))
          (when (listp value)
            (setq extra (append value extra))))))
    extra))

(defun emureader-history--make-entry (window)
  "Build a history entry from the current view in WINDOW, or nil."
  (let* ((file (emureader-history--file))
         (image (and file (emureader-history--image-size window)))
         (anchor (and image (emureader-history--window-anchor window image))))
    (when (and file image anchor)
      (let* ((attributes (file-attributes file))
             (digest (and attributes (emureader-history--file-digest file)))
             (page (and (with-selected-window window
                          (emureader-current-doc-pagenumber window))))
             (scale (and (with-selected-window window
                           (emureader-current-doc-scale-value window))))
             (rotation (and (window-live-p window)
                            (emureader-history--window-rotation window)))
             (extra (emureader-history--extra-state window)))
        (when (and attributes digest
                   (integerp page) (> page 0)
                   (numberp scale) (> scale 0.0))
          (list :path file
                :fingerprint digest
                :size (nth 7 attributes)
                :mtime (nth 5 attributes)
                :page page
                :anchor anchor
                :scale scale
                :rotation (if (integerp rotation) rotation 0)
                :title (file-name-nondirectory file)
                :last-access (float-time)
                :extra extra))))))

(defun emureader-history--restore-anchor (window anchor)
  "Restore normalized ANCHOR in WINDOW."
  (when (emureader-history--valid-anchor-p anchor)
    (let ((image (emureader-history--image-size window))
          (info (ignore-errors
                  (and (fboundp 'emureader--get-current-page-info)
                       (emureader--get-current-page-info window)))))
      (when image
        (let* ((image-width (float (car image)))
               (image-height (float (cdr image)))
               (page-offset-x (if info (float (nth 2 info)) 0.0))
               (page-offset-y (if info (float (nth 3 info)) 0.0))
               (strip-height (if info (float (nth 5 info)) image-height))
               (window-width (window-body-width window t))
               (window-height (window-body-height window t))
               (pixel-per-column (or (ignore-errors
                                       (emureader--get-pixel-per-col window))
                                     1.0))
               (target-hscroll
                (/ (- (/ window-width 2.0)
                      page-offset-x
                      (* (aref anchor 0) image-width))
                   pixel-per-column))
               (target-vscroll
                (- (+ page-offset-y
                      (* (aref anchor 1) image-height))
                   (/ window-height 2.0))))
          (when (and (> window-width 0)
                     (> window-height 0)
                     (> pixel-per-column 0))
            (with-selected-window window
              (emureader--set-window-hscroll
               window (round target-hscroll) t)
              (set-window-vscroll
               window
               (max 0 (min (round target-vscroll)
                           (max 0 (- strip-height window-height))))
               t))))))))

(defun emureader-history--extra-restore (window extra)
  "Restore extension state EXTRA for WINDOW."
  (dolist (function emureader-history-extra-restore-functions)
    (when (functionp function)
      (ignore-errors (funcall function window extra)))))

(defun emureader-history--restore-entry (entry window)
  "Restore ENTRY in WINDOW.
The page, rotation, scale, extension state and normalized anchor are
applied in that order."
  (let ((emureader-history--restoring t)
        (page (plist-get entry :page))
        (scale (plist-get entry :scale))
        (rotation (plist-get entry :rotation))
        (anchor (plist-get entry :anchor))
        (extra (plist-get entry :extra)))
    (when (integerp rotation)
      (emureader-history--set-window-rotation window rotation))
    (with-selected-window window
      (let ((pagecount (bound-and-true-p emureader-current-doc-pagecount)))
        (when (integerp page)
          (when (and (integerp pagecount) (> pagecount 0))
            (setq page (max 1 (min page pagecount))))
          (emureader-goto-page page)))
      (when (numberp scale)
        (emureader-doc-scale-page scale))
      (emureader--center-page))
    (emureader-history--extra-restore window extra)
    (with-selected-window window
      (emureader--center-page))
    (emureader-history--restore-anchor window anchor)
    (run-at-time emureader-history-anchor-settle-delay nil
                 #'emureader-history--settle-anchor
                 window anchor page
                 emureader-history--view-generation)))

(defun emureader-history--settle-anchor (window anchor page generation)
  "Reapply ANCHOR in WINDOW after display settles.
PAGE and GENERATION avoid overriding a different page or a command
issued after the restoration."
  (when (window-live-p window)
    (with-current-buffer (window-buffer window)
      (when (and (derived-mode-p 'emureader-mode)
                 (= generation emureader-history--view-generation)
                 (eql page (emureader-current-doc-pagenumber window)))
        (emureader-history--restore-anchor window anchor)))))

(defun emureader-history--maybe-restore (window)
  "Restore the saved view for WINDOW once, if appropriate."
  (unless emureader-history--restored
    (setq emureader-history--restored t)
    (when (and emureader-history-auto-restore
               (emureader-history--valid-buffer-file-p))
      (let* ((file (emureader-history--file))
             (store (and file (emureader-history--read-store)))
             (entry (and store
                         (emureader-history--find-entry file store))))
        (when (and entry
                   (emureader-history--entry-metadata-current-p entry file))
          (if (emureader-history--cached-file-digest file)
              (when (emureader-history--entry-current-p entry file)
                (condition-case error
                    (emureader-history--restore-entry entry window)
                  (error
                   (message "EmuReader history: cannot restore %s: %s"
                            file (error-message-string error)))))
            ;; Hashing a large document on the display path makes opening
            ;; the document unnecessarily slow.  Verify the digest after
            ;; redisplay has settled, unless a command interrupts it.
            (setq emureader-history--pending-restore entry)
            (run-with-idle-timer
             0 nil #'emureader-history--finish-pending-restore
             (current-buffer) window)))))))

(defun emureader-history--finish-pending-restore (buffer window)
  "Finish deferred history restoration for BUFFER in WINDOW."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((entry emureader-history--pending-restore))
        (setq emureader-history--pending-restore nil)
        (when (and entry
                   emureader-history-mode
                   (derived-mode-p 'emureader-mode)
                   (window-live-p window)
                   (eq (window-buffer window) buffer))
          (let ((file (emureader-history--file)))
            (when (and file
                       (emureader-history--entry-current-p entry file))
              (condition-case error
                  (emureader-history--restore-entry entry window)
                (error
                 (message "EmuReader history: cannot restore %s: %s"
                          file (error-message-string error)))))))))))

;;; Saving

(defun emureader-history--save-window (window)
  "Save the current view of WINDOW to the history file."
  (when (and (window-live-p window)
             (eq (window-buffer window) (current-buffer))
             (emureader-history--valid-buffer-file-p))
    (let ((entry (emureader-history--make-entry window)))
      (when entry
        (emureader-history--store-entry entry)))))

(defun emureader-history--timer-function (buffer)
  "Save BUFFER's view when its pending idle timer fires."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq emureader-history--save-timer nil)
      (when (and emureader-history-mode
                 (derived-mode-p 'emureader-mode))
        (condition-case error
            (emureader-history--save-window
             emureader-history--save-target-window)
          (error
           (message "EmuReader history: save failed: %s"
                    (error-message-string error))))))))

(defun emureader-history--schedule-save (&optional window)
  "Schedule a save for WINDOW after a short idle period."
  (when (and emureader-history-mode
             (derived-mode-p 'emureader-mode))
    (let ((window (or window (selected-window))))
      (when (and (window-live-p window)
                 (eq (window-buffer window) (current-buffer)))
        (setq emureader-history--save-target-window window)
        (unless (timerp emureader-history--save-timer)
          (let ((buffer (current-buffer)))
            (setq emureader-history--save-timer
                  (run-with-idle-timer emureader-history-idle-delay nil
                                       #'emureader-history--timer-function
                                       buffer))))))))

(defun emureader-history--cancel-timer ()
  "Cancel BUFFER's pending history save timer."
  (when (timerp emureader-history--save-timer)
    (cancel-timer emureader-history--save-timer))
  (setq emureader-history--save-timer nil))

(defun emureader-history--post-command ()
  "Schedule a history save after an EmuReader command."
  (when (and emureader-history-mode
             (derived-mode-p 'emureader-mode)
             (emureader-history--valid-buffer-file-p))
    (setq emureader-history--pending-restore nil)
    (setq emureader-history--view-generation
          (1+ emureader-history--view-generation))
    (emureader-history--schedule-save (selected-window))))

(defun emureader-history--window-size-change (&rest _arguments)
  "Schedule a save after a window size change in the current buffer."
  (when (and emureader-history-mode
             (derived-mode-p 'emureader-mode))
    (emureader-history--schedule-save
     (if (and (window-live-p emureader-history--save-target-window)
              (eq (window-buffer emureader-history--save-target-window)
                  (current-buffer)))
         emureader-history--save-target-window
       (selected-window)))))

(defun emureader-history--kill-buffer ()
  "Flush the current buffer's view before it is killed."
  (when (and emureader-history-mode
             (derived-mode-p 'emureader-mode))
    (emureader-history--cancel-timer)
    (let ((window (if (and (window-live-p
                            emureader-history--save-target-window)
                           (eq (window-buffer
                                emureader-history--save-target-window)
                               (current-buffer)))
                      emureader-history--save-target-window
                    (get-buffer-window (current-buffer) t))))
      (when window
        (condition-case error
            (emureader-history--save-window window)
          (error
           (message "EmuReader history: save failed: %s"
                    (error-message-string error))))))))

(defun emureader-history--kill-emacs ()
  "Flush pending EmuReader history entries before Emacs exits."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and emureader-history-mode
                 (derived-mode-p 'emureader-mode))
        (emureader-history--cancel-timer)
        (let ((window (if (and (window-live-p
                                emureader-history--save-target-window)
                               (eq (window-buffer
                                    emureader-history--save-target-window)
                                   buffer))
                          emureader-history--save-target-window
                        (get-buffer-window buffer t))))
          (when window
            (ignore-errors
              (emureader-history--save-window window))))))))

;;; Explicit targets and hook installation

(defun emureader-history--note-explicit (&rest _arguments)
  "Mark the current buffer as having an explicit target position."
  (unless emureader-history--restoring
    (setq emureader-history--pending-restore nil)
    (setq emureader-history--restored t)))

(defun emureader-history--install-buffer ()
  "Install local history hooks in the current EmuReader buffer."
  (when (and emureader-history-mode
             (derived-mode-p 'emureader-mode))
    (add-hook 'post-command-hook
              #'emureader-history--post-command nil t)
    (add-hook 'kill-buffer-hook
              #'emureader-history--kill-buffer nil t)
    (add-hook 'window-size-change-functions
              #'emureader-history--window-size-change nil t)))

(defun emureader-history--remove-buffer-hooks ()
  "Remove local history hooks from the current buffer."
  (remove-hook 'post-command-hook
               #'emureader-history--post-command t)
  (remove-hook 'kill-buffer-hook
               #'emureader-history--kill-buffer t)
  (remove-hook 'window-size-change-functions
               #'emureader-history--window-size-change t))

(defun emureader-history--window-shown (window)
  "Restore and record the view when WINDOW displays an EmuReader buffer."
  (when (and emureader-history-mode (window-live-p window))
    (with-current-buffer (window-buffer window)
      (when (derived-mode-p 'emureader-mode)
        (emureader-history--install-buffer)
        (emureader-history--maybe-restore window)
        (emureader-history--schedule-save window)))))

(defun emureader-history--after-fit (window)
  "Schedule a history save after fit-content adjusts WINDOW."
  (when (and emureader-history-mode (window-live-p window))
    (with-current-buffer (window-buffer window)
      (when (derived-mode-p 'emureader-mode)
        (emureader-history--schedule-save window)))))

(defun emureader-history--enable ()
  "Install global hooks for `emureader-history-mode'."
  (add-hook 'emureader-window-shown-hook
            #'emureader-history--window-shown)
  (add-hook 'emureader-mode-hook
            #'emureader-history--install-buffer)
  (add-hook 'kill-emacs-hook
            #'emureader-history--kill-emacs)
  (add-hook 'emureader-fit-content-after-fit-hook
            #'emureader-history--after-fit)
  (advice-add 'emureader-goto-page :before
              #'emureader-history--note-explicit)
  (advice-add 'emureader-first-page :before
              #'emureader-history--note-explicit)
  (advice-add 'emureader-last-page :before
              #'emureader-history--note-explicit)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (derived-mode-p 'emureader-mode)
        (setq emureader-history--restored t)
        (emureader-history--install-buffer)))))

(defun emureader-history--disable ()
  "Remove global hooks for `emureader-history-mode'."
  (remove-hook 'emureader-window-shown-hook
               #'emureader-history--window-shown)
  (remove-hook 'emureader-mode-hook
               #'emureader-history--install-buffer)
  (remove-hook 'kill-emacs-hook
               #'emureader-history--kill-emacs)
  (remove-hook 'emureader-fit-content-after-fit-hook
               #'emureader-history--after-fit)
  (advice-remove 'emureader-goto-page
                 #'emureader-history--note-explicit)
  (advice-remove 'emureader-first-page
                 #'emureader-history--note-explicit)
  (advice-remove 'emureader-last-page
                 #'emureader-history--note-explicit)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (derived-mode-p 'emureader-mode)
        (setq emureader-history--pending-restore nil)
        (emureader-history--cancel-timer)
        (emureader-history--remove-buffer-hooks)))))

;;; User commands

(defun emureader-history--sorted-entries (store)
  "Return STORE's entries sorted by most recent access."
  (sort (copy-sequence (plist-get store :entries))
        (lambda (left right)
          (> (or (plist-get left :last-access) 0.0)
             (or (plist-get right :last-access) 0.0)))))

(defun emureader-history--entry-label (entry)
  "Return a completion label for ENTRY."
  (let* ((path (plist-get entry :path))
         (page (plist-get entry :page))
         (last-access (plist-get entry :last-access))
         (time (if (numberp last-access)
                   (format-time-string "%Y-%m-%d %H:%M"
                                       (seconds-to-time last-access))
                 "unknown time")))
    (format "%s  p.%s  %s%s"
            (abbreviate-file-name path)
            page
            time
            (if (file-exists-p path) "" "  [missing]"))))

;;;###autoload
(defun emureader-history-open ()
  "Open a document from EmuReader's reading history.
Choosing an entry opens its file and restores the stored view when the
file contents still match the recorded digest."
  (interactive)
  (let* ((store (emureader-history--read-store))
         (entries (and store
                       (emureader-history--sorted-entries store))))
    (unless entries
      (user-error "EmuReader history is empty"))
    (let* ((alist (mapcar (lambda (entry)
                            (cons (emureader-history--entry-label entry)
                                  entry))
                          entries))
           (choice (completing-read "EmuReader history: " alist nil t)))
      (when choice
        (let* ((entry (cdr (assoc choice alist)))
               (path (plist-get entry :path)))
          (if (not (file-exists-p path))
              (message "EmuReader history: %s is missing" path)
            (let* ((buffer (find-file path))
                   (window (get-buffer-window buffer t)))
              (with-current-buffer buffer
                (when (and window
                           (derived-mode-p 'emureader-mode)
                           (emureader-history--entry-current-p entry path))
                  (setq emureader-history--restored t)
                  (condition-case error
                      (emureader-history--restore-entry entry window)
                    (error
                     (message "EmuReader history: cannot restore %s: %s"
                              path (error-message-string error)))))
                (when window
                  (emureader-history--schedule-save window))))))))))

;;;###autoload
(defun emureader-history-forget ()
  "Remove the current document from EmuReader's reading history."
  (interactive)
  (let ((file (emureader-history--file)))
    (unless file
      (user-error "Current buffer is not visiting an EmuReader document"))
    (when (yes-or-no-p
           (format "Forget reading history for %s? "
                   (abbreviate-file-name file)))
      (emureader-history--forget-path file)
      (message "EmuReader history: removed %s"
               (abbreviate-file-name file)))))

;;;###autoload
(defun emureader-history-clear ()
  "Clear all EmuReader reading history entries."
  (interactive)
  (when (yes-or-no-p "Clear all EmuReader reading history? ")
    (emureader-history--clear-store)
    (message "EmuReader history cleared")))

;;;###autoload
(define-minor-mode emureader-history-mode
  "Track EmuReader documents and restore their last view on reopening.

The mode is global and off by default.  It records each document's
page, normalized reading anchor, scale and rotation in
`emureader-history-file'.  Content is identified by a SHA-256 digest,
and explicit targets such as bookmarks take precedence over automatic
restoration.

The position model is based on Sioyek's per-document last position, but
uses a logical anchor instead of raw continuous-scroll offsets so that
window resizing and fit-content refitting do not lose the reading
position."
  :global t
  :init-value nil
  :lighter " EHistory"
  :group 'emureader-history
  (if emureader-history-mode
      (emureader-history--enable)
    (emureader-history--disable)))

(provide 'emureader-history)
;;; emureader-history.el ends here
