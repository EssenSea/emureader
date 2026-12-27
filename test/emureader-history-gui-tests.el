;;; emureader-history-gui-tests.el --- GUI tests for reading history -*- lexical-binding: t; -*-

;; Copyright (C) 2026 EssenMoon

;; This file is part of EmuReader's reading-history support.

;;; Commentary:

;; These tests need a graphical Emacs and a built emureader-dyn module.
;; They save and restore views through the real C renderer, change the
;; file contents and the frame size, and check that stale positions are
;; not restored.  Set EMUREADER_HISTORY_GUI_LOG to choose the log file.

;;; Code:

(setq load-prefer-newer t)

(require 'emureader-history)

(defconst emureader-history-gui-tests--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing this test file.")

(defconst emureader-history-gui-tests--fixture
  (expand-file-name "fixtures/history-sample.pdf"
                    emureader-history-gui-tests--directory)
  "Two-page fixture used by the history checks.")

(defvar emureader-history-gui-tests--log-file
  (or (getenv "EMUREADER_HISTORY_GUI_LOG")
      (expand-file-name "emureader-history-gui-test.log"
                        temporary-file-directory))
  "File receiving the test log.")

(defvar emureader-history-gui-tests--failures 0
  "Number of failed checks so far.")

(defvar emureader-history-gui-tests--window nil
  "The EmuReader window used by the checks.")

(defvar emureader-history-gui-tests--test-file nil
  "Temporary PDF used by the checks.")

(defvar emureader-history-gui-tests--saved-view nil
  "The view saved before the first reopen.")

(defun emureader-history-gui-tests--log (format-string &rest args)
  "Append a formatted line to the GUI test log.
FORMAT-STRING and ARGS describe the line."
  (write-region (concat (apply #'format format-string args) "\n")
                nil emureader-history-gui-tests--log-file t))

(defun emureader-history-gui-tests--check (condition format-string &rest args)
  "Record a failed check when CONDITION is nil.
FORMAT-STRING and ARGS describe the check."
  (if condition
      (emureader-history-gui-tests--log
       "ok: %s" (apply #'format format-string args))
    (setq emureader-history-gui-tests--failures
          (1+ emureader-history-gui-tests--failures))
    (emureader-history-gui-tests--log
     "FAIL: %s" (apply #'format format-string args)))
  condition)

(defun emureader-history-gui-tests--approx (left right &optional epsilon)
  "Return non-nil when LEFT and RIGHT differ by at most EPSILON."
  (<= (abs (- left right)) (or epsilon 0.001)))

(defun emureader-history-gui-tests--abort (error)
  "Log ERROR and terminate with failure status."
  (emureader-history-gui-tests--log "ABORT: %S" error)
  (kill-emacs 2))

(defun emureader-history-gui-tests--guard (function)
  "Call FUNCTION and abort the test on an error."
  (condition-case error
      (funcall function)
    (error (emureader-history-gui-tests--abort error))))

(defun emureader-history-gui-tests--schedule (function &optional delay)
  "Schedule FUNCTION after DELAY seconds on the normal event loop."
  (run-at-time (or delay 0.7) nil
               #'emureader-history-gui-tests--guard function))

(defun emureader-history-gui-tests--finish ()
  "Clean up, log the summary and terminate Emacs."
  (emureader-history-mode -1)
  (when (and emureader-history-gui-tests--test-file
             (file-exists-p emureader-history-gui-tests--test-file))
    (ignore-errors
      (delete-file emureader-history-gui-tests--test-file)))
  (when (and emureader-history-file
             (file-exists-p emureader-history-file))
    (ignore-errors (delete-file emureader-history-file)))
  (emureader-history-gui-tests--log
   "failures=%d" emureader-history-gui-tests--failures)
  (kill-emacs (if (zerop emureader-history-gui-tests--failures) 0 1)))

(defun emureader-history-gui-tests--window ()
  "Select and return the EmuReader window used by the checks."
  (let ((window emureader-history-gui-tests--window))
    (unless (and (window-live-p window)
                 (display-graphic-p (window-frame window)))
      (error "Tests need a live graphical window"))
    (select-window window)
    window))

(defun emureader-history-gui-tests--view ()
  "Return the current EmuReader view state."
  (let* ((window (emureader-history-gui-tests--window))
         (image (emureader--get-current-doc-image-size window)))
    (list :page (emureader-current-doc-pagenumber window)
          :scale (emureader-current-doc-scale-value window)
          :image image
          :vscroll (window-vscroll window t)
          :hscroll (window-hscroll window)
          :window (list (window-body-width window t)
                        (window-body-height window t))
          :anchor (and image
                       (emureader-history--window-anchor window image)))))

(defun emureader-history-gui-tests--view-matches-p (view)
  "Return non-nil when the current view matches VIEW's reading position."
  (let ((current (emureader-history-gui-tests--view))
        (saved-page (plist-get view :page))
        (saved-scale (plist-get view :scale))
        (saved-anchor (plist-get view :anchor)))
    (and (eql (plist-get current :page) saved-page)
         (numberp (plist-get current :scale))
         (emureader-history-gui-tests--approx
          (plist-get current :scale) saved-scale 0.02)
         (let ((anchor (plist-get current :anchor)))
           (and (vectorp anchor)
                (emureader-history-gui-tests--approx
                 (aref anchor 0) (aref saved-anchor 0) 0.025)
                (emureader-history-gui-tests--approx
                 (aref anchor 1) (aref saved-anchor 1) 0.025))))))

(defun emureader-history-gui-tests--reopen ()
  "Kill the current EmuReader buffer and reopen the test file."
  (let* ((window (emureader-history-gui-tests--window))
         (buffer (window-buffer window))
         (file emureader-history-gui-tests--test-file))
    (with-current-buffer buffer
      (kill-buffer buffer))
    (with-selected-window window
      (find-file file))
    (setq emureader-history-gui-tests--window (selected-window))
    (redisplay t)))

(defun emureader-history-gui-tests--step-set-view ()
  "Create a distinctive view and let the idle timer save it."
  (let ((window (emureader-history-gui-tests--window)))
    (with-selected-window window
      (emureader-doc-scale-page 2.0)
      (emureader--center-page)
      (emureader--set-window-hscroll window -30 t)
      (set-window-vscroll window 200 t)
      (redisplay t)
      ;; Simulate the post-command-hook that follows a real command.
      (run-hooks 'post-command-hook))
    (setq emureader-history-gui-tests--saved-view
          (emureader-history-gui-tests--view))
    (emureader-history-gui-tests--log
     "saved view: %S" emureader-history-gui-tests--saved-view)
    (emureader-history-gui-tests--schedule
     #'emureader-history-gui-tests--step-check-saved 0.8)))

(defun emureader-history-gui-tests--step-check-saved ()
  "Check the stored entry and reopen to restore its view."
  (let* ((store (emureader-history--read-store))
         (entry (and store
                     (emureader-history--find-entry
                      (expand-file-name
                       (file-truename emureader-history-gui-tests--test-file))
                      store)))
         (saved emureader-history-gui-tests--saved-view))
    (emureader-history-gui-tests--check
     entry "history entry was saved")
    (when entry
      (emureader-history-gui-tests--check
       (eql (plist-get entry :page) (plist-get saved :page))
       "saved page matches the view")
      (emureader-history-gui-tests--check
       (emureader-history-gui-tests--approx
        (plist-get entry :scale) (plist-get saved :scale) 0.001)
       "saved scale matches the view")
      (let ((anchor (plist-get entry :anchor)))
        (emureader-history-gui-tests--check
         (and (vectorp anchor)
              (emureader-history-gui-tests--approx
               (aref anchor 0) (aref (plist-get saved :anchor) 0) 0.001)
              (emureader-history-gui-tests--approx
               (aref anchor 1) (aref (plist-get saved :anchor) 1) 0.001))
         "saved anchor matches the view"))))
  (emureader-history-gui-tests--reopen)
  (emureader-history-gui-tests--schedule
   #'emureader-history-gui-tests--step-restored 1.0))

(defun emureader-history-gui-tests--step-restored ()
  "Check restoration, then reopen in a differently sized frame."
  (let ((saved emureader-history-gui-tests--saved-view))
    (emureader-history-gui-tests--check
     (emureader-history-gui-tests--view-matches-p saved)
     "view restored after reopening: %S"
     (emureader-history-gui-tests--view))
    (emureader-history-gui-tests--reopen)
    (set-frame-size (selected-frame) 95 38)
    (emureader-history-gui-tests--schedule
     #'emureader-history-gui-tests--step-resized 1.0)))

(defun emureader-history-gui-tests--step-resized ()
  "Check that a changed window size does not discard the anchor."
  (let ((saved emureader-history-gui-tests--saved-view))
  (emureader-history-gui-tests--check
   (emureader-history-gui-tests--view-matches-p saved)
   "view restored after a frame size change: %S"
   (emureader-history-gui-tests--view)))
  ;; Append valid trailing data.  The PDF remains readable but its
  ;; SHA-256 digest changes, so the old position must not be restored.
  ;; The old buffer is killed first, so auto-revert cannot record the
  ;; changed file while the old view is still displayed.
  (let ((window (emureader-history-gui-tests--window))
        (buffer (window-buffer (emureader-history-gui-tests--window))))
    (with-current-buffer buffer
      (kill-buffer buffer))
    (let ((coding-system-for-write 'no-conversion))
      (write-region "\n% changed\n" nil
                    emureader-history-gui-tests--test-file t))
    (with-selected-window window
      (find-file emureader-history-gui-tests--test-file))
    (setq emureader-history-gui-tests--window (selected-window))
    (redisplay t))
  (emureader-history-gui-tests--schedule
   #'emureader-history-gui-tests--step-changed 1.0))

(defun emureader-history-gui-tests--step-changed ()
  "Check that changed contents skip the stale saved scale."
  (let ((saved-scale (plist-get emureader-history-gui-tests--saved-view :scale))
        (current (emureader-history-gui-tests--view)))
    (emureader-history-gui-tests--check
     (not (emureader-history-gui-tests--approx
           (plist-get current :scale) saved-scale 0.05))
     "stale scale was not restored after content change: %S" current)
    (emureader-history-gui-tests--check
     (derived-mode-p 'emureader-mode)
     "changed file still opens in EmuReader"))
  (emureader-history-gui-tests--finish))

(defun emureader-history-gui-tests--open ()
  "Prepare the temporary document and open it with history enabled."
  (let ((history-file (make-temp-file "emureader-history-gui-" nil ".eld")))
    (delete-file history-file)
    (setq emureader-history-file history-file))
  (let ((test-file (make-temp-file "emureader-history-gui-" nil ".pdf")))
    (delete-file test-file)
    (copy-file emureader-history-gui-tests--fixture test-file)
    (setq emureader-history-gui-tests--test-file test-file))
  (setq emureader-history-idle-delay 0.15
        emureader-history-anchor-settle-delay 0.15)
  (emureader-history-mode 1)
  (find-file emureader-history-gui-tests--test-file)
  (setq emureader-history-gui-tests--window (selected-window))
  (redisplay t)
  (emureader-history-gui-tests--schedule
   #'emureader-history-gui-tests--step-set-view 0.6))

(condition-case error
    (progn
      (with-temp-file emureader-history-gui-tests--log-file)
      (emureader-history-gui-tests--log "loading history GUI tests")
      (set-frame-size (selected-frame) 110 45)
      (emureader-history-gui-tests--schedule
       #'emureader-history-gui-tests--open 0.3))
  (error (emureader-history-gui-tests--abort error)))

(provide 'emureader-history-gui-tests)
;;; emureader-history-gui-tests.el ends here
