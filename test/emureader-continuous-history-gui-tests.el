;;; emureader-continuous-history-gui-tests.el --- continuous history GUI tests -*- lexical-binding: t; -*-

;; Copyright (C) 2026 EssenMoon

;; This file is part of EmuReader.

;;; Commentary:

;; Verify that reading history stores and restores the centre-page anchor
;; while continuous scrolling is enabled.

;;; Code:

(setq load-prefer-newer t)

(require 'emureader)
(require 'emureader-history)
(require 'emureader-continuous)

(defconst emureader-continuous-history-gui-tests--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing this test file.")

(defconst emureader-continuous-history-gui-tests--fixture
  (expand-file-name "fixtures/continuous-sample.pdf"
                    emureader-continuous-history-gui-tests--directory)
  "Fixture used by the continuous history checks.")

(defvar emureader-continuous-history-gui-tests--log-file
  (or (getenv "EMUREADER_CONTINUOUS_HISTORY_GUI_LOG")
      (expand-file-name "emureader-continuous-history-gui-test.log"
                        temporary-file-directory))
  "File receiving the test log.")

(defvar emureader-continuous-history-gui-tests--failures 0
  "Number of failed checks so far.")

(defvar emureader-continuous-history-gui-tests--window nil
  "The EmuReader window used by the checks.")

(defvar emureader-continuous-history-gui-tests--saved-page nil)
(defvar emureader-continuous-history-gui-tests--saved-anchor nil)

(defun emureader-continuous-history-gui-tests--log
    (format-string &rest args)
  "Append a formatted line to the GUI test log."
  (write-region (concat (apply #'format format-string args) "\n")
                nil emureader-continuous-history-gui-tests--log-file t))

(defun emureader-continuous-history-gui-tests--check
    (condition format-string &rest args)
  "Record a failed check when CONDITION is nil."
  (if condition
      (emureader-continuous-history-gui-tests--log
       "ok: %s" (apply #'format format-string args))
    (setq emureader-continuous-history-gui-tests--failures
          (1+ emureader-continuous-history-gui-tests--failures))
    (emureader-continuous-history-gui-tests--log
     "FAIL: %s" (apply #'format format-string args)))
  condition)

(defun emureader-continuous-history-gui-tests--abort (error)
  "Log ERROR and terminate with failure status."
  (emureader-continuous-history-gui-tests--log "ABORT: %S" error)
  (kill-emacs 2))

(defun emureader-continuous-history-gui-tests--guard (function)
  "Call FUNCTION and abort the test on an error."
  (condition-case error
      (funcall function)
    (error (emureader-continuous-history-gui-tests--abort error))))

(defun emureader-continuous-history-gui-tests--schedule
    (function &optional delay)
  "Schedule FUNCTION after DELAY seconds on the normal event loop."
  (run-at-time (or delay 0.7) nil
               #'emureader-continuous-history-gui-tests--guard function))

(defun emureader-continuous-history-gui-tests--finish ()
  "Log the summary and terminate Emacs."
  (emureader-continuous-scroll-mode -1)
  (emureader-history-mode -1)
  (when (and emureader-history-file
             (file-exists-p emureader-history-file))
    (ignore-errors (delete-file emureader-history-file)))
  (emureader-continuous-history-gui-tests--log
   "failures=%d" emureader-continuous-history-gui-tests--failures)
  (kill-emacs (if (zerop emureader-continuous-history-gui-tests--failures) 0 1)))

(defun emureader-continuous-history-gui-tests--window ()
  "Select and return the EmuReader window used by the checks."
  (let ((window emureader-continuous-history-gui-tests--window))
    (unless (and (window-live-p window)
                 (display-graphic-p (window-frame window)))
      (error "Tests need a live graphical window"))
    (select-window window)
    window))

(defun emureader-continuous-history-gui-tests--anchor ()
  "Return the current page anchor for the test window."
  (let* ((window (emureader-continuous-history-gui-tests--window))
         (image (emureader-history--image-size window)))
    (and image (emureader-history--window-anchor window image))))

(defun emureader-continuous-history-gui-tests--open ()
  "Open the fixture with continuous scrolling and history enabled."
  (setq emureader-history-idle-delay 0.1
        emureader-history-anchor-settle-delay 0.1)
  (emureader-history-mode 1)
  (emureader-continuous-scroll-mode 1)
  (find-file emureader-continuous-history-gui-tests--fixture)
  (setq emureader-continuous-history-gui-tests--window (selected-window))
  (redisplay t)
  (emureader-continuous-history-gui-tests--schedule
   #'emureader-continuous-history-gui-tests--step-prepare 1.0))

(defun emureader-continuous-history-gui-tests--step-prepare ()
  "Create a distinctive view and save it."
  (let ((window (emureader-continuous-history-gui-tests--window)))
    (with-current-buffer (window-buffer window)
      (emureader-goto-page 2)
      (let* ((info (emureader--get-current-page-info window))
             (page-offset (nth 3 info))
             (page-height (nth 1 info))
             (target (+ page-offset
                        (round (* 0.2 page-height)))))
        (set-window-vscroll window target t)
        (run-hooks 'post-command-hook)
        (setq emureader-continuous-history-gui-tests--saved-page
              (emureader-current-doc-pagenumber window)
              emureader-continuous-history-gui-tests--saved-anchor
              (emureader-continuous-history-gui-tests--anchor))
        (emureader-history--save-window window)
        (emureader-continuous-history-gui-tests--log
         "saved page=%S anchor=%S info=%S"
         emureader-continuous-history-gui-tests--saved-page
         emureader-continuous-history-gui-tests--saved-anchor info))))
  (emureader-continuous-history-gui-tests--schedule
   #'emureader-continuous-history-gui-tests--step-reopen 0.7))

(defun emureader-continuous-history-gui-tests--step-reopen ()
  "Reopen the fixture and let history restore the view."
  (let* ((window (emureader-continuous-history-gui-tests--window))
         (buffer (window-buffer window)))
    (with-current-buffer buffer
      (kill-buffer buffer))
    (with-selected-window window
      (find-file emureader-continuous-history-gui-tests--fixture))
    (setq emureader-continuous-history-gui-tests--window (selected-window))
    (emureader-continuous-history-gui-tests--schedule
     #'emureader-continuous-history-gui-tests--step-restored 1.2)))

(defun emureader-continuous-history-gui-tests--step-restored ()
  "Check that page and anchor survive continuous history restore."
  (let ((window (emureader-continuous-history-gui-tests--window))
        (page emureader-continuous-history-gui-tests--saved-page)
        (anchor emureader-continuous-history-gui-tests--saved-anchor))
    (emureader-continuous-history-gui-tests--check
     (eql (emureader-current-doc-pagenumber window) page)
     "current page restored in continuous mode")
    (emureader-continuous-history-gui-tests--check
     (and (vectorp anchor)
          (let ((current (emureader-continuous-history-gui-tests--anchor)))
            (and (vectorp current)
                 (<= (abs (- (aref current 1) (aref anchor 1))) 0.05))))
     "centre-page anchor restored in continuous mode")
    (emureader-continuous-history-gui-tests--check
     (listp (emureader--get-current-page-info window))
     "continuous display is active after history restore"))
  (emureader-continuous-history-gui-tests--finish))

(condition-case error
    (progn
      (with-temp-file emureader-continuous-history-gui-tests--log-file)
      (emureader-continuous-history-gui-tests--log
       "loading continuous history GUI tests")
      (setq emureader-history-file
            (make-temp-file "emureader-continuous-history-" nil ".eld"))
      (set-frame-size (selected-frame) 110 50)
      (emureader-continuous-history-gui-tests--schedule
       #'emureader-continuous-history-gui-tests--open 0.4))
  (error (emureader-continuous-history-gui-tests--abort error)))

;;; emureader-continuous-history-gui-tests.el ends here
