;;; emureader-multidoc-gui-tests.el --- GUI tests for multiple documents -*- lexical-binding: t; -*-

;; Copyright (C) 2026 EssenMoon

;; This file is part of EmuReader.

;;; Commentary:

;; Graphical regression test for opening several documents with theme,
;; continuous scrolling, and history enabled.  It also checks that a
;; foreign overlay survives the window-overlay cleanup and that the public
;; page-change hook fires for programmatic page changes.

;;; Code:

(setq load-prefer-newer t)

(require 'emureader)
(require 'emureader-theme)
(require 'emureader-history)
(require 'emureader-continuous)

(defconst emureader-multidoc-gui-tests--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing this test file.")

(defconst emureader-multidoc-gui-tests--first
  (expand-file-name "fixtures/continuous-sample.pdf"
                    emureader-multidoc-gui-tests--directory)
  "First fixture document.")

(defconst emureader-multidoc-gui-tests--second
  (expand-file-name "fixtures/history-sample.pdf"
                    emureader-multidoc-gui-tests--directory)
  "Second fixture document.")

(defvar emureader-multidoc-gui-tests--log-file
  (or (getenv "EMUREADER_MULTIDOC_GUI_LOG")
      (expand-file-name "emureader-multidoc-gui-test.log"
                        temporary-file-directory))
  "File receiving the test log.")

(defvar emureader-multidoc-gui-tests--failures 0
  "Number of failed checks.")

(defvar emureader-multidoc-gui-tests--window nil
  "Window used by the test.")

(defvar emureader-multidoc-gui-tests--foreign-overlay nil
  "Foreign overlay that must survive EmuReader's overlay management.")

(defvar emureader-multidoc-gui-tests--pages nil
  "Page-change hook records.")

(defvar emureader-multidoc-gui-tests--history-file nil
  "Temporary history file used by the test.")

(defun emureader-multidoc-gui-tests--log (format-string &rest args)
  "Append a formatted line to the test log."
  (write-region (concat (apply #'format format-string args) "\n")
                nil emureader-multidoc-gui-tests--log-file t))

(defun emureader-multidoc-gui-tests--check (condition format-string &rest args)
  "Record whether CONDITION holds, using FORMAT-STRING and ARGS for the log."
  (if condition
      (emureader-multidoc-gui-tests--log
       "ok: %s" (apply #'format format-string args))
    (setq emureader-multidoc-gui-tests--failures
          (1+ emureader-multidoc-gui-tests--failures))
    (emureader-multidoc-gui-tests--log
     "FAIL: %s" (apply #'format format-string args)))
  condition)

(defun emureader-multidoc-gui-tests--schedule (function &optional delay)
  "Run FUNCTION on the event loop after DELAY seconds."
  (run-at-time (or delay 0.5) nil
               (lambda ()
                 (condition-case error
                     (funcall function)
                   (error
                    (emureader-multidoc-gui-tests--log "ABORT: %S" error)
                    (kill-emacs 2))))))

(defun emureader-multidoc-gui-tests--page-record (window page)
  "Record WINDOW and PAGE from `emureader-page-change-hook'."
  (push (list window page) emureader-multidoc-gui-tests--pages))

(defun emureader-multidoc-gui-tests--step-first ()
  "Open the first fixture and prepare the overlay/hook checks."
  (find-file emureader-multidoc-gui-tests--first)
  (setq emureader-multidoc-gui-tests--window (selected-window))
  (redisplay t)
  (emureader-multidoc-gui-tests--check
   (derived-mode-p 'emureader-mode) "first fixture opens in EmuReader")
  (setq emureader-multidoc-gui-tests--foreign-overlay
        (make-overlay (point-min) (point-min)))
  (overlay-put emureader-multidoc-gui-tests--foreign-overlay
               'after-string "foreign overlay")
  (emureader--manage-window-overlays)
  (emureader-multidoc-gui-tests--check
   (overlay-buffer emureader-multidoc-gui-tests--foreign-overlay)
   "window overlay cleanup preserves foreign overlays")
  (add-hook 'emureader-page-change-hook
            #'emureader-multidoc-gui-tests--page-record)
  (emureader-multidoc-gui-tests--schedule
   #'emureader-multidoc-gui-tests--step-second 0.3))

(defun emureader-multidoc-gui-tests--step-second ()
  "Change page, then open a second document in the same window."
  (let ((window emureader-multidoc-gui-tests--window))
    (with-selected-window window
      (emureader-goto-page 2)
      (emureader-multidoc-gui-tests--check
       (cl-some (lambda (record) (= 2 (nth 1 record)))
                emureader-multidoc-gui-tests--pages)
       "page-change hook fires for a programmatic page change")
      (redisplay t)
      (find-file emureader-multidoc-gui-tests--second)
      (emureader-multidoc-gui-tests--check
       (derived-mode-p 'emureader-mode) "second fixture opens in EmuReader")
      (emureader-multidoc-gui-tests--check
       (not (eq (current-buffer)
                (get-file-buffer emureader-multidoc-gui-tests--first)))
       "second fixture is a separate buffer"))
    (emureader-multidoc-gui-tests--schedule
     #'emureader-multidoc-gui-tests--step-rotate 0.6)))

(defun emureader-multidoc-gui-tests--step-rotate ()
  "Rotate and return to the first document."
  (let ((window emureader-multidoc-gui-tests--window))
    (with-selected-window window
      (emureader-rotate-clockwise)
      (redisplay t))
    (emureader-multidoc-gui-tests--schedule
     #'emureader-multidoc-gui-tests--step-return 0.6)))

(defun emureader-multidoc-gui-tests--step-return ()
  "Return to the first document and finish the test."
  (let ((window emureader-multidoc-gui-tests--window)
        (first-buffer (get-file-buffer emureader-multidoc-gui-tests--first)))
    (with-selected-window window
      (switch-to-buffer first-buffer)
      (redisplay t)
      (emureader-multidoc-gui-tests--check
       (derived-mode-p 'emureader-mode) "first document is still usable")
      (emureader-multidoc-gui-tests--check
       (overlay-buffer emureader-multidoc-gui-tests--foreign-overlay)
       "foreign overlay survives document switching")))
  (emureader-multidoc-gui-tests--log "failures=%d"
                                    emureader-multidoc-gui-tests--failures)
  (when emureader-multidoc-gui-tests--history-file
    (ignore-errors (delete-file emureader-multidoc-gui-tests--history-file))
    (ignore-errors
      (delete-directory
       (concat emureader-multidoc-gui-tests--history-file ".lock") t)))
  (kill-emacs (if (zerop emureader-multidoc-gui-tests--failures) 0 1)))

(when (require 'cl-lib nil t)
  (setq emureader-multidoc-gui-tests--history-file
        (make-temp-file "emureader-multidoc-history-" nil ".eld"))
  (delete-file emureader-multidoc-gui-tests--history-file)
  (setq emureader-history-file
        emureader-multidoc-gui-tests--history-file)
  (emureader-continuous-scroll-mode 1)
  (emureader-theme-mode 1)
  (emureader-history-mode 1)
  (emureader-multidoc-gui-tests--schedule
   #'emureader-multidoc-gui-tests--step-first 0.3))

;;; emureader-multidoc-gui-tests.el ends here
