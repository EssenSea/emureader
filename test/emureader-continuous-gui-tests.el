;;; emureader-continuous-gui-tests.el --- GUI tests for continuous scrolling -*- lexical-binding: t; -*-

;; Copyright (C) 2026 EssenMoon

;; This file is part of EmuReader.

;;; Commentary:

;; These tests need a graphical Emacs and the built module.  They check
;; that the continuous mode displays more than one page in its strip,
;; that real SPC input advances the centre page while both pages are
;; visible, that page jumps work, and that disabling the mode restores
;; the ordinary single-page display.

;;; Code:

(setq load-prefer-newer t)

(require 'emureader)
(require 'emureader-continuous)

(defconst emureader-continuous-gui-tests--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing this test file.")

(defconst emureader-continuous-gui-tests--fixture
  (expand-file-name "fixtures/continuous-sample.pdf"
                    emureader-continuous-gui-tests--directory)
  "Three-page fixture used by the continuous-scroll checks.")

(defvar emureader-continuous-gui-tests--log-file
  (or (getenv "EMUREADER_CONTINUOUS_GUI_LOG")
      (expand-file-name "emureader-continuous-gui-test.log"
                        temporary-file-directory))
  "File receiving the test log.")

(defvar emureader-continuous-gui-tests--failures 0
  "Number of failed checks so far.")

(defvar emureader-continuous-gui-tests--window nil
  "The EmuReader window used by the checks.")

(defvar emureader-continuous-gui-tests--single-image nil
  "Single-page image size recorded before enabling continuous mode.")

(defvar emureader-continuous-gui-tests--after-scroll nil
  "State recorded after pressing SPC once.")

(defvar emureader-continuous-gui-tests--max-image-size nil
  "Saved `max-image-size' before enabling continuous mode.")

(defun emureader-continuous-gui-tests--log (format-string &rest args)
  "Append a formatted line to the GUI test log."
  (write-region (concat (apply #'format format-string args) "\n")
                nil emureader-continuous-gui-tests--log-file t))

(defun emureader-continuous-gui-tests--check (condition format-string &rest args)
  "Record a failed check when CONDITION is nil."
  (if condition
      (emureader-continuous-gui-tests--log
       "ok: %s" (apply #'format format-string args))
    (setq emureader-continuous-gui-tests--failures
          (1+ emureader-continuous-gui-tests--failures))
    (emureader-continuous-gui-tests--log
     "FAIL: %s" (apply #'format format-string args)))
  condition)

(defun emureader-continuous-gui-tests--abort (error)
  "Log ERROR and terminate with failure status."
  (emureader-continuous-gui-tests--log "ABORT: %S" error)
  (kill-emacs 2))

(defun emureader-continuous-gui-tests--guard (function)
  "Call FUNCTION and abort the test on an error."
  (condition-case error
      (funcall function)
    (error (emureader-continuous-gui-tests--abort error))))

(defun emureader-continuous-gui-tests--schedule (function &optional delay)
  "Schedule FUNCTION after DELAY seconds on the normal event loop."
  (run-at-time (or delay 0.7) nil
               #'emureader-continuous-gui-tests--guard function))

(defun emureader-continuous-gui-tests--finish ()
  "Log the summary and terminate Emacs."
  (emureader-continuous-scroll-mode -1)
  (emureader-continuous-gui-tests--log
   "failures=%d" emureader-continuous-gui-tests--failures)
  (kill-emacs (if (zerop emureader-continuous-gui-tests--failures) 0 1)))

(defun emureader-continuous-gui-tests--window ()
  "Select and return the EmuReader window used by the checks."
  (let ((window emureader-continuous-gui-tests--window))
    (unless (and (window-live-p window)
                 (display-graphic-p (window-frame window)))
      (error "Tests need a live graphical window"))
    (select-window window)
    window))

(defun emureader-continuous-gui-tests--info ()
  "Return continuous page information for the test window."
  (emureader--get-current-page-info
   (emureader-continuous-gui-tests--window)))

(defun emureader-continuous-gui-tests--state ()
  "Return the current scroll and page state as a plist."
  (let* ((window (emureader-continuous-gui-tests--window))
         (info (emureader--get-current-page-info window)))
    (list :page (emureader-current-doc-pagenumber window)
          :vscroll (window-vscroll window t)
          :window-height (window-body-height window t)
          :image (emureader--get-current-doc-image-size window)
          :page-image (emureader--get-current-page-image-size window)
          :info info)))

(defun emureader-continuous-gui-tests--start ()
  "Open the fixture and enable continuous scrolling."
  (setq emureader-continuous-gui-tests--window (selected-window))
  (emureader-continuous-gui-tests--schedule
   #'emureader-continuous-gui-tests--step-initial 1.0))

(defun emureader-continuous-gui-tests--step-initial ()
  "Check the single-page state and enable continuous mode."
  (emureader-continuous-gui-tests--window)
  (let ((single (emureader--get-current-doc-image-size
                 (emureader-continuous-gui-tests--window))))
    (setq emureader-continuous-gui-tests--single-image single)
    (emureader-continuous-gui-tests--check
     (null (emureader-continuous-gui-tests--info))
     "initial display is single-page")
    (emureader-continuous-gui-tests--check
     (equal single (emureader--get-current-page-image-size
                    (emureader-continuous-gui-tests--window)))
     "single-page image equals page image")
    (setq max-image-size 1.5)
    (setq emureader-continuous-gui-tests--max-image-size max-image-size)
    (emureader-continuous-scroll-mode 1)
    (emureader-continuous-gui-tests--schedule
     #'emureader-continuous-gui-tests--step-enabled 0.5)))

(defun emureader-continuous-gui-tests--step-enabled ()
  "Check that enabling continuous mode exposes adjacent pages."
  (let* ((window (emureader-continuous-gui-tests--window))
         (info (emureader--get-current-page-info window)))
    (emureader-continuous-gui-tests--check
     emureader-continuous-scroll-mode "continuous mode is enabled")
  (emureader-continuous-gui-tests--check
   (and (numberp max-image-size) (>= max-image-size 30.0))
   "continuous mode raises the image-size limit for the page strip")
    (emureader-continuous-gui-tests--check
     (and (listp info) (>= (length info) 8))
     "continuous page information is available")
    (when (and (listp info) (>= (length info) 8))
      (emureader-continuous-gui-tests--check
       (>= (nth 7 info) 2)
       "the strip contains the current page and a neighbour")
      (emureader-continuous-gui-tests--check
       (> (nth 5 info) (nth 1 info))
       "the strip is taller than one page")))
  (emureader-continuous-gui-tests--schedule
   #'emureader-continuous-gui-tests--step-scroll 0.5))

(defun emureader-continuous-gui-tests--step-scroll ()
  "Press SPC once and capture the resulting viewport."
  (emureader-continuous-gui-tests--window)
  (execute-kbd-macro (kbd "SPC"))
  (emureader-continuous-gui-tests--schedule
   #'emureader-continuous-gui-tests--step-after-scroll 0.8))

(defun emureader-continuous-gui-tests--step-after-scroll ()
  "Check the centre page and that both pages are visible."
  (let* ((state (emureader-continuous-gui-tests--state))
         (info (plist-get state :info))
         (vscroll (plist-get state :vscroll))
         (window-height (plist-get state :window-height)))
    (setq emureader-continuous-gui-tests--after-scroll state)
    (emureader-continuous-gui-tests--check
     (> (plist-get state :page) 1)
     "SPC advances the centre page")
    (when (and info (>= (length info) 8))
      (emureader-continuous-gui-tests--check
       (and (< vscroll (nth 3 info))
            (> (+ vscroll window-height) (nth 3 info)))
       "the viewport spans the page boundary after SPC")))
  (emureader-continuous-gui-tests--schedule
   #'emureader-continuous-gui-tests--step-goto 0.5))

(defun emureader-continuous-gui-tests--step-goto ()
  "Check that an explicit page jump remains centred in continuous mode."
  (emureader-continuous-gui-tests--window)
  (with-current-buffer (window-buffer (emureader-continuous-gui-tests--window))
    (emureader-goto-page 3))
  (emureader-continuous-gui-tests--schedule
   #'emureader-continuous-gui-tests--step-after-goto 0.8))

(defun emureader-continuous-gui-tests--step-after-goto ()
  "Verify page 3 and then disable continuous mode."
  (let* ((state (emureader-continuous-gui-tests--state))
         (info (plist-get state :info)))
    (emureader-continuous-gui-tests--check
     (= (plist-get state :page) 3) "goto-page reaches page 3")
    (emureader-continuous-gui-tests--check
     (or (null info) (< (nth 7 info) 3))
     "last page has no following strip page")
    (emureader-continuous-scroll-mode -1))
  (emureader-continuous-gui-tests--schedule
   #'emureader-continuous-gui-tests--step-disabled 0.5))

(defun emureader-continuous-gui-tests--step-disabled ()
  "Check that disabling continuous mode restores a single page."
  (let* ((window (emureader-continuous-gui-tests--window))
         (image (emureader--get-current-doc-image-size window)))
    (emureader-continuous-gui-tests--check
     (null (emureader--get-current-page-info window))
     "continuous information is gone after disabling")
    (emureader-continuous-gui-tests--check
     (equal image (emureader--get-current-page-image-size window))
     "single-page image is restored")
    (emureader-continuous-gui-tests--check
     (eql max-image-size emureader-continuous-gui-tests--max-image-size)
     "continuous mode restores the image-size limit"))
  (emureader-continuous-gui-tests--finish))

(defun emureader-continuous-gui-tests--run ()
  "Open the fixture and run the test sequence."
  (setq emureader-continuous-gui-tests--window (selected-window))
  (find-file emureader-continuous-gui-tests--fixture)
  (setq emureader-continuous-gui-tests--window (selected-window))
  (emureader-continuous-gui-tests--schedule
   #'emureader-continuous-gui-tests--step-initial 1.0))

(condition-case error
    (progn
      (unless (emureader-module-available-p)
        (error "EmuReader's native module is not available"))
      (with-temp-file emureader-continuous-gui-tests--log-file)
      (emureader-continuous-gui-tests--log "loading continuous GUI tests")
      (set-frame-size (selected-frame) 110 50)
      (run-at-time 0.5 nil
                   #'emureader-continuous-gui-tests--run))
  (error (emureader-continuous-gui-tests--abort error)))

;;; emureader-continuous-gui-tests.el ends here
