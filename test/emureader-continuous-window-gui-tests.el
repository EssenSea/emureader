;;; emureader-continuous-window-gui-tests.el --- window tests for continuous scrolling -*- lexical-binding: t; -*-

;; Copyright (C) 2026 EssenMoon

;; This file is part of EmuReader.

;;; Commentary:

;; These tests need a graphical Emacs and the built module.  They check
;; that a new window inherits the reading position and that layout
;; changes such as a split or opening the outline keep the current
;; page's viewport-centre anchor.

;;; Code:

(setq load-prefer-newer t)

(require 'emureader)
(require 'emureader-outline)
(require 'emureader-continuous)

(defconst emureader-continuous-window-gui-tests--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing this test file.")

(defconst emureader-continuous-window-gui-tests--fixture
  (expand-file-name "fixtures/continuous-outline-sample.pdf"
                    emureader-continuous-window-gui-tests--directory)
  "Three-page fixture with a PDF outline.")

(defvar emureader-continuous-window-gui-tests--log-file
  (or (getenv "EMUREADER_CONTINUOUS_WINDOW_GUI_LOG")
      (expand-file-name "emureader-continuous-window-gui-test.log"
                        temporary-file-directory))
  "File receiving the test log.")

(defvar emureader-continuous-window-gui-tests--failures 0
  "Number of failed checks so far.")

(defvar emureader-continuous-window-gui-tests--window nil
  "The EmuReader window used by the checks.")

(defvar emureader-continuous-window-gui-tests--page nil
  "Page recorded before a window operation.")

(defvar emureader-continuous-window-gui-tests--anchor nil
  "Viewport-centre anchor recorded before a window operation.")

(defun emureader-continuous-window-gui-tests--log
    (format-string &rest args)
  "Append a formatted line to the GUI test log."
  (write-region (concat (apply #'format format-string args) "\n")
                nil emureader-continuous-window-gui-tests--log-file t))

(defun emureader-continuous-window-gui-tests--check
    (condition format-string &rest args)
  "Record a failed check when CONDITION is nil."
  (if condition
      (emureader-continuous-window-gui-tests--log
       "ok: %s" (apply #'format format-string args))
    (setq emureader-continuous-window-gui-tests--failures
          (1+ emureader-continuous-window-gui-tests--failures))
    (emureader-continuous-window-gui-tests--log
     "FAIL: %s" (apply #'format format-string args)))
  condition)

(defun emureader-continuous-window-gui-tests--approx (left right)
  "Return non-nil when LEFT and RIGHT differ by at most 0.02."
  (<= (abs (- left right)) 0.02))

(defun emureader-continuous-window-gui-tests--abort (error)
  "Log ERROR and terminate with failure status."
  (emureader-continuous-window-gui-tests--log "ABORT: %S" error)
  (kill-emacs 2))

(defun emureader-continuous-window-gui-tests--guard (function)
  "Call FUNCTION and abort the test on an error."
  (condition-case error
      (funcall function)
    (error (emureader-continuous-window-gui-tests--abort error))))

(defun emureader-continuous-window-gui-tests--schedule
    (function &optional delay)
  "Schedule FUNCTION after DELAY seconds on the normal event loop."
  (run-at-time (or delay 0.6) nil
               #'emureader-continuous-window-gui-tests--guard function))

(defun emureader-continuous-window-gui-tests--finish ()
  "Log the summary and terminate Emacs."
  (emureader-continuous-scroll-mode -1)
  (emureader-continuous-window-gui-tests--log
   "failures=%d" emureader-continuous-window-gui-tests--failures)
  (kill-emacs (if (zerop emureader-continuous-window-gui-tests--failures) 0 1)))

(defun emureader-continuous-window-gui-tests--window ()
  "Select and return the EmuReader window used by the checks."
  (let ((window emureader-continuous-window-gui-tests--window))
    (unless (window-live-p window)
      (setq window (get-buffer-window
                    (get-file-buffer emureader-continuous-window-gui-tests--fixture)
                    t)))
    (unless (and (window-live-p window)
                 (display-graphic-p (window-frame window)))
      (error "Tests need a live graphical window"))
    (select-window window)
    window))

(defun emureader-continuous-window-gui-tests--anchor (window)
  "Return the normalized page anchor for WINDOW."
  (let ((info (emureader--get-current-page-info window)))
    (when (and info (> (nth 1 info) 0))
      (/ (+ (window-vscroll window t)
            (/ (window-body-height window t) 2.0)
            (- (nth 3 info)))
         (float (nth 1 info))))))

(defun emureader-continuous-window-gui-tests--set-position ()
  "Put the test window at a distinctive position inside page 1."
  (let ((window (emureader-continuous-window-gui-tests--window)))
    (set-window-vscroll window 80 t)
    (emureader-continuous-window-gui-tests--schedule
     #'emureader-continuous-window-gui-tests--before-split 0.3)))

(defun emureader-continuous-window-gui-tests--before-split ()
  "Record the page and anchor before the split-window test."
  (let ((window (emureader-continuous-window-gui-tests--window)))
    (setq emureader-continuous-window-gui-tests--page
          (emureader-current-doc-pagenumber window)
          emureader-continuous-window-gui-tests--anchor
          (emureader-continuous-window-gui-tests--anchor window))
    (emureader-continuous-window-gui-tests--log
     "before split: page=%S anchor=%S" 
     emureader-continuous-window-gui-tests--page
     emureader-continuous-window-gui-tests--anchor)
    (split-window-right)
    (emureader-continuous-window-gui-tests--schedule
     #'emureader-continuous-window-gui-tests--step-after-split 0.8)))

(defun emureader-continuous-window-gui-tests--step-after-split ()
  "Check that the new window inherited the reading position."
  (let* ((windows (window-list nil 'no-minibuf))
         (new (seq-find (lambda (window)
                          (not (eq window
                                   emureader-continuous-window-gui-tests--window)))
                        windows)))
    (emureader-continuous-window-gui-tests--check
     (and new
          (eql (emureader-current-doc-pagenumber new)
               emureader-continuous-window-gui-tests--page))
     "new window shows the same page")
    (let ((anchor (and new
                       (emureader-continuous-window-gui-tests--anchor new))))
      (emureader-continuous-window-gui-tests--check
       (and anchor
            (emureader-continuous-window-gui-tests--approx
             anchor emureader-continuous-window-gui-tests--anchor))
       "new window inherits the page anchor: %S" anchor)))
  (emureader-continuous-window-gui-tests--schedule
   #'emureader-continuous-window-gui-tests--step-resize 0.5))

(defun emureader-continuous-window-gui-tests--step-resize ()
  "Delete the extra window and wait for its redisplay."
  (let ((window (emureader-continuous-window-gui-tests--window)))
    (delete-other-windows window)
    (emureader-continuous-window-gui-tests--schedule
     #'emureader-continuous-window-gui-tests--step-resize-prepare 0.6)))

(defun emureader-continuous-window-gui-tests--step-resize-prepare ()
  "Set the position before shrinking the window height."
  (let ((window (emureader-continuous-window-gui-tests--window)))
    (set-window-vscroll window 80 t)
    (setq emureader-continuous-window-gui-tests--page
          (emureader-current-doc-pagenumber window)
          emureader-continuous-window-gui-tests--anchor
          (emureader-continuous-window-gui-tests--anchor window))
    (emureader-continuous-window-gui-tests--schedule
     #'emureader-continuous-window-gui-tests--step-resize-split 0.3)))

(defun emureader-continuous-window-gui-tests--step-resize-split ()
  "Split the window below to reduce the current window height."
  (split-window-below)
  (emureader-continuous-window-gui-tests--schedule
   #'emureader-continuous-window-gui-tests--step-after-resize 1.0))

(defun emureader-continuous-window-gui-tests--step-after-resize ()
  "Check that the upper window retained its anchor after shrinking."
  (let ((window emureader-continuous-window-gui-tests--window))
    (emureader-continuous-window-gui-tests--check
     (eql (emureader-current-doc-pagenumber window)
          emureader-continuous-window-gui-tests--page)
     "shrunk window keeps the current page")
    (emureader-continuous-window-gui-tests--check
     (emureader-continuous-window-gui-tests--approx
      (emureader-continuous-window-gui-tests--anchor window)
      emureader-continuous-window-gui-tests--anchor)
     "shrunk window keeps its anchor: %S"
     (emureader-continuous-window-gui-tests--anchor window)))
  (emureader-continuous-window-gui-tests--schedule
   #'emureader-continuous-window-gui-tests--step-outline 0.5))

(defun emureader-continuous-window-gui-tests--step-outline ()
  "Delete the lower window and wait for its redisplay."
  (let ((window (emureader-continuous-window-gui-tests--window)))
    (delete-other-windows window)
    (emureader-continuous-window-gui-tests--schedule
     #'emureader-continuous-window-gui-tests--step-outline-prepare 0.6)))

(defun emureader-continuous-window-gui-tests--step-outline-prepare ()
  "Set the position before opening the outline."
  (let ((window (emureader-continuous-window-gui-tests--window)))
    (set-window-vscroll window 80 t)
    (setq emureader-continuous-window-gui-tests--page
          (emureader-current-doc-pagenumber window)
          emureader-continuous-window-gui-tests--anchor
          (emureader-continuous-window-gui-tests--anchor window))
    (emureader-continuous-window-gui-tests--schedule
     #'emureader-continuous-window-gui-tests--step-open-outline 0.3)))

(defun emureader-continuous-window-gui-tests--step-open-outline ()
  "Open the outline in another window."
  (let ((window (emureader-continuous-window-gui-tests--window)))
    (with-current-buffer (window-buffer window)
      (emureader-outline-show))
    (emureader-continuous-window-gui-tests--schedule
     #'emureader-continuous-window-gui-tests--step-after-outline 1.0)))

(defun emureader-continuous-window-gui-tests--step-after-outline ()
  "Check that the PDF window kept page and anchor after opening outline."
  (let ((window (get-buffer-window
                 (get-file-buffer
                  emureader-continuous-window-gui-tests--fixture) t)))
    (emureader-continuous-window-gui-tests--check
     (and window
          (eql (emureader-current-doc-pagenumber window)
               emureader-continuous-window-gui-tests--page))
     "outline leaves the PDF page unchanged")
    (emureader-continuous-window-gui-tests--check
     (and window
          (emureader-continuous-window-gui-tests--approx
           (emureader-continuous-window-gui-tests--anchor window)
           emureader-continuous-window-gui-tests--anchor))
     "outline keeps the PDF window anchor: %S"
     (and window (emureader-continuous-window-gui-tests--anchor window))))
  (emureader-continuous-window-gui-tests--schedule
   #'emureader-continuous-window-gui-tests--step-switch-away 0.5))

(defun emureader-continuous-window-gui-tests--step-switch-away ()
  "Switch the PDF window to a non-EmuReader buffer."
  (let ((window (get-buffer-window
                 (get-file-buffer
                  emureader-continuous-window-gui-tests--fixture) t)))
    (delete-other-windows window)
    (set-window-buffer window (get-buffer-create " *emu-window-test*")))
  (emureader-continuous-window-gui-tests--schedule
   #'emureader-continuous-window-gui-tests--step-switch-back 0.6))

(defun emureader-continuous-window-gui-tests--step-switch-back ()
  "Display the PDF buffer again and check that an overlay is created."
  (let* ((buffer (get-file-buffer
                  emureader-continuous-window-gui-tests--fixture))
         (window (get-buffer-window buffer t)))
    (unless window
      (setq window (selected-window))
      (set-window-buffer window buffer))
    (select-window window)
    (emureader-continuous-window-gui-tests--schedule
     #'emureader-continuous-window-gui-tests--step-switched 0.8)))

(defun emureader-continuous-window-gui-tests--step-switched ()
  "Check that showing the PDF again has a valid overlay and page."
  (let* ((window (emureader-continuous-window-gui-tests--window))
         (info (emureader--get-current-page-info window)))
    (emureader-continuous-window-gui-tests--check
     (emureader-current-doc-overlay window)
     "returning to the PDF window creates an overlay")
    (emureader-continuous-window-gui-tests--check
     info "returning to the PDF window has continuous geometry"))
  (emureader-continuous-window-gui-tests--finish))

(defun emureader-continuous-window-gui-tests--start ()
  "Open the fixture, enable continuous mode, and begin the checks."
  (find-file emureader-continuous-window-gui-tests--fixture)
  (setq emureader-continuous-window-gui-tests--window (selected-window))
  (emureader-continuous-scroll-mode 1)
  (emureader-doc-scale-page 2.0)
  (emureader-continuous-window-gui-tests--schedule
   #'emureader-continuous-window-gui-tests--set-position 0.8))

(condition-case error
    (progn
      (with-temp-file emureader-continuous-window-gui-tests--log-file)
      (emureader-continuous-window-gui-tests--log
       "loading continuous window GUI tests")
      (set-frame-size (selected-frame) 100 50)
      (emureader-continuous-window-gui-tests--schedule
       #'emureader-continuous-window-gui-tests--start 0.4))
  (error (emureader-continuous-window-gui-tests--abort error)))

;;; emureader-continuous-window-gui-tests.el ends here
