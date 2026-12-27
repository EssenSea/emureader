;;; emureader-theme-gui-tests.el --- GUI tests for EmuReader theme support -*- lexical-binding: t; -*-

;; Copyright (C) 2026 EssenMoon

;; This file is part of EmuReader's theme support.

;;; Commentary:

;; These tests need a graphical Emacs and a built emureader-dyn module.
;; The script runs on the normal event loop and exits with status zero
;; when all checks pass.  Set EMUREADER_THEME_GUI_LOG to choose the log
;; file.  The fixtures are under test/fixtures.

;;; Code:

(setq load-prefer-newer t)

(require 'emureader-theme)
(require 'emureader-continuous)

(defconst emureader-theme-gui-tests--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing this test file.")

(defconst emureader-theme-gui-tests--sample
  (expand-file-name "fixtures/theme-sample.pdf"
                    emureader-theme-gui-tests--directory)
  "Fixture with text and an embedded color image.")

(defconst emureader-theme-gui-tests--scan
  (expand-file-name "fixtures/theme-scan.pdf"
                    emureader-theme-gui-tests--directory)
  "Fixture consisting of a full-page image.")

(defconst emureader-theme-gui-tests--continuous
  (expand-file-name "fixtures/continuous-sample.pdf"
                    emureader-theme-gui-tests--directory)
  "Fixture used for the theme and continuous-scrolling check.")

(defvar emureader-theme-gui-tests--log-file
  (or (getenv "EMUREADER_THEME_GUI_LOG")
      (expand-file-name "emureader-theme-gui-test.log"
                        temporary-file-directory))
  "File receiving the test log.")

(defvar emureader-theme-gui-tests--failures 0
  "Number of failed checks so far.")

(defvar emureader-theme-gui-tests--window nil
  "The EmuReader window used by the checks.")

(defvar emureader-theme-gui-tests--palette
  '((bg-main . "#112233")
    (fg-main . "#ddeeff"))
  "Palette returned by the deterministic test provider.")

(defun emureader-theme-gui-tests--log (format-string &rest args)
  "Append a formatted line to the GUI test log.
FORMAT-STRING and ARGS describe the line."
  (write-region (concat (apply #'format format-string args) "\n")
                nil emureader-theme-gui-tests--log-file t))

(defun emureader-theme-gui-tests--check (condition format-string &rest args)
  "Record a failed check when CONDITION is nil.
FORMAT-STRING and ARGS describe the check."
  (if condition
      (emureader-theme-gui-tests--log
       "ok: %s" (apply #'format format-string args))
    (setq emureader-theme-gui-tests--failures
          (1+ emureader-theme-gui-tests--failures))
    (emureader-theme-gui-tests--log
     "FAIL: %s" (apply #'format format-string args)))
  condition)

(defun emureader-theme-gui-tests--abort (error)
  "Log ERROR and terminate with failure status."
  (emureader-theme-gui-tests--log "ABORT: %S" error)
  (kill-emacs 2))

(defun emureader-theme-gui-tests--guard (function)
  "Call FUNCTION and abort the test on an error."
  (condition-case error
      (funcall function)
    (error (emureader-theme-gui-tests--abort error))))

(defun emureader-theme-gui-tests--schedule (function &optional delay)
  "Schedule FUNCTION after DELAY seconds on the normal event loop."
  (run-at-time (or delay 0.7) nil
               #'emureader-theme-gui-tests--guard function))

(defun emureader-theme-gui-tests--finish ()
  "Log the summary and terminate Emacs."
  (emureader-theme-gui-tests--log "failures=%d"
                                  emureader-theme-gui-tests--failures)
  (kill-emacs (if (zerop emureader-theme-gui-tests--failures) 0 1)))

(defun emureader-theme-gui-tests--window ()
  "Select and return the EmuReader window used by the checks."
  (let ((window emureader-theme-gui-tests--window))
    (unless (and (window-live-p window)
                 (display-graphic-p (window-frame window)))
      (error "Tests need a live graphical window"))
    (select-window window)
    window))

(defun emureader-theme-gui-tests--provider (_frame)
  "Return the deterministic test palette."
  emureader-theme-gui-tests--palette)

(defun emureader-theme-gui-tests--target (role)
  "Return RGB for ROLE in the test palette."
  (or (emureader-theme--rgb
       (cdr (assq role emureader-theme-gui-tests--palette)))
      (error "Test palette lacks a usable %s" role)))

(defun emureader-theme-gui-tests--pnm ()
  "Return the current page PNM as (DATA WIDTH HEIGHT OFFSET).
The image is parsed from WINDOW's overlay display property."
  (let* ((window (emureader-theme-gui-tests--window))
         (overlay (with-current-buffer (window-buffer window)
                    (emureader-current-doc-overlay window)))
         (display (and (overlayp overlay) (overlay-get overlay 'display)))
         (data (and display (plist-get (cdr display) :data))))
    (unless (and (stringp data) (not (multibyte-string-p data)))
      (error "Current page has no unibyte PNM data"))
    (unless (string-match
             "\\`P6[ \t\r\n]+\\([0-9]+\\)[ \t\r\n]+\\([0-9]+\\)[ \t\r\n]+255[ \t\r\n]"
             data)
      (error "Unexpected PNM header"))
    (let ((width (string-to-number (match-string 1 data)))
          (height (string-to-number (match-string 2 data)))
          (offset (match-end 0)))
      (unless (= (length data) (+ offset (* width height 3)))
        (error "PNM size does not match its header"))
      (list data width height offset))))

(defun emureader-theme-gui-tests--pixel (x y)
  "Return the RGB list at X/Y in the current page image."
  (let* ((pnm (emureader-theme-gui-tests--pnm))
         (data (nth 0 pnm))
         (width (nth 1 pnm))
         (offset (nth 3 pnm))
         (index (+ offset (* 3 (+ x (* y width))))))
    (list (aref data index)
          (aref data (+ index 1))
          (aref data (+ index 2)))))

(defun emureader-theme-gui-tests--count-color (rgb)
  "Return the number of pixels equal to RGB in the current page image."
  (let* ((pnm (emureader-theme-gui-tests--pnm))
         (data (nth 0 pnm))
         (offset (nth 3 pnm))
         (length (length data))
         (index offset)
         (count 0)
         (r (nth 0 rgb))
         (g (nth 1 rgb))
         (b (nth 2 rgb)))
    (while (< index length)
      (when (and (= (aref data index) r)
                 (= (aref data (+ index 1)) g)
                 (= (aref data (+ index 2)) b))
        (setq count (1+ count)))
      (setq index (+ index 3)))
    count))

(defun emureader-theme-gui-tests--color-list (color)
  "Return COLOR as an integer RGB list."
  (mapcar (lambda (value) (round (* value 255.0)))
          (or (emureader-theme--rgb color)
              (error "No usable color %S" color))))

(defun emureader-theme-gui-tests--background-check (role)
  "Check the background pixel against ROLE of the test palette."
  (let ((rgb (emureader-theme-gui-tests--color-list
              (cdr (assq role emureader-theme-gui-tests--palette)))))
    (emureader-theme-gui-tests--check
     (equal (emureader-theme-gui-tests--pixel 0 0) rgb)
     "background is %S" rgb)))

(defun emureader-theme-gui-tests--step-open ()
  "Enable theme mode, open the text/image fixture, and inspect it."
  (unless (emureader-module-available-p)
    (error "EmuReader's native module is not available"))
  (setq emureader-theme-palette-functions
        (list #'emureader-theme-gui-tests--provider))
  (emureader-theme-mode 1)
  (find-file emureader-theme-gui-tests--sample)
  (setq emureader-theme-gui-tests--window (selected-window))
  (redisplay t)
  (emureader-theme-gui-tests--schedule
   #'emureader-theme-gui-tests--step-initial))

(defun emureader-theme-gui-tests--step-initial ()
  "Check initial theme rendering and then switch to mapping images."
  (emureader-theme-gui-tests--window)
  (emureader-theme-gui-tests--check
   emureader-theme-mode "theme mode is enabled")
  (emureader-theme-gui-tests--check
   (derived-mode-p 'emureader-mode) "fixture opened in EmuReader")
  (emureader-theme-gui-tests--background-check 'bg-main)
  (emureader-theme-gui-tests--check
   (> (emureader-theme-gui-tests--count-color
       (emureader-theme-gui-tests--color-list
        (cdr (assq 'fg-main emureader-theme-gui-tests--palette))))
      0)
   "at least one pixel maps to fg-main")
  (emureader-theme-gui-tests--check
   (> (emureader-theme-gui-tests--count-color '(255 0 0)) 0)
   "embedded red swatch is preserved by auto policy")
  (setq emureader-theme-image-policy 'map)
  (emureader-theme-refresh)
  (emureader-theme-gui-tests--schedule
   #'emureader-theme-gui-tests--step-mapped))

(defun emureader-theme-gui-tests--step-mapped ()
  "Check that mapping images changes the embedded swatch."
  (emureader-theme-gui-tests--window)
  (emureader-theme-gui-tests--background-check 'bg-main)
  (emureader-theme-gui-tests--check
   (zerop (emureader-theme-gui-tests--count-color '(255 0 0)))
   "embedded red swatch is recolored by map policy")
  (setq emureader-theme-image-policy 'auto)
  (emureader-theme-refresh)
  (emureader-theme-gui-tests--schedule
   #'emureader-theme-gui-tests--step-preserved))

(defun emureader-theme-gui-tests--step-preserved ()
  "Check automatic image preservation and then disable theme mode."
  (emureader-theme-gui-tests--window)
  (emureader-theme-gui-tests--check
   (> (emureader-theme-gui-tests--count-color '(255 0 0)) 0)
   "embedded red swatch is preserved again")
  (emureader-theme-mode -1)
  (emureader-theme-gui-tests--schedule
   #'emureader-theme-gui-tests--step-disabled))

(defun emureader-theme-gui-tests--step-disabled ()
  "Check that disabling theme mode restores the unthemed page."
  (emureader-theme-gui-tests--window)
  (emureader-theme-gui-tests--check
   (equal (emureader-theme-gui-tests--pixel 0 0) '(255 255 255))
   "page background is white after disabling theme mode")
  (emureader-theme-mode 1)
  (emureader-theme-gui-tests--schedule
   #'emureader-theme-gui-tests--step-reenabled))

(defun emureader-theme-gui-tests--step-reenabled ()
  "Check reenabling and a manual palette refresh."
  (emureader-theme-gui-tests--window)
  (emureader-theme-gui-tests--background-check 'bg-main)
  (setq emureader-theme-gui-tests--palette
        '((bg-main . "#223344")
          (fg-main . "#ffeedd")))
  (emureader-theme-refresh)
  (emureader-theme-gui-tests--schedule
   #'emureader-theme-gui-tests--step-refreshed))

(defun emureader-theme-gui-tests--step-refreshed ()
  "Check a palette refresh and the theme-change hook."
  (emureader-theme-gui-tests--window)
  (emureader-theme-gui-tests--background-check 'bg-main)
  (setq emureader-theme-gui-tests--palette
        '((bg-main . "#334455")
          (fg-main . "#ffeecc")))
  ;; Loading a built-in theme must run enable-theme-functions, which
  ;; theme mode installs.  The deterministic provider still supplies
  ;; the test colors.
  (load-theme 'wombat t)
  (emureader-theme-gui-tests--schedule
   #'emureader-theme-gui-tests--step-hook))

(defun emureader-theme-gui-tests--step-hook ()
  "Check the theme-change hook and the generic face fallback."
  (emureader-theme-gui-tests--window)
  (emureader-theme-gui-tests--background-check 'bg-main)
  (setq emureader-theme-palette-functions
        (list #'emureader-theme--face-palette))
  (emureader-theme-refresh)
  (emureader-theme-gui-tests--schedule
   #'emureader-theme-gui-tests--step-fallback))

(defun emureader-theme-gui-tests--step-fallback ()
  "Check face-derived fallback colors, then open a full-page scan."
  (emureader-theme-gui-tests--window)
  (let* ((face-bg (face-attribute 'default :background (selected-frame)))
         (rgb (emureader-theme--color-name-p face-bg))
         (expected (and rgb (emureader-theme-gui-tests--color-list face-bg))))
    (emureader-theme-gui-tests--check
     expected "default face has a usable background color")
    (when expected
      (emureader-theme-gui-tests--check
       (equal (emureader-theme-gui-tests--pixel 0 0) expected)
       "face fallback maps to the default face background")))
  (setq emureader-theme-palette-functions
        (list #'emureader-theme-gui-tests--provider))
  (setq emureader-theme-gui-tests--palette
        '((bg-main . "#112233")
          (fg-main . "#ddeeff")))
  (setq emureader-theme-image-policy 'auto)
  (emureader-theme-refresh)
  (find-file emureader-theme-gui-tests--scan)
  (setq emureader-theme-gui-tests--window (selected-window))
  (redisplay t)
  (emureader-theme-gui-tests--schedule
   #'emureader-theme-gui-tests--step-scan))

(defun emureader-theme-gui-tests--step-scan ()
  "Check auto policy maps a full-page scan, then test continuous mode."
  (emureader-theme-gui-tests--window)
  (emureader-theme-gui-tests--check
   (derived-mode-p 'emureader-mode) "scan opened in EmuReader")
  (emureader-theme-gui-tests--background-check 'bg-main)
  (emureader-continuous-scroll-mode 1)
  (find-file emureader-theme-gui-tests--continuous)
  (setq emureader-theme-gui-tests--window (selected-window))
  (redisplay t)
  (emureader-theme-gui-tests--schedule
   #'emureader-theme-gui-tests--step-continuous))

(defun emureader-theme-gui-tests--step-continuous ()
  "Check that themed page images compose into a continuous strip."
  (emureader-theme-gui-tests--window)
  (emureader-theme-gui-tests--check
   (and emureader-theme-mode
        (derived-mode-p 'emureader-mode))
   "continuous fixture still uses theme mode")
  (emureader-theme-gui-tests--check
   (listp (emureader--get-current-page-info
           (emureader-theme-gui-tests--window)))
   "continuous strip information is available")
  (emureader-theme-gui-tests--background-check 'bg-main)
  (emureader-continuous-scroll-mode -1)
  (emureader-theme-gui-tests--finish))

(condition-case error
    (progn
      (with-temp-file emureader-theme-gui-tests--log-file)
      (emureader-theme-gui-tests--log "loading theme GUI tests")
      (set-frame-size (selected-frame) 110 45)
      (emureader-theme-gui-tests--schedule
       #'emureader-theme-gui-tests--step-open 0.3))
  (error (emureader-theme-gui-tests--abort error)))

(provide 'emureader-theme-gui-tests)
;;; emureader-theme-gui-tests.el ends here
