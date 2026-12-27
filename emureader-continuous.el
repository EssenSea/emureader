;;; emureader-continuous.el --- continuous page scrolling for EmuReader -*- lexical-binding: t; -*-

;; Copyright (C) 2026 EssenMoon

;; This file is part of EmuReader.

;;; Commentary:

;; Optional vertical continuous-scrolling mode.  The C renderer keeps a
;; single-column page layout and displays a sliding strip of the current
;; page and its immediate neighbours.  Emacs' window scroll position is
;; the viewport inside that strip; a small post-command synchronisation
;; keeps the current (centre) page and page number up to date.

;;; Code:

(require 'emureader)

(declare-function emureader-dyn--set-window-continuous "ext:emureader-dyn.so"
		  (enabled))
(declare-function emureader-dyn--continuous-sync "ext:emureader-dyn.so" ())

(defvar emureader-continuous-scroll-mode)

(defun emureader-continuous--window-usable-p (window)
  "Return non-nil when WINDOW currently shows an EmuReader page."
  (and (window-live-p window)
       (with-current-buffer (window-buffer window)
         (and (derived-mode-p 'emureader-mode)
              (emureader-current-doc-overlay window)))
       (fboundp 'emureader-dyn--set-window-continuous)))

(defun emureader-continuous--set-window (window enable)
  "Enable continuous display for WINDOW when ENABLE is non-nil.
Disable it when ENABLE is nil."
  (when (emureader-continuous--window-usable-p window)
    (with-selected-window window
      (emureader-dyn--set-window-continuous (if enable 1 0)))))

(defun emureader-continuous--window-list ()
  "Return all windows currently showing an EmuReader page."
  (let (windows)
    (dolist (frame (frame-list))
      (dolist (window (window-list frame 'no-minibuf))
        (when (emureader-continuous--window-usable-p window)
          (push window windows))))
    windows))

(defun emureader-continuous--enable-buffer-windows ()
  "Enable continuous display in the current buffer's windows."
  (when (and emureader-continuous-scroll-mode
             (fboundp 'emureader-dyn--set-window-continuous))
    (dolist (window (get-buffer-window-list (current-buffer) nil t))
      (emureader-continuous--set-window window t))))

(defun emureader-continuous--post-command ()
  "Synchronise the current page after a command changed the viewport."
  (when (and emureader-continuous-scroll-mode
             (fboundp 'emureader-dyn--continuous-sync)
             (derived-mode-p 'emureader-mode)
             (window-live-p (selected-window))
             (emureader-current-doc-overlay (selected-window)))
    (when (ignore-errors (emureader-dyn--continuous-sync))
      (force-mode-line-update))))

(defun emureader-continuous--window-created (window)
  "Enable continuous display in newly created EmuReader WINDOW."
  (when emureader-continuous-scroll-mode
    (emureader-continuous--set-window window t)))

(defun emureader-continuous--window-shown (window)
  "Enable continuous display when WINDOW shows an EmuReader buffer."
  (when emureader-continuous-scroll-mode
    (emureader-continuous--set-window window t)))

(defun emureader-continuous--after-render (&rest _arguments)
  "Restore continuous display after `emureader--render-buffer'."
  (when emureader-continuous-scroll-mode
    (emureader-continuous--enable-buffer-windows)))

(defun emureader-continuous--install-hooks ()
  "Install hooks and advice used by continuous scrolling."
  (add-hook 'emureader-window-created-hook
            #'emureader-continuous--window-created)
  (add-hook 'emureader-window-shown-hook
            #'emureader-continuous--window-shown)
  (add-hook 'emureader-after-initial-display-hook
            #'emureader-continuous--enable-buffer-windows)
  (add-hook 'post-command-hook
            #'emureader-continuous--post-command)
  (advice-add 'emureader--render-buffer :after
              #'emureader-continuous--after-render))

(defun emureader-continuous--remove-hooks ()
  "Remove hooks and advice used by continuous scrolling."
  (remove-hook 'emureader-window-created-hook
               #'emureader-continuous--window-created)
  (remove-hook 'emureader-window-shown-hook
               #'emureader-continuous--window-shown)
  (remove-hook 'emureader-after-initial-display-hook
               #'emureader-continuous--enable-buffer-windows)
  (remove-hook 'post-command-hook
               #'emureader-continuous--post-command)
  (advice-remove 'emureader--render-buffer
                 #'emureader-continuous--after-render))

(defun emureader-continuous--enable-all ()
  "Enable continuous display in all EmuReader windows."
  (emureader-continuous--install-hooks)
  (emureader-continuous--enable-buffer-windows)
  (dolist (window (emureader-continuous--window-list))
    (emureader-continuous--set-window window t)))

(defun emureader-continuous--disable-all ()
  "Disable continuous display in all EmuReader windows."
  (dolist (window (emureader-continuous--window-list))
    (emureader-continuous--set-window window nil))
  (emureader-continuous--remove-hooks))

;;;###autoload
(define-minor-mode emureader-continuous-scroll-mode
  "Show consecutive EmuReader pages in a continuous vertical view.

The mode is global and off by default.  It uses a single-column page
layout and a sliding three-page window, so the bottom of one page and
the top of the next can be visible together while scrolling.  The
current page is the page containing the viewport centre.

The mode requires the C module's `emureader-dyn--set-window-continuous'
function.  Existing EmuReader windows are switched immediately; new
windows and reloaded documents are switched when they are displayed."
  :global t
  :init-value nil
  :lighter " ECont"
  :group 'emureader
  (if emureader-continuous-scroll-mode
      (emureader-continuous--enable-all)
    (emureader-continuous--disable-all)))

(provide 'emureader-continuous)
;;; emureader-continuous.el ends here
