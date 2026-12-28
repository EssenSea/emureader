;;; emureader-continuous.el --- continuous page scrolling for EmuReader -*- lexical-binding: t; -*-

;; Copyright (C) 2026 EssenMoon

;; Author: EssenMoon <yueqrgg@gmail.com>
;; Maintainer: EssenMoon <yueqrgg@gmail.com>
;; Keywords: lisp, files, tools

;; This file is part of EmuReader.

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

;; Optional vertical continuous-scrolling mode.  The C renderer keeps a
;; single-column page layout and displays a sliding strip of the current
;; page and its immediate neighbours.  Emacs' window scroll position is
;; the viewport inside that strip; a small post-command synchronisation
;; keeps the current (centre) page and page number up to date.

;;; Code:

(require 'emureader)

(declare-function emureader-dyn--set-window-continuous "ext:emureader-dyn.so"
		  (enabled) t)
(declare-function emureader-dyn--continuous-sync "ext:emureader-dyn.so" () t)
(declare-function emureader-dyn--continuous-refresh "ext:emureader-dyn.so" () t)
(declare-function emureader-dyn--goto-page "ext:emureader-dyn.so" (page) t)

(defvar emureader-continuous-scroll-mode)
(defvar emureader-continuous--refresh-timer nil
  "Pending redisplay timer used after window layout changes.")
(defvar emureader-continuous--saved-max-image-size 'unset
  "Saved `max-image-size' value for continuous mode.")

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
             (fboundp 'emureader-dyn--continuous-sync))
    (emureader-continuous--refresh-geometry)
    (when (and (derived-mode-p 'emureader-mode)
               (window-live-p (selected-window))
               (emureader-current-doc-overlay (selected-window)))
      (when (ignore-errors (emureader-dyn--continuous-sync))
        (force-mode-line-update)))))

(defun emureader-continuous--window-created (window)
  "Enable continuous display in newly created EmuReader WINDOW."
  (when emureader-continuous-scroll-mode
    (let* ((source (emureader-continuous--source-window window))
           (page (and source (emureader-current-doc-pagenumber source)))
           (anchor (and source (emureader-continuous--viewport-anchor source))))
      (when (and source page)
        (with-selected-window window
          (unless (eql page (emureader-current-doc-pagenumber window))
            (emureader-continuous--goto-page page))))
      (emureader-continuous--set-window window t)
      (when (and source page
                 (not (eql page (emureader-current-doc-pagenumber window))))
        (with-selected-window window
          (emureader-continuous--goto-page page)))
      (when (and anchor
                 (eql page (emureader-current-doc-pagenumber window)))
        (with-selected-window window
          (emureader-continuous--apply-anchor window anchor)))
      (emureader-continuous--schedule-refresh))))

(defun emureader-continuous--goto-page (page)
  "Go to PAGE without marking an explicit history position."
  (emureader-dyn--goto-page (1- page))
  (emureader--center-page))

(defun emureader-continuous--window-shown (window)
  "Enable continuous display when WINDOW shows an EmuReader buffer."
  (when emureader-continuous-scroll-mode
    (emureader-continuous--set-window window t)
    (emureader-continuous--schedule-refresh)))

(defun emureader-continuous--viewport-anchor (window)
  "Return WINDOW's viewport-centre anchor within its current page."
  (let ((info (ignore-errors (emureader--get-current-page-info window))))
    (when (and info (> (nth 1 info) 0))
      (let* ((height (float (window-body-height window t)))
             (vscroll (float (window-vscroll window t)))
             (page-height (float (nth 1 info)))
             (offset-y (float (nth 3 info)))
             (anchor (/ (+ vscroll (/ height 2.0) (- offset-y))
                        page-height)))
        (max 0.0 (min 1.0 anchor))))))

(defun emureader-continuous--apply-anchor (window anchor)
  "Set WINDOW's vertical position to normalized page ANCHOR."
  (let ((info (ignore-errors (emureader--get-current-page-info window))))
    (when (and info (> (nth 1 info) 0))
      (let* ((height (float (window-body-height window t)))
             (page-height (float (nth 1 info)))
             (vscroll (- (* anchor page-height) (/ height 2.0))))
        (emureader--set-window-page-vscroll window vscroll t)))))

(defun emureader-continuous--source-window (window)
  "Return another EmuReader window showing WINDOW's buffer, if any."
  (let ((buffer (window-buffer window)))
    (seq-find (lambda (candidate)
                (and (window-live-p candidate)
                     (not (eq candidate window))
                     (eq (window-buffer candidate) buffer)
                     (emureader-current-doc-overlay candidate)))
              (get-buffer-window-list buffer nil t))))

(defun emureader-continuous--schedule-refresh ()
  "Schedule a redisplay and geometry refresh after window changes."
  (when (and emureader-continuous-scroll-mode
             (fboundp 'emureader-dyn--continuous-refresh)
             (not (timerp emureader-continuous--refresh-timer)))
    (setq emureader-continuous--refresh-timer
          (run-at-time 0 nil #'emureader-continuous--refresh-now))))

(defun emureader-continuous--refresh-now ()
  "Recalculate continuous viewports and redisplay after window changes."
  (setq emureader-continuous--refresh-timer nil)
  (when emureader-continuous-scroll-mode
    (emureader-continuous--refresh-geometry)
    (redisplay t)))

(defun emureader-continuous--refresh-geometry ()
  "Recalculate continuous viewports after window geometry changes."
  (when (and emureader-continuous-scroll-mode
             (fboundp 'emureader-dyn--continuous-refresh))
    (dolist (window (emureader-continuous--window-list))
      (with-selected-window window
        (ignore-errors (emureader-dyn--continuous-refresh))))
    (force-mode-line-update t)))

(defun emureader-continuous--window-size-change (&rest _arguments)
  "Schedule a refresh after the window layout changed."
  (emureader-continuous--refresh-geometry)
  (emureader-continuous--schedule-refresh))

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
  (add-hook 'window-size-change-functions
            #'emureader-continuous--window-size-change)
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
  (remove-hook 'window-size-change-functions
               #'emureader-continuous--window-size-change)
  (remove-hook 'post-command-hook
               #'emureader-continuous--post-command)
  (advice-remove 'emureader--render-buffer
                 #'emureader-continuous--after-render))

(defun emureader-continuous--enable-all ()
  "Enable continuous display in all EmuReader windows."
  (when (eq emureader-continuous--saved-max-image-size 'unset)
    (setq emureader-continuous--saved-max-image-size max-image-size)
    (when (and (numberp max-image-size)
               (< max-image-size 30.0))
      ;; A three-page strip at a page fitted to a wide window can exceed
      ;; Emacs' default ten-times-frame limit.
      (setq max-image-size 30.0)))
  (emureader-continuous--install-hooks)
  (emureader-continuous--enable-buffer-windows)
  (dolist (window (emureader-continuous--window-list))
    (emureader-continuous--set-window window t)))

(defun emureader-continuous--disable-all ()
  "Disable continuous display in all EmuReader windows."
  (when (timerp emureader-continuous--refresh-timer)
    (cancel-timer emureader-continuous--refresh-timer)
    (setq emureader-continuous--refresh-timer nil))
  (dolist (window (emureader-continuous--window-list))
    (emureader-continuous--set-window window nil))
  (emureader-continuous--remove-hooks)
  (unless (eq emureader-continuous--saved-max-image-size 'unset)
    (setq max-image-size emureader-continuous--saved-max-image-size
          emureader-continuous--saved-max-image-size 'unset)))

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
