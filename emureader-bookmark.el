;;; emureader-bookmark.el --- bookmarks integration for the EMuReader -*- lexical-binding: t; -*-

;; Copyright (C) 2025-2026 Free Software Foundation, Inc.

;; Author: Tushar <tusharhero@sdf.org>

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

;; Bookmark record support for EmuReader documents.

;;; Code:

(require 'emureader)
(require 'bookmark)

(defun emureader-bookmark--page-vscroll-pixels (window)
  "Return WINDOW's vertical scroll in pixels relative to its current page."
  (when window
    (let* ((vscroll (window-vscroll window t))
           (info (and (fboundp 'emureader--get-current-page-info)
                      (ignore-errors
                        (emureader--get-current-page-info window)))))
      (if info
          (- vscroll (nth 3 info))
        vscroll))))

(defun emureader-bookmark--restore-vscroll (window pixels lines)
  "Restore vertical scroll in WINDOW from PIXELS or legacy LINES."
  (when (window-live-p window)
    (cond
     ((numberp pixels)
      (let ((info (and (fboundp 'emureader--get-current-page-info)
                       (ignore-errors
                         (emureader--get-current-page-info window)))))
        (if info
            (emureader--set-window-page-vscroll window pixels t)
          (let* ((image-height
                  (cdr (emureader--get-current-doc-image-size window)))
                 (window-height (window-body-height window t))
                 (maximum (max 0 (- (if (numberp image-height)
                                        image-height
                                      0)
                                    window-height))))
            (set-window-vscroll window
                                (max 0 (min pixels maximum)) t)))))
     ((numberp lines)
      (emureader--set-window-vscroll window lines)))))

;;;###autoload
(defun emureader-bookmark-make-record ()
  "Create a bookmark record for the current EmuReader document."
  (let ((win (emureader--current-doc-window)))
    (append (bookmark-make-record-default nil t 1)
            (list (cons 'page (emureader-current-doc-pagenumber win))
		  (cons 'scale (emureader-current-doc-scale-value win))
		  (cons 'hscroll (and win (emureader--window-hscroll win)))
		  (cons 'vscroll (and win (window-vscroll win)))
		  (cons 'vscroll-pixels
                        (and win
                             (emureader-bookmark--page-vscroll-pixels win)))
		  '(handler . emureader-bookmark-jump)))))

;;;###autoload
(defun emureader-bookmark-jump (bookmark)
  "Jump to BOOKMARK's EmuReader document and restore its view."
  (let ((page (bookmark-prop-get bookmark 'page))
        (file (bookmark-prop-get bookmark 'filename))
        (scale (bookmark-prop-get bookmark 'scale))
	(hscroll (bookmark-prop-get bookmark 'hscroll))
	(vscroll (bookmark-prop-get bookmark 'vscroll))
        (vscroll-pixels (bookmark-prop-get bookmark 'vscroll-pixels)))
    (find-file file)
    (when (emureader-module-available-p)
      (emureader--manage-window-overlays)
      (when scale (emureader-doc-scale-page scale))
      (when page (emureader-goto-page page))
      (when hscroll (emureader--set-window-hscroll nil hscroll))
      (emureader-bookmark--restore-vscroll
       (selected-window) vscroll-pixels vscroll))))

(put 'emureader-bookmark-jump 'bookmark-handler-type "EMuReader")

(provide 'emureader-bookmark)
;;; emureader-bookmark.el ends here
