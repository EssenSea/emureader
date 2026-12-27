;;; emureader-theme.el --- Follow the active Emacs theme in EmuReader -*- lexical-binding: t; -*-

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

;; This extension renders EmuReader pages with the colors of the active
;; Emacs theme.  The renderer needs a target background and foreground
;; color, plus optional hue and lightness handling borrowed from the
;; recolor rules used by Sioyek and Zathura.
;;
;; The palette is resolved through `emureader-theme-palette-functions'.
;; A provider receives a frame and returns an alist of semantic role
;; names and color strings.  The roles follow the Modus palette naming
;; convention (`bg-main', `fg-main', `bg-dim', `fg-dim', accents, ...).
;; The first provider that yields `bg-main' and `fg-main' is used.
;; Modus-derived themes can therefore be read through the Modus API,
;; while arbitrary Emacs themes fall back to face attributes.
;;
;; Enable the mode with `(emureader-theme-mode 1)'.  The mode is optional
;; and off by default, like Emacs' other persistent theme integrations.

;;; Code:

(require 'color)
(require 'emureader)

(declare-function emureader-dyn--set-window-theme "ext:emureader-dyn.so"
                  (bg-r bg-g bg-b fg-r fg-g fg-b flags image-policy))
(declare-function modus-themes-get-current-theme "modus-themes")
(declare-function modus-themes-get-color-value "modus-themes"
                  (color &optional with-overrides theme))

(defgroup emureader-theme nil
  "Theme rendering for EmuReader."
  :group 'emureader
  :prefix "emureader-theme-")

(defcustom emureader-theme-keep-hue t
  "Preserve the hue of colored page content while mapping lightness.

When nil, light and dark colors are interpolated directly between the
theme foreground and background.  That produces a duotone page and
also turns colored text and vector charts into the same gradient."
  :type 'boolean
  :group 'emureader-theme)

(defcustom emureader-theme-adjust-lightness nil
  "Apply the lightness curve used by the reference recolor rules.

This suppresses overly bright colored pixels and is only useful
together with `emureader-theme-keep-hue'."
  :type 'boolean
  :group 'emureader-theme)

(defcustom emureader-theme-image-policy 'auto
  "How to handle embedded raster images.

`preserve' keeps image regions unchanged, `map' applies the theme
mapping to them as well, and `auto' preserves ordinary pictures and
charts but maps a page consisting of one full-page image.  The
full-page-image case is treated as a scan so that scanned books can
follow the theme too."
  :type '(choice (const :tag "Preserve embedded images" preserve)
                 (const :tag "Map everything" map)
                 (const :tag "Preserve images, map full-page scans" auto))
  :group 'emureader-theme)

(defcustom emureader-theme-palette-functions
  '(emureader-theme--modus-palette
    emureader-theme--face-palette)
  "Functions tried in order to provide a panel of theme colors.

Each function is called with a frame.  It should return an alist of
semantic role symbols and color strings, using the Modus palette names
where applicable.  At least `bg-main' and `fg-main' must be present;
the first function that supplies usable values for both wins.

Third-party palettes can be added to this list.  Providers that do not
apply to FRAME should return nil."
  :type '(repeat function)
  :group 'emureader-theme)

(defconst emureader-theme--modus-roles
  '(bg-main fg-main
    bg-dim fg-dim
    border cursor
    red green yellow blue magenta cyan)
  "Palette roles read from Modus-derived themes.")

(defvar emureader-theme--hooks-installed nil
  "Non-nil when the global theme hooks are currently installed.")

;;; Palette helpers

(defun emureader-theme--hex-rgb (color)
  "Return COLOR parsed as a hexadecimal color, or nil.
Three, six and twelve hexadecimal digits are accepted."
  (when (and (stringp color)
             (string-match "\\`#\\([0-9a-fA-F]+\\)\\'" color))
    (let* ((digits (match-string 1 color))
           (length (length digits)))
      (cond
       ((= length 3)
        (mapcar (lambda (index)
                  (/ (string-to-number (substring digits index (1+ index)) 16)
                     15.0))
                '(0 1 2)))
       ((= length 6)
        (mapcar (lambda (index)
                  (/ (string-to-number (substring digits index (+ index 2))
                                       16)
                     255.0))
                '(0 2 4)))
       ((= length 12)
        (mapcar (lambda (index)
                  (/ (string-to-number (substring digits index (+ index 4))
                                       16)
                     65535.0))
                '(0 4 8)))
       (t nil)))))

(defun emureader-theme--color-name-p (color &optional frame)
  "Return non-nil if COLOR is a color string usable on FRAME.
Hexadecimal colors are checked syntactically so that palette
providers work in batch jobs.
With no frame, display color support is not consulted for
hexadecimal colors."
  (and (stringp color)
       (not (member color '("unspecified" "unspecified-fg" "unspecified-bg")))
       (or (emureader-theme--hex-rgb color)
           (and (ignore-errors (color-name-to-rgb color frame) t)
                t))))

(defun emureader-theme--rgb (color &optional frame)
  "Return COLOR as a list of three floats, or nil.
Use FRAME for named colors when provided."
  (when (emureader-theme--color-name-p color frame)
    (let ((rgb (or (emureader-theme--hex-rgb color)
                   (ignore-errors (color-name-to-rgb color frame)))))
      (when (and (consp rgb) (= (length rgb) 3)
                 (numberp (nth 0 rgb))
                 (numberp (nth 1 rgb))
                 (numberp (nth 2 rgb)))
        rgb))))

(defun emureader-theme--palette-color (palette role)
  "Return ROLE's color from PALETTE when it is usable, else nil."
  (let ((color (cdr (assq role palette))))
    (and (emureader-theme--color-name-p color) color)))

(defun emureader-theme--valid-palette-p (palette &optional frame)
  "Return non-nil when PALETTE has usable background and foreground.
Resolve named colors for FRAME when given."
  (and (listp palette)
       (emureader-theme--rgb (emureader-theme--palette-color
                              palette 'bg-main)
                              frame)
       (emureader-theme--rgb (emureader-theme--palette-color
                              palette 'fg-main)
                              frame)))

(defun emureader-theme--face-attr (face attr frame)
  "Return usable FACE ATTR color for FRAME, or nil."
  (let ((color (ignore-errors (face-attribute face attr frame))))
    (and (emureader-theme--color-name-p color frame) color)))

(defun emureader-theme--frame-color (frame attr)
  "Return color value of FRAME's ATTR parameter, or nil."
  (let ((color (frame-parameter frame attr)))
    (and (emureader-theme--color-name-p color frame) color)))

;;; Palette providers

(defun emureader-theme--modus-palette (frame)
  "Return a Modus palette alist for FRAME, or nil.

FRAME is ignored because the active Modus palette is global.  Only
the Modus API, not a particular Modus family or derivative, is
required."
  (ignore frame)
  (when (require 'modus-themes nil t)
    (when (and (fboundp 'modus-themes-get-current-theme)
               (modus-themes-get-current-theme))
      (let (palette)
        (dolist (role emureader-theme--modus-roles)
          (let ((color (ignore-errors
                         (modus-themes-get-color-value role t))))
            (when (emureader-theme--color-name-p color)
              (push (cons role color) palette))))
        (nreverse palette)))))

(defun emureader-theme--face-palette (frame)
  "Return a palette derived from FRAME's effective faces.

This is the generic fallback for Emacs themes that do not implement
the Modus palette protocol.  Only core semantic roles are supplied."
  (let* ((background (or (emureader-theme--face-attr 'default :background frame)
                         (emureader-theme--frame-color frame 'background-color)))
         (foreground (or (emureader-theme--face-attr 'default :foreground frame)
                         (emureader-theme--frame-color frame 'foreground-color)))
         (bg-dim (or (emureader-theme--face-attr 'mode-line-inactive
                                                 :background frame)
                     (emureader-theme--face-attr 'fringe :background frame)
                     background))
         (fg-dim (or (emureader-theme--face-attr 'shadow :foreground frame)
                     (emureader-theme--face-attr 'font-lock-comment-face
                                                 :foreground frame)
                     foreground))
         (border (or (emureader-theme--face-attr 'border :background frame)
                     (emureader-theme--face-attr 'fringe :background frame))))
    (when (and (emureader-theme--color-name-p background frame)
               (emureader-theme--color-name-p foreground frame))
      (let ((palette (list (cons 'bg-main background)
                           (cons 'fg-main foreground))))
        (when (emureader-theme--color-name-p bg-dim frame)
          (push (cons 'bg-dim bg-dim) palette))
        (when (emureader-theme--color-name-p fg-dim frame)
          (push (cons 'fg-dim fg-dim) palette))
        (when (emureader-theme--color-name-p border frame)
          (push (cons 'border border) palette))
        palette))))

(defun emureader-theme--palette (frame)
  "Return the first usable palette for FRAME."
  (let (result)
    (dolist (provider emureader-theme-palette-functions)
      (unless result
        (when (functionp provider)
          (let ((palette (ignore-errors (funcall provider frame))))
            (when (emureader-theme--valid-palette-p palette frame)
              (setq result palette))))))
    result))

;;; Applying the theme

(defun emureader-theme--flags ()
  "Return the renderer flag bitmask for the current options."
  (logior (if emureader-theme-keep-hue 2 0)
          (if emureader-theme-adjust-lightness 4 0)))

(defun emureader-theme--image-policy ()
  "Return the renderer image-policy number."
  (pcase emureader-theme-image-policy
    ('preserve 1)
    ('auto 2)
    ('map 0)
    ('tone-map 0)
    (_ 2)))

(defun emureader-theme--can-render-p (window)
  "Return non-nil when WINDOW can receive theme colors."
  (let ((overlay (emureader-current-doc-overlay window)))
    (and (window-live-p window)
         (derived-mode-p 'emureader-mode)
         (emureader-module-available-p)
         (fboundp 'emureader-dyn--set-window-theme)
         (overlayp overlay)
         (eq (overlay-buffer overlay) (current-buffer))
         (bound-and-true-p emureader-current-doc-render-status))))

(defun emureader-theme--apply-window (window &optional palette)
  "Apply theme colors to WINDOW.
Optional PALETTE avoids resolving the active palette again."
  (when (window-live-p window)
    (with-current-buffer (window-buffer window)
      (when (emureader-theme--can-render-p window)
        (let* ((frame (window-frame window))
               (palette (or palette (emureader-theme--palette frame)))
               (bg (emureader-theme--rgb
                    (emureader-theme--palette-color palette 'bg-main)
                    frame))
               (fg (emureader-theme--rgb
                    (emureader-theme--palette-color palette 'fg-main)
                    frame)))
          (when (and bg fg)
            (with-selected-window window
              (emureader-dyn--set-window-theme
               (nth 0 bg) (nth 1 bg) (nth 2 bg)
               (nth 0 fg) (nth 1 fg) (nth 2 fg)
               (logior 1 (emureader-theme--flags))
               (emureader-theme--image-policy)))))))))

(defun emureader-theme--disable-window (window)
  "Disable theme color mapping in WINDOW."
  (when (window-live-p window)
    (with-current-buffer (window-buffer window)
      (when (and (derived-mode-p 'emureader-mode)
                 (emureader-module-available-p)
                 (fboundp 'emureader-dyn--set-window-theme)
                 (let ((overlay (emureader-current-doc-overlay window)))
                   (and (overlayp overlay)
                        (eq (overlay-buffer overlay) (current-buffer)))))
        (with-selected-window window
          (emureader-dyn--set-window-theme
           0.0 0.0 0.0 0.0 0.0 0.0 0 0))))))

(defun emureader-theme--refresh-buffer-windows ()
  "Refresh all Emureader windows showing the current buffer."
  (dolist (window (get-buffer-window-list (current-buffer) nil t))
    (emureader-theme--apply-window window)))

(defun emureader-theme--refresh-frame (frame)
  "Refresh Emureader windows on FRAME."
  (dolist (window (window-list frame 'no-minibuf))
    (emureader-theme--apply-window window)))

(defun emureader-theme--refresh-all ()
  "Refresh Emureader windows on all frames."
  (dolist (frame (frame-list))
    (emureader-theme--refresh-frame frame)))

(defun emureader-theme--disable-frame (frame)
  "Disable theme colors in Emureader windows on FRAME."
  (dolist (window (window-list frame 'no-minibuf))
    (emureader-theme--disable-window window)))

(defun emureader-theme--disable-all ()
  "Disable theme colors in Emureader windows on all frames."
  (dolist (frame (frame-list))
    (emureader-theme--disable-frame frame)))

(defun emureader-theme--window-created (window)
  "Apply the current theme to a newly created WINDOW."
  (emureader-theme--apply-window window))

(defun emureader-theme--window-shown (window)
  "Apply the current theme when an EmuReader buffer is shown in WINDOW."
  (emureader-theme--apply-window window))

(defun emureader-theme--after-initial-display ()
  "Apply the current theme after initial display setup."
  (emureader-theme--refresh-buffer-windows))

(defun emureader-theme--theme-changed (&rest _arguments)
  "Refresh all Emureader windows after a theme change."
  (emureader-theme--refresh-all))

(defun emureader-theme--after-render (&rest _arguments)
  "Reapply the theme after a document reload replaced C window state."
  (emureader-theme--refresh-buffer-windows))

(defun emureader-theme--install-hooks ()
  "Install hooks used while `emureader-theme-mode' is enabled."
  (add-hook 'emureader-window-created-hook
            #'emureader-theme--window-created)
  (add-hook 'emureader-window-shown-hook
            #'emureader-theme--window-shown)
  (add-hook 'emureader-after-initial-display-hook
            #'emureader-theme--after-initial-display)
  (when (boundp 'enable-theme-functions)
    (add-hook 'enable-theme-functions #'emureader-theme--theme-changed))
  (when (boundp 'disable-theme-functions)
    (add-hook 'disable-theme-functions #'emureader-theme--theme-changed))
  (advice-add 'emureader--render-buffer :after
              #'emureader-theme--after-render)
  (setq emureader-theme--hooks-installed t))

(defun emureader-theme--remove-hooks ()
  "Remove hooks installed by `emureader-theme--install-hooks'."
  (remove-hook 'emureader-window-created-hook
               #'emureader-theme--window-created)
  (remove-hook 'emureader-window-shown-hook
               #'emureader-theme--window-shown)
  (remove-hook 'emureader-after-initial-display-hook
               #'emureader-theme--after-initial-display)
  (when (boundp 'enable-theme-functions)
    (remove-hook 'enable-theme-functions #'emureader-theme--theme-changed))
  (when (boundp 'disable-theme-functions)
    (remove-hook 'disable-theme-functions #'emureader-theme--theme-changed))
  (advice-remove 'emureader--render-buffer
                 #'emureader-theme--after-render)
  (setq emureader-theme--hooks-installed nil))

;;;###autoload
(defun emureader-theme-refresh (&optional frame)
  "Reapply the active theme to EmuReader windows.
When FRAME is non-nil, only refresh that frame; otherwise refresh
all frames.  This is useful after changing a palette provider or
Modus palette override."
  (interactive)
  (if frame
      (emureader-theme--refresh-frame frame)
    (emureader-theme--refresh-all)))

;;;###autoload
(define-minor-mode emureader-theme-mode
  "Render EmuReader pages using the active Emacs theme.

The mode is global and off by default.  It prefers Modus-derived
themes through the Modus palette API and falls back to effective face
attributes for other themes.  Theme colors supersede the legacy
`emureader-dark-mode' inversion while this mode is enabled.

The rendering rules for hue preservation, lightness adjustment and
image preservation are based on the recolor settings used by Sioyek
and Zathura; see `emureader-theme-keep-hue',
`emureader-theme-adjust-lightness' and `emureader-theme-image-policy'."
  :global t
  :init-value nil
  :lighter " ETheme"
  :group 'emureader-theme
  (if emureader-theme-mode
      (progn
        (emureader-theme--install-hooks)
        (emureader-theme--refresh-all))
    (emureader-theme--remove-hooks)
    (emureader-theme--disable-all)))

(provide 'emureader-theme)
;;; emureader-theme.el ends here
