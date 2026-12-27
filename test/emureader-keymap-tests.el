;;; emureader-keymap-tests.el --- Regression tests for EmuReader keymaps -*- lexical-binding: t; -*-

;; Copyright (C) 2026 EssenMoon

;; This file is part of EmuReader.

;;; Commentary:

;; `special-mode-map' binds the generic screen-scrolling keys.  EmuReader
;; overrides them locally; keep the inherited duplicates out of the
;; parent map so keymap inspection shows a single command for each key.

;;; Code:

(require 'ert)
(require 'emureader)

(ert-deftest emureader-mode-map-overrides-scroll-keys-unambiguously ()
  (should (eq (lookup-key emureader-mode-map (kbd "SPC"))
              #'emureader-scroll-down-screen-or-next-page))
  (should (eq (lookup-key emureader-mode-map (kbd "DEL"))
              #'emureader-scroll-up-screen-or-prev-page))
  (should (eq (lookup-key emureader-mode-map (kbd "S-SPC"))
              #'emureader-scroll-up-screen-or-prev-page))
  (let ((parent (keymap-parent emureader-mode-map)))
    (should parent)
    (should-not (lookup-key parent (kbd "SPC")))
    (should-not (lookup-key parent (kbd "DEL")))
    (should-not (lookup-key parent (kbd "S-SPC")))
    ;; Non-overridden special-mode keys remain available through the
    ;; copied parent map.
    (should (eq (lookup-key emureader-mode-map (kbd "q")) #'quit-window))))

(provide 'emureader-keymap-tests)
;;; emureader-keymap-tests.el ends here
