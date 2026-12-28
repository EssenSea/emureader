;;; emureader-theme-tests.el --- Batch tests for emureader-theme -*- lexical-binding: t; -*-

;; Copyright (C) 2026 EssenMoon

;; This file is part of EmuReader's theme support.

;;; Commentary:

;; These tests do not need a graphical frame.  The rendering behavior
;; is covered by emureader-theme-gui-tests.el.

;;; Code:

(require 'ert)
(require 'emureader-theme)

(ert-deftest emureader-theme-rgb-converts-hex ()
  (let ((rgb (emureader-theme--rgb "#112233")))
    (should rgb)
    (should (= (length rgb) 3))
    (should (< (abs (- (nth 0 rgb) (/ 17.0 255.0))) 1e-9))
    (should (< (abs (- (nth 1 rgb) (/ 34.0 255.0))) 1e-9))
    (should (< (abs (- (nth 2 rgb) (/ 51.0 255.0))) 1e-9))))

(ert-deftest emureader-theme-rgb-rejects-invalid ()
  (should-not (emureader-theme--rgb "unspecified-bg"))
  (should-not (emureader-theme--rgb 'not-a-color))
  (should-not (emureader-theme--rgb nil)))

(ert-deftest emureader-theme-color-name-rejects-invalid-names ()
  (should (emureader-theme--color-name-p "#ffffff"))
  (should-not (emureader-theme--color-name-p "not-a-real-color-name"))
  (should-not (emureader-theme--color-name-p nil)))

(ert-deftest emureader-theme-valid-palette ()
  (should (emureader-theme--valid-palette-p
           '((bg-main . "#101010") (fg-main . "#e0e0e0"))))
  (should-not (emureader-theme--valid-palette-p
               '((bg-main . "#101010"))))
  (should-not (emureader-theme--valid-palette-p
               '((bg-main . "unspecified-bg") (fg-main . "#ffffff")))))

(ert-deftest emureader-theme-palette-functions-use-first-valid ()
  (let ((emureader-theme-palette-functions
         (list (lambda (_frame)
                 '((bg-main . "#010203") (fg-main . "#040506")))
               (lambda (_frame) (error "second provider must not run")))))
    (should (equal (cdr (assq 'bg-main
                              (emureader-theme--palette (selected-frame))))
                   "#010203"))))

(ert-deftest emureader-theme-policy-mapping ()
  (let ((emureader-theme-image-policy 'preserve))
    (should (= 1 (emureader-theme--image-policy))))
  (let ((emureader-theme-image-policy 'map))
    (should (= 0 (emureader-theme--image-policy))))
  (let ((emureader-theme-image-policy 'auto))
    (should (= 2 (emureader-theme--image-policy)))))

(ert-deftest emureader-theme-flags ()
  (let ((emureader-theme-keep-hue t)
        (emureader-theme-adjust-lightness nil))
    (should (= 2 (emureader-theme--flags))))
  (let ((emureader-theme-keep-hue nil)
        (emureader-theme-adjust-lightness t))
    (should (= 4 (emureader-theme--flags)))))

(provide 'emureader-theme-tests)
;;; emureader-theme-tests.el ends here
