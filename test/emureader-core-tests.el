;;; emureader-core-tests.el --- Batch tests for EmuReader core behavior -*- lexical-binding: t; -*-

;; Copyright (C) 2026 EssenMoon

;; This file is part of EmuReader.

;;; Commentary:

;; Regression tests for overlay ownership, Emacs 31 mode setup, command
;; ordering, and bookmark scroll helpers.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'display-line-numbers)
(require 'emureader)
(require 'emureader-bookmark)

(ert-deftest emureader-core-foreign-overlay-survives-window-close ()
  "Closing an EmuReader window must not delete a foreign overlay."
  (should (emureader-module-available-p))
  (with-temp-buffer
    (let ((overlay (make-overlay (point-min) (point-max))))
      (emureader--window-close-function overlay)
      (should (overlay-buffer overlay)))))

(ert-deftest emureader-core-mode-disables-line-numbers ()
  "EmuReader buffers must actually disable line-number display."
  (with-temp-buffer
    (display-line-numbers-mode 1)
    ;; The imenu menubar hook requires a document-backed buffer with an
    ;; imenu index function; this test only checks mode-local display setup.
    (let ((emureader-mode-hook nil))
      (emureader-mode))
    (should-not display-line-numbers-mode)
    (should-not display-line-numbers)))

(ert-deftest emureader-core-mode-page-border-option ()
  "The hollow cursor border follows `emureader-page-border'."
  (dolist (value '(nil t))
    (let ((emureader-page-border value))
      (with-temp-buffer
        (let ((emureader-mode-hook nil))
          (emureader-mode))
        (should (equal cursor-type (and value 'hollow)))))))

(ert-deftest emureader-core-command-queue-is-fifo ()
  "Queued EmuReader commands run in submission order and clean up."
  (let ((emureader--command-queue nil)
        (order nil)
        (buffer (generate-new-buffer " *emureader-queue-test*")))
    (unwind-protect
        (with-current-buffer buffer
          (cl-letf (((symbol-function 'run-with-idle-timer)
                     (lambda (&rest _arguments) nil)))
            (emureader--enqueue-command (lambda (value) (push value order)) '(1))
            (emureader--enqueue-command (lambda (value) (push value order)) '(2))
            (emureader--process-command-queue)
            (should (equal order '(1)))
            (emureader--process-command-queue)
            (should (equal order '(2 1)))
            (should-not emureader--command-queue)
            (should-not (memq #'emureader--process-command-queue
                              post-command-hook))))
      (kill-buffer buffer))))

(ert-deftest emureader-core-bookmark-vscroll-is-page-relative ()
  "Bookmark pixel scroll accounts for the continuous page offset."
  (cl-letf (((symbol-function 'window-vscroll)
             (lambda (&optional _window _pixels) 120))
            ((symbol-function 'emureader--get-current-page-info)
             (lambda (&optional _window)
               '(0 500 0 30 0 800 0 2))))
    (should (= 90 (emureader-bookmark--page-vscroll-pixels
                   (selected-window))))))

(provide 'emureader-core-tests)
;;; emureader-core-tests.el ends here
