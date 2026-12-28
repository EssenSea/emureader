;;; emureader-history-tests.el --- Batch tests for emureader-history -*- lexical-binding: t; -*-

;; Copyright (C) 2026 EssenMoon

;; This file is part of EmuReader's reading-history support.

;;; Commentary:

;; These tests cover storage, identities and ordering.  GUI tests cover
;; the actual saved and restored window state.

;;; Code:

(require 'ert)
(require 'emureader-history)

(defun emureader-history-tests--entry (path last-access &optional page)
  "Return a valid history entry for PATH with LAST-ACCESS and PAGE."
  (list :path path
        :fingerprint "sha256:0123456789abcdef"
        :size 10
        :mtime '(0 0)
        :page (or page 1)
        :anchor [0.5 0.5]
        :scale 1.0
        :rotation 0
        :title (file-name-nondirectory path)
        :last-access last-access
        :extra nil))

(defmacro emureader-history-tests--with-file (&rest body)
  "Run BODY with a temporary EmuReader history file."
  (declare (indent 0))
  `(let* ((file (make-temp-file "emureader-history-test-" nil ".eld"))
          (emureader-history-file file))
     (unwind-protect
         (progn
           (delete-file file)
           ,@body)
       (ignore-errors (delete-file file))
       (ignore-errors (delete-directory (concat file ".lock") t)))))

(ert-deftest emureader-history-store-roundtrip ()
  (emureader-history-tests--with-file
    (let ((first (emureader-history-tests--entry "/tmp/first.pdf" 1.0))
          (second (emureader-history-tests--entry "/tmp/second.pdf" 2.0 7)))
      (emureader-history--store-entry first)
      (emureader-history--store-entry second)
      (let ((store (emureader-history--read-store)))
        (should (= (plist-get store :version) 1))
        (should (= (length (plist-get store :entries)) 2))
        (should (equal (plist-get
                        (emureader-history--find-entry "/tmp/second.pdf" store)
                        :page)
                       7))))))

(ert-deftest emureader-history-store-keeps-newer-entry ()
  (emureader-history-tests--with-file
    (let* ((path "/tmp/same.pdf")
           (newer (emureader-history-tests--entry path 200.0 9))
           (older (emureader-history-tests--entry path 100.0 1)))
      (emureader-history--store-entry newer)
      (emureader-history--store-entry older)
      (let ((entry (emureader-history--find-entry
                    path (emureader-history--read-store))))
        (should (= (plist-get entry :page) 9))
        (should (= (plist-get entry :last-access) 200.0))))))

(ert-deftest emureader-history-store-preserves-other-entries ()
  (emureader-history-tests--with-file
    (let ((one (emureader-history-tests--entry "/tmp/one.pdf" 1.0))
          (two (emureader-history-tests--entry "/tmp/two.pdf" 2.0)))
      (emureader-history--store-entry one)
      (emureader-history--store-entry two)
      (emureader-history--forget-path "/tmp/one.pdf")
      (let ((store (emureader-history--read-store)))
        (should-not (emureader-history--find-entry "/tmp/one.pdf" store))
        (should (emureader-history--find-entry "/tmp/two.pdf" store))))))

(ert-deftest emureader-history-store-clear ()
  (emureader-history-tests--with-file
    (emureader-history--store-entry
     (emureader-history-tests--entry "/tmp/one.pdf" 1.0))
    (emureader-history--clear-store)
    (let ((store (emureader-history--read-store)))
      (should store)
      (should-not (plist-get store :entries)))))

(ert-deftest emureader-history-sorts-newest-first ()
  (let* ((one (emureader-history-tests--entry "/tmp/one.pdf" 1.0 1))
         (two (emureader-history-tests--entry "/tmp/two.pdf" 2.0 2))
         (store (list :version 1 :entries (list one two)))
         (sorted (emureader-history--sorted-entries store)))
    (should (equal (mapcar (lambda (entry) (plist-get entry :path))
                           sorted)
                   '("/tmp/two.pdf" "/tmp/one.pdf")))))

(ert-deftest emureader-history-digest-detects-content-change ()
  (let ((file (make-temp-file "emureader-history-content-")))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'no-conversion))
            (with-temp-file file (insert "alpha")))
          (let* ((digest (emureader-history--file-digest file))
                 (entry (emureader-history-tests--entry file 1.0))
                 (attributes (file-attributes file)))
            (should digest)
            (setq entry (plist-put entry :fingerprint digest)
                  entry (plist-put entry :size (nth 7 attributes))
                  entry (plist-put entry :mtime (nth 5 attributes)))
            (should (emureader-history--entry-current-p entry file))
            (let ((coding-system-for-write 'no-conversion))
              (with-temp-file file (insert "beta!")))
            (should-not (emureader-history--entry-current-p entry file))))
      (delete-file file))))

(ert-deftest emureader-history-digest-cache-limit ()
  "The digest cache evicts least recently used entries."
  (let ((emureader-history-digest-cache-size 1)
        (emureader-history--digest-cache (make-hash-table :test #'equal))
        (emureader-history--digest-cache-order nil)
        (one (make-temp-file "emureader-history-digest-one-"))
        (two (make-temp-file "emureader-history-digest-two-")))
    (unwind-protect
        (progn
          (with-temp-file one (insert "one"))
          (with-temp-file two (insert "two"))
          (should (emureader-history--file-digest one))
          (should (emureader-history--file-digest two))
          (should (= 1 (hash-table-count emureader-history--digest-cache)))
          (should-not (emureader-history--cached-file-digest one))
          (should (emureader-history--cached-file-digest two)))
      (delete-file one)
      (delete-file two))))

(ert-deftest emureader-history-rejects-invalid-store ()
  (let ((file (make-temp-file "emureader-history-invalid-")))
    (unwind-protect
        (let ((emureader-history-file file))
          (let ((coding-system-for-write 'utf-8-unix))
            (with-temp-file file
              (insert "(:version 99 :entries nil)\n")))
          (should-not (emureader-history--read-store)))
      (delete-file file))))

(ert-deftest emureader-history-rejects-invalid-entries ()
  (let ((entry (emureader-history-tests--entry "/tmp/valid.pdf" 1.0)))
    (should (emureader-history--valid-entry-p entry))
    (should-not (emureader-history--valid-entry-p
                 (plist-put (copy-sequence entry) :page 0)))
    (should-not (emureader-history--valid-entry-p
                 (plist-put (copy-sequence entry) :page 1.5)))
    (should-not (emureader-history--valid-entry-p
                 (plist-put (copy-sequence entry) :scale 0.0)))
    (should-not (emureader-history--valid-entry-p 42))))

(ert-deftest emureader-history-read-store-filters-invalid-entries ()
  (emureader-history-tests--with-file
    (let ((valid (emureader-history-tests--entry "/tmp/valid.pdf" 2.0))
          (invalid (plist-put
                    (emureader-history-tests--entry "/tmp/invalid.pdf" 1.0)
                    :page 0)))
      (emureader-history--write-store
       (list :version 1 :entries (list invalid valid)))
      (let ((store (emureader-history--read-store)))
        (should (= 1 (length (plist-get store :entries))))
        (should (equal (plist-get (car (plist-get store :entries)) :path)
                       "/tmp/valid.pdf"))))))

(provide 'emureader-history-tests)
;;; emureader-history-tests.el ends here
