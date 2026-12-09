;;; orgify-test.el --- Tests for orgify -*- lexical-binding: t -*-

;; Copyright 2026 Jonathan Chu

;;; Commentary:

;; Each test converts a string in an Org buffer and checks the result.

;;; Code:

(require 'ert)
(require 'orgify)

(defun orgify-test--convert (text)
  "Return TEXT after running `orgify' over it in an Org buffer."
  (with-temp-buffer
    (org-mode)
    (insert text)
    (orgify (point-min) (point-max))
    (buffer-string)))

(ert-deftest orgify-refuses-non-org-buffers ()
  (with-temp-buffer
    (text-mode)
    (should-error (orgify (point-min) (point-max)) :type 'user-error)))

;;; orgify-test.el ends here
