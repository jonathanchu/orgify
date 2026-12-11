;;; orgify-llm-test.el --- Tests for orgify-llm -*- lexical-binding: t -*-

;; Copyright 2026 Jonathan Chu

;;; Commentary:

;; gptel is stubbed: `gptel-request' answers synchronously with a fixed
;; reply, so these tests need neither gptel nor a network.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'orgify)

(defvar gptel-model)

(defmacro orgify-llm-test--with-stub (reply &rest body)
  "Run BODY with a stub gptel whose model always answers REPLY.
`request' is bound to the prompt and keyword arguments of the last
`gptel-request' call."
  (declare (indent 1))
  `(let ((gptel-model 'test-model)
         (request nil))
     (provide 'gptel)
     (cl-letf (((symbol-function 'gptel-request)
                (lambda (prompt &rest args)
                  (setq request (cons prompt args))
                  (funcall (plist-get args :callback) ,reply nil))))
       (unwind-protect (progn ,@body)
         (setq features (delq 'gptel features))
         (when (get-buffer "*orgify-llm*")
           (kill-buffer "*orgify-llm*"))))))

(defmacro orgify-llm-test--with-reply (reply text &rest body)
  "Run `orgify-llm' over TEXT with the model answering REPLY, then BODY.
BODY runs in the source buffer, with `request' bound as in
`orgify-llm-test--with-stub'.  The stub replies synchronously, so the
preview's `pop-to-buffer' would otherwise leave BODY in the preview."
  (declare (indent 2))
  `(orgify-llm-test--with-stub ,reply
     (with-temp-buffer
       (org-mode)
       (insert ,text)
       (save-current-buffer (orgify-llm (point-min) (point-max)))
       ,@body)))

(ert-deftest orgify-llm-sends-text-and-system-prompt ()
  (orgify-llm-test--with-reply "* Notes\n" "notes\n"
    (should (equal (car request) "notes\n"))
    (should (equal (plist-get (cdr request) :system)
                   orgify-llm-system-prompt))))

(ert-deftest orgify-llm-accept-replaces-only-the-region ()
  (orgify-llm-test--with-stub "- a\n- b\n"
    (with-temp-buffer
      (org-mode)
      (insert "#+title: T\n\na\nb\n\nend\n")
      (save-current-buffer (orgify-llm 13 17))
      (with-current-buffer "*orgify-llm*"
        (should (equal (buffer-string) "- a\n- b\n"))
        (orgify-llm-accept))
      (should (equal (buffer-string) "#+title: T\n\n- a\n- b\n\nend\n"))
      (should-not (get-buffer "*orgify-llm*")))))

(ert-deftest orgify-llm-accept-refuses-if-source-changed ()
  (orgify-llm-test--with-reply "* Notes\n" "notes\n"
    (goto-char (point-min))
    (insert "edited ")
    (with-current-buffer "*orgify-llm*"
      (should-error (orgify-llm-accept) :type 'user-error))
    (should (equal (buffer-string) "edited notes\n"))))

(ert-deftest orgify-llm-strips-code-fences ()
  (orgify-llm-test--with-reply "```org\n* Notes\n```\n" "notes\n"
    (with-current-buffer "*orgify-llm*"
      (should (equal (buffer-string) "* Notes\n")))))

(ert-deftest orgify-llm-unchanged-reply-opens-no-preview ()
  (orgify-llm-test--with-reply "* Notes\n" "* Notes\n"
    (should-not (get-buffer "*orgify-llm*"))))

(ert-deftest orgify-llm-requires-gptel ()
  (let ((load-path nil))
    (with-temp-buffer
      (org-mode)
      (should-error (orgify-llm (point-min) (point-max)) :type 'user-error))))

(ert-deftest orgify-llm-diff-shows-changes ()
  (orgify-llm-test--with-reply "* Notes\n" "notes\n"
    (unwind-protect
        (progn
          (with-current-buffer "*orgify-llm*"
            (orgify-llm-diff))
          (with-current-buffer "*orgify-diff*"
            (should (string-search "-notes" (buffer-string)))
            (should (string-search "+* Notes" (buffer-string)))))
      (when (get-buffer "*orgify-diff*")
        (kill-buffer "*orgify-diff*")))))

;;; orgify-llm-test.el ends here
