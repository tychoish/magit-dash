;;; test-magit-dash-collect.el --- Tests for the background runner -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Smoke tests for `magit-dash-collect-run-detached'.

;;; Code:

(require 'ert)
(require 'magit-dash-collect)

(defun magit-dash-collect-test--run (fn args)
  "Run FN with ARGS detached; return (:done VALUE) or (:error MESSAGE)."
  (let ((outcome nil)
        (deadline (+ (float-time) 60)))
    (magit-dash-collect-run-detached
     fn args 'subr-x
     (lambda (value) (setq outcome (list :done value)))
     (lambda (msg) (setq outcome (list :error msg))))
    (while (and (null outcome) (< (float-time) deadline))
      (accept-process-output nil 0.1))
    outcome))

(ert-deftest magit-dash-collect/detached-returns-the-result ()
  (should (equal '(:done "ab") (magit-dash-collect-test--run 'concat '("a" "b")))))

(ert-deftest magit-dash-collect/detached-reports-errors ()
  (let ((outcome (magit-dash-collect-test--run 'error '("boom %s" 1))))
    (should (eq :error (car outcome)))
    (should (string-match-p "boom 1" (cadr outcome)))))

(provide 'test-magit-dash-collect)
;;; test-magit-dash-collect.el ends here
