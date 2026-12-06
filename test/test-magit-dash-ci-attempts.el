;;; test-magit-dash-ci-attempts.el --- Tests for latest-attempt CI rollups -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:

;; A commit's check list holds every attempt of every check: a cancelled
;; run and the re-run that replaced it both appear, and the list is not
;; newest-first.  GitHub shows only the latest attempt of each check, so
;; the dashboard rollups must do the same.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'magit-dash)
(require 'magit-dash-gh)
(require 'magit-dash-gh-ci)
(require 'magit-dash-status)
(require 'magit-dash-pr)

(defun md-ci/run (workflow name conclusion started &optional status)
  "Return a gh-style CheckRun item for check NAME of WORKFLOW."
  `((__typename . "CheckRun")
    (workflowName . ,workflow)
    (name . ,name)
    (conclusion . ,conclusion)
    (status . ,(or status "COMPLETED"))
    (startedAt . ,started)
    (completedAt . ,started)))

(defun md-ci/gql-node (workflow name conclusion started &optional status)
  "Return a GraphQL CheckRun node for check NAME of WORKFLOW."
  `((__typename . "CheckRun")
    (name . ,name)
    (conclusion . ,conclusion)
    (status . ,(or status "COMPLETED"))
    (startedAt . ,started)
    (completedAt . ,started)
    (checkSuite (workflowRun (workflow (name . ,workflow))))))

(defun md-ci/sym (rollup)
  "Return the plain text of the status rollup symbol for ROLLUP."
  (substring-no-properties (magit-dash-status--rollup-ci-symbol rollup)))

;;; Helper

(ert-deftest md-ci/latest-checks-keeps-newest-attempt ()
  (let ((got (magit-dash-gh-latest-checks
              (list (md-ci/run "CI" "lint" "CANCELLED" "2026-12-06T01:06:42Z")
                    (md-ci/run "CI" "lint" "SUCCESS" "2026-12-06T01:08:53Z")))))
    (should (= 1 (length got)))
    (should (equal "SUCCESS" (alist-get 'conclusion (car got))))))

(ert-deftest md-ci/latest-checks-ignores-list-order ()
  (let ((got (magit-dash-gh-latest-checks
              (list (md-ci/run "CI" "lint" "SUCCESS" "2026-12-06T01:08:53Z")
                    (md-ci/run "CI" "lint" "CANCELLED" "2026-12-06T01:06:42Z")))))
    (should (equal "SUCCESS" (alist-get 'conclusion (car got))))))

(ert-deftest md-ci/latest-checks-keeps-distinct-workflows ()
  (should (= 2 (length (magit-dash-gh-latest-checks
                        (list (md-ci/run "CI" "lint" "SUCCESS" "2026-12-06T01:00:00Z")
                              (md-ci/run "Koalaty" "lint" "CANCELLED"
                                         "2026-12-06T01:01:00Z")))))))

(ert-deftest md-ci/latest-checks-running-rerun-beats-finished-attempt ()
  (let* ((rerun '((__typename . "CheckRun") (workflowName . "CI") (name . "t")
                  (conclusion . "") (status . "IN_PROGRESS")
                  (startedAt . "2026-12-06T02:00:00Z")
                  (completedAt . "0001-01-01T00:00:00Z")))
         (got (magit-dash-gh-latest-checks
               (list (md-ci/run "CI" "t" "FAILURE" "2026-12-06T01:00:00Z") rerun))))
    (should (= 1 (length got)))
    (should (equal "IN_PROGRESS" (alist-get 'status (car got))))))

(ert-deftest md-ci/latest-checks-passes-untimestamped-items-through ()
  (let ((items (list '((__typename . "CheckRun") (name . "a") (conclusion . "SUCCESS"))
                     '((__typename . "CheckRun") (name . "a") (conclusion . "CANCELLED")))))
    (should (equal items (magit-dash-gh-latest-checks items)))))

(ert-deftest md-ci/latest-checks-keys-status-contexts-by-context ()
  (let ((got (magit-dash-gh-latest-checks
              (list '((__typename . "StatusContext") (context . "ci/x")
                      (state . "FAILURE") (startedAt . "2026-12-06T01:00:00Z"))
                    '((__typename . "StatusContext") (context . "ci/x")
                      (state . "SUCCESS") (startedAt . "2026-12-06T01:05:00Z"))))))
    (should (= 1 (length got)))
    (should (equal "SUCCESS" (alist-get 'state (car got))))))

(ert-deftest md-ci/latest-checks-accepts-vectors ()
  (should (= 1 (length (magit-dash-gh-latest-checks
                        (vector (md-ci/run "CI" "a" "CANCELLED" "2026-12-06T01:00:00Z")
                                (md-ci/run "CI" "a" "SUCCESS" "2026-12-06T01:01:00Z")))))))

;;; Status section rollup symbol (the "⊘" on a green PR)

(ert-deftest md-ci/rollup-symbol-superseded-cancelled-is-green ()
  (should (equal "✓"
                 (md-ci/sym
                  (list (md-ci/run "CI" "lint" "CANCELLED" "2026-12-06T01:06:42Z")
                        (md-ci/run "CI" "build" "CANCELLED" "2026-12-06T01:06:43Z")
                        (md-ci/run "CI" "lint" "SUCCESS" "2026-12-06T01:08:53Z")
                        (md-ci/run "CI" "build" "SUCCESS" "2026-12-06T01:09:10Z"))))))

(ert-deftest md-ci/rollup-symbol-skipped-checks-do-not-block-green ()
  (should (equal "✓"
                 (md-ci/sym
                  (list (md-ci/run "CI" "lint" "SUCCESS" "2026-12-06T01:00:00Z")
                        (md-ci/run "Koalaty" "review" "SKIPPED" "2026-12-06T01:00:00Z")
                        (md-ci/run "CI" "fmt" "NEUTRAL" "2026-12-06T01:00:00Z"))))))

(ert-deftest md-ci/rollup-symbol-latest-cancelled-still-shows ()
  (should (equal "⊘"
                 (md-ci/sym
                  (list (md-ci/run "CI" "lint" "SUCCESS" "2026-12-06T01:00:00Z")
                        (md-ci/run "CI" "lint" "CANCELLED" "2026-12-06T01:05:00Z"))))))

(ert-deftest md-ci/rollup-symbol-failure-superseded-by-success-is-green ()
  (should (equal "✓"
                 (md-ci/sym
                  (list (md-ci/run "CI" "t" "FAILURE" "2026-12-06T01:00:00Z")
                        (md-ci/run "CI" "t" "SUCCESS" "2026-12-06T01:05:00Z"))))))

(ert-deftest md-ci/rollup-symbol-latest-failure-wins ()
  (should (equal "✗"
                 (md-ci/sym
                  (list (md-ci/run "CI" "t" "SUCCESS" "2026-12-06T01:00:00Z")
                        (md-ci/run "CI" "t" "FAILURE" "2026-12-06T01:05:00Z"))))))

(ert-deftest md-ci/rollup-symbol-empty-conclusion-uses-status ()
  (should (equal "●"
                 (md-ci/sym
                  (list (md-ci/run "CI" "a" "SUCCESS" "2026-12-06T01:00:00Z")
                        (md-ci/run "CI" "b" "" "2026-12-06T01:01:00Z"
                                   "IN_PROGRESS"))))))

;;; PR dashboard rollup parser

(ert-deftest md-ci/pr-parser-ignores-superseded-cancelled ()
  (should (equal "SUCCESS"
                 (magit-dash-pr--parse-status-rollup
                  (list (md-ci/run "CI" "lint" "CANCELLED" "2026-12-06T01:06:42Z")
                        (md-ci/run "CI" "lint" "SUCCESS" "2026-12-06T01:08:53Z"))))))

(ert-deftest md-ci/pr-parser-latest-cancelled-is-failure ()
  (should (equal "FAILURE"
                 (magit-dash-pr--parse-status-rollup
                  (list (md-ci/run "CI" "lint" "SUCCESS" "2026-12-06T01:00:00Z")
                        (md-ci/run "CI" "lint" "CANCELLED" "2026-12-06T01:05:00Z"))))))

(provide 'test-magit-dash-ci-attempts)
;;; test-magit-dash-ci-attempts.el ends here
