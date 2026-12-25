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

(ert-deftest md-ci/latest-checks-drops-cancelled-template-name ()
  (let ((got (magit-dash-gh-latest-checks
              (list (md-ci/run "Koalaty" "Guide / Write PR #${{ inputs.pr }}"
                               "CANCELLED" "2026-12-24T23:12:38Z")
                    (md-ci/run "Koalaty" "Guide / Write PR #13399"
                               "SUCCESS" "2026-12-24T23:16:31Z")
                    (md-ci/run "Koalaty" "Guide / Other #${{ inputs.pr }}"
                               "CANCELLED" "2026-12-24T23:12:38Z")))))
    (should (equal '("SUCCESS" "CANCELLED")
                   (seq-map (lambda (i) (alist-get 'conclusion i)) got)))))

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

;;; GraphQL rollup for the repository list

(ert-deftest md-ci/graphql-rollup-ignores-superseded-cancelled ()
  (let* ((rollup `((state . "FAILURE")
                   (contexts
                    (totalCount . 4)
                    (nodes ,(md-ci/gql-node "CI" "lint" "CANCELLED" "2026-12-06T01:06:42Z")
                           ,(md-ci/gql-node "CI" "build" "CANCELLED" "2026-12-06T01:06:43Z")
                           ,(md-ci/gql-node "CI" "lint" "SUCCESS" "2026-12-06T01:08:53Z")
                           ,(md-ci/gql-node "CI" "build" "SUCCESS" "2026-12-06T01:09:10Z")))))
         (ci (magit-dash-gh-ci--parse-graphql-rollup rollup)))
    (should (equal "success" (plist-get ci :conclusion)))
    (should (= 2 (plist-get ci :total)))
    (should-not (plist-get ci :truncated))
    (should (equal "✓" (substring-no-properties
                        (magit-dash-gh-ci--format-status ci))))))

(ert-deftest md-ci/graphql-query-asks-for-attempt-data-and-full-page ()
  (let ((q (magit-dash-gh-ci--build-batch-graphql-query
            '(("r1" repo "o/r" "main")))))
    (should (string-match-p "first: 100" q))
    (should (string-match-p "startedAt" q))
    (should (string-match-p "workflowRun" q))
    (should (string-match-p "pageInfo" q))))

(defun md-ci/page (nodes next)
  "Return a GraphQL response body for one page of NODES; NEXT is the cursor."
  (json-encode
   `((data (repository
            (ref (target (statusCheckRollup
                          (contexts
                           (pageInfo (hasNextPage . ,(if next t :json-false))
                                     (endCursor . ,next))
                           (nodes . ,(vconcat nodes)))))))))))

(ert-deftest md-ci/remaining-contexts-follows-cursors ()
  (let ((pages (list (md-ci/page (list (md-ci/gql-node "CI" "b" "SUCCESS" "2026-12-06T01:00:00Z")) "c2")
                     (md-ci/page (list (md-ci/gql-node "CI" "c" "SUCCESS" "2026-12-06T01:00:00Z")) nil)))
        (cursors nil)
        got)
    (cl-letf (((symbol-function 'magit-dash-gh--run-process)
               (lambda (args _dir on-success &rest _)
                 (push (seq-find (lambda (a) (string-match-p "after:" a)) args) cursors)
                 (funcall on-success (pop pages)))))
      (magit-dash-gh-ci--fetch-remaining-contexts
       "o/r" "main" "c1" (lambda (nodes) (setq got nodes))))
    (should (equal '("b" "c") (mapcar (lambda (n) (alist-get 'name n)) got)))
    (should (= 2 (length cursors)))
    (should (string-match-p "\"c1\"" (car (last cursors))))
    (should (string-match-p "\"c2\"" (car cursors)))))

(ert-deftest md-ci/remaining-contexts-stops-at-page-cap ()
  (let ((calls 0) got (done nil)
        (magit-dash-gh-ci-max-context-pages 2))
    (cl-letf (((symbol-function 'magit-dash-gh--run-process)
               (lambda (_args _dir on-success &rest _)
                 (cl-incf calls)
                 (funcall on-success
                          (md-ci/page (list (md-ci/gql-node "CI" (format "n%d" calls)
                                                            "SUCCESS" "2026-12-06T01:00:00Z"))
                                      "more")))))
      (magit-dash-gh-ci--fetch-remaining-contexts
       "o/r" "main" "c1" (lambda (nodes) (setq got nodes done t))))
    (should done)
    (should (= 2 calls))
    (should (= 2 (length got)))))

(ert-deftest md-ci/remaining-contexts-reports-failure-as-nil ()
  (let ((got 'unset))
    (cl-letf (((symbol-function 'magit-dash-gh--run-process)
               (lambda (_args _dir _ok on-error) (funcall on-error "boom" 1))))
      (magit-dash-gh-ci--fetch-remaining-contexts
       "o/r" "main" "c1" (lambda (nodes) (setq got nodes))))
    (should (null got))))

(ert-deftest md-ci/batch-fetch-pages-past-the-first-hundred ()
  "A truncated first page is shown conservatively, then refined from the rest."
  (let* ((repo (magit-dash-repo--make :name "r" :path "/tmp/md-ci-r" :include-ci t))
         (magit-dash-gh--cache (make-hash-table :test #'equal))
         (magit-dash-gh--cache-requests (make-hash-table :test #'equal))
         (first-page
          (json-encode
           `((data (r1 (ref (target
                             (statusCheckRollup
                              (state . "FAILURE")
                              (contexts
                               (totalCount . 4)
                               (pageInfo (hasNextPage . t) (endCursor . "c1"))
                               (nodes . ,(vector
                                          (md-ci/gql-node "CI" "lint" "CANCELLED"
                                                          "2026-12-06T01:00:00Z")
                                          (md-ci/gql-node "CI" "build" "CANCELLED"
                                                          "2026-12-06T01:00:01Z"))))))))))))
         (second-page
          (md-ci/page (list (md-ci/gql-node "CI" "lint" "SUCCESS" "2026-12-06T01:05:00Z")
                            (md-ci/gql-node "CI" "build" "SUCCESS" "2026-12-06T01:05:01Z"))
                      nil))
         (responses (list first-page second-page))
         published done)
    (cl-letf (((symbol-function 'magit-dash-ci--repo-slug) (lambda (_) "o/r"))
              ((symbol-function 'magit-dash--current-branch) (lambda (_) "main"))
              ((symbol-function 'magit-dash-gh--refresh-current-p) (lambda (&rest _) t))
              ((symbol-function 'magit-dash-gh--run-process)
               (lambda (_args _dir on-success &rest _)
                 (funcall on-success (pop responses)))))
      (advice-add 'magit-dash-gh--cache-set :before
                  (lambda (_path key value)
                    (when (eq key :ci-status)
                      (push (plist-get value :conclusion) published)))
                  '((name . md-ci-spy)))
      (unwind-protect
          (magit-dash-gh-ci-fetch-batch-graphql
           (list repo) #'ignore
           (lambda (_repo status) (push status done)))
        (advice-remove 'magit-dash-gh--cache-set 'md-ci-spy)))
    (should (= 1 (length done)))
    ;; Conservative status first (not green), refined to green after paging.
    (should (= 2 (length published)))
    (should (equal "success" (car published)))
    (should-not (equal "success" (cadr published)))
    (should (equal "success"
                   (plist-get (magit-dash-gh--cache-get "/tmp/md-ci-r" :ci-status)
                              :conclusion)))
    (should (equal "success" (plist-get (car done) :conclusion)))))

(provide 'test-magit-dash-ci-attempts)
;;; test-magit-dash-ci-attempts.el ends here
