;;; test-magit-dash-mcp.el --- ERT tests for magit-dash-mcp -*- lexical-binding: t -*-

;;; Commentary:

;; Unit tests for `magit-dash-mcp'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'magit-dash)
(require 'magit-dash-mcp)
(require 'magit-dash-worktree-clean)

(ert-deftest magit-dash-mcp/provider ()
  "The provider contributes the Magit Dash service."
  (let ((mcpkit-registry nil))
    (should (equal (magit-dash-mcp-provider) '(magit-dash)))
    (should (mcpkit-get-service 'magit-dash))))

(ert-deftest magit-dash-mcp/service-and-tools-registered ()
  "Verify `magit-dash' mcpkit service and its 4 high-level tools are registered."
  (let* ((svc (mcpkit-get-service 'magit-dash))
         (tools (and svc (mcpkit-service-tools svc))))
    (should svc)
    (should (hash-table-p tools))
    (should (gethash "manage_worktrees" tools))
    (should (gethash "create_worktree_for_pr" tools))
    (should (gethash "clean_merged_worktrees" tools))
    (should (gethash "prune_branches" tools))
    (should (gethash "magit_dash_pr_status" tools))
    (should (gethash "magit_dash_pr_threads" tools))
    (should (gethash "magit_dash_pr_ci_failures" tools))
    (should (gethash "stack_show" tools))
    (should (gethash "stack_sync" tools))))

(defmacro magit-dash-mcp-test--with-inline-bg (&rest body)
  "Run BODY with `magit-dash-collect-run-background' executing synchronously.
Lets unit tests using `cl-letf' mocks on git/gh/pr helpers exercise
background MCP tool workers in-process."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'magit-dash-collect-run-background)
              (lambda (fn args _feature on-done on-error)
                (condition-case err
                    (funcall on-done (apply fn args))
                  (error (funcall on-error (error-message-string err)))))))
     ,@body))

(ert-deftest magit-dash-mcp/all-tools-are-async ()
  "All 14 registered `magit-dash' MCP tools declare `:async t'."
  (let* ((svc (mcpkit-get-service 'magit-dash))
         (tools (and svc (mcpkit-service-tools svc)))
         (expected '("manage_worktrees" "create_worktree_for_pr"
                     "clean_merged_worktrees" "prune_branches"
                     "magit_dash_pr_status" "magit_dash_pr_threads"
                     "magit_dash_pr_ci_failures" "magit_dash_ci_fetch_artifacts"
                     "magit_dash_git_context" "magit_dash_pr_review_artifacts"
                     "magit_dash_review_context" "magit_dash_review_reply"
                     "magit_dash_review_add_comment"
                     "chain_plan" "chain_resume"
                     "stack_show" "stack_sync"
                     "branch_update" "branch_resolve" "branch_verify")))
    (dolist (name expected)
      (let ((tool (gethash name tools)))
        (should tool)
        (should (mcpkit-tool-async tool))))))

(ert-deftest magit-dash-mcp/manage-worktrees-actions ()
  "Test `manage_worktrees' tool for list, create, delete, and review actions."
  (let ((tmp-repo (make-temp-file "md-mcp-repo-" t))
        (tmp-wt (make-temp-file "md-mcp-wt-" t))
        (deleted-wt nil))
    (unwind-protect
        (magit-dash-mcp-test--with-inline-bg
          (cl-letf (((symbol-function 'magit-dash-gh--git-worktrees)
                   (lambda (_dir)
                     (list `((path . ,tmp-repo) (branch . "main") (head . "111"))
                           `((path . ,tmp-wt) (branch . "feat-x") (head . "222")))))
                  ((symbol-function 'magit-dash-pr--fetch-repo-prs)
                   (lambda (_slug _state &optional _dir)
                     (list '((number . 42)
                             (state . "OPEN")
                             (mergedAt . :null)
                             (headRefName . "feat-x")))))
                  ((symbol-function 'magit-dash-gh--default-branch)
                   (lambda () "main"))
                  ((symbol-function 'magit-dash-gh--git-merged-branches)
                   (lambda (_def _dir) nil))
                  ((symbol-function 'magit-dash-worktree-uncommitted-changes-p)
                   (lambda (_dir) nil))
                  ((symbol-function 'magit-dash-worktree-create)
                   (lambda (_main wt-path branch _base)
                     (format "%s/%s" wt-path branch)))
                  ((symbol-function 'magit-dash-pr-delete-worktree)
                   (lambda (wt-path _main)
                     (setq deleted-wt (expand-file-name wt-path))))
                  ((symbol-function 'magit-dash-pr-review-worktrees)
                   (lambda (_dir _prompt-p)
                     '(:renamed 1 :deleted 2 :matching 3 :skipped 0))))
          ;; 1. list
          (let* ((res (magit-dash-mcp-call-tool
                       "manage_worktrees"
                       (list :repo tmp-repo :action "list")))
                 (wts (plist-get res :worktrees)))
            (should (equal (plist-get res :action) "list"))
            (should (= (length wts) 2))
            (should (equal (plist-get (aref wts 1) :branch) "feat-x"))
            (should (equal (plist-get (aref wts 1) :pr_number) 42)))
          ;; 2. create
          (let ((res (magit-dash-mcp-call-tool
                      "manage_worktrees"
                      (list :repo tmp-repo
                            :action "create"
                            :branch "new-feature"
                            :worktree_path "/tmp/custom-wt"))))
            (should (equal (plist-get res :action) "create"))
            (should (equal (plist-get res :branch) "new-feature"))
            (should (equal (plist-get res :worktree_path) "/tmp/custom-wt/new-feature")))
          ;; 3. delete
          (let ((res (magit-dash-mcp-call-tool
                      "manage_worktrees"
                      (list :repo tmp-repo
                            :action "delete"
                            :worktree_path tmp-wt))))
            (should (equal (plist-get res :action) "delete"))
            (should (eq (plist-get res :deleted) t))
            (should (equal deleted-wt (expand-file-name tmp-wt))))
          ;; 4. review
          (let ((res (magit-dash-mcp-call-tool
                      "manage_worktrees"
                      (list :repo tmp-repo :action "review"))))
            (should (equal (plist-get res :action) "review"))
            (should (= (plist-get res :renamed) 1))
            (should (= (plist-get res :deleted) 2))
            (should (= (plist-get res :matching) 3)))))
      (delete-directory tmp-repo t)
      (delete-directory tmp-wt t))))

(ert-deftest magit-dash-mcp/create-worktree-for-pr ()
  "Test `create_worktree_for_pr' for single PR, multiple PRs, and all_open."
  (let ((tmp-repo (make-temp-file "md-mcp-pr-" t))
        (created-nums nil))
    (unwind-protect
        (magit-dash-mcp-test--with-inline-bg
          (cl-letf (((symbol-function 'magit-dash-mcp--resolve-repo-slug)
                   (lambda (_repo _dir) "org/repo"))
                  ((symbol-function 'magit-dash-pr--create-worktree-for-entry)
                   (lambda (entry &optional _switch-p)
                     (let ((num (plist-get entry :number)))
                       (push num created-nums)
                       (format "/tmp/wt-pr-%d" num))))
                  ((symbol-function 'magit-dash-pr-review-worktrees)
                   (lambda (_dir _prompt) '(:renamed 0 :deleted 0 :matching 0 :skipped 0)))
                  ((symbol-function 'magit-dash-pr--fetch-repo-prs)
                   (lambda (_slug _state &optional _dir)
                     (list '((number . 10) (headRefName . "b10"))
                           '((number . 20) (headRefName . "b20")))))
                  ((symbol-function 'magit-dash-pr--fetch-pr)
                   (lambda (&rest _) nil))
                  ((symbol-function 'magit-dash-gh--git-worktrees)
                   (lambda (_dir) nil)))
          ;; Single PR
          (let ((res (magit-dash-mcp-call-tool
                      "create_worktree_for_pr"
                      (list :repo tmp-repo :pr_number 7))))
            (should (= (plist-get res :created) 1))
            (should (equal (plist-get res :worktree_path) "/tmp/wt-pr-7")))
          ;; All open PRs
          (setq created-nums nil)
          (let ((res (magit-dash-mcp-call-tool
                      "create_worktree_for_pr"
                      (list :repo tmp-repo :all_open t))))
            (should (= (plist-get res :created) 2))
            (should (equal (nreverse created-nums) '(10 20))))
          ;; PR with existing worktree is filtered
          (setq created-nums nil)
          (let ((orig-dir-p (symbol-function 'file-directory-p)))
            (cl-letf (((symbol-function 'magit-dash-gh--git-worktrees)
                       (lambda (_dir)
                         '(((path . "/tmp/existing-wt-10") (branch . "b10")))))
                      ((symbol-function 'magit-dash-pr--find-existing-worktree)
                       (lambda (_dir num &rest _)
                         (when (= num 10) "/tmp/existing-wt-10")))
                      ((symbol-function 'file-directory-p)
                       (lambda (p)
                         (or (string= p "/tmp/existing-wt-10")
                             (funcall orig-dir-p p)))))
              (let ((res (magit-dash-mcp-call-tool
                          "create_worktree_for_pr"
                          (list :repo tmp-repo :all_open t))))
                (should (= (plist-get res :created) 1))
                (should (= (plist-get res :existing) 1))
                (should (equal created-nums '(20))))))))
      (delete-directory tmp-repo t))))

(ert-deftest magit-dash-mcp/clean-merged-worktrees-and-prune-branches ()
  "Test `clean_merged_worktrees' and `prune_branches' MCP tools."
  (let ((tmp-repo (make-temp-file "md-mcp-prune-" t))
        (cleaned-entries nil))
    (unwind-protect
        (magit-dash-mcp-test--with-inline-bg
          (cl-letf (((symbol-function 'magit-dash-mcp--resolve-repo-slug)
                   (lambda (_repo _dir) "org/repo"))
                  ((symbol-function 'magit-dash-pr--clean-worktree-for-entry)
                   (lambda (entry _prompt-p)
                     (push (plist-get entry :number) cleaned-entries)
                     :deleted))
                  ((symbol-function 'magit-dash-pr-clean-merged-worktrees)
                   (lambda (_dir _prompt-p)
                     '(:deleted 2 :skipped 1)))
                  ((symbol-function 'magit-dash-gh--default-branch)
                   (lambda () "main"))
                  ((symbol-function 'magit-dash-gh--prune-scan)
                   (lambda ()
                     (list (cons "merged-a" '((number . 1) (state . "MERGED")))
                           (cons "merged-b" '((number . 2) (state . "MERGED"))))))
                  ((symbol-function 'magit-dash-gh--prune-delete-branches)
                   (lambda (branches _path _prompt-p)
                     (list :deleted (length branches) :skipped 0 :quit nil))))
          ;; Specific PRs clean
          (let ((res (magit-dash-mcp-call-tool
                      "clean_merged_worktrees"
                      (list :repo tmp-repo :pr_numbers [11 12]))))
            (should (= (plist-get res :deleted) 2))
            (should (equal (nreverse cleaned-entries) '(11 12))))
          ;; Dry-run prune_branches
          (let ((res (magit-dash-mcp-call-tool
                      "prune_branches"
                      (list :repo tmp-repo :dry_run t))))
            (should (eq (plist-get res :dry_run) t))
            (should (= (plist-get res :deleted_count) 0))
            (should (equal (plist-get res :candidate_branches) ["merged-a" "merged-b"])))
          ;; Actual prune_branches
          (let ((res (magit-dash-mcp-call-tool
                      "prune_branches"
                      (list :repo tmp-repo))))
            (should (eq (plist-get res :dry_run) :false))
            (should (= (plist-get res :deleted_count) 2))
            (should (= (plist-get res :worktrees_cleaned) 2)))))
      (delete-directory tmp-repo t))))


(defun magit-dash-mcp-test--status-response ()
  "Return a GraphQL response with one PR (#7) holding one approval."
  `((data . ((search . ((nodes . (((number . 7) (title . "t") (headRefName . "b")
                                   (baseRefName . "main")
                                   (reviews . ((nodes . (((state . "APPROVED")
                                                          (author . ((login . "a")
                                                                     (__typename . "User"))))))))
                                   (reviewThreads . ((nodes . nil))))))))))))

(defun magit-dash-mcp-test--status-bucket (repo-list &optional all extra cache)
  "Run `magit_dash_pr_status' with REPO-LIST registered; return its result.
When ALL is non-nil omit `repo' so the author-wide collection is used."
  (let ((tmp-repo (make-temp-file "md-mcp-status-" t))
        (magit-dash-pr--tracking-cache (or cache (make-hash-table :test #'equal))))
    (unwind-protect
        (let ((magit-dash-pr-status-required-approvals 2)
              (magit-dash-repo-list repo-list))
          (cl-letf (((symbol-function 'magit-dash-mcp--resolve-repo-slug-local)
                     (lambda (_repo _dir) "org/repo"))
                    ((symbol-function 'magit-dash-mcp--resolve-repo-slug)
                     (lambda (_repo _dir) "org/repo"))
                    ((symbol-function 'magit-dash-pr-status--fetch-search-async)
                     (lambda (_q _dir on-success _on-error &optional _job)
                       (funcall on-success (magit-dash-mcp-test--status-response)))))
            (magit-dash-mcp-call-tool
             "magit_dash_pr_status" (append (if all nil (list :repo tmp-repo)) extra))))
      (delete-directory tmp-repo t))))

(ert-deftest magit-dash-mcp/pr-status-tool ()
  "Test `magit_dash_pr_status' returns structured data without files."
  (let* ((res (magit-dash-mcp-test--status-bucket nil))
         (pr (aref (plist-get res :prs) 0)))
    (should (= 1 (plist-get res :count)))
    (should-not (plist-member res :file))
    (should (stringp (plist-get res :fingerprint)))
    ;; One approval of the default two required.
    (should (equal "reviews" (plist-get pr :bucket)))
    (should (= 7 (plist-get pr :number)))
    (should (= 1 (plist-get pr :approvals)))
    (should (vectorp (plist-get pr :failing)))
    (should (equal "new" (plist-get (plist-get pr :tracking) :delta_type)))
    (should (equal "needs 1 review" (plist-get (plist-get pr :tracking) :action_summary)))
    (should (stringp (json-serialize res)))))

(ert-deftest magit-dash-mcp/pr-status-tool-all-repos ()
  "Omitting `repo' uses the author-wide collection."
  (let ((res (magit-dash-mcp-test--status-bucket nil t)))
    (should (= 1 (plist-get res :count)))
    (should (eq :null (plist-get res :repo)))))

(ert-deftest magit-dash-mcp/pr-status-tool-per-repo-override ()
  "A per-repo `:pr' override changes the reported bucket."
  (let ((res (magit-dash-mcp-test--status-bucket
              (list (magit-dash-repo--make :name "m" :path "/tmp/m" :repo "org/repo"
                                           :pr '(:required-approvals 1))))))
    (should (= 1 (plist-get res :count)))
    (should (equal "ready" (plist-get (aref (plist-get res :prs) 0) :bucket)))))

(ert-deftest magit-dash-mcp/pr-status-tool-commit-flag ()
  "Default call leaves the tracking cache unchanged; `commit' t updates it."
  (let ((cache (make-hash-table :test #'equal)))
    (let ((res (magit-dash-mcp-test--status-bucket nil t nil cache)))
      (should (= 0 (hash-table-count cache)))
      (should (equal "new" (plist-get (plist-get (aref (plist-get res :prs) 0) :tracking)
                                      :delta_type))))
    ;; Repeat inspection still reports "new" since nothing was consumed.
    (let ((res (magit-dash-mcp-test--status-bucket nil t (list :commit :false) cache)))
      (should (= 0 (hash-table-count cache)))
      (should (equal "new" (plist-get (plist-get (aref (plist-get res :prs) 0) :tracking)
                                      :delta_type))))
    (magit-dash-mcp-test--status-bucket nil t (list :commit t) cache)
    (should (= 1 (hash-table-count cache)))
    (let ((res (magit-dash-mcp-test--status-bucket nil t nil cache)))
      (should-not (equal "new" (plist-get (plist-get (aref (plist-get res :prs) 0) :tracking)
                                          :delta_type))))))

(ert-deftest magit-dash-mcp/fingerprint-nil-fields-and-json ()
  "Fingerprint tolerates nil :repo/:state; omitted-repo result serializes."
  (should (stringp (magit-dash-pr-tracking-fingerprint
                    (list (list :number 1 :repo nil :state nil :bucket nil)))))
  (let* ((res (magit-dash-mcp-test--status-bucket nil t))
         (json (json-serialize res)))
    (should (stringp json))
    (should (string-match-p "\"repo\":null" json))
    (let ((parsed (json-parse-string json :object-type 'plist)))
      (should (eq :null (plist-get parsed :repo))))
    (let ((tool-schema '(:type "object" :properties (:repo (:type "string")) :required [])))
      (should (string-match-p "\"required\":\\[\\]" (json-serialize tool-schema))))))

(ert-deftest magit-dash-mcp/pr-threads-tool ()
  "Test `magit_dash_pr_threads' bounds, untrusted flag, and injection safety."
  (let ((mock-graphql
         '((data
            (repository
             (pullRequest
              (reviewThreads
               (nodes
                . [((id . "TH_UNRESOLVED")
                    (isResolved . :json-false)
                    (isOutdated . :json-false)
                    (path . "lisp/foo.el")
                    (line . 15)
                    (comments
                     (nodes
                      . [((id . "C1")
                          (author (login . "reviewer1"))
                          (body . "* Injected Org Heading\n:PROPERTIES:\n:PR: evil\n:END:\nPlease fix this.")
                          (createdAt . "2026-11-10T10:00:00Z"))
                         ((id . "C2")
                          (author (login . "author1"))
                          (body . "This is a very long comment that exceeds the specified bound for testing truncation.")
                          (createdAt . "2026-11-10T11:00:00Z"))])))
                   ((id . "TH_RESOLVED")
                    (isResolved . t)
                    (isOutdated . :json-false)
                    (path . "lisp/bar.el")
                    (line . 20)
                    (comments
                     (nodes
                      . [((id . "C3")
                          (author (login . "reviewer2"))
                          (body . "Already addressed.")
                          (createdAt . "2026-11-09T08:00:00Z"))])))]))))))))
    (cl-letf (((symbol-function 'magit-dash-gh--run-process)
               (lambda (_args _dir on-success &optional _on-error _attempt _cancelled-p _handle)
                 (funcall on-success
                          (json-serialize mock-graphql :false-object :json-false :null-object nil)))))
      ;; Test basic fetch and structure
      (let* ((res (magit-dash-mcp-call-tool
                   "magit_dash_pr_threads"
                   (list :repo "owner/repo" :number 42 :limit 10 :max_chars 20)))
             (threads (plist-get res :threads))
             (json (json-serialize res :false-object :false :null-object nil)))
        (should (equal "owner/repo" (plist-get res :repo)))
        (should (= 42 (plist-get res :number)))
        (should (eq t (plist-get res :untrusted)))
        (should (= 1 (plist-get res :count)))
        (should (= 1 (length threads)))
        ;; Only unresolved thread is included
        (let ((th (aref threads 0)))
          (should (equal "TH_UNRESOLVED" (plist-get th :id)))
          (should (equal "lisp/foo.el" (plist-get th :path)))
          (should (equal "reviewer1" (plist-get th :author)))
          (should (eq :false (plist-get th :outdated)))
          ;; Truncation check
          (should (string-suffix-p "..." (plist-get th :body)))
          (should (<= (length (plist-get th :body)) 20))
          ;; Comments
          (should (= 2 (length (plist-get th :comments))))
          (should (string-suffix-p "..." (plist-get (aref (plist-get th :comments) 1) :body))))
        ;; Injection check: stays completely valid JSON
        (should (stringp json))
        (should (string-match-p "\\* Injected Org" json))))))

(ert-deftest magit-dash-mcp/pr-threads-tool-errors ()
  "Test `magit_dash_pr_threads' handles network and parameter errors safely."
  ;; Missing repo
  (let ((res (magit-dash-mcp-call-tool "magit_dash_pr_threads" (list :number 42))))
    (should (plist-get res :error)))
  ;; Invalid number
  (let ((res (magit-dash-mcp-call-tool "magit_dash_pr_threads" (list :repo "owner/repo" :number 0))))
    (should (plist-get res :error)))
  ;; Network error returns (:error ...)
  (cl-letf (((symbol-function 'magit-dash-gh--run-process)
             (lambda (_args _dir _on-success on-error &optional _attempt _cancelled-p _handle)
               (funcall on-error "GraphQL request failed" 1))))
    (let ((res (magit-dash-mcp-call-tool "magit_dash_pr_threads"
                                         (list :repo "owner/repo" :number 42))))
      (should (plist-get res :error))
      (should (string-match-p "Failed to fetch review threads" (plist-get res :error))))))

(ert-deftest magit-dash-mcp/pr-ci-failures-tool ()
  "Test `magit_dash_pr_ci_failures' failing checks, log tail bounding, and untrusted flag."
  (let ((mock-pr-view
         '((statusCheckRollup
            . [((name . "test-suite")
                (conclusion . "FAILURE")
                (detailsUrl . "https://github.com/owner/repo/actions/runs/98765/job/111"))
               ((name . "lint")
                (conclusion . "SUCCESS")
                (detailsUrl . "https://github.com/owner/repo/actions/runs/98765/job/222"))
               ((name . "typecheck")
                (conclusion . "TIMED_OUT")
                (detailsUrl . "https://ci.external.com/build/123"))])
           (headRefName . "feature-branch")))
        (mock-log (mapconcat (lambda (i) (format "Log line %d: error occurred" i))
                             (number-sequence 1 300)
                             "\n")))
    (cl-letf (((symbol-function 'magit-dash-gh--run-process)
               (lambda (args _dir on-success on-error &optional _attempt _cancelled-p _handle)
                 (cond
                  ((member "statusCheckRollup,headRefName" args)
                   (funcall on-success
                            (json-serialize mock-pr-view :false-object :json-false :null-object nil)))
                  ((member "--log-failed" args)
                   (funcall on-success mock-log))
                  (t (funcall on-error "unexpected call" 1))))))
      (let* ((res (magit-dash-mcp-call-tool
                   "magit_dash_pr_ci_failures"
                   (list :repo "owner/repo" :number 50 :tail_lines 50)))
             (failing (plist-get res :failing_checks))
             (json (json-serialize res :false-object :false :null-object nil)))
        (should (equal "owner/repo" (plist-get res :repo)))
        (should (= 50 (plist-get res :number)))
        (should (eq t (plist-get res :untrusted)))
        (should (= 98765 (plist-get res :run_id)))
        (should (= 2 (length failing)))
        (should (equal "test-suite" (plist-get (aref failing 0) :name)))
        (should (equal "failure" (plist-get (aref failing 0) :conclusion)))
        (should (equal "typecheck" (plist-get (aref failing 1) :name)))
        (should (equal "timed_out" (plist-get (aref failing 1) :conclusion)))
        ;; Log tail bounding
        (should (= 50 (plist-get res :log_lines)))
        (should (string-match-p "Log line 300: error occurred" (plist-get res :log_tail)))
        (should-not (string-match-p "Log line 200: error occurred" (plist-get res :log_tail)))
        ;; Serializes to valid JSON
        (should (stringp json))))))

(ert-deftest magit-dash-mcp/pr-ci-failures-tool-errors ()
  "Test `magit_dash_pr_ci_failures' handles errors gracefully without signaling."
  ;; Missing repo
  (let ((res (magit-dash-mcp-call-tool "magit_dash_pr_ci_failures" (list :number 10))))
    (should (plist-get res :error)))
  ;; Network failure
  (cl-letf (((symbol-function 'magit-dash-gh--run-process)
             (lambda (_args _dir _on-success on-error &optional _attempt _cancelled-p _handle)
               (funcall on-error "gh pr view not found" 1))))
    (let ((res (magit-dash-mcp-call-tool "magit_dash_pr_ci_failures"
                                         (list :repo "owner/repo" :number 10))))
      (should (plist-get res :error)))))

(provide 'test-magit-dash-mcp)

;;; test-magit-dash-mcp.el ends here

;;; Real-git worktree tests (temporary repos)

(defun magit-dash-mcp-test--git (dir &rest args)
  "Run git ARGS in DIR with a fixed identity; signal on failure."
  (let ((process-environment
         (append '("GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@t"
                   "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@t")
                 process-environment)))
    (unless (zerop (apply #'call-process "git" nil nil nil "-C" dir args))
      (error "git %S failed in %s" args dir))))

(defun magit-dash-mcp-test--make-repo ()
  "Create a temporary git repo on branch main with one commit."
  (let ((dir (file-name-as-directory (make-temp-file "md-mcp-real-" t))))
    (magit-dash-mcp-test--git dir "init" "-q" "-b" "main")
    (with-temp-file (expand-file-name ".git/info/exclude" dir)
      (insert ".wt/\n"))
    (with-temp-file (expand-file-name "f.txt" dir) (insert "x\n"))
    (magit-dash-mcp-test--git dir "add" "f.txt")
    (magit-dash-mcp-test--git dir "commit" "-q" "-m" "init")
    dir))

(defmacro magit-dash-mcp-test--with-repo (var &rest body)
  "Bind VAR to a temporary repo, run BODY, delete the repo."
  (declare (indent 1))
  `(let ((,var (magit-dash-mcp-test--make-repo)))
     (unwind-protect
         (cl-letf (((symbol-function 'magit-dash-pr--fetch-repo-prs)
                    (lambda (&rest _) nil))
                   ((symbol-function 'magit-dash-mcp--resolve-repo-slug)
                    (lambda (&rest _) nil)))
           ,@body)
       (delete-directory ,var t))))

(defun magit-dash-mcp-test--call (repo &rest args)
  (magit-dash-mcp-call-tool "manage_worktrees" (append (list :repo repo) args)))

(ert-deftest magit-dash-mcp/real-create-default-path-and-list ()
  (magit-dash-mcp-test--with-repo repo
    (let* ((res (magit-dash-mcp-test--call repo :action "create" :branch "tycho/foo"))
           (path (plist-get res :worktree_path))
           (win (current-window-configuration))
           (buf (current-buffer)))
      (should (equal path (expand-file-name ".wt/foo" repo)))
      (should (file-exists-p (expand-file-name "f.txt" path)))
      (should (eq buf (current-buffer)))
      (should (window-configuration-p win))
      (let* ((wts (plist-get (magit-dash-mcp-test--call repo :action "list") :worktrees))
             (paths (mapcar (lambda (w) (directory-file-name (plist-get w :path)))
                            (append wts nil))))
        (should (member (directory-file-name path) paths))
        (should (member "tycho/foo" (mapcar (lambda (w) (plist-get w :branch))
                                            (append wts nil))))))))

(ert-deftest magit-dash-mcp/real-create-explicit-path ()
  (magit-dash-mcp-test--with-repo repo
    (let* ((target (expand-file-name ".wt/custom" repo))
           (res (magit-dash-mcp-test--call repo :action "create" :branch "b1"
                                           :worktree_path target :base_ref "main")))
      (should (equal (plist-get res :worktree_path) target))
      (should (file-directory-p target)))))

(ert-deftest magit-dash-mcp/real-create-errors ()
  (magit-dash-mcp-test--with-repo repo
    (magit-dash-mcp-test--call repo :action "create" :branch "dup")
    (let ((err (should-error (magit-dash-mcp-test--call repo :action "create" :branch "dup"))))
      (should-not (eq (car err) 'void-function))
      (should (string-match-p "already exists" (error-message-string err))))
    (make-directory (expand-file-name ".wt/taken" repo) t)
    (let ((err (should-error (magit-dash-mcp-test--call repo :action "create" :branch "taken"))))
      (should (string-match-p "already exists" (error-message-string err))))))

(ert-deftest magit-dash-mcp/real-move-new-name-and-pr-number ()
  (magit-dash-mcp-test--with-repo repo
    (magit-dash-mcp-test--call repo :action "create" :branch "mv1")
    (let ((res (magit-dash-mcp-test--call repo :action "move" :worktree_path "mv1"
                                          :new_name "renamed")))
      (should (equal (plist-get res :worktree_path) (expand-file-name ".wt/renamed" repo)))
      (should (file-directory-p (expand-file-name ".wt/renamed" repo)))
      (should-not (file-exists-p (expand-file-name ".wt/mv1" repo))))
    (let ((res (magit-dash-mcp-test--call repo :action "move" :worktree_path "renamed"
                                          :pr_number 42)))
      (should (equal (plist-get res :worktree_path) (expand-file-name ".wt/pr-42" repo))))
    ;; target exists
    (magit-dash-mcp-test--call repo :action "create" :branch "other")
    (should-error (magit-dash-mcp-test--call repo :action "move" :worktree_path "other"
                                             :new_name "pr-42"))
    ;; main worktree refused
    (should-error (magit-dash-mcp-test--call repo :action "move" :worktree_path repo
                                             :new_name "nope"))))

(ert-deftest magit-dash-mcp/real-delete-by-short-name ()
  (magit-dash-mcp-test--with-repo repo
    (magit-dash-mcp-test--call repo :action "create" :branch "gone")
    (let ((res (magit-dash-mcp-test--call repo :action "delete" :worktree_path "gone")))
      (should (eq (plist-get res :deleted) t))
      (should-not (file-exists-p (expand-file-name ".wt/gone" repo))))))

(ert-deftest magit-dash-mcp/fork-pr-does-not-match-own-checkout ()
  "MCP list/create/clean/delete never resolve a fork PR to user checkouts."
  (magit-dash-mcp-test--with-repo repo
    (let* ((user-wt (expand-file-name ".wt/fix-typo" repo))
           (other-wt (expand-file-name ".wt/pr-99" repo))
           (plain-dir (expand-file-name ".wt/cr-55" repo))
           (prs '(((number . 88)
                   (headRefName . "main")
                   (state . "OPEN")
                   (mergedAt . :null))
                  ((number . 99)
                   (headRefName . "fix-typo")
                   (isCrossRepository . t)
                   (state . "MERGED")
                   (mergedAt . "2026-01-01T00:00:00Z"))))
           (created nil)
           (deleted nil))
      (magit-dash-mcp-test--git repo "worktree" "add" "-q" "-b" "fix-typo" user-wt)
      (magit-dash-mcp-test--git repo "worktree" "add" "-q" "-b" "unrelated" other-wt)
      (make-directory plain-dir t)
      (magit-dash-mcp-test--with-inline-bg
        (cl-letf (((symbol-function 'magit-dash-pr--fetch-repo-prs)
                 (lambda (_slug state &optional _dir)
                   (if (equal state "open")
                       (list (car prs))
                     prs)))
                ((symbol-function 'magit-dash-pr--fetch-prs-for-branch)
                 (lambda (&rest _) nil))
                ((symbol-function 'magit-dash-pr--fetch-pr)
                 (lambda (_repo num _dir)
                   (seq-find (lambda (p) (equal (map-elt p 'number) num)) prs)))
                ((symbol-function 'magit-dash-mcp--resolve-repo-slug)
                 (lambda (&rest _) "owner/repo"))
                ((symbol-function 'magit-dash-pr-dashboard--current-repo-slug)
                 (lambda () "owner/repo"))
                ((symbol-function 'magit-dash-pr--create-worktree-for-entry)
                 (lambda (entry &optional _sw)
                   (let ((num (plist-get entry :number)))
                     (should (magit-dash-pr--path-equal-p (plist-get entry :repo-dir) repo))
                     (push num created)
                     (format "%s/.wt/cr-%d" repo num))))
                ((symbol-function 'magit-dash-pr-delete-worktree)
                 (lambda (wt &rest _) (push wt deleted))))
        ;; 1. list must not match main checkout or user-wt or unrelated pr-99
        (let* ((res (magit-dash-mcp-test--call repo :action "list"))
               (wts (append (plist-get res :worktrees) nil)))
          (seq-do (lambda (w)
                    (should (eq :null (plist-get w :pr_number))))
                  wts))
        ;; 2. create_worktree_for_pr :all_open must not reuse main or user-wt
        (let ((res (magit-dash-mcp-call-tool
                    "create_worktree_for_pr"
                    (list :repo repo :all_open t))))
          (should (= 1 (plist-get res :created)))
          (should (= 0 (plist-get res :existing)))
          (should (equal '(88) created)))
        ;; 3. create_worktree_for_pr :pr_number 55 must ignore plain dir .wt/cr-55
        (setq created nil)
        (let ((res (magit-dash-mcp-call-tool
                    "create_worktree_for_pr"
                    (list :repo repo :pr_number 55))))
          (should (= 1 (plist-get res :created)))
          (should (= 0 (plist-get res :existing)))
          (should (equal '(55) created)))
        ;; 4. clean_merged_worktrees must not delete main, user-wt, or unrelated pr-99
        (let ((res (magit-dash-mcp-call-tool
                    "clean_merged_worktrees"
                    (list :repo repo))))
          (should (= 0 (plist-get res :deleted)))
          (should-not deleted))
        ;; 5. manage_worktrees delete refuses main checkout (including via symlink)
        (let ((res (magit-dash-mcp-test--call repo :action "delete" :worktree_path repo)))
          (should (eq :false (plist-get res :deleted)))
          (should (eq t (plist-get res :refused))))
        (let* ((sym-parent (make-temp-file "md-mcp-sym-" t))
               (sym-main (expand-file-name "main-link" sym-parent)))
          (unwind-protect
              (progn
                (make-symbolic-link (directory-file-name repo) sym-main)
                (let ((res (magit-dash-mcp-test--call
                            repo :action "delete" :worktree_path sym-main)))
                  (should (eq :false (plist-get res :deleted)))
                  (should (eq t (plist-get res :refused)))))
            (delete-directory sym-parent t)))
        ;; 6. create_worktree_for_pr :pr_number 99 (fork PR) never returns .wt/fix-typo or .wt/pr-99
        (setq created nil)
        (let ((seen-pr nil))
          (cl-letf (((symbol-function 'magit-dash-pr--create-worktree-for-entry)
                     (lambda (entry &optional _sw)
                       (setq seen-pr (plist-get entry :pr))
                       (push (plist-get entry :number) created)
                       (format "%s/.wt/cr-99" repo))))
            (let ((res (magit-dash-mcp-call-tool
                        "create_worktree_for_pr"
                        (list :repo repo :pr_number 99))))
              (should (= 1 (plist-get res :created)))
              (should (= 0 (plist-get res :existing)))
              (should (equal '(99) created))
              (should (equal 99 (map-elt seen-pr 'number))))))
        ;; 7. create_worktree_for_pr :pr_number 99 when fetch-pr returns nil never uses uncorroborated .wt/pr-99
        (setq created nil)
        (cl-letf (((symbol-function 'magit-dash-pr--fetch-pr) (lambda (&rest _) nil)))
          (let ((res (magit-dash-mcp-call-tool
                      "create_worktree_for_pr"
                      (list :repo repo :pr_number 99))))
            (should (= 1 (plist-get res :created)))
            (should (= 0 (plist-get res :existing)))
            (should (equal '(99) created)))))))))

(ert-deftest magit-dash-mcp/targeted-cleanup-without-repo-registry ()
  "The worker uses the explicit checkout and preserves unsafe worktrees."
  (magit-dash-mcp-test--with-repo repo
    (let ((default-directory temporary-file-directory)
          (magit-dash-repo-list nil)
          (worktrees nil)
          (oid (magit-git-string "-C" repo "rev-parse" "HEAD")))
      (dolist (num '(1 2 3))
        (let ((path (expand-file-name (format ".wt/pr-%d" num) repo)))
          (magit-dash-mcp-test--git repo "worktree" "add" "-q"
                                    "-b" (format "feature-%d" num) path)
          (push (cons num path) worktrees)))
      (with-temp-file (expand-file-name "dirty.txt" (alist-get 2 worktrees))
        (insert "dirty\n"))
      (magit-dash-mcp-test--git (alist-get 3 worktrees) "commit" "-q"
                                "--allow-empty" "-m" "unpublished")
      (cl-letf (((symbol-function 'magit-dash-pr--fetch-pr)
                 (lambda (_slug num dir)
                   (should (magit-dash-pr--path-equal-p dir repo))
                   `((number . ,num)
                     (headRefName . ,(format "feature-%d" num))
                     (headRefOid . ,oid)
                     (state . "MERGED")
                     (mergedAt . "2026-01-01T00:00:00Z")))))
        (let ((result (magit-dash-mcp--worker-clean-merged-worktrees
                       (list :repo-dir repo :slug "owner/repo" :pr_numbers [1 2 3]))))
          (should (= (plist-get result :deleted) 1))
          (should (= (plist-get result :skipped) 2))
          (should-not (file-exists-p (alist-get 1 worktrees)))
          (should (file-directory-p (alist-get 2 worktrees)))
          (should (file-directory-p (alist-get 3 worktrees))))))))

(ert-deftest magit-dash-mcp/list-and-clean-scan-parity ()
  "MCP list and cleanup scan agree on PR matching, missing PRs, and dirty flags."
  (magit-dash-mcp-test--with-repo repo
    (let* ((wt-open (expand-file-name ".wt/open" repo))
           (wt-merged (expand-file-name ".wt/merged" repo))
           (wt-closed (expand-file-name ".wt/closed" repo))
           (wt-local (expand-file-name ".wt/local-only" repo))
           (prs '(((number . 10) (headRefName . "feat-open")
                   (state . "OPEN") (mergedAt . :null))
                  ((number . 11) (headRefName . "feat-merged")
                   (state . "MERGED") (mergedAt . "2026-01-01T00:00:00Z"))
                  ((number . 12) (headRefName . "feat-closed")
                   (state . "CLOSED") (mergedAt . :null)))))
      (magit-dash-mcp-test--git repo "worktree" "add" "-q" "-b" "feat-open" wt-open)
      (with-temp-file (expand-file-name "open.txt" wt-open) (insert "open\n"))
      (magit-dash-mcp-test--git wt-open "add" "open.txt")
      (magit-dash-mcp-test--git wt-open "commit" "-q" "-m" "open work")
      (magit-dash-mcp-test--git repo "worktree" "add" "-q" "-b" "feat-merged" wt-merged)
      (magit-dash-mcp-test--git repo "worktree" "add" "-q" "-b" "feat-closed" wt-closed)
      (with-temp-file (expand-file-name "closed.txt" wt-closed) (insert "closed\n"))
      (magit-dash-mcp-test--git wt-closed "add" "closed.txt")
      (magit-dash-mcp-test--git wt-closed "commit" "-q" "-m" "closed work")
      (magit-dash-mcp-test--git repo "worktree" "add" "-q" "-b" "local-only" wt-local)
      (with-temp-file (expand-file-name "dirty.txt" wt-closed) (insert "dirty\n"))
      (with-temp-file (expand-file-name "dirty.txt" wt-local) (insert "dirty\n"))
      (let ((store-dir (make-temp-file "md-mcp-clean-store-" t)))
        (unwind-protect
            (let ((magit-dash-worktree-clean-plan-directory store-dir))
              (magit-dash-mcp-test--with-inline-bg
                (cl-letf (((symbol-function 'magit-dash-pr--fetch-repo-prs)
                         (lambda (_slug _state &optional _dir) prs))
                        ((symbol-function 'magit-dash-mcp--resolve-repo-slug)
                         (lambda (&rest _) "owner/repo"))
                        ((symbol-function 'magit-dash-pr-dashboard--current-repo-slug)
                         (lambda () "owner/repo")))
                (cl-letf (((symbol-function 'magit-dash-pr--fetch-pr)
                           (lambda (&rest _) (error "unexpected per-PR fetch")))
                          ((symbol-function 'magit-dash-pr--fetch-prs-for-branch)
                           (lambda (&rest _) (error "unexpected per-branch fetch"))))
                  (let* ((res (magit-dash-mcp-test--call repo :action "list"))
                         (wts (append (plist-get res :worktrees) nil))
                         (by-path (lambda (p)
                                    (seq-find
                                     (lambda (w)
                                       (magit-dash-pr--path-equal-p
                                        (plist-get w :path) p))
                                     wts)))
                         (item-main (funcall by-path repo))
                         (item-open (funcall by-path wt-open))
                         (item-merged (funcall by-path wt-merged))
                         (item-closed (funcall by-path wt-closed))
                         (item-local (funcall by-path wt-local)))
                    (should (eq t (plist-get item-main :is_main)))
                    (should (eq :false (plist-get item-main :dirty)))
                    (should (equal 10 (plist-get item-open :pr_number)))
                    (should (eq :false (plist-get item-open :pr_merged)))
                    (should (eq :false (plist-get item-open :dirty)))
                    (should (equal 11 (plist-get item-merged :pr_number)))
                    (should (eq t (plist-get item-merged :pr_merged)))
                    (should (eq :false (plist-get item-merged :dirty)))
                    (should (equal 12 (plist-get item-closed :pr_number)))
                    (should (eq :false (plist-get item-closed :pr_merged)))
                    (should (eq t (plist-get item-closed :dirty)))
                    (should (eq :null (plist-get item-local :pr_number)))
                    (should (eq :null (plist-get item-local :pr_state)))
                    (should (eq t (plist-get item-local :dirty)))))
                (cl-letf (((symbol-function 'magit-dash-pr--fetch-pr)
                           (lambda (_repo num _dir)
                             (seq-find (lambda (p) (equal (map-elt p 'number) num)) prs)))
                          ((symbol-function 'magit-dash-pr--fetch-prs-for-branch)
                           (lambda (&rest _) nil)))
                  (let* ((targets (magit-dash-worktree-clean-scan repo))
                       (find-target (lambda (p)
                                      (seq-find
                                       (lambda (tgt)
                                         (magit-dash-pr--path-equal-p
                                          (plist-get tgt :worktree) p))
                                       targets)))
                       (tgt-merged (funcall find-target wt-merged))
                       (tgt-closed (funcall find-target wt-closed)))
                  (should (= 2 (length targets)))
                  (should-not (funcall find-target wt-open))
                  (should-not (funcall find-target wt-local))
                  (should (equal 11 (plist-get tgt-merged :number)))
                  (should (equal "merged" (plist-get tgt-merged :state)))
                  (should-not (plist-get tgt-merged :dirty))
                  (should (equal 12 (plist-get tgt-closed :number)))
                  (should (equal "closed" (plist-get tgt-closed :state)))
                  (should (plist-get tgt-closed :dirty))
                  (let* ((plan (hitl-plan-create
                                :domain 'magit-dash-worktree-clean
                                :targets targets
                                :ops '(delete-worktree)))
                         (steps (hitl-plan-steps plan)))
                    (should (eq 'pending
                                (hitl-plan-step-status
                                 (seq-find (lambda (s)
                                             (magit-dash-pr--path-equal-p
                                              (plist-get (hitl-plan-step-target s) :worktree)
                                              wt-merged))
                                           steps))))
                    (should (eq 'skipped
                                (hitl-plan-step-status
                                 (seq-find (lambda (s)
                                             (magit-dash-pr--path-equal-p
                                              (plist-get (hitl-plan-step-target s) :worktree)
                                              wt-closed))
                                           steps))))))))))
          (delete-directory store-dir t))))))

(ert-deftest magit-dash-mcp/list-without-pr-fetch ()
  "MCP list with with_prs=false skips all PR lookups while checking git state."
  (magit-dash-mcp-test--with-repo repo
    (let* ((wt-dirty (expand-file-name ".wt/dirty-branch" repo)))
      (magit-dash-mcp-test--git repo "worktree" "add" "-q" "-b" "dirty-branch" wt-dirty)
      (with-temp-file (expand-file-name "dirty.txt" wt-dirty) (insert "dirty\n"))
      (cl-letf (((symbol-function 'magit-dash-pr--fetch-repo-prs)
                 (lambda (&rest _) (error "must not fetch repo PRs")))
                ((symbol-function 'magit-dash-pr--fetch-pr)
                 (lambda (&rest _) (error "must not fetch PR")))
                ((symbol-function 'magit-dash-pr--fetch-prs-for-branch)
                 (lambda (&rest _) (error "must not fetch branch PRs"))))
        (let* ((res (magit-dash-mcp-test--call
                     repo :action "list" :with_prs :false))
               (wts (append (plist-get res :worktrees) nil))
               (item (seq-find
                      (lambda (w)
                        (magit-dash-pr--path-equal-p (plist-get w :path) wt-dirty))
                      wts)))
          (should item)
          (should (eq :null (plist-get item :pr_number)))
          (should (eq :null (plist-get item :pr_state)))
          (should (eq t (plist-get item :dirty))))))))

(ert-deftest magit-dash-mcp/async-handlers-do-not-block ()
  "Async MCP handlers return immediately while underlying work is pending."
  (let* ((svc (mcpkit-get-service 'magit-dash))
         (tools (mcpkit-service-tools svc)))
    ;; 1. magit_dash_pr_threads
    (let (pending-ok res)
      (cl-letf (((symbol-function 'magit-dash-gh--run-process)
                 (lambda (_args _dir on-success &optional _on-error _a _c _h)
                   (setq pending-ok on-success))))
        (funcall (mcpkit-tool-handler (gethash "magit_dash_pr_threads" tools))
                 '(:repo "owner/repo" :number 1)
                 (lambda (e r) (setq res (list e r))))
        (should pending-ok)
        (should-not res)
        (funcall pending-ok "{\"data\":{\"repository\":{\"pullRequest\":{\"reviewThreads\":{\"nodes\":[]}}}}}")
        (should (equal '(nil (:repo "owner/repo" :number 1 :untrusted t :count 0 :threads []))
                       res))))
    ;; 2. magit_dash_pr_ci_failures
    (let (pending-ok res)
      (cl-letf (((symbol-function 'magit-dash-gh--run-process)
                 (lambda (_args _dir on-success &optional _on-error _a _c _h)
                   (setq pending-ok on-success))))
        (funcall (mcpkit-tool-handler (gethash "magit_dash_pr_ci_failures" tools))
                 '(:repo "owner/repo" :number 2)
                 (lambda (e r) (setq res (list e r))))
        (should pending-ok)
        (should-not res)
        (funcall pending-ok "{\"statusCheckRollup\":[],\"headRefName\":\"b\"}")
        (should (equal '(nil (:repo "owner/repo" :number 2 :untrusted t :run_id :null :failing_checks [] :log_tail "" :log_lines 0))
                       res))))
    ;; 3. magit_dash_pr_status
    (let (pending-ok res)
      (cl-letf (((symbol-function 'magit-dash-pr-status-collect-all-async)
                 (lambda (on-success &optional _on-error _dir _on-partial _on-progress)
                   (setq pending-ok on-success))))
        (funcall (mcpkit-tool-handler (gethash "magit_dash_pr_status" tools))
                 nil
                 (lambda (e r) (setq res (list e r))))
        (should pending-ok)
        (should-not res)
        (funcall pending-ok nil)
        (should (null (car res)))
        (should (= 0 (plist-get (cadr res) :count)))))
    ;; 4. manage_worktrees dispatches through background runner
    (let ((tmp-repo (make-temp-file "md-mcp-bg-" t))
          pending-done res)
      (unwind-protect
          (cl-letf (((symbol-function 'magit-dash-collect-run-background)
                     (lambda (fn _args feat on-done _on-err)
                       (should (eq fn #'magit-dash-mcp--worker-manage-worktrees))
                       (should (eq feat 'magit-dash-mcp))
                       (setq pending-done on-done))))
            (funcall (mcpkit-tool-handler (gethash "manage_worktrees" tools))
                     (list :repo tmp-repo :action "list")
                     (lambda (e r) (setq res (list e r))))
            (should pending-done)
            (should-not res)
            (funcall pending-done '(:action "list" :worktrees []))
            (should (equal '(nil (:action "list" :worktrees [])) res)))
        (delete-directory tmp-repo t)))))

(ert-deftest magit-dash-mcp/ci-fetch-artifacts-worker-and-dispatch ()
  "Test `magit_dash_ci_fetch_artifacts' worker artifact output and async dispatch."
  (let ((tmp-dir (make-temp-file "md-ci-art-" t)))
    (unwind-protect
        (progn
          ;; Explicit run_id writes artifacts and returns relative links.
          (cl-letf (((symbol-function 'magit-dash-mcp--worker-canonical-repo)
                     (lambda (_spec) (cons tmp-dir "owner/app")))
                    ((symbol-function 'magit-dash-mcp--ci-head-sha)
                     (lambda (_dir) "deadbeef"))
                    ((symbol-function 'magit-dash-mcp--ci-gh-output)
                     (lambda (_dir args)
                       (cond
                        ((member "--log-failed" args) "FAIL: widget test")
                        ((member "--json" args)
                         "{\"headBranch\":\"main\",\"conclusion\":\"failure\",\"url\":\"https://example/run/123\",\"jobs\":[{\"name\":\"test\",\"conclusion\":\"failure\"},{\"name\":\"lint\",\"conclusion\":\"success\"}]}")
                        (t "X Run #123")))))
            (let* ((res (magit-dash-mcp--worker-ci-fetch-artifacts
                         (list :repo "owner/app" :root tmp-dir :run_id 123 :date "20261228")))
                   (log-path (expand-file-name (plist-get res :log_file) tmp-dir))
                   (jobs-path (expand-file-name (plist-get res :jobs_file) tmp-dir))
                   (index-path (expand-file-name (plist-get res :index_file) tmp-dir)))
              (should (equal (plist-get res :status) "ok"))
              (should (= (plist-get res :run_id) 123))
              (should (equal (plist-get res :branch) "main"))
              (should (equal (plist-get res :failing_jobs) ["test"]))
              (should (file-exists-p log-path))
              (should (file-exists-p jobs-path))
              (should (file-exists-p index-path))))
          ;; No failing run returns structured recent_runs without prompting.
          (cl-letf (((symbol-function 'magit-dash-mcp--worker-canonical-repo)
                     (lambda (_spec) (cons tmp-dir "owner/app")))
                    ((symbol-function 'magit-dash-mcp--ci-head-sha)
                     (lambda (_dir) "abc1234"))
                    ((symbol-function 'magit-dash-mcp--ci-gh-output)
                     (lambda (_dir _args)
                       "[{\"databaseId\":77,\"displayTitle\":\"CI\",\"headBranch\":\"main\",\"headSha\":\"abc1234\",\"status\":\"completed\",\"conclusion\":\"success\",\"url\":\"https://example/run/77\"}]")))
            (let ((res (magit-dash-mcp--worker-ci-fetch-artifacts
                        (list :repo "owner/app" :root tmp-dir :branch "main"))))
              (should (equal (plist-get res :status) "no-failing-run"))
              (should (= 1 (length (plist-get res :recent_runs))))))
          ;; Async MCP registration routes through background runner.
          (let* ((svc (mcpkit-get-service 'magit-dash))
                 (tools (mcpkit-service-tools svc))
                 pending-done res)
            (cl-letf (((symbol-function 'magit-dash-collect-run-background)
                       (lambda (fn _args feat on-done _on-err)
                         (should (eq fn #'magit-dash-mcp--worker-ci-fetch-artifacts))
                         (should (eq feat 'magit-dash-mcp))
                         (setq pending-done on-done))))
              (funcall (mcpkit-tool-handler (gethash "magit_dash_ci_fetch_artifacts" tools))
                       (list :repo "owner/app" :run_id 123)
                       (lambda (e r) (setq res (list e r))))
              (should pending-done)
              (funcall pending-done '(:status "ok" :run_id 123))
              (should (equal '(nil (:status "ok" :run_id 123)) res)))))
      (delete-directory tmp-dir t))))

(ert-deftest magit-dash-mcp/git-context-worker-splits-dirty-and-clean ()
  "Test `magit_dash_git_context' splits dirty/clean repos and writes diff artifact."
  (let* ((tmp (make-temp-file "md-git-ctx-" t))
         (dirty-repo (expand-file-name "dirty" tmp))
         (clean-repo (expand-file-name "clean" tmp)))
    (unwind-protect
        (progn
          (make-directory dirty-repo)
          (make-directory clean-repo)
          (cl-letf (((symbol-function 'magit-dash-mcp--git-output)
                     (lambda (dir &rest args)
                       (let ((is-dirty (string-prefix-p dirty-repo (expand-file-name dir))))
                         (cond
                          ((equal args '("status" "--short")) (if is-dirty " M a.el" ""))
                          ((equal args '("diff" "HEAD")) (if is-dirty "+changed" ""))
                          ((equal args '("rev-parse" "--abbrev-ref" "HEAD")) "main")
                          ((equal (car args) "log") "abc123 feat: init")
                          (t ""))))))
            (let* ((res (magit-dash-mcp--worker-git-context
                         (list :repo-dirs (list dirty-repo clean-repo)
                               :root tmp
                               :log-count 5)))
                   (d-entry (aref (plist-get res :dirty) 0))
                   (diff-path (expand-file-name (plist-get d-entry :diff_file) tmp)))
              (should (equal (plist-get res :status) "ok"))
              (should (= (plist-get res :dirty_count) 1))
              (should (= (plist-get res :clean_count) 1))
              (should (equal (plist-get d-entry :name) "dirty"))
              (should (file-exists-p diff-path))
              (should (string-match-p "+changed"
                                      (with-temp-buffer
                                        (insert-file-contents diff-path)
                                        (buffer-string)))))))
      (delete-directory tmp t))))

(ert-deftest magit-dash-mcp/review-artifacts-and-reply ()
  "Test `magit_dash_pr_review_artifacts', `magit_dash_review_context', and reply."
  (let* ((tmp (make-temp-file "md-rev-mcp-" t))
         (rf (expand-file-name "review.json" tmp))
         (replied nil))
    (unwind-protect
        (progn
          (with-temp-file rf
            (insert (format "{\"root\":\"%s\",\"base\":\"main\",\"head\":\"feat\",\"comments\":[]}" tmp)))
          (cl-letf (((symbol-function 'magit-dash-mcp--worker-canonical-repo)
                     (lambda (_spec) (cons tmp "owner/repo")))
                    ((symbol-function 'magit-dash-mcp--ci-gh-output)
                     (lambda (_dir args)
                       (if (member "api" args)
                           "[{\"path\":\"foo.el\",\"line\":10,\"user\":{\"login\":\"rev\"},\"body\":\"fix this\"}]"
                         "{\"number\":42,\"title\":\"Nice\",\"author\":{\"login\":\"me\"},\"headRefName\":\"feat\",\"reviews\":[],\"comments\":[]}"))))
            (let* ((res (magit-dash-mcp--worker-pr-review-artifacts
                         (list :repo "owner/repo" :root tmp :pr-number 42 :date "20261228")))
                   (md-path (expand-file-name (plist-get res :comments_file) tmp)))
              (should (equal (plist-get res :status) "ok"))
              (should (= (plist-get res :pr_number) 42))
              (should (file-exists-p md-path))
              (should (string-match-p "fix this"
                                      (with-temp-buffer
                                        (insert-file-contents md-path)
                                        (buffer-string))))))
          (cl-letf (((symbol-function 'magit-dash-mcp--git-output)
                     (lambda (_dir &rest _args) "diff --git a/x b/x")))
            (let* ((res (magit-dash-mcp--worker-review-context
                         (list :review-file rf :mode "draft" :root tmp)))
                   (patch (expand-file-name (plist-get res :diff_file) tmp)))
              (should (equal (plist-get res :status) "ok"))
              (should (equal (plist-get res :mode) "draft"))
              (should (file-exists-p patch))))
          (let* ((svc (mcpkit-get-service 'magit-dash))
                 (tools (mcpkit-service-tools svc))
                 got)
            (cl-letf (((symbol-function 'magit-dash-review-append-reply)
                       (lambda (file cid author body resolve)
                         (setq replied (list file cid author body resolve)))))
              (funcall (mcpkit-tool-handler (gethash "magit_dash_review_reply" tools))
                       (list :review_file rf :comment_id "c1" :body "Done" :resolve t)
                       (lambda (e r) (setq got (list e r))))
              (should (equal (plist-get (cadr got) :status) "ok"))
              (should (equal replied (list rf "c1" "agent-shell" "Done" t))))))
      (delete-directory tmp t))))

(ert-deftest magit-dash-mcp/review-add-comment-and-patch-context ()
  "Test `magit_dash_review_add_comment' CAS writes, sanitization, and patch context."
  (let* ((tmp (make-temp-file "md-mcp-patch-" t))
         (patches-dir (expand-file-name "patches" tmp))
         (rf (expand-file-name "sample.json" patches-dir))
         (patch-file (expand-file-name "sample.patch" patches-dir))
         (svc (mcpkit-get-service 'magit-dash))
         (tools (mcpkit-service-tools svc))
         (handler (mcpkit-tool-handler (gethash "magit_dash_review_add_comment" tools)))
         got bad-got)
    (unwind-protect
        (progn
          (make-directory patches-dir t)
          (with-temp-file patch-file
            (insert "diff --git a/a.el b/a.el\n--- a/a.el\n+++ b/a.el\n@@ -1,1 +1,1 @@\n-old\n+new\n"))
          (with-temp-file rf
            (insert (format "{\"format\":\"diff-review/1\",\"base\":\"patch\",\"viewed\":{},\"diff_source\":{\"kind\":\"patch-file\",\"patch_path\":%S},\"comments\":[]}\n"
                            patch-file)))
          ;; Add an agent-authored redline comment on LEFT line 1.
          (funcall handler
                   (list :review_file rf
                         :path "a.el"
                         :lines [1 1]
                         :diff_side "LEFT"
                         :kind "redline"
                         :suggestion "kept"
                         :severity "high"
                         :diff_hunk "@@ -1,1 +1,1 @@\n-old\n+new"
                         :body "Keep old behavior")
                   (lambda (e r) (setq got (list e r))))
          (should (null (car got)))
          (should (equal (plist-get (cadr got) :status) "ok"))
          (should (equal (plist-get (cadr got) :origin) "agent"))
          (should (equal (plist-get (cadr got) :comment_status) "draft"))
          (let* ((data (magit-dash-review-json-read-file rf))
                 (c (aref (map-elt data "comments") 0)))
            (should (equal (map-elt c "origin") "agent"))
            (should (equal (map-elt c "status") "draft"))
            (should (equal (map-elt c "diff_side") "LEFT"))
            (should (equal (map-elt c "kind") "redline"))
            (should (equal (map-elt c "suggestion") "kept"))
            (should (equal (map-elt c "severity") "high"))
            (should-not (map-contains-key c "resolved")))
          ;; Path traversal rejected.
          (funcall handler
                   (list :review_file "/tmp/../etc/passwd.json" :body "bad")
                   (lambda (e r) (setq bad-got (list e r))))
          (should (plist-get (cadr bad-got) :error))
          ;; Repo-less review_context reads patch_path in draft mode and includes metadata in findings mode.
          (let ((draft-res (magit-dash-mcp--worker-review-context
                            (list :review-file rf :mode "draft")))
                (findings-res (magit-dash-mcp--worker-review-context
                               (list :review-file rf :mode "findings" :unresolved-only nil))))
            (should (equal (plist-get draft-res :status) "ok"))
            (should (equal (plist-get findings-res :status) "ok"))
            (should (= (plist-get findings-res :findings_count) 1))
            (let ((md (with-temp-buffer
                        (insert-file-contents
                         (expand-file-name (plist-get findings-res :findings_file)
                                           (plist-get findings-res :worktree)))
                        (buffer-string))))
              (should (string-match-p "side: LEFT" md))
              (should (string-match-p "kind: redline" md))
              (should (string-match-p "severity: high" md))
              (should (string-match-p "kept" md)))))
      (delete-directory tmp t))))

(ert-deftest magit-dash-mcp/review-security-resolve-and-root-draft ()
  "Reject symlinked review_file, bad patch_path, invalid kind; honor :resolve :false and root drafts."
  (let* ((tmp (make-temp-file "md-mcp-sec-" t))
         (repo (magit-dash-test--make-repo))
         (patches-dir (expand-file-name "patches" tmp))
         (outside-dir (expand-file-name "outside" tmp))
         (outside-json (expand-file-name "evil.json" outside-dir))
         (symlink-json (expand-file-name "link.json" patches-dir))
         (outside-patch (expand-file-name "evil.patch" outside-dir))
         (symlink-patch (expand-file-name "link.patch" patches-dir))
         (rf (expand-file-name "ok.json" patches-dir))
         (svc (mcpkit-get-service 'magit-dash))
         (tools (mcpkit-service-tools svc))
         (add-h (mcpkit-tool-handler (gethash "magit_dash_review_add_comment" tools)))
         (reply-h (mcpkit-tool-handler (gethash "magit_dash_review_reply" tools)))
         (root-sha (magit-dash-test--git repo "rev-parse" "HEAD"))
         (empty-tree "4b825dc642cb6eb9a060e54bf8d69288fbee4904")
         got)
    (unwind-protect
        (progn
          (make-directory patches-dir t)
          (make-directory outside-dir t)
          (with-temp-file outside-json (insert "{}\n"))
          (with-temp-file outside-patch (insert "secret\n"))
          (make-symbolic-link outside-json symlink-json)
          (make-symbolic-link outside-patch symlink-patch)
          (with-temp-file rf
            (insert "{\"format\":\"diff-review/1\",\"base\":\"patch\",\"viewed\":{},\"comments\":[]}\n"))
          ;; Symlinked review_file rejected.
          (let ((magit-dash-review-directory nil))
            (funcall add-h (list :review_file symlink-json :body "x")
                     (lambda (e r) (setq got (list e r))))
            (should (plist-get (cadr got) :error)))
          ;; Invalid kind rejected.
          (funcall add-h (list :review_file rf :body "x" :kind "bogus")
                   (lambda (e r) (setq got (list e r))))
          (should (plist-get (cadr got) :error))
          ;; Add valid comment, then reply with :resolve :false while auto-resolve is t.
          (funcall add-h (list :review_file rf :body "Check this")
                   (lambda (e r) (setq got (list e r))))
          (let ((cid (plist-get (cadr got) :comment_id))
                (magit-dash-review-agent-auto-resolve t))
            (funcall reply-h (list :review_file rf :comment_id cid
                                   :body "Not resolved yet" :resolve :false)
                     (lambda (e r) (setq got (list e r))))
            (should (equal (plist-get (cadr got) :status) "ok"))
            (let* ((data (magit-dash-review-json-read-file rf))
                   (c (aref (map-elt data "comments") 0)))
              (should (= (length (map-elt c "replies")) 1))
              (should-not (map-contains-key c "resolved"))))
          ;; Unique IDs across consecutive add_comment calls.
          (let ((ids nil))
            (dotimes (_ 3)
              (funcall add-h (list :review_file rf :body "same")
                       (lambda (e r) (setq got (list e r))))
              (push (plist-get (cadr got) :comment_id) ids))
            (should (= (length (seq-uniq ids)) 3)))
          ;; Symlinked, TRAMP, and outside-root patch_path rejected in review_context draft mode.
          (dolist (bad-patch (list symlink-patch outside-patch "/ssh:host:/tmp/a.patch"))
            (with-temp-file rf
              (insert (format "{\"format\":\"diff-review/1\",\"base\":\"patch\",\"viewed\":{},\"diff_source\":{\"kind\":\"patch-file\",\"patch_path\":%S},\"comments\":[]}\n"
                              bad-patch)))
            (let ((magit-dash-review-directory nil))
              (should-error
               (magit-dash-mcp--worker-review-context
                (list :review-file rf :mode "draft")))))
          ;; Root-commit draft extraction uses two-arg git diff against empty tree.
          (let ((root-rf (expand-file-name "review/root.json" repo)))
            (make-directory (file-name-directory root-rf) t)
            (with-temp-file root-rf
              (insert (format "{\"format\":\"diff-review/1\",\"root\":%S,\"base\":%S,\"head\":%S,\"viewed\":{},\"comments\":[]}\n"
                              repo empty-tree root-sha)))
            (let* ((res (magit-dash-mcp--worker-review-context
                         (list :review-file root-rf :mode "draft" :root repo)))
                   (diff-file (expand-file-name (plist-get res :diff_file) repo)))
              (should (equal (plist-get res :status) "ok"))
              (should (file-exists-p diff-file))
              (should (string-match-p "a\\.txt"
                                      (with-temp-buffer
                                        (insert-file-contents diff-file)
                                        (buffer-string)))))))
      (delete-directory tmp t)
      (delete-directory repo t))))
