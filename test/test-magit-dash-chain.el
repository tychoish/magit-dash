;;; test-magit-dash-chain.el --- ERT tests for magit-dash-chain -*- lexical-binding: t; no-byte-compile: t; -*-

;; Real git against temp repositories with a local bare "origin"; PR data
;; is stubbed through `magit-dash-chain--fetch-prs'.  No network, no gh.
;;
;; Batch run:
;;   emacs --batch -l test/test-helper.el -l test/test-magit-dash-chain.el \
;;     --eval '(ert-run-tests-batch-and-exit "magit-dash-chain/")'

(require 'ert)
(require 'cl-lib)
(require 'magit-dash)
(require 'magit-dash-mcp)
(require 'magit-dash-chain)

(require 'magit-dash-chain-test-fixtures
         (expand-file-name "fixtures/magit-dash-chain-test-fixtures.el"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defun magit-dash-chain-test--chain-prs ()
  "PRs for main <- a <- b <- c."
  (list (magit-dash-chain-test--pr 1 "feat/a" "main")
        (magit-dash-chain-test--pr 2 "feat/b" "feat/a")
        (magit-dash-chain-test--pr 3 "feat/c" "feat/b")))

(defun magit-dash-chain-test--setup-chain (root)
  "Build repo with diverged main <- a <- b; return the repo path."
  (let ((repo (magit-dash-chain-test--make-repo root)))
    (magit-dash-chain-test--branch repo "feat/a" "main" "a.txt" "a\n")
    (magit-dash-chain-test--branch repo "feat/b" "feat/a" "b.txt" "b\n")
    (magit-dash-chain-test--advance-main repo "m2.txt" "main moved\n")
    (setq magit-dash-chain-test--prs
          (list (magit-dash-chain-test--pr 1 "feat/a" "main")
                (magit-dash-chain-test--pr 2 "feat/b" "feat/a")))
    repo))

(defun magit-dash-chain-test--plan (repo &rest opts)
  (let ((chain (magit-dash-chain-validate
                (magit-dash-chain-discover repo "1" nil magit-dash-chain-test--prs))))
    (should-not (plist-get chain :errors))
    (apply #'magit-dash-chain-create-plan chain opts)))

;;;; Discovery

(ert-deftest magit-dash-chain/decision-gates-collected-push ()
  (let* ((hitl-plan-directory (make-temp-file "chain-decision-" t))
         (magit-dash-chain-plan-directory hitl-plan-directory)
         (hitl-plan--store (make-hash-table :test #'equal))
         (plan (hitl-plan-create
                :domain 'magit-dash-chain :execution 'steps
                :metadata '(:ask-push t)
                :targets '((:kind push :branch "topic")) :ops '(chain-step))))
    (unwind-protect
        (cl-letf (((symbol-function 'magit-dash-chain--write-record) #'ignore))
          (magit-dash-chain--collected plan nil)
          (let ((decision (car (hitl-plan-steps plan)))
                (push-step (cadr (hitl-plan-steps plan))))
            (should (eq (hitl-plan-op-name (hitl-plan-step-op decision)) 'decide))
            (should (eq (hitl-plan-decide-policy decision) 'must-stop))
            (hitl-plan-execute plan)
            (should (eq (hitl-plan-step-status decision) 'waiting))
            (should (eq (hitl-plan-step-status push-step) 'pending))
            (hitl-plan-resolve-step plan (hitl-plan-step-id decision) nil)
            (hitl-plan-execute plan)
            (should (eq (hitl-plan-step-status push-step) 'skipped))))
      (delete-directory hitl-plan-directory t))))

(ert-deftest magit-dash-chain/decision-approval-pushes-real-worktrees ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--setup-chain root))
           (plan (magit-dash-chain-test--plan repo :push 'decide)))
      (hitl-plan-execute plan)
      (let ((decision (seq-find
                       (lambda (step)
                         (eq (hitl-plan-op-name (hitl-plan-step-op step)) 'decide))
                       (hitl-plan-steps plan))))
        (should (eq (hitl-plan-step-status decision) 'waiting))
        (should (file-directory-p
                 (plist-get (hitl-plan-step-target (car (hitl-plan-steps plan)))
                            :worktree)))
        (hitl-plan-resolve-step plan (hitl-plan-step-id decision) t)
        (hitl-plan-execute plan)
        (should (eq (hitl-plan-status plan) 'complete))
        (dolist (branch '("feat/a" "feat/b"))
          (should (equal
                   (magit-dash-chain-test--git repo "rev-parse" branch)
                   (car (split-string
                         (magit-dash-chain-test--git
                          repo "ls-remote" "origin" (concat "refs/heads/" branch)))))))))))

(ert-deftest magit-dash-chain/create-plan-with-push-decision ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--setup-chain root))
           (plan (magit-dash-chain-test--plan repo :push 'decide)))
      (should (eq (hitl-plan-execution plan) 'steps))
      (should (eq (hitl-plan-op-name
                   (hitl-plan-step-op (nth 2 (hitl-plan-steps plan)))) 'decide))
      (hitl-plan-regenerate plan)
      (should (eq (hitl-plan-op-name
                   (hitl-plan-step-op (nth 2 (hitl-plan-steps plan)))) 'decide)))))

(ert-deftest magit-dash-chain/directory-falls-back-to-existing-repository ()
  (cl-letf (((symbol-function 'magit-dash-chain--worktree-for-branch) #'ignore))
    (should (equal
             (magit-dash-chain--target-directory
              '(:repo-dir "/tmp/" :worktree "/nonexistent/chain-worktree/"
                :branch "topic"))
             "/tmp/"))))

(ert-deftest magit-dash-chain/retry-preserves-conflict-rollback-baseline ()
  (let ((plan (hitl-plan--make
               :metadata '(:chain (:results ((1 :status blocked :before "original"
                                                :conflicts ("a"))))))))
    (cl-letf (((symbol-function 'magit-dash-chain--write-record) #'ignore))
      (magit-dash-chain--after-reset plan (list (hitl-plan-step--make :id 1)))
      (should (equal (magit-dash-chain--result plan 1) '(:before "original"))))))

(ert-deftest magit-dash-chain/regenerate-refreshes-metadata-and-clears-all-results ()
  (let* ((chain '(:repo-dir "/tmp/" :root "topic" :base "main" :slug "o/r"))
         (plan (hitl-plan--make
                :metadata (list :chain (list :repo-dir "/tmp/" :root "topic"
                                            :base "main" :chain-data chain
                                            :results '((99 :sha "obsolete")))))))
    (cl-letf (((symbol-function 'magit-dash-chain--fetch-prs) #'ignore)
              ((symbol-function 'magit-dash-chain-discover) (lambda (&rest _) chain))
              ((symbol-function 'magit-dash-chain-validate) #'identity)
              ((symbol-function 'magit-dash-chain-render-ascii) (lambda (_) "fresh tree"))
              ((symbol-function 'magit-dash-chain--targets)
               (lambda (_chain _land) '(fresh-target))))
      (should (equal (magit-dash-chain--regenerate plan) '(fresh-target)))
      (should-not (plist-get (magit-dash-chain--meta plan) :results))
      (should (string-match-p "fresh tree" (hitl-plan-description plan))))))

(ert-deftest magit-dash-chain/recovery-dispatches-in-step-worktree ()
  (let ((step (hitl-plan-step--make
               :id 1 :target '(:worktree "/tmp/" :branch "topic")
               :message "verification failed"))
        dispatched)
    (cl-letf (((symbol-function 'magit-dash-chain--unmerged-files) #'ignore)
              ((symbol-function 'magit-dash-chain--target-directory)
               (lambda (_) "/tmp/"))
              ((symbol-function 'magit-dash-chain--dispatch-agent)
               (lambda (strategy directory prompt _callback)
                 (setq dispatched (list strategy directory prompt)))))
      (magit-dash-chain--recover-step nil step)
      (should (eq (car dispatched) 'agent-shell))
      (should (equal (cadr dispatched) "/tmp/"))
      (should (string-match-p "verification failed" (nth 2 dispatched))))))

(ert-deftest magit-dash-chain/reset-discards-only-reset-results ()
  (let ((plan (hitl-plan--make
               :metadata '(:chain (:results ((1 :before "old") (2 :sha "keep")))))))
    (cl-letf (((symbol-function 'magit-dash-chain--write-record) #'ignore))
      (magit-dash-chain--after-reset plan (list (hitl-plan-step--make :id 1)))
      (should-not (magit-dash-chain--result plan 1))
      (should (equal (magit-dash-chain--result plan 2) '(:sha "keep"))))))

(ert-deftest magit-dash-chain/discover-linear-chain ()
  (let* ((prs (magit-dash-chain-test--chain-prs))
         (chain (magit-dash-chain-discover "/nonexistent" 1 "main" prs)))
    (should (equal (mapcar (lambda (n) (plist-get n :branch)) (plist-get chain :nodes))
                   '("feat/a" "feat/b" "feat/c")))
    (should (equal (mapcar (lambda (n) (plist-get n :parent)) (plist-get chain :nodes))
                   '(nil "feat/a" "feat/b")))
    (should (equal (plist-get chain :base) "main"))))

(ert-deftest magit-dash-chain/discover-from-branch-and-subtree ()
  (let* ((prs (magit-dash-chain-test--chain-prs))
         (chain (magit-dash-chain-discover "/nonexistent" "feat/b" nil prs)))
    (should (equal (mapcar (lambda (n) (plist-get n :branch)) (plist-get chain :nodes))
                   '("feat/b" "feat/c")))
    (should (equal (plist-get chain :base) "feat/a"))))

(ert-deftest magit-dash-chain/discover-tree-two-children ()
  (let* ((prs (list (magit-dash-chain-test--pr 1 "feat/a" "main")
                    (magit-dash-chain-test--pr 3 "feat/c" "feat/a")
                    (magit-dash-chain-test--pr 2 "feat/b" "feat/a")
                    (magit-dash-chain-test--pr 4 "feat/d" "feat/b")))
         (chain (magit-dash-chain-discover "/nonexistent" 1 "main" prs))
         (ascii (magit-dash-chain-render-ascii chain)))
    (should (equal (mapcar (lambda (n) (plist-get n :branch)) (plist-get chain :nodes))
                   '("feat/a" "feat/b" "feat/d" "feat/c")))
    (should (string-match-p "main (base)" ascii))
    (should (string-match-p "|-- #2 feat/b" ascii))
    (should (string-match-p "`-- #3 feat/c" ascii))
    (should (string-match-p "`-- #4 feat/d" ascii))
    (should (string-match-p "^\\* PR chain" (magit-dash-chain-render-org chain)))))

(ert-deftest magit-dash-chain/discover-detects-cycle ()
  (let ((prs (list (magit-dash-chain-test--pr 1 "feat/a" "feat/b")
                   (magit-dash-chain-test--pr 2 "feat/b" "feat/a"))))
    (should-error (magit-dash-chain-discover "/nonexistent" 1 "main" prs) :type 'user-error)
    (should-error (magit-dash-chain-discover
                   "/nonexistent" 1 "main"
                   (list (magit-dash-chain-test--pr 1 "feat/a" "feat/a")))
                  :type 'user-error)))

;;;; Validation

(ert-deftest magit-dash-chain/validate-reports-problems ()
  (magit-dash-chain-test--with-env (root)
    (let ((repo (magit-dash-chain-test--setup-chain root)))
      (setq magit-dash-chain-test--prs
            (list (magit-dash-chain-test--pr 1 "feat/a" "main")
                  (magit-dash-chain-test--pr 2 "feat/b" "feat/a" :state "MERGED")
                  (magit-dash-chain-test--pr 3 "feat/ghost" "feat/b")))
      (let ((errs (plist-get (magit-dash-chain-validate
                              (magit-dash-chain-discover repo 1 nil magit-dash-chain-test--prs))
                             :errors)))
        ;; a merged PR mid-stack is skipped, not an error
        (should-not (seq-some (lambda (e) (string-match-p "#2" e)) errs))
        (should (seq-some (lambda (e) (string-match-p "feat/ghost does not exist" e)) errs)))
      (setq magit-dash-chain-test--prs
            (list (magit-dash-chain-test--pr 1 "feat/a" "main" :state "CLOSED")))
      (should (seq-some (lambda (e) (string-match-p "#1 is CLOSED" e))
                        (plist-get (magit-dash-chain-validate
                                    (magit-dash-chain-discover repo 1 nil magit-dash-chain-test--prs))
                                   :errors)))
      ;; dirty worktree + unresolvable base
      (magit-dash-chain-test--git repo "checkout" "-q" "feat/a")
      (magit-dash-chain-test--write repo "a.txt" "dirty\n")
      (let ((errs (plist-get (magit-dash-chain-validate
                              (magit-dash-chain-discover repo 1 "nobase" (list (car magit-dash-chain-test--prs))))
                             :errors)))
        (should (seq-some (lambda (e) (string-match-p "uncommitted changes" e)) errs))
        (should (seq-some (lambda (e) (string-match-p "Base branch nobase" e)) errs))))))

;;;; Execution

(ert-deftest magit-dash-chain/clean-sequential-merge-uses-no-ff-merge-commits ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--setup-chain root))
           (origin-before (magit-dash-chain-test--git repo "ls-remote" "origin"))
           (plan (magit-dash-chain-test--plan repo)))
      (should (= 2 (length (hitl-plan-steps plan))))
      (hitl-plan-execute plan)
      (should (eq 'complete (hitl-plan-status plan)))
      (should (equal '(done done) (mapcar #'hitl-plan-step-status (hitl-plan-steps plan))))
      (let ((a (magit-dash-chain-test--git repo "rev-parse" "feat/a"))
            (b (magit-dash-chain-test--git repo "rev-parse" "feat/b")))
        ;; a gained main's commit through a merge commit; b gained a likewise
        (should (= 2 (length (magit-dash-chain-test--parents repo "feat/a"))))
        (should (= 2 (length (magit-dash-chain-test--parents repo "feat/b"))))
        (should (member a (magit-dash-chain-test--parents repo "feat/b")))
        (should (magit-dash-chain--git-p repo "merge-base" "--is-ancestor" "main" "feat/b"))
        (should (string-match-p "\\`Merge "
                                (magit-dash-chain-test--git repo "log" "-1" "--format=%s" "feat/b")))
        (should (equal b (plist-get (magit-dash-chain--result plan 2) :sha))))
      ;; nothing was pushed
      (should (equal origin-before (magit-dash-chain-test--git repo "ls-remote" "origin")))
      ;; worktrees were created, clean
      (should (file-directory-p (expand-file-name "feat-b" magit-dash-chain-worktree-directory))))))

(ert-deftest magit-dash-chain/up-to-date-branch-makes-no-merge-commit ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--make-repo root)))
      (magit-dash-chain-test--branch repo "feat/a" "main" "a.txt" "a\n")
      (setq magit-dash-chain-test--prs (list (magit-dash-chain-test--pr 1 "feat/a" "main")))
      (let ((plan (magit-dash-chain-test--plan repo))
            (before (magit-dash-chain-test--git repo "rev-parse" "feat/a")))
        (hitl-plan-execute plan)
        (should (eq 'complete (hitl-plan-status plan)))
        (should (equal before (magit-dash-chain-test--git repo "rev-parse" "feat/a")))
        (should (equal "up-to-date" (plist-get (magit-dash-chain--result plan 1) :outcome)))))))

(defun magit-dash-chain-test--conflict-setup (root)
  "Chain whose root update conflicts on shared.txt; return the repo."
  (let ((repo (magit-dash-chain-test--make-repo root)))
    (magit-dash-chain-test--commit repo "shared.txt" "one\n" "shared")
    (magit-dash-chain-test--git repo "push" "-q" "origin" "main")
    (magit-dash-chain-test--branch repo "feat/a" "main" "shared.txt" "from a\n")
    (magit-dash-chain-test--branch repo "feat/b" "feat/a" "b.txt" "b\n")
    (magit-dash-chain-test--advance-main repo "shared.txt" "from main\n")
    (setq magit-dash-chain-test--prs
          (list (magit-dash-chain-test--pr 1 "feat/a" "main")
                (magit-dash-chain-test--pr 2 "feat/b" "feat/a")))
    repo))

(ert-deftest magit-dash-chain/conflict-halts-in-merge-state-and-records-files ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--conflict-setup root))
           (plan (magit-dash-chain-test--plan repo)))
      (hitl-plan-execute plan)
      (should (eq 'paused (hitl-plan-status plan)))
      (should (equal '(failed pending) (mapcar #'hitl-plan-step-status (hitl-plan-steps plan))))
      (let ((res (magit-dash-chain--result plan 1))
            (wt (expand-file-name "feat-a" magit-dash-chain-worktree-directory)))
        (should (eq 'blocked (plist-get res :status)))
        (should (equal '("shared.txt") (plist-get res :conflicts)))
        (should (magit-dash-chain--merge-in-progress-p wt))
        (should (string-match-p "shared.txt" (hitl-plan-step-message (car (hitl-plan-steps plan))))))
      ;; persisted: reload from the file
      (let* ((file (hitl-plan-file (hitl-plan-id plan) (hitl-plan-directory plan)))
             (data (with-temp-buffer (insert-file-contents file) (read (current-buffer)))))
        (should (equal '("shared.txt")
                       (plist-get (cdr (assq 1 (plist-get (plist-get (plist-get data :metadata) :chain)
                                                          :results)))
                                  :conflicts)))))))

(ert-deftest magit-dash-chain/resume-still-conflicted-stays-halted ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--conflict-setup root))
           (plan (magit-dash-chain-test--plan repo)))
      (hitl-plan-execute plan)
      (magit-dash-chain-resume plan)
      (should (eq 'paused (hitl-plan-status plan)))
      (should (eq 'failed (hitl-plan-step-status (car (hitl-plan-steps plan)))))
      (should (eq 'pending (hitl-plan-step-status (cadr (hitl-plan-steps plan))))))))

(ert-deftest magit-dash-chain/resume-after-resolved-but-uncommitted ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--conflict-setup root))
           (plan (magit-dash-chain-test--plan repo))
           (id (hitl-plan-id plan))
           (wt (expand-file-name "feat-a" magit-dash-chain-worktree-directory)))
      (hitl-plan-execute plan)
      (magit-dash-chain-test--write wt "shared.txt" "resolved\n")
      (magit-dash-chain-test--git wt "add" "shared.txt")
      ;; simulate an Emacs restart: drop the cache, resume from the file
      (clrhash hitl-plan--store)
      (magit-dash-chain-resume id)
      (let ((plan (hitl-plan-get id nil 'magit-dash-chain)))
        (should (eq 'complete (hitl-plan-status plan)))
        (should (equal "resumed" (plist-get (magit-dash-chain--result plan 1) :outcome)))
        (should-not (magit-dash-chain--merge-in-progress-p wt))
        (should (= 2 (length (magit-dash-chain-test--parents repo "feat/a"))))
        (should (= 2 (length (magit-dash-chain-test--parents repo "feat/b"))))
        (should (equal "resolved" (string-trim (magit-dash-chain-test--git
                                                repo "show" "feat/b:shared.txt"))))))))

(ert-deftest magit-dash-chain/resume-after-manual-commit ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--conflict-setup root))
           (plan (magit-dash-chain-test--plan repo))
           (wt (expand-file-name "feat-a" magit-dash-chain-worktree-directory)))
      (hitl-plan-execute plan)
      (magit-dash-chain-test--write wt "shared.txt" "resolved\n")
      (magit-dash-chain-test--git wt "add" "shared.txt")
      (magit-dash-chain-test--git wt "commit" "-q" "--no-edit")
      (magit-dash-chain-resume plan)
      (should (eq 'complete (hitl-plan-status plan)))
      (should (equal '(done done) (mapcar #'hitl-plan-step-status (hitl-plan-steps plan)))))))

(ert-deftest magit-dash-chain/resume-refuses-leftover-conflict-markers ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--conflict-setup root))
           (plan (magit-dash-chain-test--plan repo))
           (wt (expand-file-name "feat-a" magit-dash-chain-worktree-directory)))
      (hitl-plan-execute plan)
      (magit-dash-chain-test--write wt "shared.txt" "<<<<<<< ours\nx\n=======\ny\n>>>>>>> theirs\n")
      (magit-dash-chain-test--git wt "add" "shared.txt")
      (magit-dash-chain-resume plan)
      (should (eq 'paused (hitl-plan-status plan)))
      (should (magit-dash-chain--merge-in-progress-p wt)))))

;;;; Conflict strategies

(ert-deftest magit-dash-chain/agent-strategy-falls-back-to-halt-when-unavailable ()
  (magit-dash-chain-test--with-env (root)
    (let* ((magit-dash-chain-conflict-strategy 'agent-shell)
           (repo (magit-dash-chain-test--conflict-setup root))
           (plan (magit-dash-chain-test--plan repo)))
      (cl-letf (((symbol-function 'magit-dash-chain--dispatch-agent) (lambda (&rest _) nil)))
        (hitl-plan-execute plan))
      (should (eq 'paused (hitl-plan-status plan)))
      (should-not (plist-get (magit-dash-chain--result plan 1) :handoff))
      (should (eq 'blocked (plist-get (magit-dash-chain--result plan 1) :status))))))

(ert-deftest magit-dash-chain/agent-handoff-then-verified-completion ()
  (magit-dash-chain-test--with-env (root)
    (let* ((magit-dash-chain-conflict-strategy 'gptel)
           (repo (magit-dash-chain-test--conflict-setup root))
           (plan (magit-dash-chain-test--plan repo))
           (wt (expand-file-name "feat-a" magit-dash-chain-worktree-directory))
           prompt on-done)
      (cl-letf (((symbol-function 'magit-dash-chain--dispatch-agent)
                 (lambda (_strategy _dir p cb) (setq prompt p on-done cb) t)))
        (hitl-plan-execute plan))
      (should (equal "gptel" (plist-get (magit-dash-chain--result plan 1) :handoff)))
      (should (string-match-p "shared.txt" prompt))
      (should (string-match-p "Do NOT rebase" prompt))
      (should (string-match-p "do NOT push" prompt))
      ;; the agent finishing without resolving leaves the plan halted
      (funcall on-done)
      (should (eq 'paused (hitl-plan-status plan)))
      ;; the agent resolves and commits; its completion callback resumes
      (magit-dash-chain-test--write wt "shared.txt" "agent resolved\n")
      (magit-dash-chain-test--git wt "add" "shared.txt")
      (magit-dash-chain-test--git wt "commit" "-q" "--no-edit")
      (funcall on-done)
      (should (eq 'complete (hitl-plan-status plan))))))

;;;; Landing (explicit, gated; never really pushes in tests)

(ert-deftest magit-dash-chain/land-steps-are-separate-and-gated ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--setup-chain root))
           (landed nil)
           (magit-dash-chain-land-function
            (lambda (target) (push (plist-get target :branch) landed))))
      (let ((plain (magit-dash-chain-test--plan repo)))
        (should (equal '(update update)
                       (mapcar (lambda (s) (plist-get (hitl-plan-step-target s) :kind))
                               (hitl-plan-steps plain)))))
      ;; unapproved MCP-origin plan: land refuses, nothing lands
      (let ((plan (magit-dash-chain-test--plan repo :land t :origin 'mcp)))
        (should (equal '(update land update land)
                       (mapcar (lambda (s) (plist-get (hitl-plan-step-target s) :kind))
                               (hitl-plan-steps plan))))
        (hitl-plan-execute plan)
        (should (null landed))
        (should (eq 'failed (hitl-plan-step-status (nth 1 (hitl-plan-steps plan)))))
        (should (string-match-p "requires user approval"
                                (hitl-plan-step-message (nth 1 (hitl-plan-steps plan))))))
      ;; with approval, steps run in order and update follows land
      (setq landed nil)
      (let ((hitl-plan-agent-may-apply t)
            (plan (magit-dash-chain-test--plan repo :land t :origin 'mcp)))
        (hitl-plan-execute plan)
        (should (eq 'complete (hitl-plan-status plan)))
        (should (equal '("feat/b" "feat/a") landed))))))

;;;; No-rebase guard

(ert-deftest magit-dash-chain/module-never-invokes-rebase-or-pull ()
  (let ((file (locate-library "magit-dash-chain.el")))
    (should file)
    (with-temp-buffer
      (insert-file-contents (concat (file-name-sans-extension file) ".el"))
      ;; Drop the guard's own deny-list, then look for rebase/pull/force
      ;; as whole string literals (i.e. as git arguments).
      (goto-char (point-min))
      (when (re-search-forward "(defconst magit-dash-chain--forbidden-git-args" nil t)
        (let ((beg (match-beginning 0)))
          (search-forward "never passed.\")")
          (delete-region beg (point))))
      (goto-char (point-min))
      (should-not (re-search-forward
                   "\"\\(--?\\)?\\(rebase\\|pull\\|force\\|force-with-lease\\|f\\)\\(=[^\"]*\\)?\""
                   nil t))
      (goto-char (point-min))
      (should-not (re-search-forward "\"--rebase\\|\"--autostash\\|pull --rebase" nil t)))))

(defun magit-dash-chain-test--await (plan)
  "Wait up to 120 seconds for PLAN's asynchronous run to end."
  (let ((deadline (+ (float-time) 120)))
    (while (and (hitl-plan-async-running-p plan) (< (float-time) deadline))
      (accept-process-output nil 0.1))
    (should-not (hitl-plan-async-running-p plan))))

(ert-deftest magit-dash-chain/background-run-does-not-block-and-completes ()
  "With `magit-dash-chain-run-in-background' the merges run in a child Emacs."
  (magit-dash-chain-test--with-env (root)
    (let* ((magit-dash-chain-run-in-background t)
           (magit-dash-collect-sprite nil)
           (repo (magit-dash-chain-test--setup-chain root))
           (plan (magit-dash-chain-test--plan repo)))
      (should (hitl-plan-async-plan-p plan))
      (hitl-plan-execute-async plan)
      ;; Returns at once: nothing has been merged by the time we get here.
      (should (hitl-plan-async-running-p plan))
      (should-not (magit-dash-chain--git-p repo "merge-base" "--is-ancestor" "main" "feat/a"))
      (magit-dash-chain-test--await plan)
      (should (eq 'complete (hitl-plan-status plan)))
      (should (equal '(done done) (mapcar #'hitl-plan-step-status (hitl-plan-steps plan))))
      (should (magit-dash-chain--git-p repo "merge-base" "--is-ancestor" "main" "feat/b"))
      (should (stringp (plist-get (magit-dash-chain--result plan 2) :sha)))
      (should (equal "done" (symbol-name (plist-get (magit-dash-chain--result plan 1) :status)))))))

(ert-deftest magit-dash-chain/background-conflict-pauses-the-run ()
  (magit-dash-chain-test--with-env (root)
    (let* ((magit-dash-chain-run-in-background t)
           (magit-dash-collect-sprite nil)
           (repo (magit-dash-chain-test--conflict-setup root))
           (plan (magit-dash-chain-test--plan repo)))
      (hitl-plan-execute-async plan)
      (magit-dash-chain-test--await plan)
      (should (eq 'paused (hitl-plan-status plan)))
      (should (eq 'failed (hitl-plan-step-status (car (hitl-plan-steps plan)))))
      (should (eq 'pending (hitl-plan-step-status (cadr (hitl-plan-steps plan)))))
      (should (equal '("shared.txt")
                     (plist-get (magit-dash-chain--result plan 1) :conflicts))))))

(ert-deftest magit-dash-chain/git-wrapper-refuses-history-rewriting ()
  (magit-dash-chain-test--with-env (root)
    (let ((repo (magit-dash-chain-test--make-repo root)))
      (should-error (magit-dash-chain--git repo "rebase" "main"))
      (should-error (magit-dash-chain--git repo "pull" "--rebase"))
      (should-error (magit-dash-chain--git repo "merge" "--rebase" "x"))
      (should-error (magit-dash-chain--git repo "push" "origin" "main"))
      (let ((magit-dash-chain--allow-push t))
        (should-error (magit-dash-chain--git repo "push" "--force" "origin" "main"))
        (should-error (magit-dash-chain--git repo "push" "-f" "origin" "main"))))))

(ert-deftest magit-dash-chain/full-run-issues-no-rebase-pull-or-push ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--conflict-setup root))
           (plan (magit-dash-chain-test--plan repo))
           (wt (expand-file-name "feat-a" magit-dash-chain-worktree-directory)))
      (hitl-plan-execute plan)
      (magit-dash-chain-test--write wt "shared.txt" "ok\n")
      (magit-dash-chain-test--git wt "add" "shared.txt")
      (magit-dash-chain-resume plan)
      (should (eq 'complete (hitl-plan-status plan)))
      (should magit-dash-chain-test--git-log)
      (dolist (argv magit-dash-chain-test--git-log)
        (dolist (a argv)
          (should-not (member a '("rebase" "pull" "push" "--rebase" "-f" "--force"))))))))

;;;; Rollback

(ert-deftest magit-dash-chain/rollback-resets-done-steps-to-recorded-tips ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--setup-chain root))
           (a0 (magit-dash-chain-test--git repo "rev-parse" "feat/a"))
           (b0 (magit-dash-chain-test--git repo "rev-parse" "feat/b"))
           (plan (magit-dash-chain-test--plan repo)))
      (hitl-plan-execute plan)
      (should (equal a0 (plist-get (magit-dash-chain--result plan 1) :before)))
      (should (equal b0 (plist-get (magit-dash-chain--result plan 2) :before)))
      (should (equal '((2 reset nil) (1 reset nil)) (magit-dash-chain-rollback plan)))
      (should (equal a0 (magit-dash-chain-test--git repo "rev-parse" "feat/a")))
      (should (equal b0 (magit-dash-chain-test--git repo "rev-parse" "feat/b"))))))

(ert-deftest magit-dash-chain/rollback-refuses-dirty-or-advanced-worktree ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--setup-chain root))
           (plan (magit-dash-chain-test--plan repo)))
      (hitl-plan-execute plan)
      (let* ((wt (expand-file-name "feat-b" magit-dash-chain-worktree-directory))
             (merged (magit-dash-chain--head wt)))
        ;; dirty
        (magit-dash-chain-test--write wt "b.txt" "edited\n")
        (let ((r (car (magit-dash-chain-rollback plan 2))))
          (should (eq 'refused (nth 1 r)))
          (should (string-match-p "uncommitted" (nth 2 r))))
        (should (equal merged (magit-dash-chain--head wt)))
        ;; HEAD moved on
        (magit-dash-chain-test--git wt "checkout" "--" "b.txt")
        (magit-dash-chain-test--commit wt "extra.txt" "x\n" "extra")
        (let ((r (car (magit-dash-chain-rollback plan 2))))
          (should (eq 'refused (nth 1 r)))
          (should (string-match-p "HEAD" (nth 2 r))))
        (should-not (equal merged (magit-dash-chain--head wt)))))))

(ert-deftest magit-dash-chain/partial-rollback-is-reported-and-pauses-plan ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--setup-chain root))
           (a0 (magit-dash-chain-test--git repo "rev-parse" "feat/a"))
           (plan (magit-dash-chain-test--plan repo))
           (msgs nil))
      (hitl-plan-execute plan)
      (magit-dash-chain-test--write
       (expand-file-name "feat-b" magit-dash-chain-worktree-directory) "b.txt" "edited\n")
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) msgs))))
        (should (equal '(refused reset) (mapcar (lambda (r) (nth 1 r))
                                                (magit-dash-chain-rollback plan)))))
      (should (equal a0 (magit-dash-chain-test--git repo "rev-parse" "feat/a")))
      (should (eq 'paused (hitl-plan-status plan)))
      (should (seq-some (lambda (m) (and (string-match-p "partially rolled back" m)
                                         (string-match-p "uncommitted" m)))
                        msgs)))))

(ert-deftest magit-dash-chain/rollback-without-before-cannot-roll-back ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--setup-chain root))
           (plan (magit-dash-chain-test--plan repo)))
      (hitl-plan-execute plan)
      (let ((meta (magit-dash-chain--meta plan)))
        (dolist (cell (plist-get meta :results))
          (setcdr cell (map-delete (cdr cell) :before))))
      (let ((r (car (magit-dash-chain-rollback plan 1))))
        (should (eq 'refused (nth 1 r)))
        (should (string-match-p "cannot be rolled back" (nth 2 r)))))))

(ert-deftest magit-dash-chain/rollback-aborts-blocked-merge-and-keeps-before-on-resume ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--conflict-setup root))
           (a0 (magit-dash-chain-test--git repo "rev-parse" "feat/a"))
           (plan (magit-dash-chain-test--plan repo))
           (wt (expand-file-name "feat-a" magit-dash-chain-worktree-directory)))
      (hitl-plan-execute plan)
      (should (magit-dash-chain--merge-in-progress-p wt))
      (should (equal a0 (plist-get (magit-dash-chain--result plan 1) :before)))
      (should (equal '((1 aborted nil)) (magit-dash-chain-rollback plan)))
      (should-not (magit-dash-chain--merge-in-progress-p wt))
      (should (equal a0 (magit-dash-chain--head wt)))
      ;; a retry after rollback keeps the original :before
      (hitl-plan-execute plan)
      (should (equal a0 (plist-get (magit-dash-chain--result plan 1) :before))))))

(ert-deftest magit-dash-chain/second-rollback-never-drops-new-commits ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--setup-chain root))
           (plan (magit-dash-chain-test--plan repo))
           (wt (expand-file-name "feat-a" magit-dash-chain-worktree-directory)))
      (hitl-plan-execute plan)
      (magit-dash-chain-rollback plan)
      (should-not (plist-get (magit-dash-chain--result plan 1) :before))
      (magit-dash-chain-test--commit wt "x.txt" "x\n" "new work X")
      (let ((x (magit-dash-chain--head wt)))
        (hitl-plan-execute plan)
        (should (equal x (plist-get (magit-dash-chain--result plan 1) :before)))
        (magit-dash-chain-rollback plan)
        (should (magit-dash-chain--git-p repo "merge-base" "--is-ancestor" x "feat/a"))
        (should (equal x (magit-dash-chain--head wt)))))))

;;;; Worktree location

(ert-deftest magit-dash-chain/worktree-path-forms ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--make-repo root))
           (main (directory-file-name (expand-file-name repo))))
      (let ((magit-dash-chain-worktree-directory ".wt"))
        (should (equal (expand-file-name "feat-a" (expand-file-name ".wt" main))
                       (magit-dash-chain--worktree-path repo "feat/a"))))
      (let ((magit-dash-chain-worktree-directory "/abs/elsewhere"))
        (should (equal "/abs/elsewhere/feat-a" (magit-dash-chain--worktree-path repo "feat/a"))))
      (let ((magit-dash-chain-worktree-directory nil))
        (should (equal (expand-file-name "feat-a" (concat main ".chain-worktrees"))
                       (magit-dash-chain--worktree-path repo "feat/a")))))))

(ert-deftest magit-dash-chain/default-worktree-directory-is-dot-wt ()
  (should (equal ".wt" (default-value 'magit-dash-chain-worktree-directory)))
  (should (eq (indirect-function 'magit-dash-chain--worktree-for-branch)
              (indirect-function 'magit-dash-worktree-for-branch))))

(ert-deftest magit-dash-chain/default-creates-worktree-under-repo-dot-wt ()
  (magit-dash-chain-test--with-env (root)
    (let* ((magit-dash-chain-worktree-directory ".wt")
           (repo (magit-dash-chain-test--setup-chain root))
           (plan (magit-dash-chain-test--plan repo)))
      (hitl-plan-execute plan)
      (should (file-directory-p (expand-file-name ".wt/feat-a" repo))))))

;;;; The plan as a live record

(ert-deftest magit-dash-chain/plan-file-and-record-are-updated-per-step ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--setup-chain root))
           (plan (magit-dash-chain-test--plan repo))
           (file (hitl-plan-file (hitl-plan-id plan) (hitl-plan-directory plan)))
           (record (magit-dash-chain-record-file plan))
           (seen nil))
      ;; the tree leads the saved plan and the record from the start
      (should (string-match-p "PR chain feat/a onto main" (hitl-plan-description plan)))
      (should (string-match-p "main (base)" (hitl-plan-description plan)))
      (should (file-exists-p record))
      (with-temp-buffer (insert-file-contents record)
                        (should (string-match-p "^#\\+begin_example" (buffer-string))))
      ;; observe the on-disk plan after each step via the step hook
      (let ((hitl-plan-step-functions
             (list (lambda (step _plan)
                     (with-temp-buffer
                       (insert-file-contents record)
                       (push (cons (hitl-plan-step-id step) (buffer-string)) seen))))))
        (hitl-plan-execute plan))
      (should (= 2 (length seen)))
      (let ((res (magit-dash-chain--result plan 2))
            (data (with-temp-buffer (insert-file-contents file) (read (current-buffer)))))
        (should (equal "done" (symbol-name (plist-get res :status))))
        (should (plist-get res :started))
        (should (plist-get res :finished))
        (should (stringp (plist-get res :sha)))
        (should (equal "complete" (symbol-name (plist-get data :status))))
        (should (string-match-p (regexp-quote (substring (plist-get res :sha) 0 10))
                                (with-temp-buffer (insert-file-contents record) (buffer-string))))))))

;;;; MCP surface

(ert-deftest magit-dash-chain/mcp-tools-registered-and-plan-tool-works ()
  (let ((tools (mcpkit-service-tools (mcpkit-get-service 'magit-dash))))
    (should (gethash "chain_plan" tools))
    (should (gethash "chain_resume" tools)))
  (magit-dash-chain-test--with-env (root)
    (let ((repo (magit-dash-chain-test--setup-chain root)))
      (cl-letf (((symbol-function 'magit-dash-mcp--resolve-repo-slug) (lambda (&rest _) "o/r"))
                ((symbol-function 'magit-dash-collect-run-background)
                 (lambda (fn args _feature on-done on-error)
                   (condition-case err
                       (funcall on-done (apply fn args))
                     (error (funcall on-error (error-message-string err)))))))
        (let* ((res (magit-dash-mcp-call-tool "chain_plan" (list :repo repo :root "1")))
               (plan (hitl-plan-get (plist-get res :plan_id) nil 'magit-dash-chain)))
          (should (eq t (plist-get res :valid)))
          (should (string-match-p "feat/b" (plist-get res :tree)))
          (should (hitl-plan-origin-mcp-p plan))
          (should (= 2 (length (plist-get res :steps))))
          ;; unapproved MCP plan: resume asks for the user
          (should (equal "awaiting_user_confirmation"
                         (plist-get (magit-dash-mcp-call-tool
                                     "chain_resume" (list :plan_id (hitl-plan-id plan)))
                                    :status)))
          ;; approved sync plan: refuses instead of silently blocking
          (let ((hitl-plan-agent-may-apply t))
            (should-error
             (magit-dash-mcp-call-tool
              "chain_resume" (list :plan_id (hitl-plan-id plan)))
             :type 'error)))
        ;; approved async plan: returns running without blocking
        (let ((magit-dash-chain-run-in-background t)
              (hitl-plan-agent-may-apply t)
              (bg-called nil))
          (let* ((res (magit-dash-mcp-call-tool "chain_plan" (list :repo repo :root "1")))
                 (plan (hitl-plan-get (plist-get res :plan_id) nil 'magit-dash-chain)))
            (cl-letf (((symbol-function 'magit-dash-collect-run-background)
                       (lambda (fn args _feature _on-done _on-err)
                         (should (eq fn #'magit-dash-chain--check-unchanged-data))
                         (should (listp (car args)))
                         (setq bg-called t))))
              (let ((res (magit-dash-mcp-call-tool
                          "chain_resume" (list :plan_id (hitl-plan-id plan)))))
                (should bg-called)
                (should (equal "running" (plist-get res :status)))))))
        ;; invalid chains create no plan
        (setq magit-dash-chain-test--prs (list (magit-dash-chain-test--pr 1 "feat/zzz" "main")))
        (let ((res (magit-dash-mcp-call-tool "chain_plan" (list :repo repo :root "1"))))
          (should (eq :false (plist-get res :valid)))
          (should (eq :null (plist-get res :plan_id))))))))

(defun magit-dash-chain-test--settle (plan)
  "Let timers run until PLAN's first step leaves `waiting', for up to two seconds."
  (let ((deadline (+ (float-time) 2)))
    (while (and (eq 'waiting (hitl-plan-step-status (car (hitl-plan-steps plan))))
                (< (float-time) deadline))
      (sit-for 0.02))))

(ert-deftest magit-dash-chain-test-interactive-plan-opens-review ()
  "The interactive command opens a collecting plan whose first step builds the chain."
  (magit-dash-chain-test--with-env (root)
    (require (quote hitl-plan-ui))
    (let ((repo (magit-dash-chain-test--setup-chain root)) reviewed)
      (cl-letf (((symbol-function 'magit-dash-mcp--resolve-repo-slug) (lambda (&rest _) "o/r"))
                ((symbol-function 'message) #'ignore)
                ((symbol-function 'hitl-plan-review) (lambda (p &rest _) (setq reviewed p))))
        (let ((plan (magit-dash-chain-plan repo "1")))
          (should (eq plan reviewed))
          (should-not (hitl-plan-origin-mcp-p plan))
          (should (eq 'waiting (hitl-plan-step-status (car (hitl-plan-steps plan)))))
          (magit-dash-chain-test--settle plan)
          (should (equal '(done pending pending)
                         (seq-map #'hitl-plan-step-status (hitl-plan-steps plan))))
          (should (string-match-p "feat/a" (plist-get (magit-dash-chain--meta plan) :tree)))
          (should (file-exists-p (magit-dash-chain-record-file plan))))
        ;; invalid chain: the collect step fails with the problems, nothing is appended
        (setq magit-dash-chain-test--prs (list (magit-dash-chain-test--pr 1 "feat/zzz" "main")))
        (let ((plan (magit-dash-chain-plan repo "1")))
          (magit-dash-chain-test--settle plan)
          (should (equal '(failed) (seq-map #'hitl-plan-step-status (hitl-plan-steps plan))))
          (should (string-match-p "Chain is invalid"
                                  (hitl-plan-step-message (car (hitl-plan-steps plan))))))))))

(ert-deftest magit-dash-chain/validate-ignores-plain-directory-and-uses-real-worktree ()
  "Chain validation ignores plain dirs/unrelated worktrees and uses real branch worktree."
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--setup-chain root))
           (plain (expand-file-name ".wt/feat-a" repo))
           (unrelated (expand-file-name ".wt/pr-1" repo)))
      (make-directory plain t)
      (magit-dash-chain-test--git repo "worktree" "add" "-q" "-b" "unrelated" unrelated)
      (let* ((chain (magit-dash-chain-validate
                     (magit-dash-chain-discover repo 1 nil magit-dash-chain-test--prs)))
             (node-a (car (plist-get chain :nodes))))
        (should-not (plist-get node-a :worktree-exists)))
      (let ((real-wt (expand-file-name ".wt/real-feat-a" repo)))
        (magit-dash-chain-test--git repo "worktree" "add" "-q" real-wt "feat/a")
        (let* ((chain (magit-dash-chain-validate
                       (magit-dash-chain-discover repo 1 nil magit-dash-chain-test--prs)))
               (node-a (car (plist-get chain :nodes))))
          (should (plist-get node-a :worktree-exists))
          (should (equal (directory-file-name (file-truename real-wt))
                         (directory-file-name (file-truename (plist-get node-a :worktree))))))))))

;;;; PR state, fork PRs and the PR list

(defun magit-dash-chain-test--branches (chain)
  (mapcar (lambda (n) (plist-get n :branch)) (plist-get chain :nodes)))

(defun magit-dash-chain-test--parent-of (chain branch)
  (plist-get (seq-find (lambda (n) (equal (plist-get n :branch) branch))
                       (plist-get chain :nodes))
             :parent))

(ert-deftest magit-dash-chain/discover-skips-merged-pr-in-the-middle ()
  (let* ((prs (list (magit-dash-chain-test--pr 1 "feat/a" "main")
                    (magit-dash-chain-test--pr 2 "feat/b" "feat/a" :state "MERGED")
                    (magit-dash-chain-test--pr 3 "feat/c" "feat/b")))
         (chain (magit-dash-chain-discover "/nonexistent" 1 "main" prs)))
    (should (equal '("feat/a" "feat/c") (magit-dash-chain-test--branches chain)))
    (should (equal "feat/a" (magit-dash-chain-test--parent-of chain "feat/c")))
    (should (seq-some (lambda (n) (string-match-p "#2 feat/b: already merged" n))
                      (plist-get chain :notes)))))

(ert-deftest magit-dash-chain/discover-merged-bottom-merges-the-base ()
  (let* ((prs (list (magit-dash-chain-test--pr 1 "feat/a" "main" :state "MERGED")
                    (magit-dash-chain-test--pr 2 "feat/b" "feat/a")
                    (magit-dash-chain-test--pr 3 "feat/c" "feat/b")))
         (chain (magit-dash-chain-discover "/nonexistent" 1 nil prs))
         (targets (magit-dash-chain--targets chain nil)))
    (should (equal '("feat/b" "feat/c") (magit-dash-chain-test--branches chain)))
    (should (equal "main" (plist-get chain :base)))
    (should (null (magit-dash-chain-test--parent-of chain "feat/b")))
    (should (equal '(base "main") (list (plist-get (car targets) :source-kind)
                                        (plist-get (car targets) :source))))
    (should (equal '(branch "feat/b") (list (plist-get (cadr targets) :source-kind)
                                            (plist-get (cadr targets) :source))))
    (should (string-match-p "`-- #2 feat/b" (magit-dash-chain-render-ascii chain)))))

(ert-deftest magit-dash-chain/discover-merged-bottom-with-two-children-renders-both ()
  (let* ((prs (list (magit-dash-chain-test--pr 1 "feat/a" "main" :state "MERGED")
                    (magit-dash-chain-test--pr 2 "feat/b" "feat/a")
                    (magit-dash-chain-test--pr 3 "feat/c" "feat/a")))
         (ascii (magit-dash-chain-render-ascii
                 (magit-dash-chain-discover "/nonexistent" 1 nil prs))))
    (should (string-match-p "|-- #2 feat/b" ascii))
    (should (string-match-p "`-- #3 feat/c" ascii))))

(ert-deftest magit-dash-chain/discover-closed-pr-stops-the-plan-with-a-note ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--setup-chain root))
           (prs (list (magit-dash-chain-test--pr 1 "feat/a" "main")
                      (magit-dash-chain-test--pr 2 "feat/b" "feat/a" :state "CLOSED")
                      (magit-dash-chain-test--pr 3 "feat/c" "feat/b")))
           (chain (magit-dash-chain-discover repo 1 nil prs)))
      (should (equal '("feat/a") (magit-dash-chain-test--branches chain)))
      (should (seq-some (lambda (n) (string-match-p "Stopped at #2 feat/b: closed" n))
                        (plist-get chain :notes)))
      (let ((validated (magit-dash-chain-validate chain)))
        (should-not (plist-get validated :errors))
        (should (seq-some (lambda (w) (string-match-p "Stopped at #2" w))
                          (plist-get validated :warnings)))))))

(ert-deftest magit-dash-chain/discover-closed-sibling-leaves-the-other-branch ()
  (let* ((prs (list (magit-dash-chain-test--pr 1 "feat/a" "main")
                    (magit-dash-chain-test--pr 2 "feat/b" "feat/a" :state "CLOSED")
                    (magit-dash-chain-test--pr 3 "feat/c" "feat/a")))
         (chain (magit-dash-chain-discover "/nonexistent" 1 nil prs)))
    (should (equal '("feat/a" "feat/c") (magit-dash-chain-test--branches chain)))))

(ert-deftest magit-dash-chain/discover-prefers-the-open-pr-of-a-reused-branch ()
  (let* ((prs (list (magit-dash-chain-test--pr 1 "feat/a" "main")
                    (magit-dash-chain-test--pr 2 "feat/b" "feat/a" :state "CLOSED")
                    (magit-dash-chain-test--pr 5 "feat/b" "feat/a")))
         (chain (magit-dash-chain-discover "/nonexistent" 1 nil prs)))
    (should (equal '("feat/a" "feat/b") (magit-dash-chain-test--branches chain)))
    (should-not (plist-get chain :problems))
    (should (equal 5 (plist-get (cadr (plist-get chain :nodes)) :number)))))

(ert-deftest magit-dash-chain/discover-ignores-cross-repository-prs ()
  (let* ((prs (list (magit-dash-chain-test--pr 1 "feat/a" "main")
                    (magit-dash-chain-test--pr 2 "feat/b" "feat/a")
                    (magit-dash-chain-test--pr 9 "fork/x" "feat/a" :cross-repo t)))
         (chain (magit-dash-chain-discover "/nonexistent" 1 nil prs)))
    (should (equal '("feat/a" "feat/b") (magit-dash-chain-test--branches chain)))))

(defun magit-dash-chain-test--gh-rows (&rest rows)
  "Return a `magit-dash-gh--call-process' stub serving ROWS by --state."
  (lambda (args _dir)
    (cons 0 (json-serialize
             (vconcat (alist-get (nth (1+ (cl-position "--state" args :test #'equal)) args)
                                 rows nil nil #'equal))))))

(defun magit-dash-chain-test--row (number head base state &rest props)
  (append props (list :number number :title "t" :url "u" :state state
                      :isDraft :false :headRefName head :baseRefName base
                      :isCrossRepository :false)))

(ert-deftest magit-dash-chain/fetch-prs-reads-all-states-and-drops-forks ()
  (let ((magit-dash-chain-pr-limit 10))
    (cl-letf (((symbol-function 'magit-dash-gh--call-process)
               (magit-dash-chain-test--gh-rows
                (list "open"
                      (magit-dash-chain-test--row 1 "a" "main" "OPEN")
                      (magit-dash-chain-test--row 4 "x" "a" "OPEN" :isCrossRepository t))
                (list "merged" (magit-dash-chain-test--row 2 "b" "a" "MERGED"))
                (list "closed" (magit-dash-chain-test--row 3 "c" "b" "CLOSED")))))
      (let ((prs (magit-dash-chain--fetch-prs "o/r" "/tmp")))
        (should (equal '(1 2 3) (mapcar (lambda (p) (plist-get p :number)) prs)))
        (should (equal '("OPEN" "MERGED" "CLOSED") (mapcar (lambda (p) (plist-get p :state)) prs)))
        (should (equal '("main" "a" "b") (mapcar (lambda (p) (plist-get p :base)) prs)))
        (should-not (magit-dash-chain--fetch-prs nil "/tmp"))))))

(ert-deftest magit-dash-chain/fetch-prs-errors-when-open-list-is-truncated ()
  (let ((magit-dash-chain-pr-limit 2))
    (cl-letf (((symbol-function 'magit-dash-gh--call-process)
               (magit-dash-chain-test--gh-rows
                (list "open"
                      (magit-dash-chain-test--row 1 "a" "main" "OPEN")
                      (magit-dash-chain-test--row 2 "b" "a" "OPEN")))))
      (should-error (magit-dash-chain--fetch-prs "o/r" "/tmp") :type 'user-error))))

(ert-deftest magit-dash-chain/fetch-prs-warns-when-closed-list-is-truncated ()
  (let ((magit-dash-chain-pr-limit 2))
    (magit-dash-test-capturing-warnings warned
      (cl-letf (((symbol-function 'magit-dash-gh--call-process)
                 (magit-dash-chain-test--gh-rows
                  (list "closed"
                        (magit-dash-chain-test--row 1 "a" "main" "CLOSED")
                        (magit-dash-chain-test--row 2 "b" "a" "CLOSED")))))
        (should (= 2 (length (magit-dash-chain--fetch-prs "o/r" "/tmp"))))
        (should (string-match-p "closed PRs" (car warned)))))))

(ert-deftest magit-dash-chain/fetch-prs-reports-gh-failure ()
  (cl-letf (((symbol-function 'magit-dash-gh--call-process)
             (lambda (&rest _) (cons 1 "boom"))))
    (should-error (magit-dash-chain--fetch-prs "o/r" "/tmp") :type 'user-error)))

;;;; Preflight

(defun magit-dash-chain-test--add-worktree (repo branch)
  "Create a worktree of BRANCH beside REPO and return its path."
  (let ((path (expand-file-name (replace-regexp-in-string "/" "-" branch)
                                (expand-file-name "../wt" repo))))
    (make-directory (file-name-directory path) t)
    (magit-dash-chain-test--git repo "worktree" "add" "-q" path branch)
    path))

(ert-deftest magit-dash-chain/preflight-reports-every-problem-before-any-mutation ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--setup-chain root))
           (wt-a (magit-dash-chain-test--add-worktree repo "feat/a"))
           (wt-b (magit-dash-chain-test--add-worktree repo "feat/b"))
           (plan (magit-dash-chain-test--plan repo))
           (a (magit-dash-chain-test--git repo "rev-parse" "feat/a"))
           (b (magit-dash-chain-test--git repo "rev-parse" "feat/b")))
      ;; untracked files count; the first branch is clean
      (magit-dash-chain-test--write wt-b "scratch.txt" "x\n")
      (magit-dash-chain-test--write wt-a "scratch.txt" "x\n")
      (hitl-plan-execute plan)
      (let ((msg (hitl-plan-step-message (car (hitl-plan-steps plan)))))
        (should (eq 'failed (hitl-plan-step-status (car (hitl-plan-steps plan)))))
        (should (string-match-p "Preflight found 2 problems" msg))
        (should (string-match-p "feat/a" msg))
        (should (string-match-p "feat/b" msg)))
      (should-not (magit-dash-chain--started-p plan))
      (should (equal a (magit-dash-chain-test--git repo "rev-parse" "feat/a")))
      (should (equal b (magit-dash-chain-test--git repo "rev-parse" "feat/b")))
      ;; cleaning up lets a resume go through
      (delete-file (expand-file-name "scratch.txt" wt-a))
      (delete-file (expand-file-name "scratch.txt" wt-b))
      (magit-dash-chain-resume plan)
      (should (eq 'complete (hitl-plan-status plan))))))

(ert-deftest magit-dash-chain/preflight-reports-merge-in-progress-and-missing-branch ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--conflict-setup root))
           (wt-a (magit-dash-chain-test--add-worktree repo "feat/a"))
           (plan (magit-dash-chain-test--plan repo))
           (targets (mapcar #'hitl-plan-step-target (hitl-plan-steps plan))))
      (should-not (magit-dash-chain--preflight targets))
      (ignore-errors   ; the conflict leaves the merge in progress
        (magit-dash-chain-test--git wt-a "merge" "--no-ff" "main" "-m" "x"))
      (magit-dash-chain-test--git repo "branch" "-D" "feat/b")
      (let ((problems (magit-dash-chain--preflight targets)))
        (should (seq-some (lambda (p) (string-match-p "merge in progress" p)) problems))
        (should (seq-some (lambda (p) (string-match-p "Branch feat/b does not exist" p)) problems))))))

(ert-deftest magit-dash-chain/preflight-reports-missing-base-and-blocked-worktree-path ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--setup-chain root))
           (plan (magit-dash-chain-test--plan repo))
           (targets (mapcar #'hitl-plan-step-target (hitl-plan-steps plan))))
      (make-directory (plist-get (car targets) :worktree) t)
      (let ((problems (magit-dash-chain--preflight
                       (cons (plist-put (copy-sequence (car targets)) :source "nobase")
                             (cdr targets)))))
        (should (seq-some (lambda (p) (string-match-p "Cannot create worktree for feat/a" p))
                          problems))
        (should (seq-some (lambda (p) (string-match-p "Base branch nobase" p)) problems))))))

;;;; Stale local branches

(ert-deftest magit-dash-chain/behind-origin-branch-is-reported ()
  (magit-dash-chain-test--with-env (root)
    (let ((repo (magit-dash-chain-test--setup-chain root)))
      (magit-dash-chain-test--git repo "push" "-q" "origin" "feat/a")
      (should-not (magit-dash-chain--stale-problem repo "feat/a"))
      ;; local ahead of origin only: fine
      (magit-dash-chain-test--git repo "checkout" "-q" "feat/a")
      (magit-dash-chain-test--commit repo "a2.txt" "a2\n" "ahead")
      (magit-dash-chain-test--git repo "checkout" "-q" "main")
      (should-not (magit-dash-chain--stale-problem repo "feat/a"))
      ;; local behind origin
      (magit-dash-chain-test--git repo "push" "-q" "origin" "feat/a")
      (magit-dash-chain-test--git repo "branch" "-f" "feat/a" "feat/a~1")
      (should (string-match-p "1 commit behind origin/feat/a"
                              (magit-dash-chain--stale-problem repo "feat/a")))
      (let ((errs (plist-get (magit-dash-chain-validate
                              (magit-dash-chain-discover repo 1 nil magit-dash-chain-test--prs))
                             :errors)))
        (should (seq-some (lambda (e) (string-match-p "behind origin/feat/a" e)) errs)))
      ;; diverged
      (magit-dash-chain-test--git repo "checkout" "-q" "feat/a")
      (magit-dash-chain-test--commit repo "a3.txt" "a3\n" "diverge")
      (magit-dash-chain-test--git repo "checkout" "-q" "main")
      (should (string-match-p "diverged from origin/feat/a (1 ahead, 1 behind)"
                              (magit-dash-chain--stale-problem repo "feat/a"))))))

;;;; Resume re-derivation

(defun magit-dash-chain-test--slug-plan (repo)
  "Return a plan for the PRs in `magit-dash-chain-test--prs', with a slug."
  (let ((chain (magit-dash-chain-validate
                (plist-put (magit-dash-chain-discover repo 1 nil magit-dash-chain-test--prs)
                           :slug "o/r"))))
    (should-not (plist-get chain :errors))
    (magit-dash-chain-create-plan chain)))

(ert-deftest magit-dash-chain/resume-refuses-a-changed-chain ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--setup-chain root))
           (plan (magit-dash-chain-test--slug-plan repo)))
      ;; PR 2 gets merged meanwhile: the stored steps are stale
      (setq magit-dash-chain-test--prs
            (list (magit-dash-chain-test--pr 1 "feat/a" "main")
                  (magit-dash-chain-test--pr 2 "feat/b" "feat/a" :state "MERGED")))
      (let ((err (should-error (magit-dash-chain-resume plan) :type 'user-error)))
        (should (string-match-p "Chain changed since plan" (cadr err)))
        (should (string-match-p "planned: feat/a, feat/b; now: feat/a" (cadr err))))
      (should (equal '(pending pending) (mapcar #'hitl-plan-step-status (hitl-plan-steps plan))))
      (should-not (magit-dash-chain--started-p plan)))))

(ert-deftest magit-dash-chain/resume-of-an-unchanged-chain-continues ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--setup-chain root))
           (plan (magit-dash-chain-test--slug-plan repo)))
      (magit-dash-chain-resume plan)
      (should (eq 'complete (hitl-plan-status plan))))))

(ert-deftest magit-dash-chain/resume-check-skips-plans-without-a-slug ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--setup-chain root))
           (plan (magit-dash-chain-test--plan repo)))
      (setq magit-dash-chain-test--prs nil)
      (should-not (magit-dash-chain--check-unchanged plan)))))

;;;; Worktree lookup

(ert-deftest magit-dash-chain/worktree-lookup-skips-deleted-worktrees ()
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--setup-chain root))
           (wt (magit-dash-chain-test--add-worktree repo "feat/a")))
      (should (equal (file-truename wt)
                     (file-truename (magit-dash-worktree-for-branch repo "feat/a"))))
      (delete-directory wt t)
      (should-not (magit-dash-worktree-for-branch repo "feat/a"))
      (should (alist-get 'prunable
                         (seq-find (lambda (w) (equal (alist-get 'branch w) "feat/a"))
                                   (magit-dash-gh--git-worktrees repo)))))))

(ert-deftest magit-dash-chain/worktree-lookup-skips-missing-directory-entries ()
  (cl-letf (((symbol-function 'magit-dash-gh--git-worktrees)
             (lambda (_dir) '(((path . "/nonexistent/wt") (branch . "topic"))
                              ((path . "/tmp") (branch . "topic") (prunable . t))
                              ((path . "/tmp") (branch . "topic"))))))
    (should (equal "/tmp" (magit-dash-worktree-for-branch "/repo" "topic")))))

;;;; Opt-in post-merge push phase

(ert-deftest magit-dash-chain/push-option-orders-updates-before-pushes ()
  "With :push t (and not :land), all updates run first, then pushes at the end."
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--setup-chain root))
           (chain (magit-dash-chain-validate
                   (magit-dash-chain-discover repo 1 nil magit-dash-chain-test--prs))))
      ;; Default has no push steps
      (let ((plain (magit-dash-chain-create-plan chain)))
        (should (equal '(update update)
                       (mapcar (lambda (s) (plist-get (hitl-plan-step-target s) :kind))
                               (hitl-plan-steps plain)))))
      ;; :push t emits all updates first, then all pushes at the end
      (let* ((plan (magit-dash-chain-create-plan chain :push t))
             (steps (hitl-plan-steps plan)))
        (should (equal '(update update push push)
                       (mapcar (lambda (s) (plist-get (hitl-plan-step-target s) :kind))
                               steps)))
        (should (equal '("feat/a" "feat/b" "feat/a" "feat/b")
                       (mapcar (lambda (s) (plist-get (hitl-plan-step-target s) :branch))
                               steps)))
        ;; Child update still merges from parent branch, not base
        (should (equal '(base branch)
                       (list (plist-get (hitl-plan-step-target (nth 0 steps)) :source-kind)
                             (plist-get (hitl-plan-step-target (nth 1 steps)) :source-kind))))
        ;; Labels clearly identify push steps
        (should (string-match-p "^push #1 feat/a -> origin/feat/a$"
                                (magit-dash-chain--step-label (hitl-plan-step-target (nth 2 steps))))))
      ;; Positional and keyword forms of magit-dash-chain--targets agree
      (should (equal (mapcar (lambda (tg) (cons (plist-get tg :kind) (plist-get tg :branch)))
                             (magit-dash-chain--targets chain nil t))
                     '((update . "feat/a") (update . "feat/b")
                       (push . "feat/a") (push . "feat/b"))))
      (should (equal (mapcar (lambda (tg) (cons (plist-get tg :kind) (plist-get tg :branch)))
                             (magit-dash-chain--targets chain :push t))
                     '((update . "feat/a") (update . "feat/b")
                       (push . "feat/a") (push . "feat/b"))))
      ;; Land preserves land semantics without duplicate trailing push steps
      (should (equal '((update . "feat/a") (land . "feat/a")
                       (update . "feat/b") (land . "feat/b"))
                     (mapcar (lambda (tg) (cons (plist-get tg :kind) (plist-get tg :branch)))
                             (magit-dash-chain--targets chain t :push t)))))))

(ert-deftest magit-dash-chain/push-executes-git-push-without-gh-merge ()
  "With :push t, all merges finish first, then git push origin <branch> runs."
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--setup-chain root))
           (gh-calls nil)
           (plan (magit-dash-chain-test--plan repo :push t)))
      (cl-letf (((symbol-function 'magit-dash-gh--call-process)
                 (lambda (args _dir) (push args gh-calls) (cons 0 ""))))
        (hitl-plan-execute plan))
      (should (eq 'complete (hitl-plan-status plan)))
      (should (equal '(done done done done)
                     (mapcar #'hitl-plan-step-status (hitl-plan-steps plan))))
      (should-not gh-calls)
      ;; Origin now points to the merged tips of feat/a and feat/b
      (should (equal (magit-dash-chain-test--git repo "rev-parse" "feat/a")
                     (car (split-string (magit-dash-chain-test--git
                                         repo "ls-remote" "origin" "refs/heads/feat/a")))))
      (should (equal (magit-dash-chain-test--git repo "rev-parse" "feat/b")
                     (car (split-string (magit-dash-chain-test--git
                                         repo "ls-remote" "origin" "refs/heads/feat/b")))))
      ;; Guard remains nil after push finishes
      (should-not magit-dash-chain--allow-push))))

(ert-deftest magit-dash-chain/push-requires-mcp-approval-and-blocks-on-failed-merge ()
  "Push refuses unapproved MCP plans and refuses when any update step failed."
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--setup-chain root))
           (origin-before (magit-dash-chain-test--git repo "ls-remote" "origin"))
           (pushed nil)
           (magit-dash-chain-push-function
            (lambda (tg)
              (should magit-dash-chain--allow-push)
              (push (plist-get tg :branch) pushed))))
      ;; Unapproved MCP plan: updates run, push step fails with approval error
      (let ((plan (magit-dash-chain-test--plan repo :push t :origin 'mcp)))
        (hitl-plan-execute plan)
        (should (null pushed))
        (should (eq 'done (hitl-plan-step-status (nth 0 (hitl-plan-steps plan)))))
        (should (eq 'done (hitl-plan-step-status (nth 1 (hitl-plan-steps plan)))))
        (should (eq 'failed (hitl-plan-step-status (nth 2 (hitl-plan-steps plan)))))
        (should (string-match-p "requires user approval"
                                (hitl-plan-step-message (nth 2 (hitl-plan-steps plan))))))
      ;; Approved MCP plan pushes all branches in order
      (setq pushed nil)
      (let ((hitl-plan-agent-may-apply t)
            (plan (magit-dash-chain-test--plan repo :push t :origin 'mcp)))
        (hitl-plan-execute plan)
        (should (eq 'complete (hitl-plan-status plan)))
        (should (equal '("feat/a" "feat/b") (nreverse pushed))))
      (should (equal origin-before (magit-dash-chain-test--git repo "ls-remote" "origin")))))
  ;; Failed/blocked merge prevents push both via driver halt and direct step run
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--conflict-setup root))
           (origin-before (magit-dash-chain-test--git repo "ls-remote" "origin"))
           (pushed nil)
           (magit-dash-chain-push-function
            (lambda (tg) (push (plist-get tg :branch) pushed)))
           (plan (magit-dash-chain-test--plan repo :push t)))
      (hitl-plan-execute plan)
      (should (eq 'paused (hitl-plan-status plan)))
      (should (null pushed))
      (should (equal '(failed pending pending pending)
                     (mapcar #'hitl-plan-step-status (hitl-plan-steps plan))))
      ;; Direct invocation of a push step while merge step 1 is blocked still refuses
      (let* ((push-step (nth 2 (hitl-plan-steps plan)))
             (op (car (hitl-plan-ops plan)))
             (status (hitl-plan-run-step plan push-step op
                                         (hitl-plan-step-target push-step))))
        (should (eq 'failed status))
        (should (string-match-p "Refusing to push feat/a"
                                (hitl-plan-step-message push-step)))
        (should (null pushed)))
      (should (equal origin-before (magit-dash-chain-test--git repo "ls-remote" "origin"))))))

(ert-deftest magit-dash-chain/push-plan-collect-interactive-and-mcp ()
  "Test collect, interactive magit-dash-chain-plan, magit-dash-chain-push-plan, and MCP."
  (magit-dash-chain-test--with-env (root)
    (require 'hitl-plan-ui)
    (let ((repo (magit-dash-chain-test--setup-chain root)))
      (cl-letf (((symbol-function 'magit-dash-mcp--resolve-repo-slug) (lambda (&rest _) "o/r"))
                ((symbol-function 'message) #'ignore)
                ((symbol-function 'hitl-plan-review) #'ignore))
        ;; Collector with :push emits update then push
        (let ((res (magit-dash-chain-collect repo "1" nil nil :push t)))
          (should (equal '(update update push push)
                         (mapcar (lambda (tg) (plist-get tg :kind))
                                 (plist-get res :targets)))))
        ;; Interactive collecting plan with :push t
        (let ((plan (magit-dash-chain-plan repo "1" :push t)))
          (magit-dash-chain-test--settle plan)
          (should (equal '(done pending pending pending pending)
                         (seq-map #'hitl-plan-step-status (hitl-plan-steps plan))))
          (should (equal '(update update push push)
                         (seq-map (lambda (s) (plist-get (hitl-plan-step-target s) :kind))
                                  (cdr (hitl-plan-steps plan))))))
        ;; Interactive collection defers the push opt-in to a decision step.
        (cl-letf (((symbol-function 'read-directory-name) (lambda (&rest _) repo))
                  ((symbol-function 'read-string) (lambda (&rest _) "1"))
                  ((symbol-function 'y-or-n-p)
                   (lambda (&rest _) (ert-fail "Chain planning prompted"))))
          (let ((current-prefix-arg nil)
                (plan (call-interactively #'magit-dash-chain-plan)))
            (magit-dash-chain-test--settle plan)
            (should (equal '(update update nil push push)
                           (seq-map (lambda (s) (plist-get (hitl-plan-step-target s) :kind))
                                    (cdr (hitl-plan-steps plan)))))
            (let ((decision (nth 3 (hitl-plan-steps plan))))
              (should (eq (hitl-plan-op-name (hitl-plan-step-op decision)) 'decide))
              (should (eq (hitl-plan-decide-policy decision) 'must-stop)))))
        ;; MCP chain_plan without push -> no push steps
        (cl-letf (((symbol-function 'magit-dash-collect-run-background)
                   (lambda (fn args _feature on-done on-error)
                     (condition-case err
                         (funcall on-done (apply fn args))
                       (error (funcall on-error (error-message-string err)))))))
          (let* ((res-no-push (magit-dash-mcp-call-tool "chain_plan" (list :repo repo :root "1")))
                 (p0 (hitl-plan-get (plist-get res-no-push :plan_id) nil 'magit-dash-chain)))
            (should (equal '(update update)
                           (mapcar (lambda (s) (plist-get (hitl-plan-step-target s) :kind))
                                   (hitl-plan-steps p0))))
            ;; Post-merge magit-dash-chain-push-plan refuses before updates complete
            (should-error (magit-dash-chain-push-plan p0) :type 'user-error)
            ;; Complete the merge plan, then build a push plan
            (hitl-plan-execute p0)
            (should (eq 'complete (hitl-plan-status p0)))
            (let ((push-plan (magit-dash-chain-push-plan p0)))
              (should (equal '(push push)
                             (mapcar (lambda (s) (plist-get (hitl-plan-step-target s) :kind))
                                     (hitl-plan-steps push-plan))))
              (should (hitl-plan-origin-mcp-p push-plan))
              ;; Needs approval for MCP origin, then pushes cleanly when approved
              (let ((hitl-plan-agent-may-apply t))
                (hitl-plan-execute push-plan)
                (should (eq 'complete (hitl-plan-status push-plan)))
                (should (equal (magit-dash-chain-test--git repo "rev-parse" "feat/b")
                               (car (split-string
                                     (magit-dash-chain-test--git
                                      repo "ls-remote" "origin" "refs/heads/feat/b"))))))))
          ;; MCP chain_plan with :push t creates update...push plan
          (let* ((res-push (magit-dash-mcp-call-tool
                            "chain_plan" (list :repo repo :root "1" :push t)))
                 (p1 (hitl-plan-get (plist-get res-push :plan_id) nil 'magit-dash-chain)))
            (should (equal '(update update push push)
                           (mapcar (lambda (s) (plist-get (hitl-plan-step-target s) :kind))
                                   (hitl-plan-steps p1))))
            ;; Regenerate preserves :push t
            (should (equal '(update update push push)
                           (mapcar (lambda (tg) (plist-get tg :kind))
                                   (magit-dash-chain--regenerate p1))))))))))

(ert-deftest magit-dash-chain/structured-conflicts-and-classification ()
  "Conflict classifier maps generated, schema, and source paths properly."
  (let ((mock (magit-dash-chain-classify-conflict "src/shared/db/dbpg/mocks/querier_mock.gen.go"))
        (sqlc (magit-dash-chain-classify-conflict "src/shared/db/gen/money/models.go"))
        (querier (magit-dash-chain-classify-conflict "src/shared/db/gen/money/querier.go"))
        (schema (magit-dash-chain-classify-conflict "db/schema/db.sql"))
        (src (magit-dash-chain-classify-conflict "src/service/handler.go")))
    (should (eq (plist-get mock :class) 'generated))
    (should (equal (plist-get mock :regenerate) "mockgen"))
    (should (eq (plist-get sqlc :class) 'generated))
    (should (equal (plist-get sqlc :regenerate) "sqlc generate"))
    (should (eq (plist-get querier :class) 'generated))
    (should (eq (plist-get schema :class) 'schema))
    (should (eq (plist-get src :class) 'source))
    (should-not (plist-get src :regenerate))))

(ert-deftest magit-dash-chain/auto-resolve-generated-additive-and-refuse-non-additive ()
  "Auto-resolve merges pure both-sides additions (pr-12858 style) and refuses edits."
  (let ((dir (make-temp-file "md-autoresolve-" t)))
    (unwind-protect
        (let* ((gen-dir (expand-file-name "src/shared/db/gen/money" dir))
               (gen-file (expand-file-name "querier.go" gen-dir))
               (src-file (expand-file-name "handler.go" dir))
               (regen-called nil))
          (make-directory gen-dir t)
          ;; Pure both-sides addition in diff3 format
          (with-temp-file gen-file
            (insert "type Querier interface {\n"
                    "<<<<<<< HEAD\n"
                    "\tGetCoreJob(ctx context.Context) error\n"
                    "||||||| base\n"
                    "=======\n"
                    "\tGetConnectorVendorForOrg(ctx context.Context) error\n"
                    ">>>>>>> tycho/orjob\n"
                    "}\n"))
          (let ((res (magit-dash-chain-auto-resolve-file
                      gen-file (lambda (f) (setq regen-called f)))))
            (should (eq (plist-get res :resolved) t))
            (should (equal regen-called gen-file))
            (should (equal (plist-get res :regenerate) "sqlc generate"))
            (with-temp-buffer
              (insert-file-contents gen-file)
              (let ((s (buffer-string)))
                (should (string-match-p "GetConnectorVendorForOrg" s))
                (should (string-match-p "GetCoreJob" s))
                (should (< (string-match "GetConnectorVendorForOrg" s)
                           (string-match "GetCoreJob" s)))
                (should-not (string-match-p "<<<<<<" s)))))
          ;; Non-empty base (edit/delete) must be refused
          (let ((non-additive (concat "type Querier interface {\n"
                                      "<<<<<<< HEAD\n"
                                      "\tNewA()\n"
                                      "||||||| base\n"
                                      "\tOld()\n"
                                      "=======\n"
                                      "\tNewB()\n"
                                      ">>>>>>> other\n"
                                      "}\n")))
            (with-temp-file gen-file (insert non-additive))
            (let ((res (magit-dash-chain-auto-resolve-file gen-file)))
              (should-not (plist-get res :resolved))
              (with-temp-buffer
                (insert-file-contents gen-file)
                (should (equal (buffer-string) non-additive)))))
          ;; Non-generated file must be refused
          (with-temp-file src-file (insert "<<<<<<< HEAD\na\n||||||| base\n=======\nb\n>>>>>>> x\n"))
          (should-not (plist-get (magit-dash-chain-auto-resolve-file src-file) :resolved)))
      (delete-directory dir t))))

(ert-deftest magit-dash-chain/dry-run-reports-conflicts-without-mutation ()
  "Dry-run uses git merge-tree and leaves branches and worktrees untouched."
  (magit-dash-chain-test--with-env (root)
    (let ((repo (magit-dash-chain-test--make-repo root)))
      (magit-dash-chain-test--branch repo "feat/a" "main" "shared.txt" "from-a\n")
      (magit-dash-chain-test--branch repo "feat/b" "feat/a" "b.txt" "from-b\n")
      (magit-dash-chain-test--advance-main repo "shared.txt" "from-main\n")
      (let* ((head-before (magit-dash-chain-test--git repo "rev-parse" "feat/a"))
             (prs (list (magit-dash-chain-test--pr 1 "feat/a" "main")
                        (magit-dash-chain-test--pr 2 "feat/b" "feat/a")))
             (chain (magit-dash-chain-validate
                     (magit-dash-chain-discover repo "1" "main" prs)))
             (report (magit-dash-chain-dry-run chain)))
        (should-not (plist-get report :ok))
        (should (= 1 (length (plist-get report :conflicts))))
        (let ((entry (car (plist-get report :conflicts))))
          (should (equal (plist-get entry :branch) "feat/a"))
          (should (member "shared.txt" (plist-get entry :files))))
        (should (equal head-before
                       (magit-dash-chain-test--git repo "rev-parse" "feat/a")))))))

(ert-deftest magit-dash-chain/batch-merge-clean-three-branch-chain ()
  "A clean three-branch chain merges in a single batch-update step."
  (magit-dash-chain-test--with-env (root)
    (let ((repo (magit-dash-chain-test--make-repo root)))
      (magit-dash-chain-test--branch repo "feat/a" "main" "a.txt" "a\n")
      (magit-dash-chain-test--branch repo "feat/b" "feat/a" "b.txt" "b\n")
      (magit-dash-chain-test--branch repo "feat/c" "feat/b" "c.txt" "c\n")
      (magit-dash-chain-test--advance-main repo "main-only.txt" "m\n")
      (let* ((prs (list (magit-dash-chain-test--pr 1 "feat/a" "main")
                        (magit-dash-chain-test--pr 2 "feat/b" "feat/a")
                        (magit-dash-chain-test--pr 3 "feat/c" "feat/b")))
             (chain (magit-dash-chain-validate
                     (magit-dash-chain-discover repo "1" "main" prs)))
             (plan (magit-dash-chain-create-plan chain :batch t)))
        (should (= 1 (length (hitl-plan-steps plan))))
        (should (eq 'batch-update (plist-get (hitl-plan-step-target (car (hitl-plan-steps plan))) :kind)))
        (hitl-plan-execute plan)
        (should (eq 'complete (hitl-plan-status plan)))
        (should (magit-dash-chain--git-p repo "merge-base" "--is-ancestor" "main" "feat/c"))
        (should (equal "merged 3 branch(es)" (hitl-plan-step-note (car (hitl-plan-steps plan)))))))))

(ert-deftest magit-dash-chain/resume-json-returns-running-non-blocking ()
  "chain_resume returns status running immediately without blocking on rediscovery."
  (magit-dash-chain-test--with-env (root)
    (let* ((magit-dash-chain-run-in-background t)
           (hitl-plan-agent-may-apply t)
           (repo (magit-dash-chain-test--setup-chain root))
           (prs (list (magit-dash-chain-test--pr 1 "feat/a" "main")
                      (magit-dash-chain-test--pr 2 "feat/b" "feat/a")))
           (chain (magit-dash-chain-validate
                   (plist-put (magit-dash-chain-discover repo "1" "main" prs) :slug "o/r")))
           (plan (magit-dash-chain-create-plan chain :origin 'mcp))
           (bg-started nil))
      (cl-letf (((symbol-function 'magit-dash-collect-run-background)
                 (lambda (_fn _args _feat _on-done _on-err)
                   (setq bg-started t))))
        (let ((res (magit-dash-chain-resume-json (hitl-plan-id plan))))
          (should bg-started)
          (should (equal (plist-get res :status) "running")))))))

(ert-deftest magit-dash-chain/verify-command-pauses-plan-on-failure ()
  "A failing per-step :verify-command pauses the plan with output diagnostics."
  (magit-dash-chain-test--with-env (root)
    (let* ((repo (magit-dash-chain-test--setup-chain root))
           (prs (list (magit-dash-chain-test--pr 1 "feat/a" "main")
                      (magit-dash-chain-test--pr 2 "feat/b" "feat/a")))
           (chain (magit-dash-chain-validate
                   (magit-dash-chain-discover repo "1" "main" prs)))
           (plan (magit-dash-chain-create-plan chain))
           (first-tgt (hitl-plan-step-target (car (hitl-plan-steps plan)))))
      (setf (hitl-plan-step-target (car (hitl-plan-steps plan)))
            (plist-put (copy-sequence first-tgt)
                       :verify-command "echo build-broke && exit 1"))
      (hitl-plan-execute plan)
      (should (eq 'paused (hitl-plan-status plan)))
      (should (eq 'failed (hitl-plan-step-status (car (hitl-plan-steps plan)))))
      (should (string-match-p "build-broke"
                              (hitl-plan-step-message (car (hitl-plan-steps plan)))))
      (should (eq 'pending (hitl-plan-step-status (cadr (hitl-plan-steps plan))))))))

(ert-deftest magit-dash-chain/e2e-scratch-chain-with-conflict-and-risky-gate ()
  "E2E: 3-branch chain hits one conflict, resumes cleanly, and blocks before pushing."
  (magit-dash-chain-test--with-env (root)
    (let ((repo (magit-dash-chain-test--make-repo root))
          (pushed nil))
      (magit-dash-chain-test--branch repo "feat/a" "main" "a.txt" "from-a\n")
      (magit-dash-chain-test--branch repo "feat/b" "feat/a" "conflict.txt" "from-b\n")
      (magit-dash-chain-test--branch repo "feat/c" "feat/b" "c.txt" "from-c\n")
      (magit-dash-chain-test--advance-main repo "conflict.txt" "from-main\n")
      (let* ((prs (list (magit-dash-chain-test--pr 1 "feat/a" "main")
                        (magit-dash-chain-test--pr 2 "feat/b" "feat/a")
                        (magit-dash-chain-test--pr 3 "feat/c" "feat/b")))
             (chain (magit-dash-chain-validate
                     (magit-dash-chain-discover repo "1" "main" prs)))
             (plan (magit-dash-chain-create-plan chain :push 'decide :origin 'mcp))
             (hitl-plan-agent-may-apply t))
        (cl-letf (((symbol-function 'magit-dash-chain-exec-push)
                   (lambda (tg) (push (plist-get tg :branch) pushed) (list :outcome 'pushed))))
          (magit-dash-chain--add-push-decision plan (hitl-plan-steps plan))
          ;; Step 1 (feat/a) succeeds, step 2 (feat/b) conflicts with structured details.
          (hitl-plan-execute plan)
          (let* ((step-b (nth 1 (hitl-plan-steps plan)))
                 (res-b (magit-dash-chain--result plan (hitl-plan-step-id step-b))))
            (should (eq 'paused (hitl-plan-status plan)))
            (should (eq 'failed (hitl-plan-step-status step-b)))
            (should (eq 'blocked (plist-get res-b :status)))
            (should (stringp (plist-get res-b :merge-head)))
            (should (plist-get res-b :conflict-details))
            (should-not pushed)
            ;; Resolve conflict in feat/b worktree and resume.
            (let ((wt-b (plist-get res-b :worktree-path)))
              (magit-dash-chain-test--write wt-b "conflict.txt" "from-main\nfrom-b\n")
              (magit-dash-chain-test--git wt-b "add" "conflict.txt"))
            (magit-dash-chain-resume plan)
            ;; All merges finish, then push decision MUST block before any push.
            (should (eq 'paused (hitl-plan-status plan)))
            (should-not pushed)
            (let ((decision (seq-find (lambda (s)
                                        (eq (hitl-plan-op-name (hitl-plan-step-op s)) 'decide))
                                      (hitl-plan-steps plan))))
              (should (eq 'waiting (hitl-plan-step-status decision)))
              ;; Only after explicit human answer does pushing proceed.
              (hitl-plan-resolve-step plan (hitl-plan-step-id decision) t "alice")
              (hitl-plan-execute plan)
              (should (eq 'complete (hitl-plan-status plan)))
              (should (= 3 (length pushed))))))))))

(provide 'test-magit-dash-chain)
;;; test-magit-dash-chain.el ends here
