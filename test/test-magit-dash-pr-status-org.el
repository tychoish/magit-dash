;;; test-magit-dash-pr-status-org.el --- ERT tests for magit-dash-pr-status-org -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:

;; ERT test suite for `magit-dash-pr-status-org'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'org)
(require 'magit-dash-pr)
(require 'magit-dash-pr-status)
(require 'magit-dash)
(require 'magit-dash-pr-status-org)

(defconst md-test/fixture
  "#+title: Open PR status (@me)
#+filetags: :agent:prs:

* Summary
Last refreshed: [2026-11-06 Fri 12:00]

| PR | Repo | Branch | Approvals | CI failing | Unresolved | Bucket |
|-
| 1 | casaphq/go-monorepo | b1 | 1 | 0 | 0 | ready |
| 2 | casaphq/go-monorepo | b2 | 0 | 0 | 1 | threads |

* Tasks
** TODO 1: 1: ready
:PROPERTIES:
:REPO: casaphq/go-monorepo
:PR: 1
:STEP: ready
:LAST_SEEN: [2026-11-06 Fri 12:00]
:BRANCH: b1
:URL: https://github.com/casaphq/go-monorepo/pull/1
:END:
- PR one
*** TODO merge
:PROPERTIES:
:ACTION: merge
:END:

** TODO 2: 2: respond to 1 open review thread
:PROPERTIES:
:REPO: casaphq/go-monorepo
:PR: 2
:STEP: threads
:LAST_SEEN: [2026-11-06 Fri 12:00]
:BRANCH: b2
:URL: https://github.com/casaphq/go-monorepo/pull/2
:END:
- PR two
*** TODO respond to 1 open review thread
:PROPERTIES:
:ACTION: threads
:END:
")

(defun md-test/pr (n &rest kvs)
  "Build a mock PR plist for PR number N with KVS overrides."
  (let ((base (list :number n
                    :repo "casaphq/go-monorepo"
                    :branch (format "b%d" n)
                    :url (format "https://github.com/casaphq/go-monorepo/pull/%d" n)
                    :title (format "PR %d" n)
                    :bucket 'ready
                    :approvals 1
                    :threads-open 0
                    :tracking (list :last-seen "[2026-11-18 Wed 10:00]"
                                    :action-summary (format "%d: ready" n)))))
    (while kvs
      (setq base (plist-put base (pop kvs) (pop kvs))))
    base))

(defmacro md-test/with-file (sym initial &rest body)
  "Create temp file SYM holding INITIAL, execute BODY, and delete file."
  (declare (indent 2))
  `(let ((,sym (make-temp-file "md-test-pr-status-" nil ".org")))
     (unwind-protect
         (progn
           (when ,initial
             (with-temp-file ,sym (insert ,initial)))
           ,@body)
       (when (file-exists-p ,sym) (delete-file ,sym)))))

(defun md-test/slurp (f)
  "Read contents of file F."
  (with-temp-buffer
    (insert-file-contents f)
    (buffer-string)))

(ert-deftest md-test/sync-file-skeleton-created ()
  (md-test/with-file f nil
    (magit-dash-pr-status-sync-file (list (md-test/pr 1)) f)
    (let ((content (md-test/slurp f)))
      (should (string-match-p "^#\\+title: Open PR status" content))
      (should (string-match-p "^#\\+category: " content))
      (should (string-match-p "^\\* Summary" content))
      (should (string-match-p "^\\* TODO \\[0/1\\] Open PRs: .+:GROUP:" content))
      (should (string-match-p
               "^\\*\\* TODO \\[0/1\\] \\[\\[https://github\\.com/casaphq/go-monorepo/pull/1\\]\\[casaphq/go-monorepo#1\\]\\] PR 1 (ready to merge) +:ready:"
               content)))))

(ert-deftest md-test/summary-table ()
  (md-test/with-file f nil
    (let ((prs (list (md-test/pr 1) (md-test/pr 2 :bucket 'threads :threads-open 1 :approvals 0))))
      (magit-dash-pr-status-sync-file prs f)
      (let ((content (md-test/slurp f)))
        (should (string-match-p "| PR +| Repo +| Branch +| Approvals +| CI failing +| Unresolved +| Bucket" content))
        (should (string-match-p "| +1 | casaphq/go-monorepo | b1 +| +1 | +0 | +0 | ready" content))
        (should (string-match-p "| +2 | casaphq/go-monorepo | b2 +| +0 | +0 | +1 | threads" content))))))

(ert-deftest md-test/step-change-updates-heading ()
  (md-test/with-file f md-test/fixture
    (let ((pr (md-test/pr 1 :bucket 'fix-ci
                          :failing '(("ci/build" . "url"))
                          :tracking (list :last-seen "[2026-11-18 Wed 10:05]"
                                          :action-summary "1: fix failing tests: ci/build"
                                          :failing-checks '("ci/build")))))
      (magit-dash-pr-status-sync-file (list pr) f)
      (let ((content (md-test/slurp f)))
        (should (string-match-p
                 "^\\*\\* TODO \\[[0-9]+/[0-9]+\\] \\[\\[https://github\\.com/casaphq/go-monorepo/pull/1\\]\\[casaphq/go-monorepo#1\\]\\] PR 1 (fix 1 task) +:fix_ci:EPIC:"
                 content))
        (should (string-match-p "^- \\[ \\] fix 1 failing CI check" content))
        (should (string-match-p "^\\*\\*\\* TODO \\[\\[url\\]\\[ci/build\\]\\]" content))
        (should (string-match-p ":STEP: +fix-ci" content))))))

(ert-deftest md-test/closed-pr-done ()
  (md-test/with-file f md-test/fixture
    (let ((magit-dash-pr-status-max-prs 50))
      ;; PR 2 is omitted; should be marked DONE with CLOSED planning info.
      (magit-dash-pr-status-sync-file (list (md-test/pr 1)) f)
      (let ((content (md-test/slurp f)))
        (should (string-match-p "^\\*\\* TODO .*casaphq/go-monorepo#1\\]" content))
        (should (string-match-p "^\\*\\* DONE 2:" content))
        (should (string-match-p "CLOSED: \\[" content))))))

(ert-deftest md-test/truncated-list-does-not-close ()
  (md-test/with-file f md-test/fixture
    (let ((magit-dash-pr-status-max-prs 1))
      ;; Since length(prs) >= max-prs (1 >= 1), close-allowed-p is false!
      (magit-dash-pr-status-sync-file (list (md-test/pr 1)) f)
      (let ((content (md-test/slurp f)))
        (should (string-match-p "^\\*\\* TODO 2:" content))))))

(ert-deftest md-test/done-task-reopens-when-pr-present ()
  (md-test/with-file f md-test/fixture
    (let ((magit-dash-pr-status-max-prs 50))
      ;; First close PR 2
      (magit-dash-pr-status-sync-file (list (md-test/pr 1)) f)
      (should (string-match-p "^\\*\\* DONE 2:" (md-test/slurp f)))
      ;; Now reopen PR 2
      (magit-dash-pr-status-sync-file (list (md-test/pr 1) (md-test/pr 2)) f)
      (should (string-match-p "^\\*\\* TODO .*casaphq/go-monorepo#2\\]" (md-test/slurp f))))))

(ert-deftest md-test/sync-pure-elisp-synchronous ()
  (md-test/with-file f nil
    (let ((magit-dash-pr-status-file f)
          (magit-dash-pr-status-org--fingerprint nil)
          (magit-dash-pr-status-org--last-count 0))
      (cl-letf (((symbol-function 'magit-dash-pr-status-collect-all)
                 (lambda (&rest _) (list (md-test/pr 1)))))
        (magit-dash-pr-status-sync t f)
        (should (string-match-p "^\\*\\* TODO .*casaphq/go-monorepo#1\\]" (md-test/slurp f)))
        (should magit-dash-pr-status-org--fingerprint)
        (should (= magit-dash-pr-status-org--last-count 1))))))

(ert-deftest md-test/sync-pure-elisp-asynchronous ()
  (md-test/with-file f nil
    (let ((magit-dash-pr-status-file f)
          (magit-dash-pr-status-org--fingerprint nil)
          (magit-dash-pr-status-org--last-count 0)
          (done nil))
      (cl-letf (((symbol-function 'magit-dash-pr-status-collect-all-async)
                 (lambda (on-success _on-err &rest _)
                   (funcall on-success (list (md-test/pr 1))))))
        (magit-dash-pr-status-sync 'async f (lambda (_file _status) (setq done t)))
        (should done)
        (should (string-match-p "^\\*\\* TODO .*casaphq/go-monorepo#1\\]" (md-test/slurp f)))))))

(ert-deftest md-test/sync-fingerprint-unchanged-skips ()
  (md-test/with-file f nil
    (let ((magit-dash-pr-status-file f)
          (magit-dash-pr-status-org--fingerprint nil)
          (magit-dash-pr-status-org--last-count 0))
      (cl-letf (((symbol-function 'magit-dash-pr-status-collect-all)
                 (lambda (&rest _) (list (md-test/pr 1)))))
        (magit-dash-pr-status-sync t f)
        (let ((before (md-test/slurp f)))
          (magit-dash-pr-status-sync t f
                                     (lambda (_file status)
                                       (should (eq status 'unchanged))))
          (should (equal before (md-test/slurp f))))))))

(ert-deftest md-test/empty-after-nonempty-skips ()
  (md-test/with-file f nil
    (let ((magit-dash-pr-status-file f)
          (magit-dash-pr-status-org--fingerprint nil)
          (magit-dash-pr-status-org--last-count 0))
      (cl-letf (((symbol-function 'magit-dash-pr-status-collect-all)
                 (lambda (&rest _) (list (md-test/pr 1)))))
        (magit-dash-pr-status-sync t f)
        (let ((before (md-test/slurp f)))
          ;; PR collection returns empty list:
          (cl-letf (((symbol-function 'magit-dash-pr-status-collect-all)
                     (lambda (&rest _) nil)))
            (magit-dash-pr-status-sync t f
                                       (lambda (_file status)
                                         (should (eq status 'empty-after-nonempty))))
            (should (equal before (md-test/slurp f)))))))))

(defmacro md-test/with-routing (bindings &rest body)
  "Run BODY with temp files for BINDINGS (symbols), clean fingerprint state."
  (declare (indent 1))
  `(let ,(append (list '(cache-root (make-temp-file "md-test-cache-" t)))
                 (mapcar (lambda (b) `(,b (make-temp-file "md-test-route-" nil ".org")))
                         bindings))
     (unwind-protect
         (let ((magit-dash-pr-status-org--fingerprint nil)
               (magit-dash-pr-status-org--last-count 0)
               (magit-dash-pr-status-org--file-fingerprints
                (make-hash-table :test #'equal))
               (magit-dash-pr-status-max-prs 50))
           (dolist (f (list ,@bindings)) (delete-file f))
           (cl-letf (((symbol-function 'sprite-state-path)
                      (lambda (name) (expand-file-name name cache-root))))
             ,@body))
       (when (file-directory-p cache-root) (delete-directory cache-root t))
       (dolist (f (list ,@bindings))
         (when (file-exists-p f) (delete-file f))))))

(defun md-test/repo-pr (repo n &rest kvs)
  "Mock PR N in REPO with KVS overrides."
  (apply #'md-test/pr n :repo repo kvs))

(ert-deftest md-test/file-for-repo-uses-override-or-global ()
  (let ((magit-dash-pr-status-file "/tmp/global.org")
        (magit-dash-pr-status-repo-files '(("a/one" . "/tmp/one.org"))))
    (should (equal (magit-dash-pr-status-file-for "a/one") "/tmp/one.org"))
    (should (equal (magit-dash-pr-status-file-for "a/two") "/tmp/global.org"))
    (should (equal (magit-dash-pr-status-file-for nil) "/tmp/global.org"))))

(ert-deftest md-test/sync-routes-prs-to-per-repo-files ()
  (md-test/with-routing (global one)
    (let ((magit-dash-pr-status-file global)
          (magit-dash-pr-status-repo-files `(("a/one" . ,one))))
      (cl-letf (((symbol-function 'magit-dash-pr-status-collect-all)
                 (lambda (&rest _)
                   (list (md-test/repo-pr "a/one" 1) (md-test/repo-pr "b/two" 2)))))
        (magit-dash-pr-status-sync t)
        (let ((g (md-test/slurp global)) (o (md-test/slurp one)))
          (should (string-match-p "^:REPO: b/two" g))
          (should-not (string-match-p "^:REPO: a/one" g))
          (should (string-match-p "^:REPO: a/one" o))
          (should-not (string-match-p "^:REPO: b/two" o)))))))

(ert-deftest md-test/emptied-repo-file-closes-its-tasks ()
  (md-test/with-routing (global one)
    (let ((magit-dash-pr-status-file global)
          (magit-dash-pr-status-repo-files `(("a/one" . ,one)))
          (prs (list (md-test/repo-pr "a/one" 1) (md-test/repo-pr "b/two" 2))))
      (cl-letf (((symbol-function 'magit-dash-pr-status-collect-all)
                 (lambda (&rest _) prs)))
        (magit-dash-pr-status-sync t)
        (setq prs (list (md-test/repo-pr "b/two" 2)))
        (magit-dash-pr-status-sync t)
        (let ((one-content (md-test/slurp one)))
          (should (string-match-p "^\\* DONE \\[1/1\\] a/one: all clear +:GROUP:" one-content))
          (should (string-match-p "^\\*\\* DONE \\[1/1\\] .*\\[#1\\]\\]" one-content)))
        (should (string-match-p "^\\*\\* TODO .*\\[b/two#2\\]\\]" (md-test/slurp global)))))))

(ert-deftest md-test/unchanged-repo-file-is-left-untouched ()
  (md-test/with-routing (global one)
    (let ((magit-dash-pr-status-file global)
          (magit-dash-pr-status-repo-files `(("a/one" . ,one)))
          (prs (list (md-test/repo-pr "a/one" 1) (md-test/repo-pr "b/two" 2))))
      (cl-letf (((symbol-function 'magit-dash-pr-status-collect-all)
                 (lambda (&rest _) prs)))
        (magit-dash-pr-status-sync t)
        (let ((before (md-test/slurp one)))
          (setq prs (list (md-test/repo-pr "a/one" 1)
                          (md-test/repo-pr "b/two" 2 :bucket 'threads)))
          (magit-dash-pr-status-sync t)
          (should (equal before (md-test/slurp one)))
          (should (string-match-p ":STEP: +threads" (md-test/slurp global))))))))

(ert-deftest md-test/scoped-sync-touches-only-scoped-files ()
  (md-test/with-routing (global one)
    (let ((magit-dash-pr-status-file global)
          (magit-dash-pr-status-repo-files `(("a/one" . ,one))))
      (cl-letf (((symbol-function 'magit-dash-pr-status-collect-all)
                 (lambda (&rest _)
                   (list (md-test/repo-pr "a/one" 1) (md-test/repo-pr "b/two" 2)))))
        (magit-dash-pr-status-sync t nil nil '("a/one"))
        (should (file-exists-p one))
        (should-not (file-exists-p global))))))

(ert-deftest md-test/scoped-sync-keeps-shared-file-whole ()
  "A scope reaching a shared file still syncs every PR routed to it."
  (md-test/with-routing (global)
    (let ((magit-dash-pr-status-file global)
          (magit-dash-pr-status-repo-files nil))
      (cl-letf (((symbol-function 'magit-dash-pr-status-collect-all)
                 (lambda (&rest _)
                   (list (md-test/repo-pr "a/one" 1) (md-test/repo-pr "b/two" 2)))))
        (magit-dash-pr-status-sync t nil nil '("a/one"))
        (let ((g (md-test/slurp global)))
          (should (string-match-p "^:REPO: a/one" g))
          (should (string-match-p "^:REPO: b/two" g)))))))

(ert-deftest md-test/explicit-file-overrides-routing ()
  (md-test/with-routing (global one explicit)
    (let ((magit-dash-pr-status-file global)
          (magit-dash-pr-status-repo-files `(("a/one" . ,one))))
      (cl-letf (((symbol-function 'magit-dash-pr-status-collect-all)
                 (lambda (&rest _) (list (md-test/repo-pr "a/one" 1)))))
        (magit-dash-pr-status-sync t explicit)
        (should (file-exists-p explicit))
        (should-not (file-exists-p one))
        (should-not (file-exists-p global))))))

(ert-deftest md-test/entry-slugs-are-distinct-and-non-nil ()
  (should (equal (magit-dash-pr-status--entry-slugs
                  '((:repo "a/one" :number 1) (:repo "a/one" :number 2)
                    (:repo "b/two" :number 3) (:number 4)))
                 '("a/one" "b/two"))))

(ert-deftest md-test/repo-slug-reads-registry-before-git ()
  (let ((repo (magit-dash-repo--make :name "x" :path "/nonexistent" :repo "a/one")))
    (cl-letf (((symbol-function 'magit-dash-gh--repo-info)
               (lambda (&rest _) (error "must not shell out"))))
      (should (equal (magit-dash-pr-status-repo-slug repo) "a/one")))))

(ert-deftest md-test/repo-slug-falls-back-to-git-remote ()
  (let ((repo (magit-dash-repo--make :name "x" :path "/tmp")))
    (cl-letf (((symbol-function 'magit-dash-gh--repo-info)
               (lambda (&rest _) (list :owner "b" :repo "two"))))
      (should (equal (magit-dash-pr-status-repo-slug repo) "b/two")))))

(ert-deftest md-test/sync-here-passes-scope ()
  (let (got)
    (cl-letf (((symbol-function 'magit-dash-pr-status--context-slugs)
               (lambda (&optional only-point) (list "a/one" (and only-point "pt"))))
              ((symbol-function 'magit-dash-pr-status-sync)
               (lambda (&rest args) (setq got args))))
      (magit-dash-pr-status-sync-here)
      (should (equal got '(nil nil nil ("a/one" nil))))
      (magit-dash-pr-status-sync-here t)
      (should (equal (nth 3 got) '("a/one" "pt"))))))

(ert-deftest md-test/sync-here-without-scope-errors ()
  (cl-letf (((symbol-function 'magit-dash-pr-status--context-slugs)
             (lambda (&rest _) nil)))
    (should-error (magit-dash-pr-status-sync-here) :type 'user-error)))

(ert-deftest md-test/visit-file-uses-routed-file ()
  (let ((magit-dash-pr-status-file "/tmp/global.org")
        (magit-dash-pr-status-repo-files '(("a/one" . "/tmp/one.org")))
        opened)
    (cl-letf (((symbol-function 'find-file) (lambda (f &rest _) (setq opened f))))
      (magit-dash-pr-status-visit-file "a/one")
      (should (equal opened "/tmp/one.org"))
      (magit-dash-pr-status-visit-file nil)
      (should (equal opened "/tmp/global.org")))))

(ert-deftest md-test/o-prefix-bound-in-repos-and-pr-dashboard ()
  (dolist (map (list magit-dash-mode-map magit-dash-pr-dashboard-mode-map))
    (should (eq (lookup-key map (kbd "o s")) #'magit-dash-pr-status-sync-here))
    (should (eq (lookup-key map (kbd "o o")) #'magit-dash-pr-status-sync))
    (should (eq (lookup-key map (kbd "o f")) #'magit-dash-pr-status-visit-file))
    (should (eq (lookup-key map (kbd "o t")) #'magit-dash-pr-status-start-timer))
    (should (eq (lookup-key map (kbd "o x")) #'magit-dash-pr-status-stop-timer)))
  (should (eq (lookup-key magit-dash-mode-map (kbd "m o")) #'magit-dash-open-repo)))

(ert-deftest md-test/transient-menus-expose-pr-status-org ()
  "Every PR/GitHub/dashboard transient menu exposes the Org PR status commands."
  (require 'magit-dash-status)
  (require 'magit-dash-actionable)
  (dolist (menu '(magit-dash-menu
                  magit-dash-pr-dashboard-menu
                  magit-dash-pr-views-menu
                  magit-dash-status-pr-menu
                  magit-dash-dispatch
                  magit-dash-gh-menu
                  magit-dash-actionable-menu))
    (let ((flat (format "%S" (get menu 'transient--layout))))
      (should (string-match-p "magit-dash-pr-status-sync\\b" flat))
      (should (string-match-p "magit-dash-pr-status-visit-file\\b" flat))))
  (let ((views-flat (format "%S" (get 'magit-dash-pr-views-menu 'transient--layout))))
    (should (string-match-p "magit-dash-pr-status-sync-here\\b" views-flat))
    (should (string-match-p "magit-dash-pr-status-start-timer\\b" views-flat))
    (should (string-match-p "magit-dash-pr-status-stop-timer\\b" views-flat))))

(ert-deftest md-test/failure-warning-escalation ()
  (md-test/with-file f nil
    (let ((magit-dash-pr-status-file f)
          (magit-dash-pr-status-org--failures 0))
      (magit-dash-test-capturing-warnings warnings
       (cl-letf (((symbol-function 'magit-dash-pr-status-collect-all)
                 (lambda (&rest _) (error "504 Gateway Timeout"))))
        (magit-dash-pr-status-sync t f)
        (should (= magit-dash-pr-status-org--failures 1))
        (should-not warnings)
        (magit-dash-pr-status-sync t f)
        (should (= magit-dash-pr-status-org--failures 2))
        (should-not warnings)
        (magit-dash-pr-status-sync t f)
        (should (= magit-dash-pr-status-org--failures 3))
        (should warnings)
        (should (string-match-p "3 consecutive collection failures" (car warnings))))))))

(ert-deftest md-test/timer-toggle ()
  (let ((magit-dash-pr-status-org--timer nil))
    (unwind-protect
        (progn
          (should-not (magit-dash-pr-status-timer-running-p))
          (magit-dash-pr-status-toggle-timer)
          (should (magit-dash-pr-status-timer-running-p))
          (magit-dash-pr-status-toggle-timer)
          (should-not (magit-dash-pr-status-timer-running-p)))
      (magit-dash-pr-status-stop-timer))))

(ert-deftest md-test/timer-lifecycle ()
  (let ((magit-dash-pr-status-org--timer nil)
        (magit-dash-pr-status-timer-interval 120))
    (unwind-protect
        (progn
          (magit-dash-pr-status-start-timer)
          (should (timerp magit-dash-pr-status-org--timer))
          (should (= (timer--repeat-delay magit-dash-pr-status-org--timer) 120))
          ;; Calling start again restarts cleanly without leak:
          (magit-dash-pr-status-start-timer 60)
          (should (= (timer--repeat-delay magit-dash-pr-status-org--timer) 60))
          (magit-dash-pr-status-stop-timer)
          (should-not magit-dash-pr-status-org--timer)
          ;; Stop is idempotent:
          (magit-dash-pr-status-stop-timer)
          (should-not magit-dash-pr-status-org--timer))
      (when (timerp magit-dash-pr-status-org--timer)
        (cancel-timer magit-dash-pr-status-org--timer)))))

(defun md-test/dash-entry (repo num &rest kvs)
  "Build a PR dashboard entry for REPO and NUM with raw PR field overrides KVS."
  (let ((pr (list (cons 'number num)
                  (cons 'title (format "PR %s#%d" repo num))
                  (cons 'url (format "https://github.com/%s/pull/%d" repo num))
                  (cons 'state "OPEN")
                  (cons 'isDraft nil)
                  (cons 'headRefName (format "b%d" num))
                  (cons 'baseRefName "main")
                  (cons 'mergeStateStatus "CLEAN")
                  (cons 'author '((login . "alice"))))))
    (while kvs
      (let ((k (pop kvs)) (v (pop kvs)))
        (setf (alist-get k pr) v)))
    (magit-dash-pr-dashboard--build-entry pr repo)))

(ert-deftest md-test/default-file-is-ghprs ()
  (should (string-suffix-p "/ghprs.org" magit-dash-pr-status-file)))

(ert-deftest md-test/sync-from-dashboard-syncs-only-visible-entries ()
  (md-test/with-routing (global)
    (let ((magit-dash-pr-status-file global)
          (magit-dash-pr-status-repo-files nil)
          (magit-dash-pr-status-org--syncing nil))
      (with-temp-buffer
        (magit-dash-pr-dashboard-mode)
        (let ((e1 (md-test/dash-entry "a/one" 1))
              (e2 (md-test/dash-entry "b/two" 2)))
          (setq magit-dash-pr-dashboard--all-entries (list e1 e2)
                tabulated-list-entries (list e1))
          (magit-dash-pr-dashboard--set-status "a/one" 1 '(:bucket ready :approvals 1 :required 1))
          (cl-letf (((symbol-function 'magit-dash-pr-status-collect-all)
                     (lambda (&rest _) (error "must not collect all")))
                    ((symbol-function 'magit-dash-pr-status-collect-all-async)
                     (lambda (&rest _) (error "must not collect all async")))
                    ((symbol-function 'magit-dash-pr--read-scope)
                     (lambda (&rest _) (error "must not prompt in dashboard"))))
            (call-interactively #'magit-dash-pr-status-sync))
          (let ((content (md-test/slurp global)))
            (should (string-match-p "^:REPO: a/one" content))
            (should-not (string-match-p "^:REPO: b/two" content))))))))

(ert-deftest md-test/sync-from-dashboard-preserves-out-of-scope-tasks ()
  (md-test/with-routing (global)
    (let ((magit-dash-pr-status-file global)
          (magit-dash-pr-status-repo-files nil)
          (magit-dash-pr-status-org--syncing nil))
      (magit-dash-pr-status-sync-file
       (list (md-test/repo-pr "a/one" 1) (md-test/repo-pr "b/two" 2)) global t)
      (with-temp-buffer
        (magit-dash-pr-dashboard-mode)
        (let ((e1 (md-test/dash-entry "a/one" 1)))
          (setq magit-dash-pr-dashboard--filters '(:state "open" :author "@me")
                magit-dash-pr-dashboard--all-entries (list e1 (md-test/dash-entry "b/two" 2))
                tabulated-list-entries (list e1))
          (dashux-add-clause '(repo + "a/one"))
          (magit-dash-pr-dashboard--set-status
           "a/one" 1 '(:bucket threads :threads-open 2 :approvals 1 :required 1))
          (call-interactively #'magit-dash-pr-status-sync)
          (let ((content (md-test/slurp global)))
            (should (string-match-p "^\\*\\* TODO .*a/one#1\\].*:threads:" content))
            (should (string-match-p "^\\*\\* TODO .*b/two#2\\]" content))
            (should (string-match-p "| +1 | a/one" content))
            (should (string-match-p "| +2 | b/two" content))))))))

(ert-deftest md-test/sync-from-dashboard-unfiltered-repo-closes-vanished ()
  (md-test/with-routing (global)
    (let ((magit-dash-pr-status-file global)
          (magit-dash-pr-status-repo-files nil)
          (magit-dash-pr-status-org--syncing nil))
      (magit-dash-pr-status-sync-file
       (list (md-test/repo-pr "a/one" 1)
             (md-test/repo-pr "a/one" 9)
             (md-test/repo-pr "b/two" 2))
       global t)
      (with-temp-buffer
        (magit-dash-pr-dashboard-mode)
        (let ((e1 (md-test/dash-entry "a/one" 1)))
          (setq magit-dash-pr-dashboard--filters '(:state "open" :repo "a/one")
                magit-dash-pr-dashboard--all-entries (list e1)
                tabulated-list-entries (list e1))
          (magit-dash-pr-dashboard--set-status "a/one" 1 '(:bucket ready :approvals 1 :required 1))
          (call-interactively #'magit-dash-pr-status-sync)
          (let ((content (md-test/slurp global)))
            (should (string-match-p "^\\*\\* TODO .*a/one#1\\]" content))
            (should (string-match-p "^\\*\\* DONE .*a/one#9\\]" content))
            (should (string-match-p "^\\*\\* TODO .*b/two#2\\]" content))
            (should-not (string-match-p "| +9 | a/one" content))
            (should (string-match-p "| +2 | b/two" content))))))))

(ert-deftest md-test/sync-from-dashboard-fetches-missing-statuses ()
  (md-test/with-routing (global)
    (let ((magit-dash-pr-status-file global)
          (magit-dash-pr-status-repo-files nil)
          (magit-dash-pr-status-org--syncing nil)
          (noninteractive nil)
          (fetched nil))
      (with-temp-buffer
        (magit-dash-pr-dashboard-mode)
        (let ((e1 (md-test/dash-entry "a/one" 1)))
          (setq magit-dash-pr-dashboard--all-entries (list e1)
                tabulated-list-entries (list e1))
          (cl-letf (((symbol-function 'magit-dash-pr-status-fetch-one)
                     (lambda (repo num _dir on-ok _on-err)
                       (push (cons repo num) fetched)
                       (funcall on-ok '(:bucket threads :threads-open 3 :approvals 0 :required 1)))))
            (call-interactively #'magit-dash-pr-status-sync))
          (should (equal fetched '(("a/one" . 1))))
          (should (eq 'threads (plist-get (magit-dash-pr-dashboard--status "a/one" 1) :bucket)))
          (should (string-match-p ":STEP: +threads" (md-test/slurp global))))))))

(ert-deftest md-test/sync-here-in-dashboard-respects-marks-and-point ()
  (md-test/with-routing (global)
    (let ((magit-dash-pr-status-file global)
          (magit-dash-pr-status-repo-files nil)
          (magit-dash-pr-status-org--syncing nil))
      (with-temp-buffer
        (magit-dash-pr-dashboard-mode)
        (let ((e1 (md-test/dash-entry "a/one" 1))
              (e2 (md-test/dash-entry "b/two" 2)))
          (setq magit-dash-pr-dashboard--all-entries (list e1 e2)
                tabulated-list-entries (list e1 e2))
          (magit-dash-pr-dashboard--set-status "a/one" 1 '(:bucket ready :approvals 1 :required 1))
          (magit-dash-pr-dashboard--set-status "b/two" 2 '(:bucket ready :approvals 1 :required 1))
          (tabulated-list-print t)
          (goto-char (point-min))
          (magit-dash-pr-dashboard-mark)
          (magit-dash-pr-status-sync-here)
          (let ((content (md-test/slurp global)))
            (should (string-match-p "^:REPO: a/one" content))
            (should-not (string-match-p "^:REPO: b/two" content)))
          (magit-dash-pr-dashboard-unmark-all)
          (goto-char (point-min))
          (forward-line 1)
          (magit-dash-pr-status-sync-here t)
          (let ((content (md-test/slurp global)))
            (should (string-match-p "^\\*\\* TODO .*a/one#1\\]" content))
            (should (string-match-p "^\\*\\* TODO .*b/two#2\\]" content))))))))

(ert-deftest md-test/sync-interactive-outside-dashboard-prompts-scope ()
  (md-test/with-routing (global)
    (let ((magit-dash-pr-status-file global)
          (magit-dash-pr-status-repo-files nil)
          (magit-dash-pr-status-org--syncing nil)
          (noninteractive nil)
          (prompted nil)
          (got-scope nil))
      (with-temp-buffer
        (cl-letf (((symbol-function 'magit-dash-pr--read-scope)
                   (lambda (&rest _) (setq prompted t) '(:type repo :value "a/one")))
                  ((symbol-function 'magit-dash-pr-status-collect-scope-async)
                   (lambda (scope on-ok &rest _)
                     (setq got-scope scope)
                     (funcall on-ok (list (md-test/repo-pr "a/one" 1)))))
                  ((symbol-function 'magit-dash-pr-status-collect-all-async)
                   (lambda (&rest _) (error "must use scoped collector"))))
          (call-interactively #'magit-dash-pr-status-sync)))
      (should prompted)
      (should (equal got-scope '(:type repo :value "a/one")))
      (should (string-match-p "^:REPO: a/one" (md-test/slurp global))))))

(ert-deftest md-test/closed-pr-in-view-closes-task ()
  (md-test/with-routing (global)
    (let ((magit-dash-pr-status-file global)
          (magit-dash-pr-status-repo-files nil))
      (magit-dash-pr-status-sync-file (list (md-test/repo-pr "a/one" 1)) global t)
      (magit-dash-pr-status-sync-file
       (list (md-test/repo-pr "a/one" 1 :state "MERGED")
             (md-test/repo-pr "a/one" 3 :state "CLOSED"))
       global nil #'ignore)
      (let ((content (md-test/slurp global)))
        (should (string-match-p "^\\*\\* DONE .*a/one#1\\]" content))
        (should-not (string-match-p "^:PR: 3$" content))))))

(ert-deftest md-test/me-reviews-tasks-preserved-by-me-sync ()
  (md-test/with-routing (global)
    (let ((magit-dash-pr-status-file global)
          (magit-dash-pr-status-repo-files nil)
          (magit-dash-pr-status-org--syncing nil))
      (cl-letf (((symbol-function 'magit-dash-pr-status-collect-scope)
                 (lambda (scope &rest _)
                   (pcase (plist-get scope :type)
                     ('me-reviews (list (md-test/repo-pr "x/rev" 7 :author "bob")))
                     ('me (list (md-test/repo-pr "a/one" 1 :author "alice")))))))
        (magit-dash-pr-status-sync t global nil nil '(:type me-reviews))
        (magit-dash-pr-status-sync t global nil nil '(:type me))
        (let ((content (md-test/slurp global)))
          (should (string-match-p "^\\*\\* TODO .*x/rev#7\\]" content))
          (should (string-match-p "^\\*\\* TODO .*a/one#1\\]" content)))))))

(ert-deftest md-test/heading-uses-title-or-branch-by-80-col-limit ()
  (md-test/with-file f nil
    (let ((short (md-test/repo-pr
                  "a/one" 1
                  :title "fix: short title"
                  :branch "tycho/very-long-branch-name"
                  :bucket 'reviews))
          (long (md-test/repo-pr
                 "casaphq/go-monorepo" 11051
                 :title "feat(db): parity-drift-check cli for baseline audit (FND-1269)"
                 :branch "tycho/fnd-1269-parity-drift-check-cli"
                 :bucket 'threads)))
      (magit-dash-pr-status-sync-file (list short long) f)
      (let ((content (md-test/slurp f)))
        (should (string-match-p
                 "^\\*\\* TODO \\[0/0\\] \\[\\[https://github\\.com/casaphq/go-monorepo/pull/1\\]\\[a/one#1\\]\\] fix: short title +:reviews:"
                 content))
        (should (string-match-p
                 "^\\*\\* TODO \\[0/0\\] \\[\\[https://github\\.com/casaphq/go-monorepo/pull/11051\\]\\[casaphq/go-monorepo#11051\\]\\] tycho/fnd-1269-parity-drift-check-cli +:threads:"
                 content)))))
  (md-test/with-file f nil
    (let ((pr (md-test/repo-pr "a/one" 1 :title "short" :branch "b1" :bucket 'ready)))
      (magit-dash-pr-status-sync-file (list pr) f)
      ;; Add a custom user tag and verify bucket transition replaces only the bucket tag.
      (with-temp-buffer
        (insert-file-contents f)
        (org-mode)
        (goto-char (point-min))
        (re-search-forward "^\\*\\* TODO ")
        (org-set-tags '("ready" "urgent"))
        (write-region (point-min) (point-max) f nil 'silent))
      (magit-dash-pr-status-sync-file
       (list (md-test/repo-pr "a/one" 1 :title "short" :branch "b1" :bucket 'fix-ci
                              :failing '(("lint" . "https://ci/1"))))
       f)
      (let ((content (md-test/slurp f)))
        (should (string-match-p ":urgent:fix_ci:EPIC:" content))
        (should-not (string-match-p ":ready:" content))))))

(ert-deftest md-test/per-repo-file-collapses-names-and-resolves-relative ()
  (md-test/with-routing (global _unused)
    (let* ((dir (file-name-directory global))
           (workpr (expand-file-name "workpr.org" dir))
           (magit-dash-pr-status-file global)
           (magit-dash-pr-status-repo-files
            '(("casaphq/go-monorepo" . "chqprs.org")
              ("acme/api" . "workpr.org")
              ("acme/web" . "workpr.org"))))
      (unwind-protect
          (progn
            (should (equal (expand-file-name "chqprs.org" dir)
                           (expand-file-name
                            (magit-dash-pr-status-file-for "casaphq/go-monorepo"))))
            (magit-dash-pr-status-sync-file
             (list (md-test/repo-pr "casaphq/go-monorepo" 42
                                    :failing '(("test-a" . "https://ci/a")
                                               ("test-b" . "https://ci/b"))
                                    :threads-open 3
                                    :bucket 'fix-ci))
             (magit-dash-pr-status-file-for "casaphq/go-monorepo"))
            (let ((chq (md-test/slurp (magit-dash-pr-status-file-for "casaphq/go-monorepo"))))
              (should (string-match-p
                       "^\\* TODO \\[0/1\\] casaphq/go-monorepo: fix 1 task; 3 open comments +:GROUP:"
                       chq))
              (should (string-match-p
                       "^\\*\\* TODO \\[0/2\\] \\[\\[.+\\]\\[#42\\]\\] .+ (fix 2 tasks; 3 open comments) +:fix_ci:EPIC:"
                       chq))
              (should (string-match-p "^- \\[ \\] fix 2 failing CI checks" chq))
              (should (string-match-p "^- \\[ \\] respond to 3 open review threads" chq))
              (should (string-match-p "^\\*\\*\\* TODO \\[\\[https://ci/a\\]\\[test-a\\]\\]" chq))
              (should (string-match-p "^\\*\\*\\* TODO \\[\\[https://ci/b\\]\\[test-b\\]\\]" chq)))
            (magit-dash-pr-status-sync-file
             (list (md-test/repo-pr "acme/api" 7)
                   (md-test/repo-pr "acme/web" 8))
             workpr)
            (let ((w (md-test/slurp workpr)))
              (should (string-match-p "\\[api#7\\]" w))
              (should (string-match-p "\\[web#8\\]" w))))
        (dolist (p (list (expand-file-name "chqprs.org" dir) workpr))
          (when (file-exists-p p) (delete-file p)))))))

(defvar md-test/preflight-calls nil)

(ert-deftest md-test/checklists-and-ci-subtasks-reconcile-across-syncs ()
  (md-test/with-file f nil
    (let ((md-test/preflight-calls nil)
          (magit-dash-pr-status-org--preflight-requests nil)
          (magit-dash-pr-status-org--preflight-procs (make-hash-table :test #'equal))
          (magit-dash-pr-status-ci-preflight
           '(("casaphq/go-monorepo" :dir "/tmp/repo")))
          (magit-dash-pr-status-preflight-function
           (lambda (ctx cb)
             (push ctx md-test/preflight-calls)
             (funcall cb (list :ci-dir "/tmp/repo/.ci/run-99"
                              :ci-index-file "/tmp/repo/.ci/run-99/index.org")))))
      (magit-dash-pr-status-sync-file
       (list (md-test/repo-pr
              "casaphq/go-monorepo" 10
              :bucket 'fix-ci
              :threads-open 2
              :failing '(("check-1" . "https://github.com/o/r/actions/runs/99/job/1")
                         ("check-2" . "https://github.com/o/r/actions/runs/99/job/2"))))
       f)
      (let ((c1 (md-test/slurp f)))
        (should (= 1 (length md-test/preflight-calls)))
        (should (string-match-p "^- \\[ \\] fix 2 failing CI checks" c1))
        (should (string-match-p "^- \\[ \\] respond to 2 open review threads" c1))
        (should (string-match-p "^\\*\\*\\* TODO \\[\\[https://github\\.com/o/r/actions/runs/99/job/1\\]\\[check-1\\]\\]" c1))
        (should (string-match-p "^- Logs: \\[\\[file:/tmp/repo/\\.ci/run-99\\]" c1))
        (should (string-match-p ":RUN_ID: +99" c1)))
      ;; Now check-1 passes and threads drop to 0: check-1 closes DONE,
      ;; threads checklist turns into [X], cookie updates to [1/2], EPIC stays for check-2.
      (magit-dash-pr-status-sync-file
       (list (md-test/repo-pr
              "casaphq/go-monorepo" 10
              :bucket 'fix-ci
              :threads-open 0
              :failing '(("check-2" . "https://github.com/o/r/actions/runs/100/job/2"))))
       f)
      (let ((c2 (md-test/slurp f)))
        (should (string-match-p "^\\*\\* TODO \\[1/2\\] " c2))
        (should (string-match-p "^- \\[ \\] fix 1 failing CI check" c2))
        (should (string-match-p "^- \\[X\\] respond to 2 open review threads" c2))
        (should (string-match-p "^\\*\\*\\* DONE \\[\\[.+\\]\\[check-1\\]\\]" c2))
        (should (string-match-p "^\\*\\*\\* TODO \\[\\[https://github\\.com/o/r/actions/runs/100/job/2\\]\\[check-2\\]\\]" c2))
        (should (string-match-p ":EPIC:" c2)))
      ;; Now all CI passes: EPIC tag is removed cleanly!
      (magit-dash-pr-status-sync-file
       (list (md-test/repo-pr "casaphq/go-monorepo" 10 :bucket 'ready))
       f)
      (let ((c3 (md-test/slurp f)))
        (should (string-match-p "^\\*\\*\\* DONE \\[\\[.+\\]\\[check-2\\]\\]" c3))
        (should-not (string-match-p ":EPIC:" c3))
        (should (string-match-p "- \\[X\\] fix 1 failing CI check" c3))
        (should (string-match-p "- \\[ \\] merge" c3))))))

(ert-deftest md-test/sync-deduplicates-repeated-pr-headings ()
  "Sync retains one active PR and keeps complete duplicate subtrees in history."
  (let ((dup-fixture
         "#+title: Open PR status
* Summary
* TODO [/] Open PRs :GROUP:
:PROPERTIES:
:ROLE: pr-group
:END:
** DONE old PR 1
:PROPERTIES:
:REPO: Casaphq/Go-Monorepo
:PR: 1
:OWNER_NOTE: historical
:URL: https://github.com/casaphq/go-monorepo/pull/1
:END:
CLOSED: [2026-01-01 Thu]
:LOGBOOK:
- State \"DONE\" from \"TODO\" [2026-01-01 Thu]
:END:
Manual historical note
*** TODO Historical child
:PROPERTIES:
:REPO: casaphq/go-monorepo
:PR: 2
:END:
Historical child body
** TODO duplicate PR 1
:PROPERTIES:
:OWNER_NOTE: active
:URL: https://github.com/casaphq/go-monorepo/pull/1
:END:
** TODO another dup PR 1
:PROPERTIES:
:REPO: casaphq/go-monorepo
:PR: 1
:END:
Manual open duplicate note
*** Open duplicate child
"))
    (md-test/with-file f dup-fixture
      (dotimes (_ 2)
        (magit-dash-pr-status-sync-file (list (md-test/pr 1)) f))
      (let ((content (md-test/slurp f)))
        (with-temp-buffer
          (insert content)
          (org-mode)
          (let ((tasks (magit-dash-pr-status-org--task-entries)))
            (should (= (length tasks) 1))
            (should (equal (org-entry-get (cdar tasks) "OWNER_NOTE") "active")))
          (goto-char (point-min))
          (should (re-search-forward "^\\*\\*\\* Duplicate PR task history.*:ARCHIVE:" nil t))
          (dolist (text '("DONE old PR 1" ":OWNER_NOTE: historical" "CLOSED: [2026-01-01 Thu]"
                          ":LOGBOOK:" "- State \"DONE\" from \"TODO\""
                          "Manual historical note" "TODO Historical child"
                          ":PR: 2" "Historical child body" "TODO another dup PR 1"
                          "Manual open duplicate note" "Open duplicate child"))
            (should (search-forward text nil t))))
        (should (= 1 (with-temp-buffer
                       (insert content)
                       (goto-char (point-min))
                       (let ((count 0))
                         (while (re-search-forward "^\\*\\* " nil t)
                           (cl-incf count))
                         count))))))))

(provide 'test-magit-dash-pr-status-org)
;;; test-magit-dash-pr-status-org.el ends here
