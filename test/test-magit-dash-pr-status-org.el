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
      (should (string-match-p "^\\* Summary" content))
      (should (string-match-p "^\\* Tasks" content))
      (should (string-match-p "^\\*\\* TODO 1:" content)))))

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
        (should (string-match-p "^\\*\\* TODO 1: 1: fix failing tests: ci/build" content))
        (should (string-match-p ":STEP: +fix-ci" content))))))

(ert-deftest md-test/closed-pr-done ()
  (md-test/with-file f md-test/fixture
    (let ((magit-dash-pr-status-max-prs 50))
      ;; PR 2 is omitted; should be marked DONE with CLOSED planning info.
      (magit-dash-pr-status-sync-file (list (md-test/pr 1)) f)
      (let ((content (md-test/slurp f)))
        (should (string-match-p "^\\*\\* TODO 1:" content))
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
      (should (string-match-p "^\\*\\* TODO 2:" (md-test/slurp f))))))

(ert-deftest md-test/sync-pure-elisp-synchronous ()
  (md-test/with-file f nil
    (let ((magit-dash-pr-status-file f)
          (magit-dash-pr-status-org--fingerprint nil)
          (magit-dash-pr-status-org--last-count 0))
      (cl-letf (((symbol-function 'magit-dash-pr-status-collect-all)
                 (lambda (&rest _) (list (md-test/pr 1)))))
        (magit-dash-pr-status-sync t f)
        (should (string-match-p "^\\*\\* TODO 1:" (md-test/slurp f)))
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
        (should (string-match-p "^\\*\\* TODO 1:" (md-test/slurp f)))))))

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
  `(let ,(mapcar (lambda (b) `(,b (make-temp-file "md-test-route-" nil ".org")))
                 bindings)
     (unwind-protect
         (let ((magit-dash-pr-status-org--fingerprint nil)
               (magit-dash-pr-status-org--last-count 0)
               (magit-dash-pr-status-org--file-fingerprints
                (make-hash-table :test #'equal))
               (magit-dash-pr-status-max-prs 50))
           (dolist (f (list ,@bindings)) (delete-file f))
           ,@body)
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
        (should (string-match-p "^\\*\\* DONE 1:" (md-test/slurp one)))
        (should (string-match-p "^\\*\\* TODO 2:" (md-test/slurp global)))))))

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
          (magit-dash-pr-status-org--failures 0)
          (warnings nil))
      (cl-letf (((symbol-function 'magit-dash-pr-status-collect-all)
                 (lambda (&rest _) (error "504 Gateway Timeout")))
                ((symbol-function 'display-warning)
                 (lambda (type msg &rest _) (push (list type msg) warnings))))
        (magit-dash-pr-status-sync t f)
        (should (= magit-dash-pr-status-org--failures 1))
        (should-not warnings)
        (magit-dash-pr-status-sync t f)
        (should (= magit-dash-pr-status-org--failures 2))
        (should-not warnings)
        (magit-dash-pr-status-sync t f)
        (should (= magit-dash-pr-status-org--failures 3))
        (should warnings)
        (should (string-match-p "3 consecutive collection failures" (cadr (car warnings))))))))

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

(provide 'test-magit-dash-pr-status-org)
;;; test-magit-dash-pr-status-org.el ends here
