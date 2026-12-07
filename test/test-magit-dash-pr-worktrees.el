;;; test-magit-dash-pr-worktrees.el --- Tests for the PR worktree plan -*- lexical-binding: t; no-byte-compile: t; -*-

(require 'ert)
(require 'cl-lib)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'magit-dash)
(require 'magit-dash-pr-worktrees)
(require 'hitl-plan-ui)

(defmacro magit-dash-pr-worktrees-test--with-store (&rest body)
  "Run BODY with plans stored in a throwaway directory."
  (declare (indent 0))
  `(let* ((dir (make-temp-file "mdpw-test-" t))
          (magit-dash-pr-worktrees-plan-directory dir)
          (magit-dash-collect-sprite nil))
     (unwind-protect (progn ,@body)
       (delete-directory dir t))))

(defun magit-dash-test--settle-collect (plan)
  "Let timers run until PLAN's first step leaves `waiting', for up to two seconds."
  (let ((deadline (+ (float-time) 2)))
    (while (and (eq 'waiting (hitl-plan-step-status (car (hitl-plan-steps plan))))
                (< (float-time) deadline))
      (sit-for 0.02))))

(defun magit-dash-pr-worktrees-test--plan (collector)
  "Create and start a worktree plan whose collector is COLLECTOR; return it."
  (cl-letf (((symbol-function 'magit-dash-pr-worktrees-collect) collector)
            ((symbol-function 'message) #'ignore))
    (let ((plan (hitl-plan-create-collecting
                 :domain 'magit-dash-pr-worktrees
                 :collector 'magit-dash-pr-worktrees-collect
                 :feature 'magit-dash-pr-worktrees
                 :args '("/tmp/repo") :op 'create-worktree :label "list")))
      (magit-dash-collect-start plan)
      (magit-dash-test--settle-collect plan)
      plan)))

(ert-deftest magit-dash-pr-worktrees/collect-appends-create-steps ()
  (magit-dash-pr-worktrees-test--with-store
    (let ((plan (magit-dash-pr-worktrees-test--plan
                 (lambda (_dir)
                   (list (list :repo "o/r" :number 1 :repo-dir "/tmp/repo" :branch "a" :title "A")
                         (list :repo "o/r" :number 2 :repo-dir "/tmp/repo" :branch "b" :title "B"))))))
      (should (equal '(done pending pending)
                     (seq-map #'hitl-plan-step-status (hitl-plan-steps plan))))
      (should (equal '("list" "PR #1 A (a)" "PR #2 B (b)")
                     (seq-map (lambda (step)
                                (cdr (magit-dash-pr-worktrees--format-target
                                      (hitl-plan-step-target step))))
                              (hitl-plan-steps plan)))))))

(ert-deftest magit-dash-pr-worktrees/execute-creates-each-worktree ()
  (magit-dash-pr-worktrees-test--with-store
    (let* ((plan (magit-dash-pr-worktrees-test--plan
                  (lambda (_dir)
                    (list (list :repo "o/r" :number 1 :repo-dir "/tmp/repo" :branch "a")))))
           (created nil))
      (cl-letf (((symbol-function 'magit-dash-pr--create-worktree-for-entry)
                 (lambda (entry &optional _switch) (push (plist-get entry :number) created))))
        (hitl-plan-execute plan))
      (should (equal '(1) created))
      (should (eq 'complete (hitl-plan-status plan))))))

(ert-deftest magit-dash-pr-worktrees/explicit-targets-are-refused ()
  (should-error (magit-dash-pr-worktrees--sanitize-target '(:number 1)) :type 'user-error))

(ert-deftest magit-dash-pr-worktrees/dashboard-command-plans-for-filtered-repo ()
  (with-temp-buffer
    (magit-dash-pr-dashboard-mode)
    (setq magit-dash-pr-dashboard--filters '(:repo "o/r" :state "open"))
    (let (planned)
      (cl-letf (((symbol-function 'magit-dash-pr-dashboard--find-local-path)
                 (lambda (_) "/tmp/repo"))
                ((symbol-function 'magit-dash-pr-worktrees-plan)
                 (lambda (dir) (setq planned dir))))
        (magit-dash-pr-dashboard-create-all-worktrees))
      (should (equal "/tmp/repo" planned)))))
