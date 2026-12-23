;;; test-magit-dash-ci-maintenance.el --- CI maintenance tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Exercise CLI arguments and transient entries without GitHub requests.

;;; Code:
(require 'ert)
(require 'cl-lib)
(require 'magit-dash)
(require 'magit-dash-gh-actions)

(ert-deftest magit-dash-ci-maintenance/cache-scopes ()
  (dolist (repo-wide '(nil t))
    (let (call)
      (cl-letf (((symbol-function 'magit-dash-gh--check-gh) #'ignore)
                ((symbol-function 'magit-dash-gh-actions--context)
                 (lambda () '("/tmp/" "feature/test")))
                ((symbol-function 'magit-dash-gh--run-process)
                 (lambda (args dir &rest _) (setq call (list args dir)))))
        (if repo-wide
            (magit-dash-gh-actions-delete-repo-caches)
          (magit-dash-gh-actions-delete-caches))
        (should (equal (cadr call) "/tmp/"))
        (should (equal (car call)
                       (append '("cache" "delete" "--all" "--succeed-on-no-caches")
                               (unless repo-wide
                                 '("--ref" "refs/heads/feature/test")))))))))

(ert-deftest magit-dash-ci-maintenance/rerun-modes ()
  (dolist (failed-only '(nil t))
    (let (calls)
      (cl-letf (((symbol-function 'magit-dash-gh--check-gh) #'ignore)
                ((symbol-function 'magit-dash-gh-actions--context)
                 (lambda () '("/tmp/" "feature/test")))
                ((symbol-function 'magit-dash-gh--run-process)
                 (lambda (args dir success &rest _)
                   (push (list args dir) calls)
                   (when (equal (cadr args) "list")
                     (funcall success "[{\"databaseId\":42,\"status\":\"completed\"}]")))))
        (if failed-only
            (magit-dash-gh-actions-rerun-last-failed)
          (magit-dash-gh-actions-rerun-last))
        (should (equal (caar calls)
                       (append '("run" "rerun" "42")
                               (when failed-only '("--failed")))))
        (should (equal (caadr calls)
                       '("run" "list" "--branch" "feature/test" "--limit" "1"
                         "--json" "databaseId,status")))
        (should (seq-every-p (lambda (call) (equal (cadr call) "/tmp/")) calls))))))

(ert-deftest magit-dash-ci-maintenance/rerun-unavailable ()
  (dolist (output '("[]" "[{\"databaseId\":42,\"status\":\"in_progress\"}]"))
    (let ((calls 0))
      (cl-letf (((symbol-function 'magit-dash-gh--check-gh) #'ignore)
                ((symbol-function 'magit-dash-gh-actions--context)
                 (lambda () '("/tmp/" "main")))
                ((symbol-function 'magit-dash-gh--run-process)
                 (lambda (_args _dir success &rest _)
                   (setq calls (1+ calls))
                   (funcall success output))))
        (should-error (magit-dash-gh-actions-rerun-last) :type 'user-error)
        (should (= calls 1))))))

(ert-deftest magit-dash-ci-maintenance/detached-head ()
  (cl-letf (((symbol-function 'magit-dash-gh--check-gh) #'ignore)
            ((symbol-function 'magit-dash-gh-actions--context)
             (lambda () '("/tmp/" nil)))
            ((symbol-function 'magit-dash-gh--run-process)
             (lambda (&rest _) (ert-fail "Must not start gh"))))
    (should-error (magit-dash-gh-actions-delete-caches) :type 'user-error)
    (should-error (magit-dash-gh-actions-rerun-last) :type 'user-error)))

(ert-deftest magit-dash-ci-maintenance/context-at-point ()
  (let ((default-directory "/"))
    (cl-letf (((symbol-function 'magit-dash--repo-at-point-p) (lambda () t))
              ((symbol-function 'magit-dash--repo-at-point)
               (lambda () (magit-dash-repo--make :path "/tmp/")))
              ((symbol-function 'magit-dash-worktree-main-dir) #'identity)
              ((symbol-function 'magit-get-current-branch)
               (lambda () (should (equal default-directory "/tmp/")) "topic")))
      (should (equal (magit-dash-gh-actions--context) '("/tmp/" "topic"))))))

(ert-deftest magit-dash-ci-maintenance/context-keeps-worktree ()
  (cl-letf (((symbol-function 'magit-dash--repo-at-point-p) #'ignore)
            ((symbol-function 'magit-toplevel) (lambda () "/tmp/"))
            ((symbol-function 'magit-dash-worktree-main-dir)
             (lambda (dir) (should (equal dir "/tmp/")) "/canonical/"))
            ((symbol-function 'magit-get-current-branch)
             (lambda () (should (equal default-directory "/tmp/")) "topic")))
    (should (equal (magit-dash-gh-actions--context) '("/canonical/" "topic")))))

(ert-deftest magit-dash-ci-maintenance/transient-keys ()
  (let* ((layout (get 'magit-dash-gh-menu 'transient--layout))
         (suffixes (seq-mapcat (lambda (group) (seq-map #'cdr (aref group 2))) (aref layout 2)))
         (keys (seq-map (lambda (suffix) (plist-get suffix :key)) suffixes)))
    (should (= (length keys) (length (delete-dups (copy-sequence keys)))))
    (dolist (binding '(("kb" . magit-dash-gh-actions-delete-caches)
                       ("kr" . magit-dash-gh-actions-delete-repo-caches)
                       ("rf" . magit-dash-gh-actions-rerun-last-failed)
                       ("ra" . magit-dash-gh-actions-rerun-last)
                       ("rr" . magit-dash-status-refresh-all)))
      (should (seq-some
               (lambda (suffix)
                 (and (equal (plist-get suffix :key) (car binding))
                      (eq (plist-get suffix :command) (cdr binding))))
               suffixes)))
    (dolist (command '(magit-dash-gh-actions-delete-caches
                       magit-dash-gh-actions-delete-repo-caches
                       magit-dash-gh-actions-rerun-last
                       magit-dash-gh-actions-rerun-last-failed))
      (should (seq-some (lambda (suffix) (eq (plist-get suffix :command) command))
                        suffixes)))))

(provide 'test-magit-dash-ci-maintenance)
;;; test-magit-dash-ci-maintenance.el ends here
