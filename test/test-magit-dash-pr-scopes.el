;;; test-magit-dash-pr-scopes.el --- Bounded discovery -*- lexical-binding: t; -*-

;;; Commentary:
;; Unscoped discovery must fail before starting a GitHub process.

;;; Code:

(require 'ert)
(require 'magit-dash-pr)

(ert-deftest magit-dash-pr-scopes-reject-unbounded-query ()
  (should-error (magit-dash-pr-dashboard--build-args '(:state "open")))
  (should-error (magit-dash-pr-dashboard--build-args '(:review-requested "any")))
  (should-error (magit-dash-pr-dashboard--build-args '(:author ""))))

(ert-deftest magit-dash-pr-scopes-map-bounded-types ()
  (seq-do
   (lambda (scope)
     (let ((filters (magit-dash-pr--scope-filters scope)))
       (should (consp (magit-dash-pr-dashboard--build-args filters)))))
   '((:type me) (:type me-reviews) (:type repo :value "o/r") (:type org :value "owner")))
  (should-error (magit-dash-pr--scope-filters '(:type repo-set :repos nil)))
  (should-error (magit-dash-pr--scope-filters '(:type repo :value ""))))

(ert-deftest magit-dash-pr-scopes-repo-set-fetches-each-repository ()
  (let ((original-run (symbol-function 'magit-dash-gh--run-process))
        (original-local (symbol-function 'magit-dash-pr-dashboard--find-local-path))
        (original-gen (symbol-function 'gen-run-async))
        calls result)
    (unwind-protect
        (progn
          (fset 'magit-dash-pr-dashboard--find-local-path
                (lambda (repo) (concat "/tmp/" repo)))
          (fset 'magit-dash-gh--run-process
                (lambda (args dir success &rest _)
                  (push (list args dir) calls)
                  (funcall success "[]")))
          (fset 'gen-run-async
                (lambda (worker repos &rest options)
                  (seq-do (lambda (repo) (funcall worker repo #'ignore)) repos)
                  (funcall (plist-get options :on-done))))
          (magit-dash-pr--discover-scoped
           '(:repos ("o/one" "p/two")) nil "/tmp/"
           (lambda (output) (setq result output)))
          (should (equal "[]" result))
          (should (= 2 (length calls)))
          (seq-do (lambda (call)
                    (should (equal '("pr" "list") (seq-take (car call) 2)))
                    (should (member "-R" (car call)))
                    (should (string-prefix-p "/tmp/" (cadr call))))
                  calls))
      (fset 'magit-dash-gh--run-process original-run)
      (fset 'magit-dash-pr-dashboard--find-local-path original-local)
      (fset 'gen-run-async original-gen))))

(ert-deftest magit-dash-pr-scopes-filter-clone-and-reset ()
  (let ((original (symbol-function 'magit-dash-gh--run-process))
        clone)
    (unwind-protect
        (progn
          (fset 'magit-dash-gh--run-process (lambda (&rest _) (error "Unexpected network request")))
          (with-temp-buffer
            (magit-dash-pr-dashboard-mode)
            (setq magit-dash-pr-dashboard--all-entries
                  (list (magit-dash-pr-dashboard--build-entry
                         '((number . 1) (title . "one") (author (login . "alice"))
                           (statusCheckRollup (state . "SUCCESS"))) "o/r")
                        (magit-dash-pr-dashboard--build-entry
                         '((number . 2) (title . "two") (author (login . "bob"))
                           (statusCheckRollup (state . "FAILURE"))) "o/r")))
            (setq tabulated-list-entries magit-dash-pr-dashboard--all-entries)
            (dashux-add-clause '(author + "alice"))
            (dashux-add-clause '(ci + "passing"))
            (should (= 1 (length tabulated-list-entries)))
            (should-error (dashux-add-clause '(draft + true)) :type 'user-error)
            (dashux-save "green")
            (setq clone (save-window-excursion (dashux-clone)))
            (with-current-buffer clone
              (should (= 1 (length tabulated-list-entries)))
              (should (equal "green" (dashux-state-name dashux--base)))
              (should (= 2 (length magit-dash-pr-dashboard--all-entries)))
              (should (eq 'me (plist-get (dashux-state-scope dashux--current) :type))))))
      (when (buffer-live-p clone) (kill-buffer clone))
      (fset 'magit-dash-gh--run-process original))))

(ert-deftest magit-dash-pr-scopes-legacy-load-adopts-scope-and-base ()
  (let ((dashux-saved-views nil)
        (magit-dash-pr-saved-filters '(("legacy" :ci "passing"))))
    (with-temp-buffer
      (magit-dash-pr-dashboard-mode)
      (setf (dashux-state-scope dashux--current) '(:type org :value "old"))
      (setq magit-dash-pr-dashboard--filters '(:org "old" :state "open"))
      (setf (dashux-state-clauses dashux--current) '((author + "old")))
      (let ((original (symbol-function 'magit-dash-pr-dashboard-refresh))
            refreshed)
        (unwind-protect
            (progn
              (fset 'magit-dash-pr-dashboard-refresh (lambda () (setq refreshed t)))
              (magit-dash-pr-dashboard-apply-saved-filter "legacy")
              (should refreshed)
              (should (equal "legacy" (dashux-state-name dashux--base)))
              (should (eq 'me (plist-get (dashux-state-scope dashux--current) :type)))
              (should (equal '((ci + "passing")) (dashux-state-clauses dashux--current))))
          (fset 'magit-dash-pr-dashboard-refresh original))))))

(ert-deftest magit-dash-pr-scopes-me-filter-never-discovers-login ()
  (let ((original (symbol-function 'magit-dash-pr--account-login))
        (magit-dash-pr-dashboard--author-login "alice")
        (magit-dash-pr--account-logins (make-hash-table :test #'equal))
        (magit-dash-repo-list nil)
        (entry (magit-dash-pr-dashboard--build-entry
                '((number . 1) (author (login . "alice"))) "o/r")))
    (unwind-protect
        (progn
          (fset 'magit-dash-pr--account-login (lambda (_) (error "Unexpected login discovery")))
          (should (magit-dash-pr--view-match-p entry 'author "@me")))
      (fset 'magit-dash-pr--account-login original))))

(provide 'test-magit-dash-pr-scopes)
;;; test-magit-dash-pr-scopes.el ends here
