;;; test-magit-dash-actionable.el --- Tests for actionable view -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:
(require 'ert)
(require 'cl-lib)
(require 'magit-dash-actionable)

(ert-deftest magit-dash-actionable-local-entries ()
  (let ((repo (magit-dash-repo--make :name "repo" :path "/tmp")))
    (cl-letf (((symbol-function 'magit-dash--get-stats-fast)
               (lambda (_) '(:ahead 2 :behind 1 :dirty t))))
      (let ((rows (magit-dash-actionable--repo-entries repo)))
        (should (equal (mapcar (lambda (row) (plist-get (car row) :kind)) rows)
                       '(push pull changes)))))))

(ert-deftest magit-dash-actionable-pr-entries ()
  (let ((rows (magit-dash-actionable--pr-entries
               '((:repo "o/r" :number 1 :title "broken" :bucket fix-ci)
                 (:repo "o/r" :number 2 :title "feedback" :bucket threads)
                 (:repo "o/r" :number 3 :title "ready" :bucket ready)))))
    (should (= (length rows) 2))
    (should (equal (aref (cadar rows) 0) "o/r#1"))))

(ert-deftest magit-dash-actionable-partial-marker ()
  "Only PRs with truncated data get the marker."
  (should (equal " [partial data]"
                 (magit-dash-actionable--partial-marker '(:truncated t))))
  (should (equal "" (magit-dash-actionable--partial-marker '(:truncated nil))))
  (should (equal "" (magit-dash-actionable--partial-marker '(:number 1)))))

(ert-deftest magit-dash-actionable-pr-entries-mark-truncated-keep-bucket ()
  (let* ((rows (magit-dash-actionable--pr-entries
                '((:repo "o/r" :number 1 :title "a" :bucket fix-ci :truncated t)
                  (:repo "o/r" :number 2 :title "b" :bucket threads))))
         (why (lambda (row) (aref (cadr row) 1))))
    (should (equal "fix-ci: a [partial data]" (funcall why (car rows))))
    (should (equal "threads: b" (funcall why (cadr rows))))))

(ert-deftest magit-dash-actionable-render-marks-truncated-synthetic-row ()
  "A PR with no local repo carries the marker in its why summary."
  (with-temp-buffer
    (magit-dash-actionable-mode)
    (let ((magit-dash-repo-list nil))
      (magit-dash-actionable--render
       '((:repo "o/r" :number 1 :title "broken" :bucket fix-ci :truncated t))
       nil)
      (should (equal "fix-ci: broken [partial data]"
                     (map-elt magit-dash-actionable--why-cache "o/r"))))))

(ert-deftest magit-dash-actionable-keys ()
  (should (eq (lookup-key magit-dash-mode-map (kbd "a p")) 'magit-dash-actionable-open))
  (should (eq (lookup-key magit-dash-actionable-mode-map (kbd "C-c C-c")) 'magit-dash-actionable-menu)))

(ert-deftest magit-dash-actionable-refresh-retains-local-results-on-pr-failure ()
  (cl-letf (((symbol-function 'magit-dash--populate-stats-async) #'ignore))
    (with-temp-buffer
      (magit-dash-actionable-mode)
      (let ((magit-dash-repo-list (list (magit-dash-repo--make :name "repo" :path "/tmp"))))
	(cl-letf (((symbol-function 'magit-dash--get-stats-fast) (lambda (_) '(:ahead 1)))
                  ((symbol-function 'magit-dash-pr-status-collect-all-async)
                   (lambda (_ok on-error &rest _) (funcall on-error "offline"))))
          (magit-dash-actionable-refresh)
          (should (= (length tabulated-list-entries) 1))
          (should (string-match-p "offline" header-line-format)))))))

(ert-deftest magit-dash-actionable-mode-derives-from-magit-dash-mode ()
  "magit-dash-actionable-mode inherits full magit-dash-mode functionality."
  (with-temp-buffer
    (magit-dash-actionable-mode)
    (should (derived-mode-p 'magit-dash-mode))
    (should (derived-mode-p 'tabulated-list-mode))))

(ert-deftest magit-dash-actionable-columns-show-updated-and-omit-why-type-sync ()
  "magit-dash-actionable-mode enables 'updated' column and disables 'why', 'worktree' and 'sync'."
  (with-temp-buffer
    (magit-dash-actionable-mode)
    (should (eq t (cdr (assq 'updated magit-dash-columns))))
    (should (null (cdr (assq 'why magit-dash-columns))))
    (should (null (cdr (assq 'worktree magit-dash-columns))))
    (should (null (cdr (assq 'sync magit-dash-columns))))))

(ert-deftest magit-dash-actionable-filters-clean-repos ()
  "Clean repositories with no PRs are filtered out of the actionable dashboard."
  (cl-letf (((symbol-function 'magit-dash--populate-stats-async) #'ignore))
    (with-temp-buffer
      (magit-dash-actionable-mode)
      (let ((clean-repo (magit-dash-repo--make :name "clean" :path "/tmp/clean"))
            (dirty-repo (magit-dash-repo--make :name "dirty" :path "/tmp/dirty")))
	(let ((magit-dash-repo-list (list clean-repo dirty-repo)))
          (cl-letf (((symbol-function 'magit-dash--get-stats-fast)
                     (lambda (r)
                       (if (equal (magit-dash-repo-name r) "dirty")
                           '(:dirty t)
			 '(:ahead 0 :behind 0 :dirty nil))))
                    ((symbol-function 'magit-dash-pr-status-collect-all-async)
                     (lambda (on-ok &rest _) (funcall on-ok nil))))
            (magit-dash-actionable-refresh)
            (should (= (length tabulated-list-entries) 1))
            (should (equal (magit-dash-repo-name (caar tabulated-list-entries)) "dirty"))))))))

(ert-deftest magit-dash-actionable-includes-failing-ci-repo ()
  "Repositories with failing CI are included in actionable view even if clean locally."
  (cl-letf (((symbol-function 'magit-dash--populate-stats-async) #'ignore))
    (with-temp-buffer
      (magit-dash-actionable-mode)
      (let ((clean-repo (magit-dash-repo--make :name "clean" :path "/tmp/clean"))
            (ci-fail-repo (magit-dash-repo--make :name "ci-fail" :path "/tmp/ci-fail")))
	(let ((magit-dash-repo-list (list clean-repo ci-fail-repo)))
          (cl-letf (((symbol-function 'magit-dash--get-stats-fast)
                     (lambda (_) '(:ahead 0 :behind 0 :dirty nil)))
                    ((symbol-function 'magit-dash-gh--cache-get)
                     (lambda (path key)
                       (when (and (equal path "/tmp/ci-fail") (eq key :ci-status))
			 '(:conclusion "failure" :status "completed"))))
                    ((symbol-function 'magit-dash-pr-status-collect-all-async)
                     (lambda (on-ok &rest _) (funcall on-ok nil))))
            (magit-dash-actionable-refresh)
            (should (= (length tabulated-list-entries) 1))
            (should (equal (magit-dash-repo-name (caar tabulated-list-entries)) "ci-fail"))))))))

(ert-deftest magit-dash-actionable-refresh-is-non-blocking-and-renders-async-prs ()
  "Local rows render before PRs arrive; PR rows appear on completion."
  (cl-letf (((symbol-function 'magit-dash--populate-stats-async) #'ignore))
    (with-temp-buffer
      (magit-dash-actionable-mode)
      (let ((magit-dash-repo-list nil)
            (callbacks nil))
	(cl-letf (((symbol-function 'magit-dash-pr-status-collect-all-async)
                   (lambda (on-ok on-error dir on-partial &rest _)
                     (setq callbacks (list on-ok on-error dir on-partial)))))
          (magit-dash-actionable-refresh)
          (should (string-match-p "loading" header-line-format))
          (should (null tabulated-list-entries))
          (funcall (nth 3 callbacks) '("work@github.com: HTTP 401"))
          (funcall (nth 0 callbacks)
                   '((:repo "o/r" :number 1 :title "broken" :bucket fix-ci)))
          (should (= (length tabulated-list-entries) 1))
          (should (string-match-p "work@github.com" header-line-format)))))))

(ert-deftest magit-dash-actionable-refresh-clears-header-on-clean-success ()
  "A refresh that completes with no problems restores column headers."
  (cl-letf (((symbol-function 'magit-dash--populate-stats-async) #'ignore))
    (with-temp-buffer
      (magit-dash-actionable-mode)
      (let ((magit-dash-repo-list nil)
            (callbacks nil))
	(cl-letf (((symbol-function 'magit-dash-pr-status-collect-all-async)
                   (lambda (on-ok &rest _) (setq callbacks on-ok) #'ignore)))
          (magit-dash-actionable-refresh)
          (should (string-match-p "loading" header-line-format))
          (funcall callbacks nil)
          (should header-line-format)
          (should-not (string-match-p "loading" (format-mode-line header-line-format))))))))

(ert-deftest magit-dash-actionable/open-preserves-buffer-name ()
  "Opening actionable view keeps *magit-dash-actions* even alongside repos view."
  (cl-letf (((symbol-function 'magit-dash--populate-stats-async) #'ignore))
    (let ((repos-buf (get-buffer-create "*magit-dash-repos*"))
          (actions-buf nil)
          (magit-dash-repo-list nil))
      (unwind-protect
          (cl-letf (((symbol-function 'magit-dash--view-repos) (lambda (&rest _) nil))
                    ((symbol-function 'magit-dash--discover-worktrees) (lambda (&rest _) nil))
                    ((symbol-function 'magit-dash--prune-worktrees) (lambda (&rest _) nil))
                    ((symbol-function 'magit-dash-pr-status-collect-all-async)
                     (lambda (on-ok &rest _) (funcall on-ok nil) #'ignore))
                    ((symbol-function 'pop-to-buffer) (lambda (buf &rest _) buf)))
            (with-current-buffer repos-buf
              (magit-dash-mode)
              (should (bound-and-true-p dashux-mode)))
            (magit-dash-actionable-open)
            (setq actions-buf (get-buffer "*magit-dash-actions*"))
            (should (buffer-live-p actions-buf))
            (with-current-buffer actions-buf
              (should (string= (buffer-name) "*magit-dash-actions*"))
              (should (eq major-mode 'magit-dash-actionable-mode))
              (should-not (bound-and-true-p dashux-mode))
              (should header-line-format)
              ;; Direct mode re-activation (without `magit-dash--inhibit-dashux')
              ;; also restores `*magit-dash-actions*' rather than keeping dashux's name.
              (magit-dash-actionable-mode)
              (should (string= (buffer-name) "*magit-dash-actions*"))
              (should-not (bound-and-true-p dashux-mode))))
	(when (buffer-live-p repos-buf) (kill-buffer repos-buf))
	(when (buffer-live-p actions-buf) (kill-buffer actions-buf))))))

(ert-deftest magit-dash-actionable/tag-and-refresh-keep-actionable-view ()
  "Tagging or refreshing in actionable mode keeps the filtered view and header."
  (cl-letf (((symbol-function 'magit-dash--populate-stats-async) #'ignore))
    (let* ((dirty-repo (magit-dash-repo--make :name "dirty-repo" :path "/tmp/dirty-repo"))
           (clean-repo (magit-dash-repo--make :name "clean-repo" :path "/tmp/clean-repo"))
           (magit-dash-repo-list (list dirty-repo clean-repo))
           (magit-dash--repo-tags (make-hash-table :test #'equal))
           (view-repos-called nil)
           (buf (get-buffer-create "*magit-dash-actions*")))
      (unwind-protect
          (cl-letf (((symbol-function 'magit-dash--view-repos)
                     (lambda (&rest _) (setq view-repos-called t) nil))
                    ((symbol-function 'magit-dash--get-stats-fast)
                     (lambda (repo)
                       (if (eq repo dirty-repo)
                           '(:branch "main" :dirty t :ahead 0 :behind 0)
			 '(:branch "main" :dirty nil :ahead 0 :behind 0))))
                    ((symbol-function 'magit-dash--get-stats-fast)
                     (lambda (repo)
                       (if (eq repo dirty-repo)
                           '(:branch "main" :dirty t :ahead 0 :behind 0)
			 '(:branch "main" :dirty nil :ahead 0 :behind 0))))
                    ((symbol-function 'magit-dash--repo-tags-list)
                     (lambda (repo) (gethash (magit-dash-repo-path repo) magit-dash--repo-tags)))
                    ((symbol-function 'magit-dash--save-tags) #'ignore)
                    ((symbol-function 'completing-read) (lambda (&rest _) "focus"))
                    ((symbol-function 'magit-dash-pr-status-collect-all-async)
                     (lambda (on-ok &rest _) (funcall on-ok nil) #'ignore)))
            (with-current-buffer buf
              (magit-dash-actionable-mode)
              (magit-dash-actionable-refresh)
              (goto-char (point-min))
              (should (eq (tabulated-list-get-id) dirty-repo))
              (should (= (length tabulated-list-entries) 1))
              (magit-dash-add-tag)
              (should-not view-repos-called)
              (should (string= (buffer-name) "*magit-dash-actions*"))
              (should (eq major-mode 'magit-dash-actionable-mode))
              (should (= (length tabulated-list-entries) 1))
              (should (eq (tabulated-list-get-id) dirty-repo))
              (should header-line-format)
              (should-not (string-match-p "loading" (format-mode-line header-line-format)))))
	(when (buffer-live-p buf) (kill-buffer buf))))))

(ert-deftest magit-dash-actionable-refresh-renders-progress-and-cancels-previous ()
  "Rows render as accounts answer, and a new refresh cancels the previous one."
  (cl-letf (((symbol-function 'magit-dash--populate-stats-async) #'ignore))
    (with-temp-buffer
      (magit-dash-actionable-mode)
      (let ((magit-dash-repo-list nil)
            (on-progress nil)
            (cancelled 0))
	(cl-letf (((symbol-function 'magit-dash-pr-status-collect-all-async)
                   (lambda (_ok _err _dir _partial progress)
                     (setq on-progress progress)
                     (lambda () (setq cancelled (1+ cancelled))))))
          (magit-dash-actionable-refresh)
          (funcall on-progress
                   '((:repo "o/r" :number 1 :title "broken" :bucket fix-ci))
                   '("work: no response within 90s") 1)
          (should (= (length tabulated-list-entries) 1))
          (should (string-match-p "loading 1 more account…" header-line-format))
          (should (string-match-p "work: no response" header-line-format))
          (should (= cancelled 0))
          (magit-dash-actionable-refresh)
          (should (= cancelled 1)))))))

(ert-deftest magit-dash-actionable-refresh-drops-stale-async-results ()
  (cl-letf (((symbol-function 'magit-dash--populate-stats-async) #'ignore))
    (with-temp-buffer
      (magit-dash-actionable-mode)
      (let ((magit-dash-repo-list nil)
            (callbacks nil))
	(cl-letf (((symbol-function 'magit-dash-pr-status-collect-all-async)
                   (lambda (on-ok &rest _) (push on-ok callbacks) #'ignore)))
          (magit-dash-actionable-refresh)
          (magit-dash-actionable-refresh)
          ;; The first (stale) refresh completing must not render.
          (funcall (cadr callbacks)
                   '((:repo "o/r" :number 1 :title "old" :bucket fix-ci)))
          (should (null tabulated-list-entries))
          (funcall (car callbacks)
                   '((:repo "o/r" :number 2 :title "new" :bucket fix-ci)))
          (should (= (length tabulated-list-entries) 1)))))))

(ert-deftest magit-dash-actionable/refresh-does-not-corrupt-other-buffers ()
  "magit-dash-actionable-refresh from an arbitrary buffer does not overwrite it."
  (cl-letf (((symbol-function 'magit-dash--populate-stats-async) #'ignore))
    (with-temp-buffer
      (insert "original actionable text")
      (magit-dash-actionable-refresh)
      (should (equal (buffer-string) "original actionable text"))
      (should-not (bound-and-true-p tabulated-list-format)))))

(ert-deftest magit-dash-actionable/update-entry-keeps-actionable-view ()
  "Updating a row in `magit-dash-actionable-mode' does not switch to full dashux view."
  (with-temp-buffer
    (magit-dash-actionable-mode)
    (should-not (bound-and-true-p dashux-mode))
    (let* ((repo (magit-dash-repo--make :name "repo-a" :path "/tmp/repo-a"))
           (other (magit-dash-repo--make :name "repo-b" :path "/tmp/repo-b"))
           (magit-dash-repo-list (list repo other)))
      (cl-letf (((symbol-function 'magit-dash--get-stats-fast)
                 (lambda (r)
                   (if (equal (magit-dash-repo-path r) "/tmp/repo-a")
                       '(:ahead 1)
                     nil)))
                ((symbol-function 'magit-dash--all-repos)
                 (lambda () magit-dash-repo-list))
                ((symbol-function 'magit-dash--view-render)
                 (lambda (&rest _)
                   (ert-fail "Should not invoke full dashux view render"))))
        (magit-dash-actionable--render nil nil)
        (should (= (length tabulated-list-entries) 1))
        (magit-dash--update-entry repo)
        (should (= (length tabulated-list-entries) 1))
        (let ((dashux-mode t))
          (magit-dash--update-entry repo)
          (should (= (length tabulated-list-entries) 1)))
        (should (equal (magit-dash-repo-path (caar tabulated-list-entries))
                       "/tmp/repo-a"))))))

(ert-deftest magit-dash-actionable/menu-exposes-workflows ()
  "`magit-dash-actionable-menu' exposes workflow dispatch commands."
  (let* ((aw (transient-get-suffix 'magit-dash-actionable-menu "aw"))
         (ad (transient-get-suffix 'magit-dash-actionable-menu "ad"))
         (aw-plist (if (integerp (car aw)) (nth 2 aw) (cdr aw)))
         (ad-plist (if (integerp (car ad)) (nth 2 ad) (cdr ad))))
    (should aw)
    (should ad)
    (should (eq (plist-get aw-plist :command) 'magit-dash-agent-shell-workflow))
    (should (eq (plist-get ad-plist :command) 'magit-dash-dispatch-workflow))))

(provide 'test-magit-dash-actionable)
;;; test-magit-dash-actionable.el ends here
