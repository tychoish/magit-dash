;;; test-magit-dash-views.el --- Independent repository views -*- lexical-binding: t; -*-

;;; Commentary:
;; In-memory fixtures cover filtering, cache ownership, and refresh scope.

;;; Code:

(require 'ert)
(require 'magit-dash)

(defmacro magit-dash-views--fixture (&rest body)
  "Run BODY with two registered repositories and cached stats."
  (declare (indent 0) (debug t))
  `(let* ((first (magit-dash-repo--make :name "first" :path "/tmp/first" :tags '(work)))
          (second (magit-dash-repo--make :name "second" :path "/tmp/second" :tags '(personal)))
          (magit-dash-repo-list (list first second))
          (magit-dash-gh--cache (make-hash-table :test #'equal))
          (magit-dash-gh--cache-requests (make-hash-table :test #'equal))
          (dashux-saved-views nil))
     (with-temp-buffer
       (magit-dash-mode)
       (magit-dash-gh--cache-set "/tmp/first" :stats '(:branch "main" :ahead 1 :dirty t))
       (magit-dash-gh--cache-set "/tmp/second" :stats '(:branch "main" :ahead 0 :dirty nil))
       ,@body)))

(ert-deftest magit-dash-views-compose-clone-and-reset ()
  (magit-dash-views--fixture
    (dashux-add-clause '(tag + work))
    (magit-dash-filter-unpushed)
    (should (= 1 (length tabulated-list-entries)))
    (should (equal '((tag + work) (status + unpushed))
                   (dashux-state-clauses dashux--current)))
    (should-error (dashux-add-clause '(status + behind)) :type 'user-error)
    (let ((source (current-buffer))
          (clone (save-window-excursion (dashux-clone))))
      (unwind-protect
          (with-current-buffer clone
            (should (= 1 (length tabulated-list-entries)))
            (should-not (eq magit-dash--buffer-cache
                            (buffer-local-value 'magit-dash--buffer-cache source)))
            (magit-dash-gh--cache-set "/tmp/first" :stats '(:branch "new" :ahead 5))
            (dashux-reset-to-base)
            (should (= 1 (length tabulated-list-entries)))
            (should (equal "main"
                           (plist-get
                            (plist-get (map-elt (buffer-local-value 'magit-dash--buffer-cache source)
                                                "/tmp/first") :stats)
                            :branch))))
        (kill-buffer clone)))))

(ert-deftest magit-dash-views-refresh-only-visible-repositories ()
  (magit-dash-views--fixture
    (dashux-add-clause '(tag + work))
    (let ((worktrees (symbol-function 'magit-dash--discover-worktrees))
          (submodules (symbol-function 'magit-dash--discover-submodules))
          (refresh (symbol-function 'magit-dash--refresh-repos))
          seen)
      (unwind-protect
          (progn
            (fset 'magit-dash--discover-worktrees (lambda (repos) (push repos seen)))
            (fset 'magit-dash--discover-submodules
                  (lambda (_callback repos) (push repos seen) nil))
            (fset 'magit-dash--refresh-repos
                  (lambda (repos _force _quiet done buffer)
                    (should (eq buffer (current-buffer)))
                    (push repos seen) (funcall done) nil))
            (magit-dash-refresh)
            (should (= 3 (length seen)))
            (should (seq-every-p (lambda (repos) (equal repos (list first))) seen)))
        (fset 'magit-dash--discover-worktrees worktrees)
        (fset 'magit-dash--discover-submodules submodules)
        (fset 'magit-dash--refresh-repos refresh)))))

(ert-deftest magit-dash-views-request-tokens-and-hard-refresh-are-independent ()
  (magit-dash-views--fixture
    (dashux-add-clause '(tag + work))
    (let* ((source (current-buffer))
           (first-token (magit-dash-gh--cache-request "/tmp/first" :stats))
           (clone (save-window-excursion (dashux-clone)))
           (refresh (symbol-function 'magit-dash-refresh)))
      (unwind-protect
          (progn
            (with-current-buffer clone
              (let ((second-token (magit-dash-gh--cache-request "/tmp/first" :stats)))
                (magit-dash-gh--cache-set-if-current
                 "/tmp/first" :stats '(:branch "clone" :ahead 2) second-token)))
            (magit-dash-gh--cache-set-if-current
             "/tmp/first" :stats '(:branch "source" :ahead 1) first-token)
            (should (equal "source" (plist-get (magit-dash-gh--cache-get "/tmp/first" :stats) :branch)))
            (with-current-buffer clone
              (should (equal "clone" (plist-get (magit-dash-gh--cache-get "/tmp/first" :stats) :branch))))
            (fset 'magit-dash-refresh #'ignore)
            (magit-dash-hard-refresh)
            (should (map-elt magit-dash--buffer-cache "/tmp/second"))
            (with-current-buffer clone
              (should (map-elt magit-dash--buffer-cache "/tmp/first")))
            (should (eq source (current-buffer))))
        (fset 'magit-dash-refresh refresh)
        (kill-buffer clone)))))

(ert-deftest magit-dash-views-refreshed-stats-reapply-filter ()
  (magit-dash-views--fixture
    (dashux-add-clause '(status + dirty))
    (should (= 1 (length tabulated-list-entries)))
    (magit-dash-gh--cache-set "/tmp/first" :stats '(:branch "main" :dirty nil))
    (magit-dash--update-entry first)
    (should-not tabulated-list-entries)))

(ert-deftest magit-dash-views-fold-worktrees ()
  (let* ((parent (magit-dash-repo--make :name "parent" :path "/tmp/parent/"))
         (wt (magit-dash-repo--make :name "wt" :path "/tmp/parent-wt/"
                                    :parent "/tmp/parent/" :worktree t))
         (other (magit-dash-repo--make :name "other" :path "/tmp/other/"))
         (magit-dash-repo-list (list parent wt other))
         (magit-dash-columns '((name . t))))
    (with-temp-buffer
      (magit-dash-mode)
      (magit-dash--view-render (dashux-state-create))
      (should (= 3 (length tabulated-list-entries)))
      (goto-char (point-min))
      (should (magit-dash--goto-path "/tmp/parent/"))
      ;; No fold arrow for repos with worktrees; worktree uses indented basename.
      (should-not (string-match-p "[▾▸]" (buffer-string)))
      (should (string-match-p "^parent" (buffer-string)))
      (should (string-match-p "^  parent-wt" (buffer-string)))
      ;; Collapsing behavior remains active.
      (dashux-toggle-fold)
      (should (= 2 (length tabulated-list-entries)))
      (should-not (string-match-p "parent-wt" (buffer-string)))
      (dashux-toggle-fold)
      (should (= 3 (length tabulated-list-entries)))
      (should (string-match-p "^  parent-wt" (buffer-string))))))

(provide 'test-magit-dash-views)
;;; test-magit-dash-views.el ends here
