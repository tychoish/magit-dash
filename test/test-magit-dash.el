;;; test-magit-dash.el --- ERT tests for magit-dash -*- lexical-binding: t; no-byte-compile: t; -*-

;; Run inside a live Emacs session:
;;   (ert "^magit-dash/")
;;
;; Batch run:
;;   emacs --batch -l test/test-helper.el \
;;     -l test/test-magit-dash.el \
;;     --eval '(ert-run-tests-batch-and-exit "magit-dash/")'

(require 'ert)
(require 'cl-lib)
(require 'map)
(require 'magit-dash)
(require 'magit-dash-pr)
(require 'magit-dash-pr-cache)
(require 'magit-dash-global)

;;;; stale row dimming

(ert-deftest magit-dash/row-stale-p-thresholds ()
  "Old rows are stale; fresh, future-dated, and unrecorded rows are not."
  (let ((now 1000000.0)
        (limit (magit-dash-pr-cache-stale-seconds)))
    (should (magit-dash--row-stale-p (list :fetched-at (- now limit 1)) now))
    (should-not (magit-dash--row-stale-p (list :fetched-at (- now 5)) now))
    (should-not (magit-dash--row-stale-p (list :fetched-at (+ now 9999)) now))
    (should-not (magit-dash--row-stale-p (list :branch "…") now))))

(ert-deftest magit-dash/dim-cells-applies-stale-face ()
  "Dimming adds `magit-dash-stale' to string cells without mutating inputs."
  (let* ((orig (propertize "x" 'face 'bold))
         (out (magit-dash--dim-cells (vector orig 3)))
         (face (flatten-tree (get-text-property 0 'face (aref out 0)))))
    (should (memq 'magit-dash-stale face))
    (should (memq 'bold face))
    (should (equal 'bold (get-text-property 0 'face orig)))
    (should (= 3 (aref out 1)))))

(ert-deftest magit-dash/build-entry-dims-only-stale-rows ()
  "build-entry dims a stale fixture row and leaves fresh/future rows alone."
  (let ((repo (magit-dash-repo--make :name "r" :path "/tmp/stale-fixture-r"))
        (limit (magit-dash-pr-cache-stale-seconds))
        (stats nil))
    (cl-letf (((symbol-function 'magit-dash--get-stats-fast)
               (lambda (_r) stats)))
      (let ((dimmed-p (lambda (s)
                        (setq stats s)
                        (let ((cell (aref (cadr (magit-dash--build-entry repo)) 0)))
                          (memq 'magit-dash-stale
                                (flatten-tree (get-text-property 0 'face cell)))))))
        (should (funcall dimmed-p (list :branch "m" :fetched-at (- (float-time) limit 60))))
        (should-not (funcall dimmed-p (list :branch "m" :fetched-at (float-time))))
        (should-not (funcall dimmed-p (list :branch "m" :fetched-at (+ (float-time) 99999))))
        (should-not (funcall dimmed-p (list :branch "m")))))))

;;;; stale row dimming: :fetched-at and stacking

(defun magit-dash-test--face-count (str face)
  "Count FACE occurrences across all face segments of STR."
  (let ((pos 0)
        (total 0))
    (while pos
      (let ((next (next-single-property-change pos 'face str)))
        (setq total (+ total
                       (length (seq-filter
                                (lambda (f) (eq f face))
                                (flatten-tree (get-text-property pos 'face str))))))
        (setq pos next)))
    total))

(ert-deftest magit-dash/collect-stats-sets-fetched-at ()
  "Synchronous collect-stats records :fetched-at as the current time."
  (let ((repo (magit-dash-repo--make :name "test" :path "/tmp/test"))
        (before (float-time)))
    (cl-letf (((symbol-function 'magit-git-string) (lambda (&rest _) nil))
              ((symbol-function 'magit-git-lines) (lambda (&rest _) nil))
              ((symbol-function 'magit-dash--fetch-age) (lambda (_) nil))
              ((symbol-function 'magit-dash--head-hash) (lambda (_) "abc")))
      (let* ((magit-dash--stats-cache (make-hash-table :test #'equal))
             (stats (magit-dash--collect-stats repo)))
        (should (numberp (plist-get stats :fetched-at)))
        (should (>= (plist-get stats :fetched-at) before))
        (should (<= (plist-get stats :fetched-at) (float-time)))))))

(ert-deftest magit-dash/collect-stats-async-sets-fetched-at ()
  "Asynchronous collect-stats records :fetched-at when the callback fires."
  (let ((repo (magit-dash-repo--make :name "test" :path "/tmp/test"))
        (before (float-time))
        (result nil))
    (cl-letf (((symbol-function 'magit-dash-gh--cache-request) (lambda (&rest _) 'tok))
              ((symbol-function 'magit-dash-gh--cache-set-if-current) #'ignore)
              ((symbol-function 'magit-dash--run-git)
               (lambda (_path _args on-success &optional _on-error)
                 (funcall on-success "")))
              ((symbol-function 'magit-dash--fetch-age) (lambda (_) nil))
              ((symbol-function 'magit-dash--head-hash) (lambda (_) "abc")))
      (magit-dash--collect-stats-async repo (lambda (stats) (setq result stats)))
      (should (numberp (plist-get result :fetched-at)))
      (should (>= (plist-get result :fetched-at) before))
      (should (<= (plist-get result :fetched-at) (float-time))))))

(ert-deftest magit-dash/reused-stats-keep-original-fetched-at ()
  "Building rows from a cached stats plist leaves its :fetched-at untouched."
  (let* ((repo (magit-dash-repo--make :name "r" :path "/tmp/stale-fixture-r"))
         (old (- (float-time) (magit-dash-pr-cache-stale-seconds) 60))
         (stats (list :branch "m" :fetched-at old)))
    (cl-letf (((symbol-function 'magit-dash--get-stats-fast) (lambda (_r) stats)))
      (magit-dash--build-entry repo)
      (magit-dash--build-entry repo))
    (should (= old (plist-get stats :fetched-at)))
    (should (magit-dash--row-stale-p stats))))

(ert-deftest magit-dash/repeated-rebuild-does-not-stack-stale-face ()
  "Rebuilding a stale row repeatedly applies `magit-dash-stale' once per cell."
  (let* ((repo (magit-dash-repo--make :name "r" :path "/tmp/stale-fixture-r"))
         (stats (list :branch "m"
                      :fetched-at (- (float-time) (magit-dash-pr-cache-stale-seconds) 60))))
    (cl-letf (((symbol-function 'magit-dash--get-stats-fast) (lambda (_r) stats))
              ((symbol-function 'magit-dash--active-columns)
               (lambda () '(name branch))))
      (dotimes (_ 3)
        (let ((cells (cadr (magit-dash--build-entry repo))))
          (should (= 1 (magit-dash-test--face-count (aref cells 0) 'magit-dash-stale)))
          (should (= 1 (magit-dash-test--face-count (aref cells 1) 'magit-dash-stale))))))))

(ert-deftest magit-dash/dimming-applies-to-non-first-column ()
  "A stale row dims non-first columns, and a fresh row does not."
  (let* ((repo (magit-dash-repo--make :name "r" :path "/tmp/stale-fixture-r"))
         (stats (list :branch "m" :fetched-at (float-time))))
    (cl-letf (((symbol-function 'magit-dash--get-stats-fast) (lambda (_r) stats))
              ((symbol-function 'magit-dash--active-columns)
               (lambda () '(name branch))))
      (should (= 0 (magit-dash-test--face-count
                    (aref (cadr (magit-dash--build-entry repo)) 1) 'magit-dash-stale)))
      (setq stats (list :branch "m"
                        :fetched-at (- (float-time)
                                       (magit-dash-pr-cache-stale-seconds) 60)))
      (should (= 1 (magit-dash-test--face-count
                    (aref (cadr (magit-dash--build-entry repo)) 1) 'magit-dash-stale))))))

;;;; magit-dash-register

(ert-deftest magit-dash/register-adds-to-list ()
  "register creates a struct and prepends it to `magit-dash-repo-list'."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "foo" :path "/tmp/foo")
    (should (= 1 (length magit-dash-repo-list)))
    (let ((r (car magit-dash-repo-list)))
      (should (magit-dash-repo-p r))
      (should (equal "foo" (magit-dash-repo-name r)))
      (should (equal "/tmp/foo" (magit-dash-repo-path r))))))

(ert-deftest magit-dash/register-expands-path ()
  "register expands the path with `expand-file-name'."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "bar" :path "~/bar")
    (should (string-prefix-p "/" (magit-dash-repo-path (car magit-dash-repo-list))))))

(ert-deftest magit-dash/register-replaces-existing ()
  "Registering the same name replaces the previous entry."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "dup" :path "/tmp/dup1")
    (magit-dash-register :name "dup" :path "/tmp/dup2")
    (should (= 1 (length magit-dash-repo-list)))
    (should (equal "/tmp/dup2" (magit-dash-repo-path (car magit-dash-repo-list))))))

(ert-deftest magit-dash/register-multiple ()
  "Multiple distinct names accumulate in the list."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "a" :path "/tmp/a")
    (magit-dash-register :name "b" :path "/tmp/b")
    (should (= 2 (length magit-dash-repo-list)))))

(ert-deftest magit-dash/register-defaults ()
  "Registering with only name+path yields correct defaults for new fields."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "r" :path "/tmp/r")
    (let ((r (car magit-dash-repo-list)))
      (should (null (magit-dash-repo-include-prs r)))
      (should (null (magit-dash-repo-auto-fetch r)))
      (should (null (magit-dash-repo-auto-pull r)))
      (should (null (magit-dash-repo-auto-commit r)))
      (should (null (magit-dash-repo-auto-push r)))
      (should (null (magit-dash-repo-hooks r)))
      (should (null (magit-dash-repo-tags r)))
      (should (null (magit-dash-repo-commands r)))
      (should (null (magit-dash-repo-sort-hint r)))
      (should (null (magit-dash-repo-worktree r))))))

(ert-deftest magit-dash/register-worktree ()
  ":worktree t is stored correctly."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "r" :path "/tmp/r" :worktree t)
    (should (eq t (magit-dash-repo-worktree (car magit-dash-repo-list))))))

(ert-deftest magit-dash/register-include-prs-true ()
  ":include-prs t is stored correctly."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "r" :path "/tmp/r" :include-prs t)
    (should (eq t (magit-dash-repo-include-prs (car magit-dash-repo-list))))))

(ert-deftest magit-dash/register-auto-fetch ()
  ":auto-fetch t is stored correctly."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "r" :path "/tmp/r" :auto-fetch t)
    (should (magit-dash-repo-auto-fetch (car magit-dash-repo-list)))))

(ert-deftest magit-dash/register-auto-pull ()
  ":auto-pull t is stored correctly."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "r" :path "/tmp/r" :auto-pull t)
    (should (magit-dash-repo-auto-pull (car magit-dash-repo-list)))))

(ert-deftest magit-dash/register-auto-push ()
  ":auto-push t is stored correctly."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "r" :path "/tmp/r" :auto-push t)
    (should (magit-dash-repo-auto-push (car magit-dash-repo-list)))))

(ert-deftest magit-dash/auto-sync-steps-fetch-only ()
  ":auto-fetch produces a single fetch step."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "r" :path "/tmp/r" :auto-fetch t)
    (let ((steps (magit-dash--auto-sync-op-symbols (car magit-dash-repo-list))))
      (should (= 1 (length steps)))
      (should (eq :fetch (car steps))))))

(ert-deftest magit-dash/auto-sync-steps-pull-implies-fetch ()
  ":auto-pull produces fetch then pull steps."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "r" :path "/tmp/r" :auto-pull t)
    (let ((steps (magit-dash--auto-sync-op-symbols (car magit-dash-repo-list))))
      (should (= 2 (length steps)))
      (should (eq :fetch (car steps)))
      (should (eq :pull (cadr steps))))))

(ert-deftest magit-dash/register-tags ()
  ":tags list of symbols is stored correctly."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "r" :path "/tmp/r" :tags '(work personal))
    (should (equal '(work personal) (magit-dash-repo-tags (car magit-dash-repo-list))))))

(ert-deftest magit-dash/register-auto-commit-bool ()
  ":auto-commit t is stored correctly."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "r" :path "/tmp/r" :auto-commit t)
    (should (eq t (magit-dash-repo-auto-commit (car magit-dash-repo-list))))))

(ert-deftest magit-dash/register-auto-commit-function ()
  ":auto-commit function is stored correctly."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "r" :path "/tmp/r" :auto-commit #'ignore)
    (should (eq #'ignore (magit-dash-repo-auto-commit (car magit-dash-repo-list))))))

(ert-deftest magit-dash/register-commands ()
  ":commands alist is stored correctly."
  (let ((magit-dash-repo-list nil)
        (cmds '(("run tests" . my-test-fn) ("lint" . my-lint-fn))))
    (magit-dash-register :name "r" :path "/tmp/r" :commands cmds)
    (should (equal cmds (magit-dash-repo-commands (car magit-dash-repo-list))))))

(ert-deftest magit-dash/register-sort-hint ()
  ":sort-hint number is stored correctly."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "r" :path "/tmp/r" :sort-hint 10)
    (should (= 10 (magit-dash-repo-sort-hint (car magit-dash-repo-list))))))

(ert-deftest magit-dash/register-clone-url ()
  ":clone-url and :remote-url are stored in magit-dash-repo-clone-url."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "r1" :path "/tmp/r1" :clone-url "https://github.com/user/r1.git")
    (should (equal "https://github.com/user/r1.git" (magit-dash-repo-clone-url (car magit-dash-repo-list))))
    (magit-dash-register :name "r2" :path "/tmp/r2" :remote-url "git@github.com:user/r2.git")
    (should (equal "git@github.com:user/r2.git" (magit-dash-repo-remote-url (car magit-dash-repo-list))))))

(ert-deftest magit-dash/register-repo-upstream ()
  ":repo stores the path/url of the upstream repository."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "r1" :path "/tmp/r1" :repo "/srv/git/r1.git")
    (should (equal "/srv/git/r1.git" (magit-dash-repo-repo (car magit-dash-repo-list))))
    (should (equal "/srv/git/r1.git" (magit-dash-repo-upstream-repo (car magit-dash-repo-list))))
    (should (equal "/srv/git/r1.git" (magit-dash-repo-upstream (car magit-dash-repo-list))))))

(ert-deftest magit-dash/register-upstream-repo-and-branch ()
  ":upstream-repo and :upstream-branch store dedicated upstream info."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "r1" :path "/tmp/r1"
                         :upstream-repo "git@github.com:upstream/r1.git"
                         :upstream-branch "master")
    (should (equal "git@github.com:upstream/r1.git"
                   (magit-dash-repo-upstream-repo (car magit-dash-repo-list))))
    (should (equal "master"
                   (magit-dash-repo-upstream-branch (car magit-dash-repo-list))))
    (should (magit-dash--repo-has-upstream-repo-p))))

(ert-deftest magit-dash/register-expands-local-repo-path ()
  ":repo expands local file paths but preserves URLs."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "r1" :path "/tmp/r1" :repo "~/upstream/r1")
    (should (string-prefix-p "/" (magit-dash-repo-repo (car magit-dash-repo-list))))
    (magit-dash-register :name "r2" :path "/tmp/r2" :repo "git@github.com:user/r2.git")
    (should (equal "git@github.com:user/r2.git" (magit-dash-repo-repo (car magit-dash-repo-list))))
    (magit-dash-register :name "r3" :path "/tmp/r3" :repo "https://github.com/user/r3.git")
    (should (equal "https://github.com/user/r3.git" (magit-dash-repo-repo (car magit-dash-repo-list))))))

(ert-deftest magit-dash/register-batch-defaults-and-overrides ()
  "magit-dash-register-batch applies defaults and merges overrides key-by-key."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register-batch
     :root-path "/srv/projects"
     :defaults '(:include-ci t
                 :sort-hint 7
                 :repo-format "git@github.com:test/%s.git"
                 :auto-pull t)
     :repos '((:name "alpha")
              (:name "beta" :sort-hint 3 :include-prs t)
              (:name "gamma" :path "/custom/gamma" :repo "git@github.com:special/gamma.git")))
    (should (= 3 (length magit-dash-repo-list)))
    (let ((r-alpha (seq-find (lambda (r) (equal (magit-dash-repo-name r) "alpha")) magit-dash-repo-list))
          (r-beta  (seq-find (lambda (r) (equal (magit-dash-repo-name r) "beta")) magit-dash-repo-list))
          (r-gamma (seq-find (lambda (r) (equal (magit-dash-repo-name r) "gamma")) magit-dash-repo-list)))
      (should (equal (magit-dash-repo-path r-alpha) "/srv/projects/alpha"))
      (should (equal (magit-dash-repo-repo r-alpha) "git@github.com:test/alpha.git"))
      (should (eq (magit-dash-repo-include-ci r-alpha) t))
      (should (= (magit-dash-repo-sort-hint r-alpha) 7))
      (should (null (magit-dash-repo-include-prs r-alpha)))

      (should (equal (magit-dash-repo-path r-beta) "/srv/projects/beta"))
      (should (equal (magit-dash-repo-repo r-beta) "git@github.com:test/beta.git"))
      (should (eq (magit-dash-repo-include-ci r-beta) t))
      (should (= (magit-dash-repo-sort-hint r-beta) 3))
      (should (eq (magit-dash-repo-include-prs r-beta) t))

      (should (equal (magit-dash-repo-path r-gamma) "/custom/gamma"))
      (should (equal (magit-dash-repo-repo r-gamma) "git@github.com:special/gamma.git"))
      (should (eq (magit-dash-repo-include-ci r-gamma) t))
      (should (= (magit-dash-repo-sort-hint r-gamma) 7)))))

(ert-deftest magit-dash/register-batch-additive ()
  "magit-dash-register-batch skips repositories already present in magit-dash-repo-list."
  (let ((magit-dash-repo-list nil))
    ;; Explicit registration first
    (magit-dash-register :name "alpha" :path "/srv/projects/alpha" :sort-hint 1 :repo "git@github.com:explicit/alpha.git")
    ;; Batch registration should not overwrite alpha
    (magit-dash-register-batch
     :root-path "/srv/projects"
     :defaults '(:sort-hint 10 :repo-format "git@github.com:batch/%s.git")
     :repos '((:name "alpha")
              (:name "beta")))
    (should (= 2 (length magit-dash-repo-list)))
    (let ((r-alpha (seq-find (lambda (r) (equal (magit-dash-repo-name r) "alpha")) magit-dash-repo-list))
          (r-beta  (seq-find (lambda (r) (equal (magit-dash-repo-name r) "beta")) magit-dash-repo-list)))
      (should (= (magit-dash-repo-sort-hint r-alpha) 1))
      (should (equal (magit-dash-repo-repo r-alpha) "git@github.com:explicit/alpha.git"))
      (should (= (magit-dash-repo-sort-hint r-beta) 10)))))

(ert-deftest magit-dash/register-batch-ignore ()
  "magit-dash-register-batch respects :ignore t in repo spec."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register-batch
     :root-path "/srv/projects"
     :defaults '(:sort-hint 5)
     :repos '((:name "alpha")
              (:name "ignored" :ignore t)
              (:name "beta")))
    (should (= 2 (length magit-dash-repo-list)))
    (should (seq-find (lambda (r) (equal (magit-dash-repo-name r) "alpha")) magit-dash-repo-list))
    (should (seq-find (lambda (r) (equal (magit-dash-repo-name r) "beta")) magit-dash-repo-list))
    (should-not (seq-find (lambda (r) (equal (magit-dash-repo-name r) "ignored")) magit-dash-repo-list))))

(ert-deftest magit-dash/register-directory-matches-explicit ()
  "A directory of three repositories with one exception matches three explicit calls."
  (let* ((tmp (make-temp-file "magit-dash-test-dir-" t))
         (repo-a (expand-file-name "repo-a" tmp))
         (repo-b (expand-file-name "repo-b" tmp))
         (repo-c (expand-file-name "repo-c" tmp))
         (non-repo (expand-file-name "non-repo" tmp))
         dir-repos explicit-repos)
    (unwind-protect
        (progn
          (make-directory (expand-file-name ".git" repo-a) t)
          (make-directory (expand-file-name ".git" repo-b) t)
          (make-directory (expand-file-name ".git" repo-c) t)
          (make-directory non-repo t) ; directory without .git should be ignored

          ;; 1. Register via directory
          (let ((magit-dash-repo-list nil))
            (magit-dash-register-directory
             tmp
             :defaults '(:include-ci t
                         :sort-hint 5
                         :repo-format "git@github.com:test/%s.git")
             :exceptions '(("repo-b" :sort-hint 2 :include-prs t :repo "git@github.com:custom/repo-b.git")))
            (setq dir-repos magit-dash-repo-list))

          ;; 2. Register via explicit calls
          (let ((magit-dash-repo-list nil))
            (magit-dash-register
             :name "repo-a"
             :path repo-a
             :include-ci t
             :sort-hint 5
             :repo "git@github.com:test/repo-a.git")
            (magit-dash-register
             :name "repo-b"
             :path repo-b
             :include-ci t
             :sort-hint 2
             :include-prs t
             :repo "git@github.com:custom/repo-b.git")
            (magit-dash-register
             :name "repo-c"
             :path repo-c
             :include-ci t
             :sort-hint 5
             :repo "git@github.com:test/repo-c.git")
            (setq explicit-repos magit-dash-repo-list))

          ;; Compare results
          (should (= (length dir-repos) 3))
          (should (= (length explicit-repos) 3))
          ;; Sorting by name to ensure stable comparison regardless of registration order
          (let ((sort-fn (lambda (r1 r2) (string< (magit-dash-repo-name r1) (magit-dash-repo-name r2)))))
            (should (equal (sort (copy-sequence dir-repos) sort-fn)
                           (sort (copy-sequence explicit-repos) sort-fn)))))
      (delete-directory tmp t))))

(ert-deftest magit-dash/register-directory-additive ()
  "magit-dash-register-directory skips repositories already registered explicitly."
  (let* ((tmp (make-temp-file "magit-dash-test-additive-" t))
         (repo-a (expand-file-name "repo-a" tmp))
         (repo-b (expand-file-name "repo-b" tmp)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name ".git" repo-a) t)
          (make-directory (expand-file-name ".git" repo-b) t)
          (let ((magit-dash-repo-list nil))
            ;; Explicit call first with custom sort-hint
            (magit-dash-register :name "repo-a" :path repo-a :sort-hint 1 :repo "git@github.com:explicit/repo-a.git")
            (magit-dash-register-directory
             tmp
             :defaults '(:sort-hint 10 :repo-format "git@github.com:auto/%s.git"))
            (should (= 2 (length magit-dash-repo-list)))
            (let ((r-a (seq-find (lambda (r) (equal (magit-dash-repo-name r) "repo-a")) magit-dash-repo-list))
                  (r-b (seq-find (lambda (r) (equal (magit-dash-repo-name r) "repo-b")) magit-dash-repo-list)))
              (should (= (magit-dash-repo-sort-hint r-a) 1))
              (should (equal (magit-dash-repo-repo r-a) "git@github.com:explicit/repo-a.git"))
              (should (= (magit-dash-repo-sort-hint r-b) 10)))))
      (delete-directory tmp t))))

;;;; magit-dash--sorted-repos

(ert-deftest magit-dash/sorted-repos-by-hint ()
  "Repos with sort-hints are ordered numerically."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1" :sort-hint 20))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2" :sort-hint 5))
         (r3 (magit-dash-repo--make :name "r3" :path "/tmp/r3" :sort-hint 10))
         (sorted (magit-dash--sorted-repos (list r1 r2 r3))))
    (should (equal "r2" (magit-dash-repo-name (nth 0 sorted))))
    (should (equal "r3" (magit-dash-repo-name (nth 1 sorted))))
    (should (equal "r1" (magit-dash-repo-name (nth 2 sorted))))))

(ert-deftest magit-dash/sorted-repos-hinted-before-unhinted ()
  "Repos with sort-hints appear before those without."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1"))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2" :sort-hint 1))
         (sorted (magit-dash--sorted-repos (list r1 r2))))
    (should (equal "r2" (magit-dash-repo-name (nth 0 sorted))))
    (should (equal "r1" (magit-dash-repo-name (nth 1 sorted))))))

(ert-deftest magit-dash/sorted-repos-unhinted-preserve-order ()
  "Repos without sort-hints preserve their relative order."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1"))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2"))
         (sorted (magit-dash--sorted-repos (list r1 r2))))
    (should (equal "r1" (magit-dash-repo-name (nth 0 sorted))))
    (should (equal "r2" (magit-dash-repo-name (nth 1 sorted))))))

;;;; magit-dash--format-age

(ert-deftest magit-dash/format-age-nil ()
  (should (equal "┄" (magit-dash--format-age nil))))

(ert-deftest magit-dash/format-age-seconds ()
  (should (equal "30s" (magit-dash--format-age 30.0))))

(ert-deftest magit-dash/format-age-minutes ()
  (should (equal "5m" (magit-dash--format-age 300.0))))

(ert-deftest magit-dash/format-age-hours ()
  (should (equal "2h" (magit-dash--format-age 7200.0))))

(ert-deftest magit-dash/format-age-days ()
  (should (equal "3d" (magit-dash--format-age (* 3 86400.0)))))

(ert-deftest magit-dash/format-age-boundary-59s ()
  "59 seconds formats as seconds."
  (should (equal "59s" (magit-dash--format-age 59.0))))

(ert-deftest magit-dash/format-age-boundary-60s ()
  "60 seconds formats as 1 minute."
  (should (equal "1m" (magit-dash--format-age 60.0))))

;;;; magit-dash--repo-is-pr-p

(ert-deftest magit-dash/repo-is-pr-p-worktree-dir-name ()
  "Worktree dirs named pr-N or foo-pr-N count as PRs; others do not."
  (cl-letf (((symbol-function 'magit-dash-gh--cache-get) #'ignore))
    (seq-do
     (lambda (case)
       (should (eq (car case)
                   (and (magit-dash--repo-is-pr-p
                         (magit-dash-repo--make :name "x" :path (cdr case)
                                                :worktree t :branch "main")
                         nil)
                        t))))
     '((t . "/tmp/r/.wt/pr-12163")
       (t . "/tmp/r/.wt/r-pr-12163/")
       (nil . "/tmp/r/.wt/fix-typo")
       (nil . "/tmp/r/.wt/improve-12")))))

;;;; magit-dash--format-status

(ert-deftest magit-dash/format-status-all-clean ()
  "All-zero/nil returns empty string."
  (should (equal "" (magit-dash--format-status 0 0 nil))))

(ert-deftest magit-dash/format-status-dirty-only ()
  "Dirty with no divergence shows only \"!\"."
  (should (equal "!" (substring-no-properties
                      (magit-dash--format-status 0 0 t)))))

(ert-deftest magit-dash/format-status-ahead-only ()
  "Ahead count shows ↑N."
  (should (equal "↑3" (substring-no-properties
                       (magit-dash--format-status 3 0 nil)))))

(ert-deftest magit-dash/format-status-behind-only ()
  "Behind count shows ↓N."
  (should (equal "↓5" (substring-no-properties
                       (magit-dash--format-status 0 5 nil)))))

(ert-deftest magit-dash/format-status-all-set ()
  "All three indicators appear in order ↑ ↓ ! separated by spaces."
  (should (equal "↑2 ↓3 !" (substring-no-properties
                             (magit-dash--format-status 2 3 t)))))

;;;; magit-dash--head-hash

(ert-deftest magit-dash/head-hash-nonexistent-path ()
  "head-hash returns nil for a path with no .git/HEAD."
  (should (null (magit-dash--head-hash "/tmp/nonexistent-no-git-here"))))

;;;; gitlink resolution: worktrees and submodules
;;
;; A linked worktree's PATH/.git is a *file* containing "gitdir: ..." that
;; points at a private directory (own HEAD) whose "commondir" file points
;; back at the main repo's real .git (shared FETCH_HEAD/refs).  A
;; submodule's PATH/.git is likewise a file, pointing at a self-contained
;; module directory with no commondir.  `magit-dash--fetch-age' and
;; `magit-dash--head-hash' used to assume PATH/.git was always a plain
;; directory, so both silently returned nil for worktrees and submodules.

(defun magit-dash-test--write-file (path content)
  "Write CONTENT to PATH, creating parent directories as needed."
  (make-directory (file-name-directory path) t)
  (with-temp-file path (insert content)))

(ert-deftest magit-dash/resolve-git-dir-plain-repo ()
  "resolve-git-dir returns PATH/.git as-is when it is already a directory."
  (let ((root (make-temp-file "magit-dash-test-" t)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name ".git" root))
          (should (equal (expand-file-name ".git" root)
                         (magit-dash--resolve-git-dir root))))
      (delete-directory root t))))

(ert-deftest magit-dash/resolve-git-dir-follows-worktree-gitlink ()
  "resolve-git-dir follows a worktree's \"gitdir: ...\" pointer file."
  (let ((root (make-temp-file "magit-dash-test-" t)))
    (unwind-protect
        (let* ((private-dir (expand-file-name "main/.git/worktrees/wt" root))
               (wt-checkout (expand-file-name "wt-checkout" root)))
          (make-directory private-dir t)
          (magit-dash-test--write-file
           (expand-file-name ".git" wt-checkout)
           (format "gitdir: %s\n" private-dir))
          (should (equal private-dir (magit-dash--resolve-git-dir wt-checkout))))
      (delete-directory root t))))

(ert-deftest magit-dash/resolve-common-git-dir-follows-commondir ()
  "resolve-common-git-dir follows a worktree's private dir to the shared common dir."
  (let ((root (make-temp-file "magit-dash-test-" t)))
    (unwind-protect
        (let* ((main-git-dir (expand-file-name "main/.git" root))
               (private-dir (expand-file-name "main/.git/worktrees/wt" root))
               (wt-checkout (expand-file-name "wt-checkout" root)))
          (make-directory private-dir t)
          (magit-dash-test--write-file
           (expand-file-name ".git" wt-checkout)
           (format "gitdir: %s\n" private-dir))
          (magit-dash-test--write-file
           (expand-file-name "commondir" private-dir)
           "../..\n")
          (should (equal main-git-dir
                         (magit-dash--resolve-common-git-dir wt-checkout))))
      (delete-directory root t))))

(ert-deftest magit-dash/resolve-common-git-dir-no-commondir-returns-git-dir ()
  "resolve-common-git-dir returns the resolved git-dir as-is when there is no commondir.
Covers plain repos and submodules, whose module directory is self-contained."
  (let ((root (make-temp-file "magit-dash-test-" t)))
    (unwind-protect
        (let ((module-dir (expand-file-name "main/.git/modules/subm" root))
              (subm-checkout (expand-file-name "subm-checkout" root)))
          (make-directory module-dir t)
          (magit-dash-test--write-file
           (expand-file-name ".git" subm-checkout)
           (format "gitdir: %s\n" module-dir))
          (should (equal module-dir
                         (magit-dash--resolve-common-git-dir subm-checkout))))
      (delete-directory root t))))

(ert-deftest magit-dash/fetch-age-non-nil-for-worktree ()
  "fetch-age reads the shared FETCH_HEAD via the worktree's commondir, not PATH/.git."
  (let ((root (make-temp-file "magit-dash-test-" t)))
    (unwind-protect
        (let* ((main-git-dir (expand-file-name "main/.git" root))
               (private-dir (expand-file-name "main/.git/worktrees/wt" root))
               (wt-checkout (expand-file-name "wt-checkout" root)))
          (make-directory private-dir t)
          (magit-dash-test--write-file
           (expand-file-name ".git" wt-checkout)
           (format "gitdir: %s\n" private-dir))
          (magit-dash-test--write-file (expand-file-name "commondir" private-dir) "../..\n")
          (magit-dash-test--write-file (expand-file-name "FETCH_HEAD" main-git-dir) "irrelevant\n")
          (should (numberp (magit-dash--fetch-age wt-checkout))))
      (delete-directory root t))))

(ert-deftest magit-dash/fetch-age-non-nil-for-submodule ()
  "fetch-age reads FETCH_HEAD from a submodule's resolved module directory."
  (let ((root (make-temp-file "magit-dash-test-" t)))
    (unwind-protect
        (let ((module-dir (expand-file-name "main/.git/modules/subm" root))
              (subm-checkout (expand-file-name "subm-checkout" root)))
          (make-directory module-dir t)
          (magit-dash-test--write-file
           (expand-file-name ".git" subm-checkout)
           (format "gitdir: %s\n" module-dir))
          (magit-dash-test--write-file (expand-file-name "FETCH_HEAD" module-dir) "irrelevant\n")
          (should (numberp (magit-dash--fetch-age subm-checkout))))
      (delete-directory root t))))

(ert-deftest magit-dash/head-hash-resolves-worktree-private-head-via-common-refs ()
  "head-hash reads a worktree's own HEAD but resolves its ref against the common dir."
  (let ((root (make-temp-file "magit-dash-test-" t)))
    (unwind-protect
        (let* ((main-git-dir (expand-file-name "main/.git" root))
               (private-dir (expand-file-name "main/.git/worktrees/wt" root))
               (wt-checkout (expand-file-name "wt-checkout" root)))
          (make-directory private-dir t)
          (magit-dash-test--write-file
           (expand-file-name ".git" wt-checkout)
           (format "gitdir: %s\n" private-dir))
          (magit-dash-test--write-file (expand-file-name "commondir" private-dir) "../..\n")
          (magit-dash-test--write-file (expand-file-name "HEAD" private-dir) "ref: refs/heads/feature\n")
          (magit-dash-test--write-file
           (expand-file-name "refs/heads/feature" main-git-dir) "1111222233334444\n")
          (should (equal "1111222233334444" (magit-dash--head-hash wt-checkout))))
      (delete-directory root t))))

(ert-deftest magit-dash/head-hash-resolves-submodule-head ()
  "head-hash resolves a submodule's HEAD and ref from its own module directory."
  (let ((root (make-temp-file "magit-dash-test-" t)))
    (unwind-protect
        (let ((module-dir (expand-file-name "main/.git/modules/subm" root))
              (subm-checkout (expand-file-name "subm-checkout" root)))
          (make-directory module-dir t)
          (magit-dash-test--write-file
           (expand-file-name ".git" subm-checkout)
           (format "gitdir: %s\n" module-dir))
          (magit-dash-test--write-file (expand-file-name "HEAD" module-dir) "ref: refs/heads/main\n")
          (magit-dash-test--write-file (expand-file-name "refs/heads/main" module-dir) "deadbeef\n")
          (should (equal "deadbeef" (magit-dash--head-hash subm-checkout))))
      (delete-directory root t))))

;;;; magit-dash--commit-timestamp-to-age

(ert-deftest magit-dash/commit-timestamp-to-age-empty-is-nil ()
  "commit-timestamp-to-age returns nil for an empty timestamp (no commits yet)."
  (should (null (magit-dash--commit-timestamp-to-age ""))))

(ert-deftest magit-dash/commit-timestamp-to-age-converts-unix-seconds ()
  "commit-timestamp-to-age converts a unix-seconds string to a seconds-ago float."
  (let ((age (magit-dash--commit-timestamp-to-age
              (number-to-string (round (- (float-time) 120))))))
    (should (numberp age))
    (should (> age 100))
    (should (< age 140))))

;;;; magit-dash--display-branch-name

(ert-deftest magit-dash/display-branch-name-unchanged-when-disabled ()
  "display-branch-name returns BRANCH unchanged when the basename toggle is off."
  (let ((magit-dash-render-branch-name-as-basename nil))
    (should (equal "feature/some/thing" (magit-dash--display-branch-name "feature/some/thing")))))

(ert-deftest magit-dash/display-branch-name-trims-to-basename-when-enabled ()
  "display-branch-name trims everything up to the final \"/\" when the toggle is on."
  (let ((magit-dash-render-branch-name-as-basename t))
    (should (equal "thing" (magit-dash--display-branch-name "feature/some/thing")))))

(ert-deftest magit-dash/display-branch-name-no-slash-unaffected ()
  "display-branch-name returns a branch with no slash unchanged, toggle on or off."
  (let ((magit-dash-render-branch-name-as-basename t))
    (should (equal "main" (magit-dash--display-branch-name "main")))))

;;;; magit-dash--collect-stats (via mock)

(ert-deftest magit-dash/collect-stats-extracts-fields ()
  "collect-stats populates all stat fields using magit-git functions."
  (let ((repo (magit-dash-repo--make :name "test" :path "/tmp/test")))
    (cl-letf (((symbol-function 'magit-git-string)
               (lambda (&rest args)
                 (cond
                  ((member "branch" args) "main")
                  ((member "rev-list" args) "2")
                  ((and (member "config" args) (member "remote.origin.url" args))
                   "git@github.com:user/test.git")
                  (t nil))))
              ((symbol-function 'magit-git-lines)
               (lambda (&rest args)
                 (cond
                  ((member "status" args) '(" M foo.el"))
                  ((member "log" args) '("abc123 fix foo" "def456 add bar"))
                  (t nil))))
              ((symbol-function 'magit-dash--fetch-age)
               (lambda (_) 3600.0))
              ((symbol-function 'magit-dash--head-hash)
               (lambda (_) "abc123def456")))
      (let ((magit-dash--stats-cache (make-hash-table :test #'equal)))
        (let ((stats (magit-dash--collect-stats repo)))
          (should (equal "main" (plist-get stats :branch)))
          (should (equal "git@github.com:user/test.git" (plist-get stats :remote-origin)))
          (should (= 2 (plist-get stats :behind)))
          (should (eq t (plist-get stats :dirty)))
          (should (equal '(" M foo.el") (plist-get stats :uncommitted-files)))
          (should (= 3600.0 (plist-get stats :fetch-age)))
          (should (equal "abc123def456" (plist-get stats :head-hash)))
          (should (string-match-p "fix foo" (plist-get stats :recent-log))))))))

(ert-deftest magit-dash/collect-stats-clean-workdir ()
  "collect-stats sets :dirty nil and :uncommitted-files nil when porcelain is empty."
  (let ((repo (magit-dash-repo--make :name "test" :path "/tmp/test")))
    (cl-letf (((symbol-function 'magit-git-string)
               (lambda (&rest args)
                 (cond
                  ((member "branch" args) "feat")
                  ((member "rev-list" args) "0")
                  (t nil))))
              ((symbol-function 'magit-get)
               (lambda (&rest _) nil))
              ((symbol-function 'magit-git-lines)
               (lambda (&rest _) nil))
              ((symbol-function 'magit-dash--fetch-age)
               (lambda (_) nil))
              ((symbol-function 'magit-dash--head-hash)
               (lambda (_) "deadbeef")))
      (let ((magit-dash--stats-cache (make-hash-table :test #'equal)))
        (let ((stats (magit-dash--collect-stats repo)))
          (should (eq nil (plist-get stats :dirty)))
          (should (null (plist-get stats :uncommitted-files)))
          (should (null (plist-get stats :remote-origin)))
          (should (= 0 (plist-get stats :behind))))))))

;;;; magit-dash--get-stats (cache invalidation)

(ert-deftest magit-dash/get-stats-uses-cache-on-same-hash ()
  "get-stats returns cached stats when HEAD hash matches."
  (let* ((repo (magit-dash-repo--make :name "test" :path "/tmp/test"))
         (cached (list :branch "main" :remote-origin nil :behind 0
                       :dirty nil :uncommitted-files nil
                       :fetch-age 60.0 :head-hash "abc123" :recent-log ""))
         (magit-dash-gh--cache (make-hash-table :test #'equal)))
    (magit-dash-gh--cache-set "/tmp/test" :stats cached)
    (cl-letf (((symbol-function 'magit-dash--head-hash)
               (lambda (_) "abc123")))
      (should (equal cached (magit-dash--get-stats repo))))))

(ert-deftest magit-dash/get-stats-invalidates-on-new-hash ()
  "get-stats collects fresh stats when HEAD hash has changed."
  (let* ((repo (magit-dash-repo--make :name "test" :path "/tmp/test"))
         (cached (list :branch "main" :remote-origin nil :behind 0
                       :dirty nil :uncommitted-files nil
                       :fetch-age 60.0 :head-hash "old123" :recent-log ""))
         (magit-dash-gh--cache (make-hash-table :test #'equal)))
    (magit-dash-gh--cache-set "/tmp/test" :stats cached)
    (cl-letf (((symbol-function 'magit-dash--head-hash)
               (lambda (_) "new456"))
              ((symbol-function 'magit-dash--collect-stats)
               (lambda (_) (list :branch "feat" :remote-origin nil :behind 1
                                 :dirty t :uncommitted-files nil
                                 :fetch-age nil :head-hash "new456" :recent-log ""))))
      (let ((result (magit-dash--get-stats repo)))
        (should (equal "feat" (plist-get result :branch)))
        (should (= 1 (plist-get result :behind)))))))

;;;; magit-dash--get-stats-fast (non-blocking cache access)

(ert-deftest magit-dash/get-stats-fast-returns-cached-stats ()
  "get-stats-fast returns cached stats without validation."
  (let* ((repo (magit-dash-repo--make :name "test" :path "/tmp/test-fast"))
         (cached (list :branch "main" :remote-origin nil :behind 0 :ahead 0
                       :dirty nil :uncommitted-files nil
                       :fetch-age 60.0 :head-hash "abc123" :recent-log ""))
         (magit-dash-gh--cache (make-hash-table :test #'equal)))
    (magit-dash-gh--cache-set "/tmp/test-fast" :stats cached)
    (should (equal cached (magit-dash--get-stats-fast repo)))))

(ert-deftest magit-dash/get-stats-fast-returns-placeholder-when-empty ()
  "get-stats-fast returns a loading placeholder when no cache entry exists."
  (let* ((repo (magit-dash-repo--make :name "test" :path "/tmp/test-nocache"))
         (magit-dash-gh--cache (make-hash-table :test #'equal))
         (result (magit-dash--get-stats-fast repo)))
    (should (equal "…" (plist-get result :branch)))
    (should (null (plist-get result :head-hash)))))

(ert-deftest magit-dash/get-stats-fast-returns-empty-for-missing-submodule ()
  "get-stats-fast returns empty branch string for missing submodules."
  (let* ((repo (magit-dash-repo--make :name "p<s>" :path "/tmp/p/s" :submodule 'missing))
         (magit-dash-gh--cache (make-hash-table :test #'equal))
         (result (magit-dash--get-stats-fast repo)))
    (should (equal "" (plist-get result :branch)))))

(ert-deftest magit-dash/get-stats-fast-does-not-validate-stale-cache ()
  "get-stats-fast returns cached stats even when HEAD hash has changed."
  (let* ((repo (magit-dash-repo--make :name "test" :path "/tmp/test-stale"))
         (stale (list :branch "old" :remote-origin nil :behind 0 :ahead 0
                      :dirty nil :uncommitted-files nil
                      :fetch-age nil :head-hash "old-hash" :recent-log ""))
         (magit-dash-gh--cache (make-hash-table :test #'equal)))
    (magit-dash-gh--cache-set "/tmp/test-stale" :stats stale)
    (cl-letf (((symbol-function 'magit-dash--head-hash) (lambda (_) "new-hash")))
      (should (equal stale (magit-dash--get-stats-fast repo))))))

;;;; magit-dash--auto-commit

(ert-deftest magit-dash/auto-commit-uses-default-message ()
  "With :auto-commit t, calls magit-call-git add then commit with the default message."
  (let ((repo (magit-dash-repo--make :name "test" :path "/tmp/test" :auto-commit t))
        (git-calls nil))
    (cl-letf (((symbol-function 'magit-call-git)
               (lambda (&rest args)
                 (push args git-calls)
                 0)))
      (should (magit-dash--auto-commit repo)))
    ;; git-calls is (commit-args add-args) — commit was pushed last
    (should (= 2 (length git-calls)))
    (should (member "add" (cadr git-calls)))
    (let ((commit-args (car git-calls)))
      (should (equal "commit" (car commit-args)))
      (should (member (magit-dash--default-commit-message repo)
                      commit-args)))))

(ert-deftest magit-dash/auto-commit-calls-message-function ()
  "With :auto-commit as a function, calls it to produce the commit message."
  (let* ((custom-msg "custom: my message")
         (repo (magit-dash-repo--make :name "test" :path "/tmp/test"
                                    :auto-commit (lambda (_r) custom-msg)))
         (commit-msg nil))
    (cl-letf (((symbol-function 'magit-call-git)
               (lambda (&rest args)
                 (when (equal "commit" (car args))
                   (setq commit-msg (cadr (member "-m" args))))
                 0)))
      (magit-dash--auto-commit repo)
      (should (equal custom-msg commit-msg)))))

(ert-deftest magit-dash/commit-user-error-when-not-configured ()
  "commit signals user-error when :auto-commit is nil."
  (let ((repo (magit-dash-repo--make :name "test" :path "/tmp/test")))
    (cl-letf (((symbol-function 'magit-dash--repo-at-point)
               (lambda () repo)))
      (should-error (magit-dash-commit) :type 'user-error))))

;;;; magit-dash-sync-all

(ert-deftest magit-dash/sync-all-user-error-when-none-configured ()
  "sync-all signals user-error when no repos have :auto-sync."
  (let ((magit-dash-repo-list (list (magit-dash-repo--make :name "r" :path "/tmp/r"))))
    (should-error (magit-dash-sync-all) :type 'user-error)))

(ert-deftest magit-dash/sync-all-skips-repos-without-auto-sync ()
  "sync-all only runs on repos that have auto operations configured."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1" :auto-fetch t))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2"))
         (magit-dash-repo-list (list r1 r2))
         (magit-dash--batch-all t)
         (batch-repos nil))
    (cl-letf (((symbol-function 'magit-dash--batch-run)
               (lambda (repos _op _label &optional _done)
                 (setq batch-repos repos))))
      (magit-dash-sync-all))
    (should (= 1 (length batch-repos)))
    (should (equal "r1" (magit-dash-repo-name (car batch-repos))))))

;;;; magit-dash-sync-repo

(ert-deftest magit-dash/sync-repo-errors-when-no-repos ()
  "Signals user-error when no repos have auto-sync configured."
  (cl-letf (((symbol-value 'magit-dash-repo-list) nil)
            ((symbol-function 'magit-dash--auto-sync-op-symbols) #'ignore))
    (should-error (magit-dash-sync-repo) :type 'user-error)))

(ert-deftest magit-dash/sync-repo-errors-when-none-configured ()
  "Signals user-error when repos exist but none have auto-sync steps."
  (cl-letf (((symbol-value 'magit-dash-repo-list)
             (list (magit-dash-repo--make :name "fake" :path "/tmp/fake")))
            ((symbol-function 'magit-dash--auto-sync-op-symbols) (lambda (_) nil)))
    (should-error (magit-dash-sync-repo) :type 'user-error)))

(ert-deftest magit-dash/sync-repo-calls-async-on-selected ()
  "Calls `magit-dash--auto-sync-async' with the repo matching the selection.
`annotated-completing-read' resolves the picked candidate's triple-form
target directly to the repo struct."
  (let* ((fake-repo (magit-dash-repo--make :name "my-repo" :path "/tmp/my-repo"))
         (called-with nil))
    (cl-letf (((symbol-value 'magit-dash-repo-list) (list fake-repo))
              ((symbol-function 'magit-dash--auto-sync-op-symbols) (lambda (_) '(fetch)))
              ((symbol-function 'annotated-completing-read)
               (lambda (_table &rest _) fake-repo))
              ((symbol-function 'magit-dash--auto-sync-async)
               (lambda (repo _cb) (setq called-with repo)))
              ((symbol-function 'magit-dash--maybe-refresh) #'ignore))
      (magit-dash-sync-repo)
      (should (eq called-with fake-repo)))))

;;;; magit-dash--run-command-for

(ert-deftest magit-dash/run-command-user-error-when-no-commands ()
  "run-command-for signals user-error when repo has no commands."
  (let ((repo (magit-dash-repo--make :name "test" :path "/tmp/test")))
    (should-error (magit-dash--run-command-for repo) :type 'user-error)))

(ert-deftest magit-dash/normalize-command-op-formats ()
  "normalize-command-op extracts target and background flag correctly."
  ;; Plain string
  (should (equal (magit-dash--normalize-command-op "make test") '("make test" . nil)))
  ;; Plain symbol/function
  (should (equal (magit-dash--normalize-command-op 'my-func) '(my-func . nil)))
  ;; List with keyword
  (should (equal (magit-dash--normalize-command-op '("make test" :background t)) '("make test" . t)))
  (should (equal (magit-dash--normalize-command-op '(my-func :background t)) '(my-func . t)))
  ;; Plist
  (should (equal (magit-dash--normalize-command-op '(:command "make test" :background t)) '("make test" . t)))
  (should (equal (magit-dash--normalize-command-op '(:command "make test" :background nil)) '("make test" . nil))))

(ert-deftest magit-dash/run-command-for-foreground-starts-compilation ()
  "run-command-for in foreground calls compilation-start with command-named buffer."
  (let ((repo (magit-dash-repo--make :name "test" :path "/tmp/test"
                                     :commands '(("build" . "make build"))))
        (started nil))
    (cl-letf (((symbol-function 'annotated-completing-read)
               (lambda (_choices &rest _args) '("build" . "make build")))
              ((symbol-function 'compilation-start)
               (lambda (cmd &optional _mode name-fn)
                 (setq started (list cmd (funcall name-fn nil)))
                 (get-buffer-create (funcall name-fn nil)))))
      (magit-dash--run-command-for repo nil)
      (should (equal started '("make build" "*test-dash-cmd-build*"))))))

(ert-deftest magit-dash/run-command-for-background-suppresses-window ()
  "run-command-for in background suppresses window display using display-buffer-no-window."
  (let ((repo (magit-dash-repo--make :name "test" :path "/tmp/test"
                                     :commands '(("build" . "make build"))))
        (started nil)
        (has-no-window-rule nil))
    (cl-letf (((symbol-function 'annotated-completing-read)
               (lambda (_choices &rest _args) '("build" . "make build")))
              ((symbol-function 'compilation-start)
               (lambda (cmd &optional _mode name-fn)
                 (setq started cmd)
                 (let ((bname (funcall name-fn nil)))
                   (setq has-no-window-rule
                         (seq-some (lambda (rule)
                                     (and (stringp (car rule))
                                          (string-match-p (car rule) bname)
                                          (eq (cadr rule) #'display-buffer-no-window)))
                                   display-buffer-alist))
                   (get-buffer-create bname)))))
      (magit-dash--run-command-for repo t)
      (should (equal started "make build"))
      (should has-no-window-rule))))

(ert-deftest magit-dash/run-command-for-per-command-background ()
  "run-command-for respects :background t on registered command entry."
  (let ((repo (magit-dash-repo--make :name "test" :path "/tmp/test"
                                     :commands '(("bg-test" . ("make bg-test" :background t))))))
    (cl-letf (((symbol-function 'annotated-completing-read)
               (lambda (_choices &rest _args) '("bg-test" . ("make bg-test" :background t))))
              ((symbol-function 'compilation-start)
               (lambda (cmd &optional _mode name-fn)
                 (should (equal cmd "make bg-test"))
                 (let ((bname (funcall name-fn nil)))
                   (should (equal bname "*test-dash-cmd-bg-test*"))
                   (should (seq-some (lambda (rule)
                                       (and (stringp (car rule))
                                            (string-match-p (car rule) bname)
                                            (eq (cadr rule) #'display-buffer-no-window)))
                                     display-buffer-alist))
                   (get-buffer-create bname)))))
      (magit-dash--run-command-for repo nil))))
(ert-deftest magit-dash/run-command-delegates-prefix-arg ()
  "magit-dash-run-command passes prefix argument as background flag."
  (let ((repo (magit-dash-repo--make :name "test" :path "/tmp/test"))
        (called-bg nil))
    (cl-letf (((symbol-function 'magit-dash--repo-at-point) (lambda () repo))
              ((symbol-function 'magit-dash--run-command-for)
               (lambda (_repo &optional bg) (setq called-bg bg))))
      (let ((current-prefix-arg '(4)))
        (call-interactively #'magit-dash-run-command))
      (should (equal called-bg '(4))))))

(ert-deftest magit-dash/run-command-background-invokes-bg ()
  "magit-dash-run-command-background explicitly passes t for background."
  (let ((repo (magit-dash-repo--make :name "test" :path "/tmp/test"))
        (called-bg nil))
    (cl-letf (((symbol-function 'magit-dash--repo-at-point) (lambda () repo))
              ((symbol-function 'magit-dash--run-command-for)
               (lambda (_repo &optional bg) (setq called-bg bg))))
      (magit-dash-run-command-background)
      (should (eq called-bg t)))))
(ert-deftest magit-dash/run-command-includes-rebuild-when-ci-enabled ()
  "run-command-for offers 'rebuild' command when repo has :include-ci t."
  (let ((repo (magit-dash-repo--make :name "test" :path "/tmp/test" :include-ci t))
        (offered nil))
    (cl-letf (((symbol-function 'annotated-completing-read)
               (lambda (choices &rest _args)
                 (setq offered (mapcar #'car choices))
                 '("rebuild" . magit-dash-gh-workflow-run)))
              ((symbol-function 'magit-dash-gh-workflow-run) #'ignore))
      (magit-dash--run-command-for repo nil)
      (should (member "rebuild" offered)))))

(ert-deftest magit-dash/run-command-includes-upstream-when-upstream-configured ()
  "run-command-for offers 'merge-upstream' and 'rebase-upstream' when :upstream-repo is set."
  (let ((repo (magit-dash-repo--make :name "upstream-repo" :path "/tmp/upstream-repo"
                                     :upstream-repo "git@github.com:upstream/repo.git"))
        (offered nil))
    (cl-letf (((symbol-function 'annotated-completing-read)
               (lambda (choices &rest _args)
                 (setq offered (mapcar #'car choices))
                 '("merge-upstream" . magit-dash-upstream-merge)))
              ((symbol-function 'magit-dash-upstream-merge) #'ignore))
      (magit-dash--run-command-for repo nil)
      (should (member "merge-upstream" offered))
      (should (member "rebase-upstream" offered)))))

(ert-deftest magit-dash/has-commands-p-true-when-ci-enabled ()
  "has-commands-p returns t for a repo with :include-ci t even without :commands."
  (let ((repo (magit-dash-repo--make :name "ci-repo" :path "/tmp/ci-repo" :include-ci t)))
    (cl-letf (((symbol-function 'magit-dash--repo-at-point) (lambda () repo)))
      (should (magit-dash--has-commands-p)))))

(defmacro magit-dash-test--with-refresh-stubs (&rest body)
  "Run BODY with `magit-dash-refresh' infrastructure stubbed out.
Stubs worktree/submodule discovery, stats, fetch/sync, and table rendering
so tests can call `magit-dash-refresh' without real git repos or a live
dashboard buffer."
  `(cl-letf (((symbol-function 'magit-dash--discover-worktrees) (lambda (&rest _) nil))
             ((symbol-function 'magit-dash--discover-submodules) (lambda (&rest _) nil))
             ((symbol-function 'magit-dash--populate-stats-async) (lambda (&rest _) nil))
             ((symbol-function 'magit-dash--refresh-fetch-or-sync-async) (lambda (&rest _) nil))
             ((symbol-function 'tabulated-list-print) (lambda (&rest _) nil))
             ((symbol-function 'tabulated-list-init-header) (lambda () nil)))
     ,@body))

(ert-deftest magit-dash/filter-by-tag-reduces-entries ()
  "Refresh with a tag filter shows only matching repos."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1" :tags '(work)))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2" :tags '(personal)))
         (magit-dash-repo-list (list r1 r2))
         (built nil))
    (magit-dash-test--with-refresh-stubs
      (cl-letf (((symbol-function 'magit-dash--build-entry)
                 (lambda (r) (push (magit-dash-repo-name r) built) nil)))
        (with-temp-buffer
          (magit-dash-mode)
          (setq-local magit-dash--tag-filter 'work)
          (magit-dash-refresh))))
    (should (= 1 (length built)))
    (should (member "r1" built))
    (should-not (member "r2" built))))

(ert-deftest magit-dash/filter-nil-shows-all ()
  "Refresh with no tag filter shows all repos."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1" :tags '(work)))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2" :tags '(personal)))
         (magit-dash-repo-list (list r1 r2))
         (built nil))
    (magit-dash-test--with-refresh-stubs
      (cl-letf (((symbol-function 'magit-dash--build-entry)
                 (lambda (r) (push (magit-dash-repo-name r) built) nil)))
        (with-temp-buffer
          (magit-dash-mode)
          (setq-local magit-dash--tag-filter nil)
          (magit-dash-refresh))))
    (should (= 2 (length built)))))

(ert-deftest magit-dash/hide-repo-at-point ()
  "Hiding repo at point adds path to `magit-dash--hidden-paths' and removes entry."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1"))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2"))
         (magit-dash-repo-list (list r1 r2)))
    (with-temp-buffer
      (magit-dash-mode)
      (setq tabulated-list-entries
            (list (magit-dash--build-entry r1)
                  (magit-dash--build-entry r2)))
      (cl-letf (((symbol-function 'magit-dash--repo-at-point) (lambda () r1)))
        (magit-dash-hide-repo)
        (should (equal magit-dash--hidden-paths '("/tmp/r1")))
        (should (= 1 (length tabulated-list-entries)))
        (should (eq (caar tabulated-list-entries) r2))))))

(ert-deftest magit-dash/hide-repo-marked ()
  "Hiding when marks exist hides all marked repos and clears marks."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1"))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2"))
         (r3 (magit-dash-repo--make :name "r3" :path "/tmp/r3"))
         (magit-dash-repo-list (list r1 r2 r3)))
    (with-temp-buffer
      (magit-dash-mode)
      (setq tabulated-list-entries
            (list (magit-dash--build-entry r1)
                  (magit-dash--build-entry r2)
                  (magit-dash--build-entry r3)))
      (setq-local magit-dash--marked-paths '("/tmp/r1" "/tmp/r3"))
      (magit-dash-hide-repo)
      (should (null magit-dash--marked-paths))
      (should (member "/tmp/r1" magit-dash--hidden-paths))
      (should (member "/tmp/r3" magit-dash--hidden-paths))
      (should-not (member "/tmp/r2" magit-dash--hidden-paths))
      (should (= 1 (length tabulated-list-entries)))
      (should (eq (caar tabulated-list-entries) r2)))))

(ert-deftest magit-dash/hide-repo-omits-from-refresh ()
  "Refresh excludes repositories in `magit-dash--hidden-paths'."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1"))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2"))
         (magit-dash-repo-list (list r1 r2))
         (built nil))
    (magit-dash-test--with-refresh-stubs
      (cl-letf (((symbol-function 'magit-dash--build-entry)
                 (lambda (r) (push (magit-dash-repo-name r) built) nil)))
        (with-temp-buffer
          (magit-dash-mode)
          (setq-local magit-dash--hidden-paths '("/tmp/r1"))
          (magit-dash-refresh))))
    (should (= 1 (length built)))
    (should (member "r2" built))
    (should-not (member "r1" built))))

(ert-deftest magit-dash/unhide-all-restores-entries ()
  "Unhiding all clears `magit-dash--hidden-paths' and restores repos on refresh."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1"))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2"))
         (magit-dash-repo-list (list r1 r2))
         (built nil))
    (magit-dash-test--with-refresh-stubs
      (cl-letf (((symbol-function 'magit-dash--build-entry)
                 (lambda (r) (push (magit-dash-repo-name r) built) nil)))
        (with-temp-buffer
          (magit-dash-mode)
          (setq-local magit-dash--hidden-paths '("/tmp/r1" "/tmp/r2"))
          (magit-dash-unhide-all)
          (should (null magit-dash--hidden-paths)))))
    (should (= 2 (length built)))
    (should (member "r1" built))
    (should (member "r2" built))))

(ert-deftest magit-dash/has-hidden-p-and-can-hide-p ()
  "Tests transient predicates for hidden repos."
  (with-temp-buffer
    (magit-dash-mode)
    (should-not (magit-dash--has-hidden-p))
    (setq-local magit-dash--hidden-paths '("/tmp/foo"))
    (should (magit-dash--has-hidden-p))
    ;; can-hide-p with marks
    (should-not (magit-dash--can-hide-p))
    (setq-local magit-dash--marked-paths '("/tmp/bar"))
    (should (magit-dash--can-hide-p))))

(ert-deftest magit-dash/unhide-repo-acr ()
  "Unhiding a single repo via ACR removes only that path."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1"))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2"))
         (magit-dash-repo-list (list r1 r2)))
    (magit-dash-test--with-refresh-stubs
      (with-temp-buffer
        (magit-dash-mode)
        (setq-local magit-dash--hidden-paths '("/tmp/r1" "/tmp/r2"))
        (cl-letf (((symbol-function 'annotated-completing-read) (lambda (_table &rest _) "/tmp/r1")))
          (magit-dash-unhide-repo)
          (should (equal magit-dash--hidden-paths '("/tmp/r2"))))))))

(ert-deftest magit-dash/unhide-repo-errors-when-none ()
  "Unhiding when no repos are hidden signals user-error."
  (with-temp-buffer
    (magit-dash-mode)
    (setq-local magit-dash--hidden-paths nil)
    (should-error (magit-dash-unhide-repo) :type 'user-error)))

(ert-deftest magit-dash/hide-select-acr ()
  "Toggling repo visibility via ACR hides visible repo and unhides hidden repo."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1"))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2"))
         (magit-dash-repo-list (list r1 r2)))
    (magit-dash-test--with-refresh-stubs
      (with-temp-buffer
        (magit-dash-mode)
        ;; 1. Hide r1
        (cl-letf (((symbol-function 'annotated-completing-read) (lambda (_table &rest _) r1)))
          (magit-dash-hide-select)
          (should (member "/tmp/r1" magit-dash--hidden-paths)))
        ;; 2. Unhide r1
        (cl-letf (((symbol-function 'annotated-completing-read) (lambda (_table &rest _) r1)))
          (magit-dash-hide-select)
          (should-not (member "/tmp/r1" magit-dash--hidden-paths)))))))

(ert-deftest magit-dash/run-command-batch-finds-and-runs-shared-commands ()
  "Batch execute runs commands sharing the same name across repos via --batch-run."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1"
                                    :commands '(("build" . "make r1") ("only1" . "echo 1"))))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2"
                                    :commands '((build . "make r2") ("only2" . "echo 2"))))
         (r3 (magit-dash-repo--make :name "r3" :path "/tmp/r3"
                                    :commands '(("only3" . "echo 3"))))
         (shared (magit-dash--shared-commands (list r1 r2 r3)))
         (ran nil)
         (batch-repos nil)
         (batch-label nil))
    (should (equal (mapcar #'car shared) '("build")))
    (should (equal (mapcar #'magit-dash-repo-name (cdar shared)) '("r1" "r2")))
    (cl-letf (((symbol-function 'annotated-completing-read)
               (lambda (choices &rest _)
                 (should (equal (mapcar #'car choices) '("build")))
                 "build"))
              ((symbol-function 'magit-dash--batch-run)
               (lambda (repos op-fn label &optional _on-done)
                 (setq batch-repos repos
                       batch-label label)
                 (dolist (r repos)
                   (funcall op-fn r (lambda (status &optional _msg)
                                      (push (cons (magit-dash-repo-name r) status) ran))))))
              ((symbol-function 'magit-dash--run-target)
               (lambda (repo target cb)
                 (push (cons (magit-dash-repo-name repo) target) ran)
                 (funcall cb 'ok))))
      (magit-dash-run-command-batch nil (list r1 r2 r3))
      (should (equal (mapcar #'magit-dash-repo-name batch-repos) '("r1" "r2")))
      (should (equal batch-label "magit-dash cmd:build"))
      (should (member '("r1" . "make r1") ran))
      (should (member '("r2" . "make r2") ran)))))

(ert-deftest magit-dash/run-command-batch-errors-without-shared-command ()
  "Batch execute signals user-error when no command name is shared."
  (let ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1"
                                   :commands '(("a" . "echo a"))))
        (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2"
                                   :commands '(("b" . "echo b")))))
    (should-error (magit-dash-run-command-batch nil (list r1 r2))
                  :type 'user-error)))

(ert-deftest magit-dash/keymap-prefixed-hide ()
  "Verify hide keybindings are prefixed under h."
  (let ((map magit-dash-mode-map))
    (should (eq (lookup-key map (kbd "h r")) #'magit-dash-hide-repo))
    (should (eq (lookup-key map (kbd "h c")) #'magit-dash-unhide-all))
    (should (eq (lookup-key map (kbd "h u")) #'magit-dash-unhide-repo))
    (should (eq (lookup-key map (kbd "h s")) #'magit-dash-hide-select))
    (should (eq (lookup-key map (kbd "x c")) #'magit-dash-run-command))
    (should (eq (lookup-key map (kbd "x b")) #'magit-dash-run-command-background))
    (should (eq (lookup-key map (kbd "x a")) #'magit-dash-run-command-batch))))

;;;; magit-dash--build-format

(ert-deftest magit-dash/build-format-elastic-width ()
  "Name column width is capped at the longest repo name + 2."
  (let* ((r1 (magit-dash-repo--make :name "short" :path "/tmp/r1"))
         (r2 (magit-dash-repo--make :name "a-much-longer-name" :path "/tmp/r2"))
         (fmt (magit-dash--build-format (list r1 r2))))
    (should (= (+ (length "a-much-longer-name") 2) (cadr (aref fmt 0))))))

(ert-deftest magit-dash/build-format-minimum-width ()
  "Name column is at least as wide as the header label \"Name\"."
  (let* ((r (magit-dash-repo--make :name "x" :path "/tmp/r"))
         (fmt (magit-dash--build-format (list r))))
    (should (>= (cadr (aref fmt 0)) (length "Name")))))

(ert-deftest magit-dash/build-format-empty-list ()
  "Empty repo list yields the minimum column width (header label \"Name\")."
  (let ((fmt (magit-dash--build-format nil)))
    (should (= (length "Name") (cadr (aref fmt 0))))))

;;;; width cap and point preservation

(ert-deftest magit-dash/build-format-caps-name-at-quarter-width ()
  "A very long name is capped at 25% of the window width."
  (let* ((r (magit-dash-repo--make :name (make-string 120 ?x) :path "/tmp/r"))
         (fmt (cl-letf (((symbol-function 'window-width) (lambda (&rest _) 100)))
                (magit-dash--build-format (list r)))))
    (should (= 25 (cadr (aref fmt 0))))))

(ert-deftest magit-dash/build-format-right-aligns-fixed-columns ()
  "Non-elastic columns carry :right-align."
  (let* ((fmt (magit-dash--build-format nil))
         (fixed (seq-find (lambda (c) (not (member (car c) '("Name" "Branch"))))
                          (append fmt nil))))
    (should (plist-get (nthcdr 3 fixed) :right-align))))

(ert-deftest magit-dash/print-preserves-point-by-path ()
  "Redrawing with rebuilt (non-eq) repo structs keeps point on the same path."
  (with-temp-buffer
    (magit-dash-mode)
    (let ((mk (lambda (n) (magit-dash-repo--make :name n :path (concat "/tmp/" n)))))
      (setq tabulated-list-format [("Name" 10 nil)])
      (tabulated-list-init-header)
      (setq tabulated-list-entries
            (seq-map (lambda (n) (list (funcall mk n) (vector n))) '("a" "b" "c")))
      (tabulated-list-print t)
      (goto-char (point-min))
      (forward-line 2)
      (setq tabulated-list-entries
            (seq-map (lambda (n) (list (funcall mk n) (vector n))) '("a" "b" "c")))
      (magit-dash--print)
      (should (equal "/tmp/c" (magit-dash-repo-path (tabulated-list-get-id)))))))


;;;; operation guard recovery

(ert-deftest magit-dash/op-guard-reclaims-stuck-operation ()
  "An op older than the timeout no longer blocks the repo."
  (let* ((magit-dash--active-operations (make-hash-table :test #'equal))
         (magit-dash--operation-history nil)
         (magit-dash-operation-timeout 10)
         (repo (magit-dash-repo--make :name "r" :path "/tmp/stuck-r"))
         (op (magit-dash--op-start repo "fetch")))
    (should (magit-dash--op-running-p "/tmp/stuck-r"))
    (setf (magit-dash-operation-started-at op) (- (float-time) 60))
    (should-not (magit-dash--op-running-p "/tmp/stuck-r"))
    (should (magit-dash--op-start repo "fetch"))))

(ert-deftest magit-dash/guarded-op-run-finishes-op-on-sync-error ()
  "A synchronously signalling OP-FN releases the guard and reports `error'."
  (let* ((magit-dash--active-operations (make-hash-table :test #'equal))
         (magit-dash--operation-history nil)
         (repo (magit-dash-repo--make :name "r" :path "/tmp/sync-err-r"))
         status)
    (magit-dash--guarded-op-run
     repo "fetch" (lambda (_r _cb) (error "boom"))
     (lambda (st &optional _text) (setq status st)))
    (should (eq 'error status))
    (should-not (magit-dash--op-running-p "/tmp/sync-err-r"))))

(ert-deftest magit-dash/run-git-tracks-all-op-processes ()
  "A later git process in the repo does not displace the op's earlier one."
  (let* ((magit-dash--active-operations (make-hash-table :test #'equal))
         (magit-dash--operation-history nil)
         (dir (make-temp-file "mdash" t))
         (repo (magit-dash-repo--make :name "r" :path dir))
         (op (magit-dash--op-start repo "fetch"))
         (sleeper (let ((default-directory dir))
                    (make-process :name "sleeper" :command '("sleep" "30") :noquery t))))
    (unwind-protect
        (progn
          (setf (magit-dash-operation-process op) (list sleeper))
          (let ((proc (magit-dash--run-git dir '("--version") #'ignore)))
            (should (memq sleeper (magit-dash-operation-process op)))
            (should (memq proc (magit-dash-operation-process op)))))
      (delete-process sleeper)
      (delete-directory dir t))))

;;;; magit-dash--build-entry

(ert-deftest magit-dash/build-entry-structure ()
  "build-entry returns (REPO VECTOR) with columns matching active column count."
  (let ((repo (magit-dash-repo--make :name "myrep" :path "/tmp/myrep"))
        (magit-dash--stats-cache (make-hash-table :test #'equal))
        (magit-dash-columns
         '((name . t) (branch . t) (fetched . t) (updated . nil) (ci . nil) (status . t)
           (worktree . t) (sync . nil) (cached . nil)))
        (magit-dash--worktree-map (make-hash-table :test #'equal)))
    (cl-letf (((symbol-function 'magit-dash--get-stats-fast)
               (lambda (_)
                 (list :branch "main" :ahead 0 :behind 0 :dirty nil :fetch-age 120.0
                       :head-hash "abc" :recent-log ""))))
      (let* ((entry (magit-dash--build-entry repo))
             (id (car entry))
             (vec (cadr entry)))
        (should (magit-dash-repo-p id))
        (should (= 5 (length vec)))
        (should (string-match-p "myrep" (aref vec 0)))
        (should (string-match-p "main" (aref vec 1)))
        (should (equal "2m" (aref vec 2)))
        (should (equal "" (aref vec 3)))))))

(ert-deftest magit-dash/build-entry-updated-column-shows-commit-age ()
  "build-entry's Updated column formats :updated-age like :fetch-age does."
  (let ((repo (magit-dash-repo--make :name "myrep" :path "/tmp/myrep"))
        (magit-dash-columns '((name . t) (branch . nil) (fetched . nil) (updated . t)
                              (ci . nil) (status . nil) (worktree . nil)
                              (sync . nil) (cached . nil))))
    (cl-letf (((symbol-function 'magit-dash--get-stats-fast)
               (lambda (_)
                 (list :branch "main" :ahead 0 :behind 0 :dirty nil
                       :fetch-age nil :updated-age 3600.0
                       :head-hash "abc" :recent-log ""))))
      (let* ((entry (magit-dash--build-entry repo))
             (vec (cadr entry)))
        (should (equal "1h" (aref vec 1)))))))

(ert-deftest magit-dash/build-entry-updated-column-nil-age-shows-placeholder ()
  "build-entry's Updated column shows the \"never\" placeholder when :updated-age is nil."
  (let ((repo (magit-dash-repo--make :name "myrep" :path "/tmp/myrep"))
        (magit-dash-columns '((name . t) (branch . nil) (fetched . nil) (updated . t)
                              (ci . nil) (status . nil) (worktree . nil)
                              (sync . nil) (cached . nil))))
    (cl-letf (((symbol-function 'magit-dash--get-stats-fast)
               (lambda (_)
                 (list :branch "main" :ahead 0 :behind 0 :dirty nil
                       :fetch-age nil :updated-age nil
                       :head-hash "abc" :recent-log ""))))
      (let* ((entry (magit-dash--build-entry repo))
             (vec (cadr entry)))
        (should (equal "┄" (aref vec 1)))))))

;;;; magit-dash-pr-dashboard--build-args

(ert-deftest magit-dash/pr-build-args-default ()
  "Default filters bound discovery to authored PRs."
  (let ((filters (list :state "open" :author "@me" :repo nil :org nil)))
    (let ((args (magit-dash-pr-dashboard--build-args filters)))
      (should (equal "search" (nth 0 args)))
      (should (equal "prs" (nth 1 args)))
      (should (member "--state" args))
      (should (member "open" args))
      (should (member "--author" args)))))

(ert-deftest magit-dash/pr-build-args-with-author ()
  "Explicit author filter adds --author to the search command."
  (let ((filters (list :state "open" :author "@me" :repo nil :org nil)))
    (let ((args (magit-dash-pr-dashboard--build-args filters)))
      (should (equal "search" (nth 0 args)))
      (should (member "--author" args))
      (should (member "@me" args)))))
(ert-deftest magit-dash/pr-build-args-with-repo ()
  "When :repo is set, uses gh pr list -R REPO."
  (let ((filters (list :state "open" :author nil :repo "owner/myrepo" :org nil)))
    (let ((args (magit-dash-pr-dashboard--build-args filters)))
      (should (equal "pr" (nth 0 args)))
      (should (equal "list" (nth 1 args)))
      (should (member "-R" args))
      (should (member "owner/myrepo" args)))))

(ert-deftest magit-dash/pr-build-args-with-org ()
  "When :org is set (no :repo), adds --owner to the search command."
  (let ((filters (list :state "open" :author "@me" :repo nil :org "myorg")))
    (let ((args (magit-dash-pr-dashboard--build-args filters)))
      (should (equal "search" (nth 0 args)))
      (should (member "--owner" args))
      (should (member "myorg" args)))))

(ert-deftest magit-dash/pr-build-args-state-closed ()
  "State \"closed\" is passed through for both search and per-repo modes."
  (let ((filters (list :state "closed" :author "@me" :repo nil :org nil)))
    (let ((args (magit-dash-pr-dashboard--build-args filters)))
      (should (member "closed" args)))))

(ert-deftest magit-dash/pr-build-args-state-unknown ()
  "Unknown state falls back to \"open\" in search mode."
  (let ((filters (list :state "merged" :author "@me" :repo nil :org nil)))
    (let ((args (magit-dash-pr-dashboard--build-args filters)))
      (should (equal "search" (nth 0 args)))
      (should (member "open" args))
      (should-not (member "merged" args)))))

(ert-deftest magit-dash/pr-build-args-no-author ()
  "Nil :author omits --author from the command."
  (let ((filters (list :state "open" :author nil :repo nil :org "owner")))
    (let ((args (magit-dash-pr-dashboard--build-args filters)))
      (should-not (member "--author" args)))))

;;;; magit-dash-pr-dashboard--format-ci

(ert-deftest magit-dash/format-ci-success ()
  (should (equal "✓" (substring-no-properties
                         (magit-dash-pr-dashboard--format-ci "SUCCESS")))))

(ert-deftest magit-dash/format-ci-failure ()
  (should (equal "x" (substring-no-properties
                         (magit-dash-pr-dashboard--format-ci "FAILURE")))))

(ert-deftest magit-dash/format-ci-pending ()
  (should (equal "☼" (substring-no-properties
                            (magit-dash-pr-dashboard--format-ci "PENDING")))))

(ert-deftest magit-dash/format-ci-nil ()
  "Nil or unknown CI state produces a dash."
  (should (equal "—" (magit-dash-pr-dashboard--format-ci nil)))
  (should (equal "—" (magit-dash-pr-dashboard--format-ci "UNKNOWN"))))

;;;; magit-dash-pr-dashboard--format-review

(ert-deftest magit-dash/format-review-approved ()
  (should (equal "approved" (substring-no-properties
                             (magit-dash-pr-dashboard--format-review "APPROVED")))))

(ert-deftest magit-dash/format-review-changes ()
  (should (equal "changes req" (substring-no-properties
                                (magit-dash-pr-dashboard--format-review "CHANGES_REQUESTED")))))

(ert-deftest magit-dash/format-review-needed ()
  (should (equal "needed" (substring-no-properties
                           (magit-dash-pr-dashboard--format-review "REVIEW_REQUIRED")))))

(ert-deftest magit-dash/format-review-nil ()
  "Nil review decision returns empty string."
  (should (equal "" (magit-dash-pr-dashboard--format-review nil))))

;;;; magit-dash-pr-dashboard--comments-count

(ert-deftest magit-dash/comments-count-integer ()
  "When comments field is already an integer, return it directly."
  (let ((pr '((comments . 7))))
    (should (= 7 (magit-dash-pr-dashboard--comments-count pr)))))

(ert-deftest magit-dash/comments-count-alist ()
  "When comments is an alist with totalCount, extract it."
  (let ((pr `((comments . ((totalCount . 3))))))
    (should (= 3 (magit-dash-pr-dashboard--comments-count pr)))))

(ert-deftest magit-dash/comments-count-nil ()
  "Nil comments field returns 0."
  (let ((pr '((title . "test"))))
    (should (= 0 (magit-dash-pr-dashboard--comments-count pr)))))

;;;; magit-dash-pr-dashboard--parse-output

(defun magit-dash-test--make-pr-json (&rest overrides)
  "Build a minimal PR JSON object string, optionally overriding fields."
  (let ((pr (append
             (list (cons 'number 42)
                   (cons 'title "Test PR")
                   (cons 'state "OPEN")
                   (cons 'author '((login . "alice")))
                   (cons 'updatedAt "2024-01-15T10:30:00Z")
                   (cons 'comments 5)
                   (cons 'reviewDecision "APPROVED")
                   (cons 'isDraft :false)
                   (cons 'url "https://github.com/owner/repo/pull/42"))
             overrides)))
    pr))

(ert-deftest magit-dash/parse-output-empty-array ()
  "Empty JSON array produces nil."
  (should (null (magit-dash-pr-dashboard--parse-output
                 "[]"
                 (list :repo "owner/myrepo")))))

(ert-deftest magit-dash/parse-output-non-json ()
  "Non-JSON output (e.g., error message) produces nil."
  (should (null (magit-dash-pr-dashboard--parse-output
                 "error: not found"
                 (list :state "open")))))

(ert-deftest magit-dash/parse-output-per-repo-mode ()
  "Per-repo mode uses :repo filter value as the repo-name."
  (let* ((pr (magit-dash-test--make-pr-json))
         (json (concat "[" (json-serialize pr) "]"))
         (filters (list :state "open" :repo "owner/myrepo"))
         (entries (magit-dash-pr-dashboard--parse-output json filters)))
    (should (= 1 (length entries)))
    (let* ((entry (car entries))
           (id (car entry))
           (vec (cadr entry)))
      (should (equal "owner/myrepo" (plist-get id :repo)))
      (should (= 42 (plist-get id :number)))
      (should (equal "myrepo" (aref vec 0)))
      (should (equal "42" (aref vec 1))))))

(ert-deftest magit-dash/parse-output-search-mode ()
  "Search mode extracts repo name from the `repository' field."
  (let* ((pr (append (magit-dash-test--make-pr-json)
                     (list (cons 'repository '((nameWithOwner . "org/other"))))))
         (json (concat "[" (json-serialize pr) "]"))
         (filters (list :state "open" :author "@me"))
         (entries (magit-dash-pr-dashboard--parse-output json filters)))
    (should (= 1 (length entries)))
    (let* ((entry (car entries))
           (id (car entry)))
      (should (equal "org/other" (plist-get id :repo))))))

(ert-deftest magit-dash/parse-output-multiple-prs ()
  "Multiple PRs produce multiple entries."
  (let* ((pr1 (magit-dash-test--make-pr-json))
         (pr2 (append (magit-dash-test--make-pr-json) (list (cons 'number 99))))
         (json (concat "[" (json-serialize pr1) "," (json-serialize pr2) "]"))
         (filters (list :repo "owner/repo"))
         (entries (magit-dash-pr-dashboard--parse-output json filters)))
    (should (= 2 (length entries)))))

;;;; magit-dash-pr-dashboard--build-entry (column structure)

(ert-deftest magit-dash/build-entry-columns ()
  "build-entry produces vector matching the column format with WT and separated Org/Repo."
  (let* ((pr '((number . 10)
               (title . "My PR")
               (updatedAt . "2024-06-01T12:00:00Z")
               (comments . 2)
               (reviewDecision . "APPROVED")
               (statusCheckRollup . ((state . "SUCCESS")))
               (url . "https://example.com/10")))
         (magit-dash-pr-columns (append '((author . nil) (drift . nil) (approvals . nil) (threads . nil))
                                        magit-dash-pr-columns))
         (entry (magit-dash-pr-dashboard--build-entry pr "myorg/myrepo"))
         (id (car entry))
         (vec (cadr entry)))
    (should (= 8 (length vec)))
    (should (equal "myrepo" (aref vec 0)))
    (should (equal "10" (aref vec 1)))
    (should (equal "✓" (substring-no-properties (aref vec 2))))
    (should (equal "My PR" (aref vec 3)))
    (should (equal "approved" (substring-no-properties (aref vec 7))))
    (should (equal 10 (plist-get id :number)))
    (should (equal "myorg/myrepo" (plist-get id :repo))))
  ;; With Org column enabled:
  (let* ((magit-dash-pr-show-org t)
         (magit-dash-pr-columns (append '((author . nil) (drift . nil) (approvals . nil) (threads . nil))
                                        magit-dash-pr-columns))
         (pr '((number . 10)
               (title . "My PR")
               (updatedAt . "2024-06-01T12:00:00Z")
               (comments . 2)
               (reviewDecision . "APPROVED")
               (statusCheckRollup . ((state . "SUCCESS")))
               (url . "https://example.com/10")))
         (entry (magit-dash-pr-dashboard--build-entry pr "myorg/myrepo"))
         (vec (cadr entry)))
    (should (= 9 (length vec)))
    (should (equal "myorg" (aref vec 0)))
    (should (equal "myrepo" (aref vec 1)))
    (should (equal "10" (aref vec 2)))))

(ert-deftest magit-dash/build-entry-truncates-long-title ()
  "Titles longer than 36 chars are truncated with an ellipsis."
  (let* ((pr `((number . 1)
               (title . ,(make-string 50 ?X))
               (updatedAt . "")
               (comments . 0)))
         (entry (magit-dash-pr-dashboard--build-entry pr "r"))
         (vec (cadr entry)))
    (should (<= (length (aref vec 3)) 37))))

;;;; magit-dash-mode-map RET binding

(ert-deftest magit-dash/ret-opens-magit-status ()
  "RET in `magit-dash-mode-map' is bound to `magit-dash-magit-status'."
  (should (eq (lookup-key magit-dash-mode-map (kbd "RET"))
              #'magit-dash-magit-status)))
;;;; magit-dash--batch-run

(ert-deftest magit-dash/batch-run-collects-ok ()
  "batch-run calls on-all-done with all results when each op returns 'ok."
  (let* ((repos (list (magit-dash-repo--make :name "r1" :path "/tmp/r1")
                      (magit-dash-repo--make :name "r2" :path "/tmp/r2")))
         (all-results nil))
    (magit-dash--batch-run
     repos
     (lambda (repo cb) (funcall cb 'ok))
     "test"
     (lambda (results) (setq all-results results)))
    (should (= 2 (length all-results)))
    (should (seq-every-p (lambda (r) (eq 'ok (cdr r))) all-results))))

(ert-deftest magit-dash/batch-run-mixed-statuses ()
  "batch-run handles a mix of 'ok, 'skipped, and 'error results."
  (let* ((statuses '(ok skipped error))
         (repos (list (magit-dash-repo--make :name "r1" :path "/tmp/r1")
                      (magit-dash-repo--make :name "r2" :path "/tmp/r2")
                      (magit-dash-repo--make :name "r3" :path "/tmp/r3")))
         (all-results nil)
         (idx 0))
    (magit-dash--batch-run
     repos
     (lambda (repo cb)
       (funcall cb (nth idx statuses))
       (setq idx (1+ idx)))
     "test"
     (lambda (results) (setq all-results results)))
    (should (= 1 (seq-count (lambda (r) (eq 'ok (cdr r))) all-results)))
    (should (= 1 (seq-count (lambda (r) (eq 'skipped (cdr r))) all-results)))
    (should (= 1 (seq-count (lambda (r) (eq 'error (cdr r))) all-results)))))

(ert-deftest magit-dash/batch-run-calls-on-all-done ()
  "batch-run calls on-all-done exactly once after the last repo completes."
  (let* ((repos (list (magit-dash-repo--make :name "r1" :path "/tmp/r1")))
         (call-count 0))
    (magit-dash--batch-run
     repos
     (lambda (_repo cb) (funcall cb 'ok))
     "test"
     (lambda (_) (setq call-count (1+ call-count))))
    (should (= 1 call-count))))

;;;; magit-dash--auto-commit-async

(ert-deftest magit-dash/auto-commit-async-skipped-when-clean ()
  "auto-commit-async returns 'skipped when git status --porcelain is empty."
  (let* ((repo (magit-dash-repo--make :name "r" :path "/tmp/r" :auto-commit t))
         (result nil))
    (cl-letf (((symbol-function 'magit-dash--run-git)
               (lambda (_path args on-success &optional _on-error)
                 (when (member "status" args)
                   (funcall on-success "")))))
      (magit-dash--auto-commit-async repo (lambda (s) (setq result s))))
    (should (eq 'skipped result))))

(ert-deftest magit-dash/auto-commit-async-ok-when-dirty ()
  "auto-commit-async returns 'ok after successful add+commit."
  (let* ((repo (magit-dash-repo--make :name "r" :path "/tmp/r" :auto-commit t))
         (result nil)
         (git-calls nil))
    (cl-letf (((symbol-function 'magit-dash--run-git)
               (lambda (_path args on-success &optional _on-error)
                 (push (car args) git-calls)
                 (cond
                  ((member "status" args) (funcall on-success " M foo.el"))
                  ((member "add" args) (funcall on-success ""))
                  ((member "commit" args) (funcall on-success ""))))))
      (magit-dash--auto-commit-async repo (lambda (s) (setq result s))))
    (should (eq 'ok result))
    (should (member "status" git-calls))
    (should (member "add" git-calls))
    (should (member "commit" git-calls))))

(ert-deftest magit-dash/auto-commit-async-error-on-add-failure ()
  "auto-commit-async returns 'error when git add fails."
  (let* ((repo (magit-dash-repo--make :name "r" :path "/tmp/r" :auto-commit t))
         (result nil))
    (cl-letf (((symbol-function 'magit-dash--run-git)
               (lambda (_path args on-success on-error)
                 (cond
                  ((member "status" args) (funcall on-success " M foo.el"))
                  ((member "add" args) (funcall on-error "error" 1))))))
      (magit-dash--auto-commit-async repo (lambda (s &optional _) (setq result s))))
    (should (eq 'error result))))

(ert-deftest magit-dash/auto-commit-async-uses-message-function ()
  "auto-commit-async uses the :auto-commit function to generate the commit message."
  (let* ((custom-msg "custom: my message")
         (repo (magit-dash-repo--make :name "r" :path "/tmp/r"
                                    :auto-commit (lambda (_r) custom-msg)))
         (commit-msg nil))
    (cl-letf (((symbol-function 'magit-dash--run-git)
               (lambda (_path args on-success &optional _on-error)
                 (cond
                  ((member "status" args) (funcall on-success " M foo.el"))
                  ((member "add" args) (funcall on-success ""))
                  ((member "commit" args)
                   (setq commit-msg (cadr (member "-m" args)))
                   (funcall on-success ""))))))
      (magit-dash--auto-commit-async repo #'ignore))
    (should (equal custom-msg commit-msg))))

;;;; magit-dash-auto-commit-only

(ert-deftest magit-dash/auto-commit-or-sync-p-eligibility ()
  "Eligibility matches auto-commit, auto-* flags, and sync overrides."
  (should-not (magit-dash--auto-commit-or-sync-p nil))
  (should-not (magit-dash--auto-commit-or-sync-p
               (magit-dash-repo--make :name "plain" :path "/tmp/plain")))
  (should (magit-dash--auto-commit-or-sync-p
           (magit-dash-repo--make :name "ac" :path "/tmp/ac" :auto-commit t)))
  (should (magit-dash--auto-commit-or-sync-p
           (magit-dash-repo--make :name "af" :path "/tmp/af" :auto-fetch t)))
  (should (magit-dash--auto-commit-or-sync-p
           (magit-dash-repo--make :name "ap" :path "/tmp/ap" :auto-push t)))
  (should (magit-dash--auto-commit-or-sync-p
           (magit-dash-repo--make :name "hook" :path "/tmp/hook"
                                  :hooks '(:sync (:operation "true"))))))

(ert-deftest magit-dash/auto-commit-only-errors-when-ineligible ()
  "Command signals `user-error' when repo enables neither auto-commit nor sync."
  (let ((repo (magit-dash-repo--make :name "plain" :path "/tmp/plain"))
        (magit-dash--marked-paths nil))
    (cl-letf (((symbol-function 'magit-dash--repo-at-point) (lambda () repo)))
      (should-error (magit-dash-auto-commit-only) :type 'user-error))))

(ert-deftest magit-dash/auto-commit-only-runs-commit-op-only ()
  "Single-repo run invokes only `:commit' for sync-enabled repos."
  (let* ((repo (magit-dash-repo--make :name "s1" :path "/tmp/s1"
                                      :auto-fetch t :auto-pull t :auto-push t))
         (magit-dash--marked-paths nil)
         (magit-dash--guarded-repos nil)
         (magit-dash--active-operations (make-hash-table :test #'equal))
         (magit-dash--operation-history nil)
         (ops nil)
         (refreshed nil))
    (cl-letf (((symbol-function 'magit-dash--repo-at-point) (lambda () repo))
              ((symbol-function 'magit-dash--run-operation)
               (lambda (_r op cb)
                 (push op ops)
                 (funcall cb 'ok)))
              ((symbol-function 'magit-dash-refresh-repo)
               (lambda (r &rest _) (push (magit-dash-repo-name r) refreshed))))
      (magit-dash-auto-commit-only))
    (should (equal ops '(:commit)))
    (should (equal refreshed '("s1")))))

(ert-deftest magit-dash/auto-commit-only-batch-and-marked ()
  "Batch mode filters to repos enabling auto-commit or sync."
  (let* ((r-ac (magit-dash-repo--make :name "ac" :path "/tmp/ac" :auto-commit t))
         (r-sy (magit-dash-repo--make :name "sy" :path "/tmp/sy" :auto-fetch t))
         (r-no (magit-dash-repo--make :name "no" :path "/tmp/no"))
         (magit-dash-repo-list (list r-ac r-sy r-no))
         (magit-dash--marked-paths nil)
         (batched nil)
         (label-seen nil))
    (cl-letf (((symbol-function 'magit-dash--visible-repos)
               (lambda () magit-dash-repo-list))
              ((symbol-function 'magit-dash--batch-run)
               (lambda (repos _op label &optional _done)
                 (setq batched (seq-map #'magit-dash-repo-name repos))
                 (setq label-seen label))))
      (magit-dash-auto-commit-only t)
      (should (equal batched '("ac" "sy")))
      (should (equal label-seen "magit-dash auto-commit-only"))
      (let ((magit-dash--marked-paths '("/tmp/sy" "/tmp/no")))
        (magit-dash-auto-commit-only)
        (should (equal batched '("sy")))))))

(ert-deftest magit-dash/auto-commit-only-batch-errors-when-none ()
  "Batch mode signals `user-error' when no eligible repositories match."
  (let* ((r-no (magit-dash-repo--make :name "no" :path "/tmp/no"))
         (magit-dash-repo-list (list r-no))
         (magit-dash--marked-paths nil))
    (cl-letf (((symbol-function 'magit-dash--visible-repos)
               (lambda () magit-dash-repo-list)))
      (should-error (magit-dash-auto-commit-only t) :type 'user-error))))

(ert-deftest magit-dash/auto-commit-only-bindings ()
  "Command is bound to `c s' in `magit-dash-mode-map', not in the menu."
  (should (eq (keymap-lookup magit-dash-mode-map "c s")
              #'magit-dash-auto-commit-only))
  (should-not (seq-find (lambda (s)
                          (eq (plist-get s :command)
                              'magit-dash-auto-commit-only))
                        (test-magit-dash--all-transient-suffixes 'magit-dash-menu))))

(ert-deftest magit-dash/menu-has-three-rows ()
  "`magit-dash-menu' has three rows and clone entries are conditional."
  (should (= 3 (length (get 'magit-dash-menu 'transient--layout))))
  (dolist (cmd '(magit-dash-clone-repo magit-dash-bootstrap-repo))
    (let ((suffix (seq-find (lambda (s) (eq (plist-get s :command) cmd))
                            (test-magit-dash--all-transient-suffixes 'magit-dash-menu))))
      (should suffix)
      (should (plist-get suffix :if)))))

;;;; magit-dash-commit-all (async)

(ert-deftest magit-dash/commit-all-async-user-error-when-none ()
  "commit-all signals user-error when no repos have :auto-commit configured."
  (let ((magit-dash-repo-list (list (magit-dash-repo--make :name "r" :path "/tmp/r"))))
    (should-error (magit-dash-commit-all) :type 'user-error)))

(ert-deftest magit-dash/commit-all-async-runs-batch ()
  "commit-all runs one batch for all repos with :auto-commit configured."
  (let* ((magit-dash-repo-list
          (list (magit-dash-repo--make :name "r1" :path "/tmp/r1" :auto-commit t)
                (magit-dash-repo--make :name "r2" :path "/tmp/r2")))
         (magit-dash--batch-all t)
         (batched-repos nil))
    (cl-letf (((symbol-function 'magit-dash--batch-run)
               (lambda (repos op _label &optional _done)
                 (should (eq op #'magit-dash--auto-commit-only-async))
                 (setq batched-repos (seq-map #'magit-dash-repo-name repos)))))
      (magit-dash-commit-all))
    (should (= 1 (length batched-repos)))
    (should (equal "r1" (car batched-repos)))))

;;;; magit-dash-auto-sync

(ert-deftest magit-dash/auto-sync-user-error-when-none ()
  "autosync signals user-error when no repos have :auto-commit or :auto-sync."
  (let ((magit-dash-repo-list (list (magit-dash-repo--make :name "r" :path "/tmp/r"))))
    (should-error (magit-dash-auto-sync) :type 'user-error)))

(ert-deftest magit-dash/auto-sync-dispatches-single-batch ()
  "autosync runs one batch for all repos with any auto operation configured."
  (let* ((magit-dash-repo-list
          (list (magit-dash-repo--make :name "c1" :path "/tmp/c1" :auto-commit t)
                (magit-dash-repo--make :name "f1" :path "/tmp/f1" :auto-fetch t)
                (magit-dash-repo--make :name "n1" :path "/tmp/n1")))
         (magit-dash--batch-all t)
         (batch-repos nil)
         (batch-labels nil))
    (cl-letf (((symbol-function 'magit-dash--batch-run)
               (lambda (repos _op label &optional _done)
                 (push label batch-labels)
                 (setq batch-repos repos))))
      (magit-dash-auto-sync))
    (should (= 1 (length batch-labels)))
    (should (equal "magit-dash autosync" (car batch-labels)))
    (should (= 2 (length batch-repos)))))

(ert-deftest magit-dash/auto-sync-commit-only-repo-included ()
  "autosync includes a repo with only :auto-commit in the single batch."
  (let* ((magit-dash-repo-list
          (list (magit-dash-repo--make :name "c1" :path "/tmp/c1" :auto-commit t)))
         (magit-dash--batch-all t)
         (batch-repos nil))
    (cl-letf (((symbol-function 'magit-dash--batch-run)
               (lambda (repos _op _label &optional _done)
                 (setq batch-repos repos))))
      (magit-dash-auto-sync))
    (should (= 1 (length batch-repos)))))

;;;; magit-dash-register :hooks

(ert-deftest magit-dash/register-hooks-stored ()
  ":hooks plist is stored verbatim on the struct."
  (let ((magit-dash-repo-list nil)
        (hooks '(:fetch (:post (docs)) :sync (:operation orchestrate))))
    (magit-dash-register :name "r" :path "/tmp/r" :hooks hooks)
    (should (equal hooks (magit-dash-repo-hooks (car magit-dash-repo-list))))))

(ert-deftest magit-dash/register-hooks-rejects-unknown-operation ()
  ":hooks with an operation outside fetch/pull/commit/push/sync signals user-error."
  (let ((magit-dash-repo-list nil))
    (should-error
     (magit-dash-register :name "r" :path "/tmp/r" :hooks '(:rebase (:pre (foo))))
     :type 'user-error)))

(ert-deftest magit-dash/register-hooks-rejects-unknown-slot ()
  ":hooks with a slot outside :pre/:post/:operation signals user-error."
  (let ((magit-dash-repo-list nil))
    (should-error
     (magit-dash-register :name "r" :path "/tmp/r" :hooks '(:fetch (:during (foo))))
     :type 'user-error)))

(ert-deftest magit-dash/register-auto-sync-command-deprecation-warning ()
  ":auto-sync-command logs a deprecation warning through logx."
  (let ((magit-dash-repo-list nil))
    (magit-dash-test-capturing-warnings warned
      (magit-dash-register :name "r" :path "/tmp/r" :auto-sync-command "make sync")
      (should warned))))

(ert-deftest magit-dash/register-auto-sync-command-aliases-to-sync-operation ()
  ":auto-sync-command translates to :hooks (:sync (:operation VALUE))."
  (let ((magit-dash-repo-list nil))
    (let ((logx-event-hook nil))
      (magit-dash-register :name "r" :path "/tmp/r" :auto-sync-command "make sync"))
    (should (equal "make sync"
                    (magit-dash--repo-operation (car magit-dash-repo-list) :sync)))))

(ert-deftest magit-dash/register-auto-sync-command-merges-with-explicit-hooks ()
  "Explicit :hooks and the :auto-sync-command alias merge rather than clobber."
  (let ((magit-dash-repo-list nil))
    (let ((logx-event-hook nil))
      (magit-dash-register :name "r" :path "/tmp/r"
                            :auto-sync-command "make sync"
                            :hooks '(:sync (:pre (notify)))))
    (let ((hooks (magit-dash-repo-hooks (car magit-dash-repo-list))))
      (should (equal "make sync" (magit-dash--hook-slot hooks :sync :operation)))
      (should (equal '(notify) (magit-dash--hook-slot hooks :sync :pre))))))

;;;; magit-dash-set-global-hooks

(ert-deftest magit-dash/set-global-hooks-stores-value ()
  (let (magit-dash-global-hooks)
    (magit-dash-set-global-hooks '(:fetch (:post (docs))))
    (should (equal '(:fetch (:post (docs))) magit-dash-global-hooks))))

(ert-deftest magit-dash/set-global-hooks-rejects-operation ()
  ":operation is not valid in `magit-dash-global-hooks'."
  (let (magit-dash-global-hooks)
    (should-error
     (magit-dash-set-global-hooks '(:sync (:operation orchestrate)))
     :type 'user-error)))

;;;; magit-dash--run-target

(ert-deftest magit-dash/run-target-string-runs-shell-command ()
  (let ((repo (magit-dash-repo--make :name "r" :path "/tmp/r"))
        (ran nil))
    (cl-letf (((symbol-function 'magit-dash--run-shell-string-async)
               (lambda (cmd _path cb) (setq ran cmd) (funcall cb 'ok))))
      (magit-dash--run-target repo "echo hi" (lambda (status &optional _) (should (eq 'ok status)))))
    (should (equal "echo hi" ran))))

(ert-deftest magit-dash/run-target-function-called-with-repo-and-callback ()
  (let* ((repo (magit-dash-repo--make :name "r" :path "/tmp/r"))
         (called-with nil))
    (magit-dash--run-target
     repo (lambda (r cb) (setq called-with r) (funcall cb 'ok))
     #'ignore)
    (should (eq repo called-with))))

(ert-deftest magit-dash/run-target-function-zero-args-called ()
  (let* ((repo (magit-dash-repo--make :name "r" :path "/tmp/r"))
         (called nil)
         (got-dir nil))
    (magit-dash--run-target
     repo (lambda () (setq called t got-dir default-directory))
     (lambda (status &optional _)
       (should (eq 'ok status))))
    (should called)
    (should (string-suffix-p "tmp/r/" got-dir))))

(ert-deftest magit-dash/run-target-function-one-arg-called ()
  (let* ((repo (magit-dash-repo--make :name "r" :path "/tmp/r"))
         (called-with nil))
    (magit-dash--run-target
     repo (lambda (r) (setq called-with r))
     (lambda (status &optional _)
       (should (eq 'ok status))))
    (should (eq repo called-with))))

(ert-deftest magit-dash/save-project-buffers-falls-back-to-project-el ()
  (let* ((projectile-mode nil)
         (project-current-called nil)
         (project-buffers-called nil)
         (saved nil)
         (buf (get-buffer-create "*magit-dash-test-buf*")))
    (with-current-buffer buf
      (setq-local buffer-file-name "/tmp/fake-file")
      (set-buffer-modified-p t))
    (cl-letf (((symbol-function 'project-current)
               (lambda (&optional _maybe-prompt _dir) (setq project-current-called t) 'fake-project))
              ((symbol-function 'project-buffers)
               (lambda (p)
                 (should (eq p 'fake-project))
                 (setq project-buffers-called t)
                 (list buf)))
              ((symbol-function 'save-buffer)
               (lambda () (setq saved t))))
      (unwind-protect
          (cl-letf (((symbol-function 'magit-dash--resolve-repo-path)
                     (lambda () "/tmp/")))
            (magit-dash-save-project-buffers)
            (should project-current-called)
            (should project-buffers-called)
            (should saved))
        (with-current-buffer buf
          (set-buffer-modified-p nil))
        (kill-buffer buf)))))

(ert-deftest magit-dash/drop-stashes-calls-magit-stash-clear ()
  "drop-stashes resolves repo path and calls magit-stash-clear interactively."
  (let ((resolved nil)
        (stash-cleared nil))
    (cl-letf (((symbol-function 'magit-dash--resolve-repo-path)
               (lambda () (setq resolved t) "/tmp/test-repo"))
              ((symbol-function 'magit-stash-clear)
               (lambda ()
                 (interactive)
                 (setq stash-cleared (equal default-directory "/tmp/test-repo/")))))
      (magit-dash-drop-stashes)
      (should resolved)
      (should stash-cleared))))

(ert-deftest magit-dash/run-target-symbol-resolves-via-commands ()
  (let ((repo (magit-dash-repo--make :name "r" :path "/tmp/r"
                                     :commands '((docs . "make docs"))))
        (ran nil))
    (cl-letf (((symbol-function 'magit-dash--run-shell-string-async)
               (lambda (cmd _path cb) (setq ran cmd) (funcall cb 'ok))))
      (magit-dash--run-target repo 'docs #'ignore))
    (should (equal "make docs" ran))))

(ert-deftest magit-dash/run-target-symbol-resolves-via-commands-with-background ()
  (let ((repo (magit-dash-repo--make :name "r" :path "/tmp/r"
                                     :commands '((docs . ("make docs" :background t)))))
        (ran nil))
    (cl-letf (((symbol-function 'magit-dash--run-shell-string-async)
               (lambda (cmd _path cb) (setq ran cmd) (funcall cb 'ok))))
      (magit-dash--run-target repo 'docs #'ignore))
    (should (equal "make docs" ran))))

(ert-deftest magit-dash/run-target-symbol-not-in-commands-errors ()
  (let ((repo (magit-dash-repo--make :name "r" :path "/tmp/r"))
        (result nil))
    (magit-dash--run-target repo 'missing (lambda (status &optional text) (setq result (cons status text))))
    (should (eq 'error (car result)))))

(ert-deftest magit-dash/run-target-unsupported-type-errors ()
  (let ((repo (magit-dash-repo--make :name "r" :path "/tmp/r"))
        (result nil))
    (magit-dash--run-target repo 42 (lambda (status &optional _) (setq result status)))
    (should (eq 'error result))))

;;;; magit-dash--run-operation: hooks and operation resolution

(ert-deftest magit-dash/run-operation-runs-pre-then-operation-then-post ()
  "pre, operation, and post run in that order for a single op."
  (let* ((order nil)
         (repo (magit-dash-repo--make
                :name "r" :path "/tmp/r"
                :hooks (list :fetch (list :pre (list (lambda (_r cb) (push 'pre order) (funcall cb 'ok)))
                                          :post (list (lambda (_r cb) (push 'post order) (funcall cb 'ok)))
                                          :operation (lambda (_r cb) (push 'op order) (funcall cb 'ok)))))))
    (magit-dash--run-operation repo :fetch (lambda (&rest _) (push 'done order)))
    (should (equal '(done post op pre) order))))

(ert-deftest magit-dash/run-operation-global-outermost-for-pre ()
  "Global :pre hooks run before repo :pre hooks."
  (let* ((order nil)
         (magit-dash-global-hooks
          (list :fetch (list :pre (list (lambda (_r cb) (push 'global order) (funcall cb 'ok))))))
         (repo (magit-dash-repo--make
                :name "r" :path "/tmp/r"
                :hooks (list :fetch (list :pre (list (lambda (_r cb) (push 'local order) (funcall cb 'ok)))
                                          :operation (lambda (_r cb) (funcall cb 'ok)))))))
    (magit-dash--run-operation repo :fetch #'ignore)
    (should (equal '(local global) order))))

(ert-deftest magit-dash/run-operation-repo-outermost-for-post ()
  "Repo :post hooks run before global :post hooks (global closes last)."
  (let* ((order nil)
         (magit-dash-global-hooks
          (list :fetch (list :post (list (lambda (_r cb) (push 'global order) (funcall cb 'ok))))))
         (repo (magit-dash-repo--make
                :name "r" :path "/tmp/r"
                :hooks (list :fetch (list :post (list (lambda (_r cb) (push 'local order) (funcall cb 'ok)))
                                          :operation (lambda (_r cb) (funcall cb 'ok)))))))
    (magit-dash--run-operation repo :fetch #'ignore)
    (should (equal '(global local) order))))

(ert-deftest magit-dash/run-operation-multiple-pre-targets-run-in-order ()
  (let* ((order nil)
         (repo (magit-dash-repo--make
                :name "r" :path "/tmp/r"
                :hooks (list :fetch (list :pre (list (lambda (_r cb) (push 'a order) (funcall cb 'ok))
                                                      (lambda (_r cb) (push 'b order) (funcall cb 'ok)))
                                          :operation (lambda (_r cb) (funcall cb 'ok)))))))
    (magit-dash--run-operation repo :fetch #'ignore)
    (should (equal '(b a) order))))

(ert-deftest magit-dash/run-operation-pre-failure-skips-operation ()
  "A `:pre' hook signaling `error' skips the operation; ON-COMPLETE gets `skipped'."
  (let* ((op-ran nil)
         (result nil)
         (repo (magit-dash-repo--make
                :name "r" :path "/tmp/r"
                :hooks (list :fetch (list :pre (list (lambda (_r cb) (funcall cb 'error "boom")))
                                          :operation (lambda (_r cb) (setq op-ran t) (funcall cb 'ok)))))))
    (magit-dash--run-operation repo :fetch (lambda (status &optional text) (setq result (cons status text))))
    (should (null op-ran))
    (should (eq 'skipped (car result)))))

(ert-deftest magit-dash/run-operation-post-failure-does-not-fail-overall-status ()
  "A `:post' hook failure is not reflected in the status passed to ON-COMPLETE."
  (let* ((result nil)
         (repo (magit-dash-repo--make
                :name "r" :path "/tmp/r"
                :hooks (list :fetch (list :post (list (lambda (_r cb) (funcall cb 'error "boom")))
                                          :operation (lambda (_r cb) (funcall cb 'ok)))))))
    (magit-dash--run-operation repo :fetch (lambda (status &optional _) (setq result status)))
    (should (eq 'ok result))))

(ert-deftest magit-dash/run-operation-post-does-not-run-after-error ()
  (let* ((post-ran nil)
         (repo (magit-dash-repo--make
                :name "r" :path "/tmp/r"
                :hooks (list :fetch (list :post (list (lambda (_r cb) (setq post-ran t) (funcall cb 'ok)))
                                          :operation (lambda (_r cb) (funcall cb 'error "op failed")))))))
    (magit-dash--run-operation repo :fetch #'ignore)
    (should (null post-ran))))

(ert-deftest magit-dash/run-operation-step-uses-operation-override-when-auto-flag-set ()
  "A step's `:operation' override runs instead of the default while the step
is still gated by its own auto-* flag."
  (let* ((default-ran nil) (override-ran nil)
         (repo (magit-dash-repo--make
                :name "r" :path "/tmp/r" :auto-fetch t
                :hooks (list :fetch (list :operation (lambda (_r cb) (setq override-ran t) (funcall cb 'ok)))))))
    (cl-letf (((symbol-function 'magit-dash--auto-fetch-async)
               (lambda (_r cb) (setq default-ran t) (funcall cb 'ok))))
      (magit-dash--run-operation repo :fetch #'ignore))
    (should override-ran)
    (should (null default-ran))))

(ert-deftest magit-dash/sync-operation-override-bypasses-entire-default-pipeline ()
  "A `:sync' `:operation' override replaces fetch/pull/commit/push entirely —
they are not consulted even when their own auto-* flags are set."
  (let* ((step-ran nil) (override-ran nil)
         (repo (magit-dash-repo--make
                :name "r" :path "/tmp/r"
                :auto-fetch t :auto-pull t :auto-commit t :auto-push t
                :hooks (list :sync (list :operation (lambda (_r cb) (setq override-ran t) (funcall cb 'ok)))))))
    (cl-letf (((symbol-function 'magit-dash--auto-fetch-async)
               (lambda (_r cb) (setq step-ran t) (funcall cb 'ok)))
              ((symbol-function 'magit-dash--auto-pull-async)
               (lambda (_r cb) (setq step-ran t) (funcall cb 'ok)))
              ((symbol-function 'magit-dash--auto-commit-async)
               (lambda (_r cb) (setq step-ran t) (funcall cb 'ok)))
              ((symbol-function 'magit-dash--auto-push-async)
               (lambda (_r cb) (setq step-ran t) (funcall cb 'ok))))
      (magit-dash--auto-sync-async repo #'ignore))
    (should override-ran)
    (should (null step-ran))))

;;;; magit-dash--auto-sync-pipeline-async: default `:sync' implementation

(ert-deftest magit-dash/auto-sync-pipeline-matches-legacy-behavior-fetch-pull ()
  "The migrated default pipeline runs fetch then pull for :auto-pull, same as before."
  (let* ((order nil)
         (repo (magit-dash-repo--make :name "r" :path "/tmp/r" :auto-pull t)))
    (cl-letf (((symbol-function 'magit-dash--auto-fetch-async)
               (lambda (_r cb) (push 'fetch order) (funcall cb 'ok)))
              ((symbol-function 'magit-dash--auto-pull-async)
               (lambda (_r cb) (push 'pull order) (funcall cb 'ok))))
      (magit-dash--auto-sync-async repo #'ignore))
    (should (equal '(pull fetch) order))))

(ert-deftest magit-dash/auto-sync-pipeline-aborts-on-step-error ()
  (let* ((order nil)
         (repo (magit-dash-repo--make :name "r" :path "/tmp/r" :auto-fetch t :auto-commit t)))
    (cl-letf (((symbol-function 'magit-dash--auto-fetch-async)
               (lambda (_r cb) (push 'fetch order) (funcall cb 'error "boom")))
              ((symbol-function 'magit-dash--auto-commit-async)
               (lambda (_r cb) (push 'commit order) (funcall cb 'ok))))
      (magit-dash--auto-sync-async repo #'ignore))
    (should (equal '(fetch) order))))

(ert-deftest magit-dash/auto-sync-pipeline-skipped-when-no-steps-configured ()
  (let ((repo (magit-dash-repo--make :name "r" :path "/tmp/r"))
        (result nil))
    (magit-dash--auto-sync-async repo (lambda (status &optional _) (setq result status)))
    (should (eq 'skipped result))))

;;;; magit-dash--has-sync-configured-p

(ert-deftest magit-dash/has-sync-configured-p-true-for-sync-operation-only ()
  "A repo with only a `:sync' `:operation' override (no auto-* flags) counts as configured."
  (let ((repo (magit-dash-repo--make
               :name "r" :path "/tmp/r"
               :hooks (list :sync (list :operation "make sync")))))
    (should (magit-dash--has-sync-configured-p repo))))

(ert-deftest magit-dash/has-sync-configured-p-false-when-nothing-set ()
  (let ((repo (magit-dash-repo--make :name "r" :path "/tmp/r")))
    (should (null (magit-dash--has-sync-configured-p repo)))))

;;;; Agent-shell commands

(ert-deftest magit-dash/agent-shell-queue-callable ()
  "agent-shell-queue command calls agent-shell-queue-buffer-open."
  (let ((called nil))
    (cl-letf (((symbol-function 'magit-dash--repo-at-point)
               (lambda () (magit-dash-repo--make :name "r" :path "/tmp/r")))
              ((symbol-function 'agent-shell-queue-buffer-open)
               (lambda () (interactive) (setq called t))))
      (magit-dash-agent-shell-queue))
    (should called)))

(ert-deftest magit-dash/agent-shell-new-prompts-session-before-create ()
  "agent-shell-new prompts for agent and session before creating shell."
  (let ((order nil)
        (start-args nil))
    (cl-letf* (((symbol-function 'magit-dash--repo-at-point)
               (lambda () (magit-dash-repo--make :name "r" :path "/tmp/r")))
              ((symbol-function 'agent-shell-select-config)
               (lambda (&rest _)
                 (push :select-agent order)
                 'mock-config))
              ((symbol-function 'completing-read)
               (lambda (prompt _choices &rest _)
                 (push (list :prompt-session prompt) order)
                 "New session"))
              ((symbol-function 'agent-shell--start)
               (lambda (&rest args)
                 (push :start order)
                 (setq start-args args)
                 'mock-buf)))
      (magit-dash-agent-shell-new)
      (should (equal (nreverse order)
                     '(:select-agent (:prompt-session "Session (default New session): ") :start)))
      (should (eq (plist-get start-args :session-strategy) 'new))
      (should (eq (plist-get start-args :new-session) t))
      (should (eq (plist-get start-args :config) 'mock-config)))))

(ert-deftest magit-dash/agent-shell-new-load-previous-strategy ()
  "agent-shell-new selects 'prompt strategy when 'Load previous session' is chosen."
  (let ((start-args nil))
    (cl-letf* (((symbol-function 'magit-dash--repo-at-point)
               (lambda () (magit-dash-repo--make :name "r" :path "/tmp/r")))
              ((symbol-function 'agent-shell-select-config)
               (lambda (&rest _) 'mock-config))
              ((symbol-function 'completing-read)
               (lambda (&rest _) "Load previous session"))
              ((symbol-function 'agent-shell--start)
               (lambda (&rest args)
                 (setq start-args args)
                 'mock-buf)))
      (magit-dash-agent-shell-new)
      (should (eq (plist-get start-args :session-strategy) 'prompt))
      (should (eq (plist-get start-args :new-session) nil)))))

(ert-deftest magit-dash/agent-shell-project-buffers-p-checks-functions ()
  "`magit-dash--agent-shell-project-buffers-p' delegates to available project buffer fns."
  (let ((repo (magit-dash-repo--make :name "r" :path "/tmp/r")))
    ;; Menu project buffers returns non-nil
    (cl-letf* (((symbol-function 'magit-dash--repo-at-point) (lambda () repo))
               ((symbol-function 'agent-shell-menu-project-buffers)
                (lambda () '("menu-buf")))
               ((symbol-function 'agent-shell-workflow--project-buffers)
                (lambda (_) nil)))
      (should (magit-dash--agent-shell-project-buffers-p)))
    ;; Falls back to agent-shell-workflow--project-buffers
    (cl-letf* (((symbol-function 'magit-dash--repo-at-point) (lambda () repo))
               ((symbol-function 'agent-shell-menu-project-buffers)
                (lambda () nil))
               ((symbol-function 'agent-shell-workflow--project-buffers)
                (lambda (_) '("wf-buf"))))
      (should (magit-dash--agent-shell-project-buffers-p)))
    ;; Neither returns buffers
    (cl-letf* (((symbol-function 'magit-dash--repo-at-point) (lambda () repo))
               ((symbol-function 'agent-shell-menu-project-buffers)
                (lambda () nil))
               ((symbol-function 'agent-shell-workflow--project-buffers)
                (lambda (_) nil)))
      (should-not (magit-dash--agent-shell-project-buffers-p)))))

;;;; magit-dash--parse-worktrees

(defconst magit-dash-test--worktree-output
  '("worktree /tmp/main"
    "HEAD abc123def456"
    "branch refs/heads/main"
    ""
    "worktree /tmp/wt1"
    "HEAD 111111aaaaaa"
    "branch refs/heads/feature-1"
    ""
    "worktree /tmp/wt2"
    "HEAD 222222bbbbbb"
    "detached"
    "")
  "Sample `git worktree list --porcelain' output as a list of lines.")

(ert-deftest magit-dash/parse-worktrees-skips-main ()
  "parse-worktrees omits the main worktree (first block)."
  (let ((result (magit-dash--parse-worktrees
                 "/tmp/main"
                 magit-dash-test--worktree-output)))
    (should (= 2 (length result)))
    (should-not (seq-find (lambda (r) (equal "/tmp/main" (magit-dash-repo-path r)))
                          result))))

(ert-deftest magit-dash/parse-worktrees-hides-review-worktrees ()
  "code-review worktrees under .wt/cr/ are hidden unless opted in."
  (let ((lines '("worktree /tmp/main" "HEAD a" "branch refs/heads/main" ""
                 "worktree /tmp/main/.wt/cr/42" "HEAD b" "detached" ""
                 "worktree /tmp/main/.wt/pr-7" "HEAD c" "branch refs/heads/x" "")))
    (let ((magit-dash-show-review-worktrees nil))
      (should (equal '("/tmp/main/.wt/pr-7")
                     (seq-map #'magit-dash-repo-path
                              (magit-dash--parse-worktrees "/tmp/main" lines)))))
    (let ((magit-dash-show-review-worktrees t))
      (should (= 2 (length (magit-dash--parse-worktrees "/tmp/main" lines)))))))

(ert-deftest magit-dash/keyboard-quit-guards-running-refresh ()
  "A running refresh needs two presses and a confirmation to cancel."
  (with-temp-buffer
    (let ((magit-dash--refresh-cancel-handle #'ignore)
          (magit-dash--last-quit-time nil)
          (cancelled nil))
      (setq magit-dash--dim-overlay (make-overlay (point-min) (point-max)))
      (cl-letf (((symbol-function 'magit-dash--cancel-refresh-jobs)
                 (lambda () (setq cancelled t)))
                ((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
        (magit-dash-keyboard-quit)
        (should-not cancelled)
        (magit-dash-keyboard-quit)
        (should cancelled)))))

(ert-deftest magit-dash/refresh-cancel-preserves-cached-stats ()
  "Stats remain available before and after cancelling a refresh."
  (let* ((path "/tmp/cancel-restore")
         (repo (magit-dash-repo--make :name "r" :path path))
         (magit-dash-gh--cache (make-hash-table :test #'equal))
         (magit-dash-gh--cache-requests (make-hash-table :test #'equal))
         (stats '(:branch "feature" :head-hash "abc")))
    (magit-dash-gh--cache-set path :stats stats)
    (cl-letf (((symbol-function 'magit-dash--populate-stats-async) (lambda (&rest _) #'ignore))
              ((symbol-function 'magit-dash-gh-ci-fetch-batch) (lambda (&rest _) #'ignore))
              ((symbol-function 'magit-dash--refresh-fetch-or-sync-async) (lambda (&rest _) #'ignore)))
      (let ((handle (magit-dash--refresh-repos (list repo) nil t)))
        (should (equal stats (magit-dash-gh--cache-get path :stats)))
        (funcall handle :cancel)
        (should (equal stats (magit-dash-gh--cache-get path :stats)))))))

(ert-deftest magit-dash/parse-worktrees-paths ()
  "parse-worktrees sets correct paths on returned structs."
  (let ((result (magit-dash--parse-worktrees
                 "/tmp/main"
                 magit-dash-test--worktree-output)))
    (should (equal "/tmp/wt1" (magit-dash-repo-path (nth 0 result))))
    (should (equal "/tmp/wt2" (magit-dash-repo-path (nth 1 result))))))

(ert-deftest magit-dash/parse-worktrees-names ()
  "parse-worktrees constructs names from main-repo basename and branch."
  (let ((result (magit-dash--parse-worktrees
                 "/tmp/main"
                 magit-dash-test--worktree-output)))
    (should (equal "main@feature-1" (magit-dash-repo-name (nth 0 result))))
    (should (equal "main@detached" (magit-dash-repo-name (nth 1 result))))))

(ert-deftest magit-dash/parse-worktrees-worktree-flag ()
  "parse-worktrees sets :worktree t on all returned structs."
  (let ((result (magit-dash--parse-worktrees
                 "/tmp/main"
                 magit-dash-test--worktree-output)))
    (should (seq-every-p #'magit-dash-repo-worktree result))))

(ert-deftest magit-dash/parse-worktrees-empty-output ()
  "parse-worktrees returns nil when only the main worktree is listed."
  (let ((result (magit-dash--parse-worktrees
                 "/tmp/main"
                 '("worktree /tmp/main" "HEAD abc123" "branch refs/heads/main" ""))))
    (should (null result))))

(ert-deftest magit-dash/parse-worktrees-uses-registered-name ()
  "parse-worktrees uses the registered repo's :name, not the path basename, when they differ."
  (let* ((magit-dash-repo-list
          (list (magit-dash-repo--make :name "custom-name" :path "/tmp/main")))
         (result (magit-dash--parse-worktrees
                  "/tmp/main"
                  magit-dash-test--worktree-output)))
    (should (equal "custom-name@feature-1" (magit-dash-repo-name (nth 0 result))))
    (should (equal "custom-name@detached" (magit-dash-repo-name (nth 1 result))))))

(ert-deftest magit-dash/parse-worktrees-inherits-parent-sort-hint ()
  "parse-worktrees copies the registered parent's :sort-hint onto each worktree."
  (let* ((magit-dash-repo-list
          (list (magit-dash-repo--make :name "main" :path "/tmp/main" :sort-hint 7)))
         (result (magit-dash--parse-worktrees
                  "/tmp/main"
                  magit-dash-test--worktree-output)))
    (should (seq-every-p (lambda (r) (= 7 (magit-dash-repo-sort-hint r))) result))))

(ert-deftest magit-dash/parse-worktrees-no-sort-hint-when-unregistered ()
  "parse-worktrees leaves :sort-hint nil when the parent isn't a registered repo."
  (let* ((magit-dash-repo-list nil)
         (result (magit-dash--parse-worktrees
                  "/tmp/main"
                  magit-dash-test--worktree-output)))
    (should (seq-every-p (lambda (r) (null (magit-dash-repo-sort-hint r))) result))))

(ert-deftest magit-dash/parse-worktrees-inherits-parent-include-ci ()
  "parse-worktrees copies the registered parent's :include-ci onto each worktree."
  (let* ((magit-dash-repo-list
          (list (magit-dash-repo--make :name "main" :path "/tmp/main" :include-ci t)))
         (result (magit-dash--parse-worktrees
                  "/tmp/main"
                  magit-dash-test--worktree-output)))
    (should (seq-every-p #'magit-dash-repo-include-ci result))))

(ert-deftest magit-dash/parse-worktrees-no-include-ci-when-parent-disabled ()
  "parse-worktrees leaves :include-ci nil when the parent doesn't have it set."
  (let* ((magit-dash-repo-list
          (list (magit-dash-repo--make :name "main" :path "/tmp/main")))
         (result (magit-dash--parse-worktrees
                  "/tmp/main"
                  magit-dash-test--worktree-output)))
    (should (seq-every-p (lambda (r) (null (magit-dash-repo-include-ci r))) result))))

;;;; magit-dash--sorted-repos with worktrees

(ert-deftest magit-dash/sorted-repos-appends-worktrees ()
  "sorted-repos places discovered worktrees immediately after their parent."
  (let* ((main (magit-dash-repo--make :name "main" :path "/tmp/main"))
         (wt (magit-dash-repo--make :name "main@feat" :path "/tmp/wt" :worktree t))
         (magit-dash-gh--cache (make-hash-table :test #'equal))
         (magit-dash-show-discovered-worktrees t))
    (magit-dash-gh--cache-set "/tmp/main" :worktrees (list wt))
    (let ((result (magit-dash--sorted-repos (list main))))
      (should (= 2 (length result)))
      (should (equal "main" (magit-dash-repo-name (nth 0 result))))
      (should (equal "main@feat" (magit-dash-repo-name (nth 1 result)))))))

;;;; Column configuration

(ert-deftest magit-dash/column-enabled-defaults ()
  "CI is enabled by default; upstream is disabled by default in magit-dash-columns."
  (should (eq t (alist-get 'ci magit-dash-columns)))
  (should (eq nil (alist-get 'upstream magit-dash-columns))))

(ert-deftest magit-dash/savehist-additional-variables ()
  "magit-dash-columns is included in savehist-additional-variables."
  (let ((was-on (bound-and-true-p magit-dash-global-mode)))
    (unwind-protect
        (progn
          (unless was-on (magit-dash-global-mode 1))
          (should (memq 'magit-dash-columns savehist-additional-variables))
          (should (memq #'magit-dash--which-key-register-replacements which-key-mode-hook)))
      (unless was-on
        (magit-dash-global-mode -1)))))

(ert-deftest magit-dash/global-mode-managed-settings ()
  "Enabling `magit-dash-global-mode' applies managed settings; disabling reverts them."
  (let ((magit-dash-global-mode nil)
        (vc-follow-symlinks nil)
        (version-control nil))
    (unwind-protect
        (progn
          (magit-dash-global-mode 1)
          (should (eq vc-follow-symlinks t))
          (should (eq version-control t))
          (magit-dash-global-mode -1)
          (should (null vc-follow-symlinks))
          (should (null version-control)))
      (magit-dash-global-mode -1))))

(ert-deftest magit-dash/global-mode-after-load-hook ()
  "Enabling `magit-dash-global-mode' manages after-load hook; disabling cleans up."
  (let ((magit-dash-global-mode nil)
        (after-load-functions nil))
    (unwind-protect
        (progn
          (magit-dash-global-mode 1)
          (should (memq #'magit-dash-global--on-after-load after-load-functions))
          (magit-dash-global-mode -1)
          (should-not (memq #'magit-dash-global--on-after-load after-load-functions)))
      (magit-dash-global-mode -1))))

(ert-deftest magit-dash/global-mode-on-after-load-code-review ()
  "When code-review loads, `magit-dash-global--on-after-load' refreshes PR review keys."
  (let ((called nil))
    (cl-letf (((symbol-function 'magit-dash-pr-dashboard--setup-code-review-keys)
               (lambda () (setq called t))))
      (magit-dash-global--on-after-load "/path/to/code-review.el")
      (should called)
      (setq called nil)
      (magit-dash-global--on-after-load "/path/to/other.el")
      (should-not called))))

(ert-deftest magit-dash/column-disabled ()
  "A disabled column is excluded from active-columns."
  (let ((magit-dash-columns
         '((name . t) (branch . nil) (fetched . t) (status . t) (worktree . t))))
    (should-not (magit-dash--column-enabled-p 'branch))
    (should-not (member 'branch (magit-dash--active-columns)))))

(ert-deftest magit-dash/build-format-omits-disabled-columns ()
  "build-format produces a vector that excludes disabled columns."
  (let ((magit-dash-columns
         '((name . t) (branch . nil) (fetched . t) (updated . nil) (ci . nil) (status . t)
           (worktree . nil) (sync . nil) (cached . nil)))
        (repos (list (magit-dash-repo--make :name "r" :path "/tmp/r"))))
    (let ((fmt (magit-dash--build-format repos)))
      (should (= 3 (length fmt)))
      (should-not (seq-find (lambda (col) (equal "Branch" (car col))) (append fmt nil)))
      (should-not (seq-find (lambda (col) (equal "Type" (car col))) (append fmt nil))))))

(ert-deftest magit-dash/build-entry-matches-format ()
  "build-entry vector length matches active-column count."
  (let ((magit-dash-columns
         '((name . t) (branch . t) (fetched . nil) (status . t) (worktree . nil)))
        (magit-dash--worktree-map (make-hash-table :test #'equal)))
    (cl-letf (((symbol-function 'magit-dash--get-stats-fast)
               (lambda (_)
                 (list :branch "main" :ahead 0 :behind 0 :dirty nil :fetch-age 60.0
                       :head-hash "abc" :recent-log "" :remote-origin nil
                       :uncommitted-files nil))))
      (let* ((repo (magit-dash-repo--make :name "r" :path "/tmp/r"))
             (entry (magit-dash--build-entry repo))
             (active (magit-dash--active-columns)))
        (should (= (length active) (length (cadr entry))))))))

;;;; New command user-error conditions

(ert-deftest magit-dash/visit-buffer-user-error-when-none ()
  "visit-buffer signals user-error when no buffers visit the repo."
  (let ((magit-dash-repo-list nil))
    (cl-letf (((symbol-function 'magit-dash--repo-at-point)
               (lambda () (magit-dash-repo--make :name "r" :path "/nonexistent/path")))
              ((symbol-function 'buffer-list) (lambda (&optional _) nil)))
      (should-error (magit-dash-visit-buffer) :type 'user-error))))

(ert-deftest magit-dash/worktree-delete-user-error-when-not-worktree ()
  "worktree-delete signals user-error when the entry is not a worktree."
  (cl-letf (((symbol-function 'magit-dash--repo-at-point)
             (lambda () (magit-dash-repo--make :name "r" :path "/tmp/r"))))
    (should-error (magit-dash-worktree-delete) :type 'user-error)))

(ert-deftest magit-dash/worktree-delete-uses-row-path ()
  "Delete passes the selected path to the risk-checked deleter, not to Magit."
  (let ((repo (magit-dash-repo--make :name "wt" :path "/tmp/wt" :worktree t))
        deleted)
    (cl-letf (((symbol-function 'magit-dash--repo-at-point) (lambda () repo))
              ((symbol-function 'magit-worktree-delete)
               (lambda (&rest _) (error "must not bypass the risk check")))
              ((symbol-function 'magit-dash-pr-delete-worktree)
               (lambda (path &rest _) (setq deleted path)))
              ((symbol-function 'magit-dash-refresh) #'ignore))
      (magit-dash-worktree-delete)
      (should (equal deleted "/tmp/wt")))))

(ert-deftest magit-dash/worktree-add-user-error-when-at-worktree ()
  "worktree-add signals user-error when the entry is itself a worktree."
  (cl-letf (((symbol-function 'magit-dash--repo-at-point)
             (lambda () (magit-dash-repo--make :name "r@feat" :path "/tmp/wt" :worktree t))))
    (should-error (magit-dash-worktree-add) :type 'user-error)))

;;;; worktree branch field

(ert-deftest magit-dash/parse-worktrees-stores-branch ()
  "parse-worktrees stores branch name in the :branch struct slot."
  (let ((result (magit-dash--parse-worktrees
                 "/tmp/main"
                 magit-dash-test--worktree-output)))
    (should (equal "feature-1" (magit-dash-repo-branch (nth 0 result))))
    (should (equal "detached"  (magit-dash-repo-branch (nth 1 result))))))

(ert-deftest magit-dash/build-entry-branch-falls-back-to-struct ()
  "build-entry uses struct :branch when stats return empty string."
  (let ((magit-dash-columns
         '((name . t) (branch . t) (fetched . nil) (ci . nil) (status . nil)
           (worktree . nil) (sync . nil) (cached . nil)))
        (magit-dash-gh--cache (make-hash-table :test #'equal)))
    (cl-letf (((symbol-function 'magit-dash--get-stats-fast)
               (lambda (_) (list :branch "" :ahead 0 :behind 0 :dirty nil :fetch-age nil
                                 :head-hash "abc" :recent-log "" :remote-origin nil
                                 :uncommitted-files nil))))
      (let* ((repo (magit-dash-repo--make :name "r@feat" :path "/tmp/wt"
                                        :worktree t :branch "feat"))
             (entry (magit-dash--build-entry repo))
             (branch-cell (aref (cadr entry) 1)))
        (should (equal "feat" (substring-no-properties branch-cell)))))))

(ert-deftest magit-dash/build-entry-branch-uses-stats-when-available ()
  "build-entry uses stats :branch when non-empty, even for worktrees."
  (let ((magit-dash-columns
         '((name . t) (branch . t) (fetched . nil) (ci . nil) (status . nil)
           (worktree . nil) (sync . nil) (cached . nil)))
        (magit-dash-gh--cache (make-hash-table :test #'equal)))
    (cl-letf (((symbol-function 'magit-dash--get-stats-fast)
               (lambda (_) (list :branch "live-branch" :ahead 0 :behind 0 :dirty nil :fetch-age nil
                                 :head-hash "abc" :recent-log "" :remote-origin nil
                                 :uncommitted-files nil))))
      (let* ((repo (magit-dash-repo--make :name "r@old" :path "/tmp/wt"
                                        :worktree t :branch "old"))
             (entry (magit-dash--build-entry repo))
             (branch-cell (aref (cadr entry) 1)))
        (should (equal "live-branch" (substring-no-properties branch-cell)))))))

(ert-deftest magit-dash/build-entry-name-replaces-branch-with-placeholder ()
  "build-entry's Name column displays indented worktree directory basename."
  (let ((magit-dash-columns
         '((name . t) (branch . t) (fetched . nil) (ci . nil) (status . nil)
           (worktree . nil) (sync . nil) (cached . nil)))
        (magit-dash-gh--cache (make-hash-table :test #'equal)))
    (cl-letf (((symbol-function 'magit-dash--get-stats-fast)
               (lambda (_) (list :branch nil :ahead 0 :behind 0 :dirty nil :fetch-age nil
                                 :head-hash "abc" :recent-log "" :remote-origin nil
                                 :uncommitted-files nil))))
      (let* ((repo (magit-dash-repo--make :name "main@feature-1" :path "/tmp/wt"
                                        :worktree t :branch "feature-1"))
             (entry (magit-dash--build-entry repo))
             (name-cell (aref (cadr entry) 0)))
        (should (equal "  wt" (substring-no-properties name-cell)))))))

(ert-deftest magit-dash/format-worktree-name-uses-dir-basename ()
  "Worktree name formatting returns the basename of the worktree directory."
  (let ((repo (magit-dash-repo--make :name "myrepo@feature" :path "/tmp/work/feature-wt/"
                                    :worktree t :branch "feature")))
    (should (equal "feature-wt" (magit-dash--format-worktree-name repo)))))

(ert-deftest magit-dash/classify-porcelain-status ()
  "Classify porcelain status into uncommitted, untracked, and submodule dirty flags."
  (let ((magit-dash--submodule-path-set (make-hash-table :test #'equal))
        (magit-dash-gh--cache (make-hash-table :test #'equal)))
    (puthash "/tmp/repo/submodule-dir" "submodule-dir" magit-dash--submodule-path-set)
    (let ((res (magit-dash--classify-porcelain-status "/tmp/repo" '("?? newfile.txt"))))
      (should (plist-get res :untracked))
      (should-not (plist-get res :uncommitted))
      (should-not (plist-get res :submodule-dirty)))
    (let ((res (magit-dash--classify-porcelain-status "/tmp/repo" '(" M src/foo.el"))))
      (should-not (plist-get res :untracked))
      (should (plist-get res :uncommitted))
      (should-not (plist-get res :submodule-dirty)))
    (let ((res (magit-dash--classify-porcelain-status "/tmp/repo" '(" M submodule-dir"))))
      (should-not (plist-get res :untracked))
      (should-not (plist-get res :uncommitted))
      (should (plist-get res :submodule-dirty)))
    (let ((res (magit-dash--classify-porcelain-status "/tmp/repo" '("?? file.txt" " M src/foo.el" " M submodule-dir"))))
      (should (plist-get res :untracked))
      (should (plist-get res :uncommitted))
      (should (plist-get res :submodule-dirty)))))

(ert-deftest magit-dash/format-status-granular ()
  "Format status properly displays !, ?, and S for granular states."
  (should (equal "?" (substring-no-properties (magit-dash--format-status 0 0 nil t nil))))
  (should (equal "S" (substring-no-properties (magit-dash--format-status 0 0 nil nil t))))
  (should (equal "! ? S" (substring-no-properties (magit-dash--format-status 0 0 t t t))))
  (should (equal "↑1 ↓2 ! ? S" (substring-no-properties (magit-dash--format-status 1 2 t t t)))))

(ert-deftest magit-dash/build-entry-name-unchanged-for-non-worktree ()
  "build-entry's Name column is untouched for a plain (non-worktree) repo."
  (let ((magit-dash-columns
         '((name . t) (branch . t) (fetched . nil) (ci . nil) (status . nil)
           (worktree . nil) (sync . nil) (cached . nil)))
        (magit-dash-gh--cache (make-hash-table :test #'equal)))
    (cl-letf (((symbol-function 'magit-dash--get-stats-fast)
               (lambda (_) (list :branch "main" :ahead 0 :behind 0 :dirty nil :fetch-age nil
                                 :head-hash "abc" :recent-log "" :remote-origin nil
                                 :uncommitted-files nil))))
      (let* ((repo (magit-dash-repo--make :name "main" :path "/tmp/main"))
             (entry (magit-dash--build-entry repo))
             (name-cell (aref (cadr entry) 0)))
        (should (equal "main" (substring-no-properties name-cell)))))))

;;;; magit-dash--parse-submodules

(defconst magit-dash-test--submodule-output
  '(" abc1234def5 vendor/lib (v1.2)"
    " 0000000000a sub/other (HEAD)"
    "-deadbeef00b uninit-mod"
    "+cafebabe001 modified-sub (HEAD)")
  "Sample `git submodule status' output as a list of lines.")

(ert-deftest magit-dash/parse-submodules-count ()
  "parse-submodules returns one struct per accessible submodule."
  (cl-letf (((symbol-function 'file-directory-p) (lambda (_) t)))
    (let ((result (magit-dash--parse-submodules
                   "/tmp/main"
                   magit-dash-test--submodule-output)))
      (should (= 4 (length result))))))

(ert-deftest magit-dash/parse-submodules-paths ()
  "parse-submodules sets absolute paths on returned structs."
  (cl-letf (((symbol-function 'file-directory-p) (lambda (_) t)))
    (let ((result (magit-dash--parse-submodules
                   "/tmp/main"
                   magit-dash-test--submodule-output)))
      (should (equal "/tmp/main/vendor/lib" (magit-dash-repo-path (nth 0 result))))
      (should (equal "/tmp/main/sub/other"  (magit-dash-repo-path (nth 1 result)))))))

(ert-deftest magit-dash/parse-submodules-names ()
  "parse-submodules formats names as \"parent<submod>\"."
  (cl-letf (((symbol-function 'file-directory-p) (lambda (_) t)))
    (let ((result (magit-dash--parse-submodules
                   "/tmp/main"
                   magit-dash-test--submodule-output)))
      (should (equal "main<lib>"      (magit-dash-repo-name (nth 0 result))))
      (should (equal "main<other>"    (magit-dash-repo-name (nth 1 result))))
      (should (equal "main<uninit-mod>"  (magit-dash-repo-name (nth 2 result))))
      (should (equal "main<modified-sub>" (magit-dash-repo-name (nth 3 result)))))))

(ert-deftest magit-dash/parse-submodules-uses-registered-name ()
  "parse-submodules uses registered repo names for both parent and submodule."
  (let ((magit-dash-repo-list
         (list (magit-dash-repo--make :name "my-parent" :path "/tmp/main")
               (magit-dash-repo--make :name "my-lib" :path "/tmp/main/vendor/lib"))))
    (cl-letf (((symbol-function 'file-directory-p) (lambda (_) t)))
      (let ((result (magit-dash--parse-submodules "/tmp/main"
                      magit-dash-test--submodule-output)))
        (should (equal "my-parent<my-lib>" (magit-dash-repo-name (nth 0 result))))
        (should (equal "my-parent<other>"  (magit-dash-repo-name (nth 1 result))))))))

(ert-deftest magit-dash/parse-submodules-submodule-flag ()
  "parse-submodules sets :submodule t on all returned structs."
  (cl-letf (((symbol-function 'file-directory-p) (lambda (_) t)))
    (let ((result (magit-dash--parse-submodules
                   "/tmp/main"
                   magit-dash-test--submodule-output)))
      (should (seq-every-p #'magit-dash-repo-submodule result)))))

(ert-deftest magit-dash/parse-submodules-skips-missing-paths ()
  "parse-submodules marks entries with non-existent paths as :submodule \\='missing."
  (cl-letf (((symbol-function 'file-directory-p) (lambda (_) nil)))
    (let ((result (magit-dash--parse-submodules
                   "/tmp/main"
                   magit-dash-test--submodule-output)))
      (should (= 4 (length result)))
      (should (seq-every-p (lambda (r) (eq 'missing (magit-dash-repo-submodule r)))
                           result)))))

(ert-deftest magit-dash/parse-submodules-empty-output ()
  "parse-submodules returns nil for empty output."
  (cl-letf (((symbol-function 'file-directory-p) (lambda (_) t)))
    (should (null (magit-dash--parse-submodules "/tmp/main" '())))))

;;;; --sorted-repos with submodules

(ert-deftest magit-dash/sorted-repos-appends-submodules ()
  "sorted-repos places discovered submodules after their parent."
  (let* ((main (magit-dash-repo--make :name "main" :path "/tmp/main"))
         (mod (magit-dash-repo--make :name "main<lib>" :path "/tmp/main/lib" :submodule t))
         (magit-dash-gh--cache (make-hash-table :test #'equal))
         (magit-dash-show-discovered-submodules t))
    (magit-dash-gh--cache-set "/tmp/main" :worktrees nil)
    (magit-dash-gh--cache-set "/tmp/main" :submodules (list mod))
    (let ((result (magit-dash--sorted-repos (list main))))
      (should (= 2 (length result)))
      (should (equal "main"      (magit-dash-repo-name (nth 0 result))))
      (should (equal "main<lib>" (magit-dash-repo-name (nth 1 result)))))))

(ert-deftest magit-dash/sorted-repos-appends-worktrees-and-submodules ()
  "sorted-repos appends both worktrees and submodules after parent, in that order."
  (let* ((main (magit-dash-repo--make :name "main" :path "/tmp/main"))
         (wt   (magit-dash-repo--make :name "main@feat" :path "/tmp/wt" :worktree t))
         (mod  (magit-dash-repo--make :name "main<lib>" :path "/tmp/main/lib" :submodule t))
         (magit-dash-gh--cache (make-hash-table :test #'equal))
         (magit-dash-show-discovered-worktrees t)
         (magit-dash-show-discovered-submodules t))
    (magit-dash-gh--cache-set "/tmp/main" :worktrees (list wt))
    (magit-dash-gh--cache-set "/tmp/main" :submodules (list mod))
    (let ((result (magit-dash--sorted-repos (list main))))
      (should (= 3 (length result)))
      (should (equal "main"      (magit-dash-repo-name (nth 0 result))))
      (should (equal "main@feat" (magit-dash-repo-name (nth 1 result))))
      (should (equal "main<lib>" (magit-dash-repo-name (nth 2 result)))))))

(ert-deftest magit-dash/sorted-repos-deduplicates-registered-submodules ()
  "sorted-repos suppresses auto-discovered submodule rows whose path is already
in magit-dash-repo-list, preventing duplicate rows."
  (let* ((main (magit-dash-repo--make :name "main" :path "/tmp/main"))
         (lib  (magit-dash-repo--make :name "lib"  :path "/tmp/main/lib"))
         (mod  (magit-dash-repo--make :name "main<lib>" :path "/tmp/main/lib" :submodule t))
         (magit-dash-gh--cache (make-hash-table :test #'equal))
         (magit-dash-repo-list (list main lib))
         (magit-dash-show-discovered-submodules t))
    (magit-dash-gh--cache-set "/tmp/main" :worktrees nil)
    (magit-dash-gh--cache-set "/tmp/main" :submodules (list mod))
    (let ((result (magit-dash--sorted-repos (list main lib))))
      (should (= 2 (length result)))
      (should (equal "main" (magit-dash-repo-name (nth 0 result))))
      (should (equal "lib"  (magit-dash-repo-name (nth 1 result)))))))

(ert-deftest magit-dash/sorted-repos-keeps-unregistered-submodules ()
  "sorted-repos still appends auto-discovered submodules that are not in magit-dash-repo-list."
  (let* ((main (magit-dash-repo--make :name "main" :path "/tmp/main"))
         (mod  (magit-dash-repo--make :name "main<lib>" :path "/tmp/main/lib" :submodule t))
         (magit-dash-gh--cache (make-hash-table :test #'equal))
         (magit-dash-repo-list (list main))
         (magit-dash-show-discovered-submodules t))
    (magit-dash-gh--cache-set "/tmp/main" :worktrees nil)
    (magit-dash-gh--cache-set "/tmp/main" :submodules (list mod))
    (let ((result (magit-dash--sorted-repos (list main))))
      (should (= 2 (length result)))
      (should (equal "main"      (magit-dash-repo-name (nth 0 result))))
      (should (equal "main<lib>" (magit-dash-repo-name (nth 1 result)))))))

;;;; magit-dash--resolve-repo-path

(ert-deftest magit-dash/resolve-repo-path-prefers-dashboard-point ()
  "resolve-repo-path uses the repo at point over `magit-toplevel' when both are available."
  (let ((repo (magit-dash-repo--make :name "r" :path "/tmp/at-point")))
    (cl-letf (((symbol-function 'magit-dash--repo-at-point-p) (lambda () t))
              ((symbol-function 'magit-dash--repo-at-point) (lambda () repo))
              ((symbol-function 'magit-toplevel) (lambda () "/tmp/toplevel")))
      (should (equal "/tmp/at-point" (magit-dash--resolve-repo-path))))))

(ert-deftest magit-dash/resolve-repo-path-falls-back-to-toplevel ()
  "resolve-repo-path uses `magit-toplevel' when there's no dashboard repo at point."
  (cl-letf (((symbol-function 'magit-dash--repo-at-point-p) (lambda () nil))
            ((symbol-function 'magit-toplevel) (lambda () "/tmp/toplevel")))
    (should (equal "/tmp/toplevel" (magit-dash--resolve-repo-path)))))

(ert-deftest magit-dash/repo-annotation-formats-path-and-cache ()
  "magit-dash--repo-annotation formats path and enriches with cached stats, CI, and PRs."
  (let ((magit-dash-gh--cache (make-hash-table :test #'equal))
        (r (magit-dash-repo--make :name "alpha" :path "/tmp/alpha")))
    ;; 1. Plain path when no extra cache data
    (should (equal (magit-dash--repo-annotation r) "/tmp/alpha"))
    ;; 2. With cached stats (ahead/behind/dirty)
    (magit-dash-gh--cache-set "/tmp/alpha" :stats
                              (list :branch "main" :ahead 2 :behind 1 :dirty t))
    (should (equal (magit-dash--repo-annotation r) "/tmp/alpha  (main +2/-1*)"))
    ;; 3. With cached CI status
    (magit-dash-gh--cache-set "/tmp/alpha" :ci-status
                              (list :conclusion "success" :status "completed"))
    (should (equal (magit-dash--repo-annotation r) "/tmp/alpha  (main +2/-1* · CI:✓)"))
    ;; 4. With cached PR counts
    (magit-dash-gh--cache-set "/tmp/alpha" :pr-counts (cons 3 1))
    (should (equal (magit-dash--repo-annotation r) "/tmp/alpha  (main +2/-1* · CI:✓ · 3 PRs)"))))

(ert-deftest magit-dash/resolve-repo-path-prompts-when-nothing-obvious ()
  "resolve-repo-path prompts among registered repos via annotated-completing-read."
  (let ((magit-dash-repo-list
         (list (magit-dash-repo--make :name "alpha" :path "/tmp/alpha")
               (magit-dash-repo--make :name "beta" :path "/tmp/beta"))))
    (cl-letf (((symbol-function 'magit-dash--repo-at-point-p) (lambda () nil))
              ((symbol-function 'magit-toplevel) (lambda () nil))
              ((symbol-function 'annotated-completing-read)
               (lambda (table &key prompt require-match &rest _)
                 (should require-match)
                 (should (equal prompt "Repository: "))
                 (cdr (map-elt table "beta")))))
      (should (equal "/tmp/beta" (magit-dash--resolve-repo-path))))))

(ert-deftest magit-dash/open-registered-repo-opens-status-buffer ()
  "open-registered-repo prompts for a repo and calls magit-status-setup-buffer."
  (let ((magit-dash-repo-list
         (list (magit-dash-repo--make :name "alpha" :path "/tmp/alpha")))
        (opened nil))
    (cl-letf (((symbol-function 'magit-dash--prompt-for-repo-path)
               (lambda (&optional _prompt) "/tmp/alpha"))
              ((symbol-function 'magit-status-setup-buffer)
               (lambda (path) (setq opened path))))
      (magit-dash-open-registered-repo)
      (should (equal opened "/tmp/alpha")))))
(ert-deftest magit-dash/resolve-repo-path-user-error-when-no-registered-repos ()
  "prompt-for-repo-path signals `user-error' when there is nothing to choose from."
  (let ((magit-dash-repo-list nil))
    (cl-letf (((symbol-function 'magit-dash--repo-at-point-p) (lambda () nil))
              ((symbol-function 'magit-toplevel) (lambda () nil)))
      (should-error (magit-dash--resolve-repo-path) :type 'user-error))))

;;;; Transient menu key conflict detection

(defun test-magit-dash--transient-keys (prefix)
  "Collect all key strings from transient PREFIX layout across rows/columns."
  (when-let* ((layout (get prefix 'transient--layout))
              ((vectorp layout))
              (rows (aref layout 2)))
    (let ((keys nil))
      (seq-do
       (lambda (row)
         (when (vectorp row)
           (let ((cols (aref row 2)))
             (seq-do
              (lambda (col)
                (when (vectorp col)
                  (let ((items (aref col 2)))
                    (seq-do
                     (lambda (s)
                       (when (and (listp s) (eq (car s) 'transient-suffix))
                         (when-let* ((k (plist-get (cdr s) :key)))
                           (push k keys))))
                     items))))
              (if (vectorp cols) (append cols nil) cols)))))
       rows)
      (nreverse keys))))

(ert-deftest magit-dash/transient-predicates-safe-with-no-repo ()
  "All transient :inapt-if-not predicates return nil (not error) with no repo at point."
  (let ((magit-dash-repo-list nil)
        (magit-dash-gh--cache (make-hash-table :test #'equal)))
    (cl-letf (((symbol-function 'tabulated-list-get-id) (lambda () nil))
              ((symbol-function 'derived-mode-p) (lambda (&rest _) t)))
      (should (null (magit-dash--repo-at-point-p)))
      (should (null (magit-dash--repo-has-ci-p)))
      (should (null (magit-dash--repo-has-ci-status-p)))
      (should (null (magit-dash--dirty-or-unknown-p)))
      (should (null (magit-dash--has-auto-commit-p)))
      (should (null (magit-dash--has-auto-sync-p)))
      (should (null (magit-dash--has-auto-commit-or-sync-p)))
      (should (null (magit-dash--has-commands-p)))
      (should (null (magit-dash--repo-has-upstream-p)))
      (should (null (magit-dash--repo-has-upstream-repo-p)))
      (should (null (magit-dash--repo-at-point-behind-p)))
      (should (null (magit-dash--repo-at-point-ahead-p)))
      (should (null (magit-dash--agent-shell-project-buffers-p)))
      (should (null (magit-dash--at-worktree-p)))
      (should (null (magit-dash--can-add-worktree-p)))
      (should (null (magit-dash--can-refresh-repo-p)))
      (should (null (magit-dash--can-hide-p))))))

(defun test-magit-dash--all-loaded-prefixes ()
  "Return sorted list of loaded `magit-dash-*' transient prefix symbols.
Skips `magit-dash-diffrx-*' only when library `diff-review' is absent."
  (let ((prefixes nil)
        (has-diff-review (or (featurep 'diff-review)
                             (locate-library "diff-review"))))
    (mapatoms (lambda (sym)
                (let ((name (symbol-name sym)))
                  (when (and (string-prefix-p "magit-dash-" name)
                             (get sym 'transient--layout)
                             (or has-diff-review
                                 (not (string-prefix-p "magit-dash-diffrx-" name))))
                    (push sym prefixes)))))
    (sort prefixes (lambda (a b)
                     (string< (symbol-name a) (symbol-name b))))))

(ert-deftest magit-dash/group-menu-no-key-prefix-conflicts ()
  "No key in `magit-dash-group-menu' is a string prefix of another key."
  (let ((keys (test-magit-dash--transient-keys 'magit-dash-group-menu)))
    (should (> (length keys) 0))
    (seq-do
     (lambda (k)
       (let ((conflict (seq-find (lambda (other)
                                   (and (not (equal k other))
                                        (string-prefix-p k other)))
                                 keys)))
         (should-not conflict)))
     keys)))

(ert-deftest magit-dash/menu-initializes-without-repo-at-point ()
  "Every loaded `magit-dash-*' transient initializes and renders with no repo at point."
  (let ((magit-dash-repo-list nil)
        (magit-dash--marked-paths nil)
        (magit-dash--hidden-paths nil)
        (magit-dash-gh--cache (make-hash-table :test #'equal))
        (prefixes (test-magit-dash--all-loaded-prefixes))
        (modes '(magit-dash-mode magit-dash-pr-dashboard-mode fundamental-mode))
        (failures nil))
    (should (memq 'magit-dash-menu prefixes))
    (seq-do (lambda (prefix)
              (seq-do (lambda (mode)
                        (with-temp-buffer
                          (funcall mode)
                          (let ((transient--prefix nil)
                                (transient--layout nil)
                                (transient--suffixes nil)
                                (transient--transient-map nil)
                                (transient--predicate-map nil)
                                (transient--redisplay-map nil))
                            (condition-case err
                                (progn
                                  (transient--init-objects prefix nil nil)
                                  (transient--init-keymaps)
                                  (with-temp-buffer
                                    (transient--insert-menu t)))
                              (error
                               (push (list prefix mode err) failures))))))
                      modes))
            prefixes)
    (should (null failures))))

(ert-deftest magit-dash/menu-no-key-prefix-conflicts ()
  "No key in the dashboard transient menu is a string prefix of another key.
A conflict (e.g. \"b\" and \"bp\" coexisting) causes transient to raise
\"Wrong type argument: command, (keymap ...), command\" when the menu is opened."
  (let ((keys (test-magit-dash--transient-keys
               'magit-dash-menu)))
    (should (> (length keys) 0))
    (seq-do
     (lambda (k)
       (let ((conflict (seq-find (lambda (other)
                                   (and (not (equal k other))
                                        (string-prefix-p k other)))
                                 keys)))
         (should (equal nil conflict))))
     keys)))

(defun test-magit-dash--all-transient-suffixes (prefix)
  "Collect all suffix plists from transient PREFIX layout across all levels."
  (when-let* ((layout (get prefix 'transient--layout)))
    (cl-labels ((walk (elem)
                  (cond
                   ((vectorp elem)
                    (seq-mapcat #'walk elem))
                   ((and (listp elem) (memq (car elem) '(transient-suffix transient-switch transient-argument)))
                    (list (cdr elem)))
                   ((listp elem)
                    (seq-mapcat #'walk elem))
                   (t nil))))
      (walk layout))))

(ert-deftest magit-dash/transient-menu-clear-marks-key ()
  "Clear marks suffix in `magit-dash-menu' is bound to mc."
  (let* ((suffixes (test-magit-dash--all-transient-suffixes 'magit-dash-menu))
         (unmark-suffix (seq-find (lambda (s)
                                    (eq (plist-get s :command) 'magit-dash-unmark-all))
                                  suffixes)))
    (should unmark-suffix)
    (should (equal "mc" (plist-get unmark-suffix :key)))))

(ert-deftest magit-dash/transient-menu-chain-resume-key ()
  "Chain resume suffix in `magit-dash-menu' is bound to wm without capitals."
  (let* ((suffixes (test-magit-dash--all-transient-suffixes 'magit-dash-menu))
         (resume-suffix (seq-find (lambda (s)
                                    (eq (plist-get s :command) 'magit-dash-chain-resume))
                                  suffixes))
         (push-suffix (seq-find (lambda (s)
                                  (eq (plist-get s :command) 'magit-dash-chain-push-plan))
                                suffixes)))
    (should resume-suffix)
    (should (equal "wm" (plist-get resume-suffix :key)))
    (should push-suffix)
    (should (equal "wu" (plist-get push-suffix :key)))))

(ert-deftest magit-dash/transient-menu-no-batch-all-toggle ()
  "`magit-dash-menu' does not have the redundant ma toggle."
  (let* ((suffixes (test-magit-dash--all-transient-suffixes 'magit-dash-menu))
         (toggle-suffix (seq-find (lambda (s)
                                    (eq (plist-get s :command) 'magit-dash-toggle-batch-all))
                                  suffixes)))
    (should-not toggle-suffix)))

(ert-deftest magit-dash/transient-menu-agent-shell-workflow-direct ()
  "`magit-dash-menu' binds 'ap' directly to `magit-dash-agent-shell-workflow'."
  (let* ((suffixes (test-magit-dash--all-transient-suffixes 'magit-dash-menu))
         (ap-suffix (seq-find (lambda (s)
                                (equal "ap" (plist-get s :key)))
                              suffixes)))
    (should ap-suffix)
    (should (eq (plist-get ap-suffix :command) 'magit-dash-agent-shell-workflow))))

(ert-deftest magit-dash/agent-shell-workflow-calls-select ()
  "`magit-dash-agent-shell-workflow' invokes `agent-shell-workflow-select' in repo at point."
  (let ((repo (magit-dash-repo--make :name "test" :path "/tmp/test-repo"))
        called-in-dir)
    (cl-letf (((symbol-function 'magit-dash--repo-at-point) (lambda () repo))
              ((symbol-function 'agent-shell-workflow-select)
               (lambda ()
                 (interactive)
                 (setq called-in-dir default-directory))))
      (magit-dash-agent-shell-workflow)
      (should (equal (file-name-as-directory called-in-dir)
                     (file-name-as-directory "/tmp/test-repo"))))))

(ert-deftest magit-dash/agent-shell-workflow-dispatches-marked-repos ()
  "`magit-dash-agent-shell-workflow' dispatches across marked repos when present."
  (magit-dash-test--with-tag-repos
    (let (dispatched)
      (cl-letf (((symbol-function 'magit-dash-marked-repos) (lambda () (list a b)))
                ((symbol-function 'agent-shell-workflow-read) (lambda (&rest _) 'spec))
                ((symbol-function 'agent-shell-workflow-spec-id)
                 (lambda (_) 'group-create-commit-series))
                ((symbol-function 'agent-shell-workflow-dispatch-group)
                 (lambda (id paths) (setq dispatched (list id paths)))))
        (magit-dash-agent-shell-workflow)
        (should (equal '(group-create-commit-series ("/tmp/a" "/tmp/b")) dispatched))))))

;;;; Ephemeral tag tests

(ert-deftest magit-dash/all-tags-for-permanent-only ()
  "all-tags-for returns permanent tags when no ephemeral tags exist."
  (let ((magit-dash-repo-list nil)
        (magit-dash--ephemeral-tags (make-hash-table :test #'equal)))
    (magit-dash-register :name "r" :path "/tmp/r" :tags '(work personal))
    (should (equal '(work personal)
                   (magit-dash--all-tags-for (car magit-dash-repo-list))))))

(ert-deftest magit-dash/all-tags-for-combines-ephemeral ()
  "all-tags-for appends ephemeral tags after permanent ones."
  (let ((magit-dash-repo-list nil)
        (magit-dash--ephemeral-tags (make-hash-table :test #'equal)))
    (magit-dash-register :name "r" :path "/tmp/r" :tags '(work))
    (puthash "/tmp/r" '(temp) magit-dash--ephemeral-tags)
    (should (equal '(work temp)
                   (magit-dash--all-tags-for (car magit-dash-repo-list))))))

(ert-deftest magit-dash/all-tags-for-ephemeral-only ()
  "all-tags-for returns ephemeral tags for a repo with no permanent tags."
  (let ((magit-dash-repo-list nil)
        (magit-dash--ephemeral-tags (make-hash-table :test #'equal)))
    (magit-dash-register :name "r" :path "/tmp/r")
    (puthash "/tmp/r" '(draft) magit-dash--ephemeral-tags)
    (should (equal '(draft)
                   (magit-dash--all-tags-for (car magit-dash-repo-list))))))

(ert-deftest magit-dash/permanent-tag-set-collects-all ()
  "permanent-tag-set returns deduplicated symbols from all repo :tags fields."
  (let ((magit-dash-repo-list nil)
        (magit-dash--ephemeral-tags (make-hash-table :test #'equal)))
    (magit-dash-register :name "a" :path "/tmp/a" :tags '(work))
    (magit-dash-register :name "b" :path "/tmp/b" :tags '(work personal))
    (let ((tags (magit-dash--permanent-tag-set)))
      (should (memq 'work tags))
      (should (memq 'personal tags))
      (should (= 2 (length tags))))))

(ert-deftest magit-dash/permanent-tag-set-excludes-ephemeral ()
  "permanent-tag-set does not include ephemeral-only tags."
  (let ((magit-dash-repo-list nil)
        (magit-dash--ephemeral-tags (make-hash-table :test #'equal)))
    (magit-dash-register :name "r" :path "/tmp/r" :tags '(work))
    (puthash "/tmp/r" '(ephemeral-only) magit-dash--ephemeral-tags)
    (let ((tags (magit-dash--permanent-tag-set)))
      (should (memq 'work tags))
      (should (null (memq 'ephemeral-only tags))))))

(ert-deftest magit-dash/build-tag-table-format ()
  "build-tag-table returns a triple-form alist of (name annotation . tag)."
  (let ((magit-dash-repo-list nil)
        (magit-dash--ephemeral-tags (make-hash-table :test #'equal)))
    (magit-dash-register :name "alpha" :path "/tmp/a" :tags '(work))
    (magit-dash-register :name "beta"  :path "/tmp/b" :tags '(work personal))
    (let* ((table (magit-dash--build-tag-table))
           (work-entry (seq-find (lambda (e) (equal (car e) "work")) table))
           (personal-entry (seq-find (lambda (e) (equal (car e) "personal")) table)))
      (should (consp work-entry))
      (should (string-match-p "2 repos" (car (cdr work-entry))))
      (should (eq (cdr (cdr work-entry)) 'work))
      (should (consp personal-entry))
      (should (string-match-p "1 repo:" (car (cdr personal-entry))))
      (should (eq (cdr (cdr personal-entry)) 'personal)))))

(ert-deftest magit-dash/build-tag-table-permanent-before-ephemeral ()
  "build-tag-table lists permanent tags before ephemeral-only tags."
  (let ((magit-dash-repo-list nil)
        (magit-dash--ephemeral-tags (make-hash-table :test #'equal)))
    (magit-dash-register :name "r" :path "/tmp/r" :tags '(permanent))
    (puthash "/tmp/r" '(ephemeral) magit-dash--ephemeral-tags)
    (let* ((table (magit-dash--build-tag-table))
           (names (seq-map #'car table)))
      (should (< (seq-position names "permanent")
                 (seq-position names "ephemeral"))))))

(ert-deftest magit-dash/transient-predicates-include-auto-sync ()
  "has-auto-sync-p returns nil when no repo is at point."
  (let ((magit-dash-repo-list nil)
        (magit-dash-gh--cache (make-hash-table :test #'equal)))
    (cl-letf (((symbol-function 'tabulated-list-get-id) (lambda () nil))
              ((symbol-function 'derived-mode-p) (lambda (&rest _) t)))
      (should (null (magit-dash--has-auto-sync-p))))))


;;; PR badge and submodule auto-pull tests

(ert-deftest magit-dash/repo-is-pr-detection ()
  "Detect PR status via branch name, cache, or worktree."
  (let ((magit-dash-gh--cache (make-hash-table :test #'equal)))
    ;; 1. Branch named pr-12
    (let ((repo (magit-dash-repo--make :name "r1" :path "/tmp/r1" :branch "pr-12")))
      (should (magit-dash--repo-is-pr-p repo nil)))
    ;; 2. Branch named pull/42
    (let ((repo (magit-dash-repo--make :name "r2" :path "/tmp/r2" :branch "pull/42")))
      (should (magit-dash--repo-is-pr-p repo nil)))
    ;; 3. Worktree path with -pr-99
    (let ((repo (magit-dash-repo--make :name "repo-pr-99" :path "/tmp/repo-pr-99" :worktree t)))
      (should (magit-dash--repo-is-pr-p repo nil)))
    ;; 4. Plain branch
    (let ((repo (magit-dash-repo--make :name "r3" :path "/tmp/r3" :branch "main")))
      (should-not (magit-dash--repo-is-pr-p repo nil)))
    ;; 5. Cache flag
    (let ((repo (magit-dash-repo--make :name "r4" :path "/tmp/r4" :branch "feat")))
      (magit-dash-gh--cache-set "/tmp/r4" :is-pr t)
      (should (magit-dash--repo-is-pr-p repo nil)))))

(ert-deftest magit-dash/format-status-with-pr-badge ()
  "Status indicator includes PR badge and optional stack badge when is-pr is non-nil."
  (let ((magit-dash-status-pr-badge "PR")
        (magit-dash-status-stack-badge "←"))
    (should (equal "PR" (substring-no-properties (magit-dash--format-status 0 0 nil nil nil t))))
    (should (equal "↑1 ! PR" (substring-no-properties (magit-dash--format-status 1 0 t nil nil t))))
    (should (equal "PR ←" (substring-no-properties (magit-dash--format-status 0 0 nil nil nil t nil t))))
    (should (equal "↑1 ! PR ←" (substring-no-properties (magit-dash--format-status 1 0 t nil nil t nil t))))
    (should (equal "" (substring-no-properties (magit-dash--format-status 0 0 nil nil nil nil nil t))))))

(ert-deftest magit-dash/repo-is-stacked-p ()
  "Stacked PR detection checks PR base against default branch or main/master."
  (let ((magit-dash-gh--cache (make-hash-table :test #'equal)))
    (let ((repo (magit-dash-repo--make :name "wt" :path "/tmp/wt" :parent "/tmp/repo" :worktree t)))
      ;; Default main/master fallback
      (should-not (magit-dash--repo-is-stacked-p repo '(:pr-base "main")))
      (should-not (magit-dash--repo-is-stacked-p repo '(:pr-base "master")))
      (should (magit-dash--repo-is-stacked-p repo '(:pr-base "feat/parent")))
      ;; Cached :status-branch-pr :base-ref
      (magit-dash-gh--cache-set "/tmp/wt" :status-branch-pr '(:base-ref "feat/base"))
      (should (magit-dash--repo-is-stacked-p repo nil))
      ;; Parent repo's :default-branch overrides main/master fallback
      (magit-dash-gh--cache-set "/tmp/repo" :default-branch "feat/base")
      (should-not (magit-dash--repo-is-stacked-p repo nil))
      (magit-dash-gh--cache-set "/tmp/wt" :status-branch-pr '(:base-ref "main"))
      (should (magit-dash--repo-is-stacked-p repo nil)))))

(ert-deftest magit-dash/submodule-pull-on-fetch-emacs-conf ()
  "Repo emacs<conf> is matched for submodule pull on fetch."
  (let ((repo1 (magit-dash-repo--make :name "emacs<conf>" :path "/tmp/emacs-conf"))
        (repo2 (magit-dash-repo--make :name "ordinary-repo" :path "/tmp/ordinary")))
    (should (magit-dash--repo-pull-submodules-on-fetch-p repo1))
    (should-not (magit-dash--repo-pull-submodules-on-fetch-p repo2))))


(ert-deftest magit-dash/org-column-enabled ()
  "When org column is enabled, build-entry extracts the org/owner."
  (let ((magit-dash-columns
         '((org . t) (name . t) (branch . nil) (fetched . nil) (status . nil) (worktree . nil)))
        (magit-dash--worktree-map (make-hash-table :test #'equal)))
    (cl-letf (((symbol-function 'magit-dash--get-stats-fast)
               (lambda (_) (list :branch "main"))))
      (let* ((repo (magit-dash-repo--make :name "myrepo" :path "/tmp/myrepo" :repo "myorg/myrepo"))
             (entry (magit-dash--build-entry repo))
             (vec (cadr entry)))
        (should (= 2 (length vec)))
        (should (equal "myorg" (aref vec 0)))
        (should (equal "myrepo" (substring-no-properties (aref vec 1))))))))

;;;; runtime tags and dispatch

(ert-deftest magit-dash/clear-tags-all ()
  "clear-tags with ALL empties the runtime tag table."
  (let ((magit-dash--ephemeral-tags (make-hash-table :test #'equal)))
    (setf (map-elt magit-dash--ephemeral-tags "/tmp/a") '(x))
    (cl-letf (((symbol-function 'magit-dash-refresh) #'ignore))
      (magit-dash-clear-tags t))
    (should (zerop (hash-table-count magit-dash--ephemeral-tags)))))

(ert-deftest magit-dash/clear-tags-marked-only ()
  "clear-tags clears only marked repos when marks exist."
  (let* ((magit-dash--ephemeral-tags (make-hash-table :test #'equal))
         (a (magit-dash-repo--make :name "a" :path "/tmp/a"))
         (b (magit-dash-repo--make :name "b" :path "/tmp/b"))
         (magit-dash-repo-list (list a b)))
    (setf (map-elt magit-dash--ephemeral-tags "/tmp/a") '(x))
    (setf (map-elt magit-dash--ephemeral-tags "/tmp/b") '(y))
    (with-temp-buffer
      (magit-dash-mode)
      (setq-local magit-dash--marked-paths '("/tmp/a"))
      (cl-letf (((symbol-function 'magit-dash-refresh) #'ignore))
        (magit-dash-clear-tags)))
    (should (null (map-elt magit-dash--ephemeral-tags "/tmp/a")))
    (should (equal '(y) (map-elt magit-dash--ephemeral-tags "/tmp/b")))))

(ert-deftest magit-dash/marked-repos-global ()
  "marked-repos finds marks from dashboard buffers when called elsewhere."
  (let* ((a (magit-dash-repo--make :name "a" :path "/tmp/a"))
         (magit-dash-repo-list (list a))
         (buf (generate-new-buffer " *md-test*")))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (magit-dash-mode)
            (setq-local magit-dash--marked-paths '("/tmp/a")))
          (with-temp-buffer
            (should (equal (list a) (magit-dash-marked-repos)))))
      (kill-buffer buf))))

(defmacro magit-dash-test--with-tag-repos (&rest body)
  "Run BODY with repos a and b, an empty runtime tag table and refresh stubbed."
  (declare (indent 0))
  `(let* ((magit-dash--ephemeral-tags (make-hash-table :test #'equal))
          (a (magit-dash-repo--make :name "a" :path "/tmp/a"))
          (b (magit-dash-repo--make :name "b" :path "/tmp/b"))
          (magit-dash-repo-list (list a b)))
     (cl-letf (((symbol-function 'magit-dash-refresh) #'ignore))
       ,@body)))

(ert-deftest magit-dash/dispatch-workflow-missing-package ()
  "dispatch-workflow signals a user-error without agent-shell-workflow."
  (cl-letf (((symbol-function 'agent-shell-workflow-dispatch-group) nil)
            ((symbol-function 'agent-shell-workflow-read) nil))
    (should-error (magit-dash-dispatch-workflow) :type 'user-error)))

(ert-deftest magit-dash/dispatch-workflow-marked-repos ()
  "dispatch-workflow sends the marked repos' paths to dispatch-group."
  (magit-dash-test--with-tag-repos
    (let (dispatched)
      (cl-letf (((symbol-function 'magit-dash-marked-repos) (lambda () (list a b)))
                ((symbol-function 'agent-shell-workflow-read) (lambda (&rest _) 'spec))
                ((symbol-function 'agent-shell-workflow-spec-id) (lambda (_) 'fix-ci))
                ((symbol-function 'agent-shell-workflow-dispatch-group)
                 (lambda (id paths) (setq dispatched (list id paths)))))
        (magit-dash-dispatch-workflow)
        (should (equal '(fix-ci ("/tmp/a" "/tmp/b")) dispatched))))))

(ert-deftest magit-dash/dispatch-workflow-by-tag ()
  "With a prefix argument dispatch-workflow targets every repo carrying the tag."
  (magit-dash-test--with-tag-repos
    (setf (map-elt magit-dash--ephemeral-tags "/tmp/b") '(deploy))
    (let (dispatched)
      (cl-letf (((symbol-function 'magit-dash--read-tag) (lambda (&rest _) 'deploy))
                ((symbol-function 'agent-shell-workflow-read) (lambda (&rest _) 'spec))
                ((symbol-function 'agent-shell-workflow-spec-id) (lambda (_) 'fix-ci))
                ((symbol-function 'agent-shell-workflow-dispatch-group)
                 (lambda (id paths) (setq dispatched (list id paths)))))
        (magit-dash-dispatch-workflow t)
        (should (equal '(fix-ci ("/tmp/b")) dispatched))))))

(ert-deftest magit-dash/tag-targets-falls-back-to-repo-at-point ()
  "tag-targets uses the repo at point when nothing is marked."
  (magit-dash-test--with-tag-repos
    (cl-letf (((symbol-function 'magit-dash-marked-repos) #'ignore)
              ((symbol-function 'magit-dash--repo-at-point) (lambda () a)))
      (should (equal (list a) (magit-dash--tag-targets))))))

(ert-deftest magit-dash/marked-repos-in-dash-buffer-uses-its-own-marks ()
  "Inside a dashboard buffer only that buffer's marks count; unregistered rows drop out."
  (magit-dash-test--with-tag-repos
    (let ((other (generate-new-buffer " *md-other*")))
      (unwind-protect
          (progn
            (with-current-buffer other
              (magit-dash-mode)
              (setq-local magit-dash--marked-paths '("/tmp/b")))
            (with-temp-buffer
              (magit-dash-mode)
              (should (null (magit-dash-marked-repos)))
              (setq-local magit-dash--marked-paths '("/tmp/a" "/tmp/synthetic"))
              (should (equal (list a) (magit-dash-marked-repos)))))
        (kill-buffer other)))))

(ert-deftest magit-dash/add-tag-applies-to-all-marked-repos ()
  (magit-dash-test--with-tag-repos
    (cl-letf (((symbol-function 'magit-dash--tag-targets) (lambda () (list a b)))
              ((symbol-function 'magit-dash--read-tag) (lambda (&rest _) 'ship)))
      (magit-dash-add-tag)
      (magit-dash-add-tag)
      (should (equal '(ship) (map-elt magit-dash--ephemeral-tags "/tmp/a")))
      (should (equal '(ship) (map-elt magit-dash--ephemeral-tags "/tmp/b"))))))

(ert-deftest magit-dash/remove-tag-drops-empty-entries ()
  (magit-dash-test--with-tag-repos
    (setf (map-elt magit-dash--ephemeral-tags "/tmp/a") '(x))
    (setf (map-elt magit-dash--ephemeral-tags "/tmp/b") '(x y))
    (cl-letf (((symbol-function 'magit-dash--tag-targets) (lambda () (list a b)))
              ((symbol-function 'completing-read) (lambda (&rest _) "x")))
      (magit-dash-remove-tag)
      (should-not (map-contains-key magit-dash--ephemeral-tags "/tmp/a"))
      (should (equal '(y) (map-elt magit-dash--ephemeral-tags "/tmp/b"))))))

(ert-deftest magit-dash/remove-tag-without-runtime-tags-signals ()
  (magit-dash-test--with-tag-repos
    (cl-letf (((symbol-function 'magit-dash--tag-targets) (lambda () (list a))))
      (should-error (magit-dash-remove-tag) :type 'user-error))))

(ert-deftest magit-dash/clear-tags-deletes-keys ()
  (magit-dash-test--with-tag-repos
    (setf (map-elt magit-dash--ephemeral-tags "/tmp/a") '(x))
    (cl-letf (((symbol-function 'magit-dash--tag-targets) (lambda () (list a))))
      (magit-dash-clear-tags)
      (should-not (map-contains-key magit-dash--ephemeral-tags "/tmp/a")))))

(ert-deftest magit-dash/global-mode-registers-runtime-tags-with-savehist ()
  "Enabling the global mode persists the runtime tag table through savehist."
  (let ((savehist-additional-variables nil))
    (cl-letf (((symbol-function 'magit-dash-global--apply-settings) #'ignore)
              ((symbol-function 'magit-dash-global--setup-magit) #'ignore)
              ((symbol-function 'magit-dash-global--revert-settings) #'ignore)
              ((symbol-function 'magit-dash-global--teardown-magit) #'ignore))
      (unwind-protect
          (progn
            (magit-dash-global-mode 1)
            (should (memq 'magit-dash--ephemeral-tags savehist-additional-variables)))
        (magit-dash-global-mode -1)))))

(defvar code-review-worktree-resolver)

(ert-deftest magit-dash/global-managed-settings-set-worktree-resolver ()
  "The global mode points code-review at the magit-dash worktree resolver and restores it."
  (let ((magit-dash-global--saved-settings nil)
        (magit-dash-global-managed-settings
         '((code-review-worktree-resolver . magit-dash-review-worktree-resolver)))
        (code-review-worktree-resolver 'sentinel))
    (magit-dash-global--apply-settings)
    (should (eq code-review-worktree-resolver 'magit-dash-review-worktree-resolver))
    (magit-dash-global--revert-settings)
    (should (eq code-review-worktree-resolver 'sentinel))))

(ert-deftest magit-dash/global-default-settings-include-worktree-resolver ()
  "The shipped default managed settings include the worktree resolver."
  (should (eq (map-elt (default-value 'magit-dash-global-managed-settings)
                       'code-review-worktree-resolver)
              'magit-dash-review-worktree-resolver)))

(ert-deftest magit-dash/tag-keys-agree-between-map-and-transient ()
  "Tag and dispatch commands are reachable from the same keys in the map and the menu."
  (let ((suffixes (test-magit-dash--all-transient-suffixes 'magit-dash-menu)))
    (seq-do
     (lambda (spec)
       (let* ((command (car spec))
              (menu-key (plist-get (seq-find (lambda (s) (eq (plist-get s :command) command))
                                             suffixes)
                                   :key)))
         (should menu-key)
         (should (eq command (lookup-key magit-dash-mode-map (kbd (string-join (split-string menu-key "" t) " ")))))))
     '((magit-dash-add-tag) (magit-dash-remove-tag) (magit-dash-clear-tags)
       (magit-dash-dispatch-workflow)))))

(ert-deftest magit-dash/transient-menu-keys-unique ()
  "No key appears twice in `magit-dash-menu'."
  (let ((keys (seq-map (lambda (s) (plist-get s :key))
                       (test-magit-dash--all-transient-suffixes 'magit-dash-menu))))
    (should (equal (seq-uniq keys) keys))))

(ert-deftest magit-dash/global-review-suffix-uses-free-lowercase-key ()
  "Use a free lowercase key when Magit already occupies v."
  (require 'magit-dash-global)
  (require 'magit-diff)
  (let ((selected nil)
        (magit-mode-map (make-sparse-keymap))
        (magit-post-refresh-hook nil)
        (magit-post-worktree-add-hook nil))
    (cl-letf (((symbol-function 'transient-get-suffix)
               (lambda (_prefix suffix)
                 (when (equal suffix "v") t)))
              ((symbol-function 'transient-append-suffix)
               (lambda (_prefix _location suffix)
                 (setq selected (car suffix)))))
      (magit-dash-global--setup-magit)
      (should (equal selected "r")))))

(provide 'test-magit-dash)

;;; test-magit-dash.el ends here

;;;; Cache reset and rendering (regression tests)

(ert-deftest magit-dash/cache-reset-rendering ()
  "Regression: rendering after cache reset should not fail.
Simulates the user's issue where a cache reset caused rendering problems."
  (let* ((repo (magit-dash-repo--make :name "test" :path "/tmp/test"))
         (magit-dash-repo-list (list repo))
         (magit-dash-gh--cache (make-hash-table :test #'equal))
         (build-entry-called nil))
    ;; Pre-populate cache with valid stats
    (magit-dash-gh--cache-set "/tmp/test" :stats
                         (list :branch "main"
                               :remote-origin "git@github.com:user/test.git"
                               :behind 0
                               :ahead 0
                               :dirty nil
                               :uncommitted-files nil
                               :fetch-age 3600.0
                               :head-hash "abc123"
                               :recent-log "abc123 initial commit"))
    ;; Reset cache (this is what user did)
    (clrhash magit-dash-gh--cache)
    (cl-letf (((symbol-function 'magit-dash--discover-worktrees) (lambda (&rest _) nil))
              ((symbol-function 'magit-dash--discover-submodules) (lambda (&rest _) nil))
              ((symbol-function 'magit-dash--populate-stats-async) (lambda (_) nil))
              ((symbol-function 'magit-dash--build-entry)
               (lambda (r)
                 (setq build-entry-called t)
                 (list r (vector "test" "main" "1h" "" "REPO"))))
              ((symbol-function 'tabulated-list-print) (lambda (&rest _) nil))
              ((symbol-function 'tabulated-list-init-header) (lambda () nil)))
      (with-temp-buffer
        (magit-dash-mode)
        (magit-dash-refresh)
        (should build-entry-called)))))

(ert-deftest magit-dash/cache-reset-all-repopulates ()
  "cache-reset-all clears the entire cache."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1"))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2"))
         (magit-dash-repo-list (list r1 r2))
         (magit-dash-gh--cache (make-hash-table :test #'equal)))
    (magit-dash-gh--cache-set "/tmp/r1" :stats '(:branch "main"))
    (magit-dash-gh--cache-set "/tmp/r2" :stats '(:branch "feat"))
    (should (= 2 (hash-table-count magit-dash-gh--cache)))
    (cl-letf (((symbol-function 'magit-dash--maybe-refresh) (lambda () nil)))
      (magit-dash-cache-reset-all))
    (should (= 0 (hash-table-count magit-dash-gh--cache)))))

(ert-deftest magit-dash/cache-diagnose-finds-missing-stats ()
  "cache-diagnose should detect repos with missing stats."
  (let* ((repo (magit-dash-repo--make :name "r1" :path "/tmp/r1"))
         (magit-dash-repo-list (list repo))
         (magit-dash-gh--cache (make-hash-table :test #'equal))
         (messages nil))
    ;; No stats in cache
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args)
                 (push (apply #'format fmt args) messages)))
              ((symbol-function 'pop-to-buffer) (lambda (_) nil))
              ((symbol-function 'view-mode) (lambda (_) nil)))
      (magit-dash-cache-diagnose)
      ;; Should report 1 warning
      (should (seq-some (lambda (msg) (string-match-p "1 warning" msg)) messages)))))

(ert-deftest magit-dash/cache-diagnose-finds-malformed-stats ()
  "cache-diagnose should detect stats missing required fields."
  (let* ((repo (magit-dash-repo--make :name "r1" :path "/tmp/r1"))
         (magit-dash-repo-list (list repo))
         (magit-dash-gh--cache (make-hash-table :test #'equal))
         (messages nil))
    ;; Add malformed stats (missing :head-hash)
    (magit-dash-gh--cache-set "/tmp/r1" :stats (list :branch "main" :dirty nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args)
                 (push (apply #'format fmt args) messages)))
              ((symbol-function 'pop-to-buffer) (lambda (_) nil))
              ((symbol-function 'view-mode) (lambda (_) nil)))
      (magit-dash-cache-diagnose)
      ;; Should report errors
      (should (seq-some (lambda (msg) (string-match-p "error" msg)) messages)))))

(ert-deftest magit-dash/cache-stats-shows-summary ()
  "cache-stats should display a summary of cached data."
  (let* ((repo (magit-dash-repo--make :name "r1" :path "/tmp/r1"))
         (magit-dash-repo-list (list repo))
         (magit-dash-gh--cache (make-hash-table :test #'equal))
         (buffer-shown nil))
    (magit-dash-gh--cache-set "/tmp/r1" :stats
                         (list :branch "main" :head-hash "abc123"
                               :dirty nil :behind 0 :ahead 0))
    (magit-dash-gh--cache-set "/tmp/r1" :pr-counts (cons 5 2))
    (cl-letf (((symbol-function 'pop-to-buffer)
               (lambda (buf) (setq buffer-shown buf)))
              ((symbol-function 'view-mode) (lambda (_) nil)))
      (magit-dash-cache-stats)
      (should buffer-shown)
      (with-current-buffer buffer-shown
        (let ((text (buffer-string)))
          (should (string-match-p "Repository: r1" text))
          (should (string-match-p "Stats cached: yes" text))
          (should (string-match-p "PR counts cached: yes" text)))))))

(ert-deftest magit-dash/build-entry-handles-missing-stats ()
  "build-entry should handle repos with no cached stats gracefully."
  (let* ((repo (magit-dash-repo--make :name "test" :path "/tmp/test"))
         (magit-dash-gh--cache (make-hash-table :test #'equal))
         (magit-dash--submodule-path-set (make-hash-table :test #'equal))
         (magit-dash-columns
          '((name . t) (branch . t) (fetched . t) (updated . nil) (ci . nil) (status . t)
            (worktree . t) (sync . nil) (cached . nil))))
    (cl-letf (((symbol-function 'magit-dash--get-stats-fast)
               (lambda (_)
                 (list :branch "main" :ahead 0 :behind 0 :dirty nil
                       :fetch-age nil :head-hash "abc" :recent-log ""))))
      (let* ((entry (magit-dash--build-entry repo))
             (vec (cadr entry)))
        (should (= 5 (length vec)))
        (should (string-match-p "test" (aref vec 0)))
        (should (equal "main" (substring-no-properties (aref vec 1))))
        (should (equal "┄" (aref vec 2)))))))

(ert-deftest magit-dash/cache-reset-at-point-refreshes ()
  "cache-reset-at-point should clear cache for one repo and refresh."
  (let* ((repo (magit-dash-repo--make :name "test" :path "/tmp/test"))
         (magit-dash-gh--cache (make-hash-table :test #'equal))
         (refresh-called nil)
         (collect-called nil))
    ;; Pre-populate cache
    (magit-dash-gh--cache-set "/tmp/test" :stats (list :branch "main" :dirty nil))
    (cl-letf (((symbol-function 'magit-dash--repo-at-point)
               (lambda () repo))
              ((symbol-function 'magit-dash--collect-stats)
               (lambda (r)
                 (setq collect-called t)
                 (list :branch "feat" :dirty t :head-hash "new")))
              ((symbol-function 'magit-dash--maybe-refresh)
               (lambda (&optional _) (setq refresh-called t))))
      (magit-dash-cache-reset-at-point)
      (should collect-called)
      (should refresh-called)
      ;; Stats should be updated
      (let ((stats (magit-dash-gh--cache-get "/tmp/test" :stats)))
        (should (equal "feat" (plist-get stats :branch)))))))

(ert-deftest magit-dash/format-age-consistent-after-cache-reset ()
  "Regression: format-age should work consistently after cache reset."
  ;; Test that formatting functions don't depend on cache state
  (let ((magit-dash-gh--cache (make-hash-table :test #'equal)))
    (should (equal "┄" (magit-dash--format-age nil)))
    (should (equal "1h" (magit-dash--format-age 3600.0)))
    (clrhash magit-dash-gh--cache)
    (should (equal "┄" (magit-dash--format-age nil)))
    (should (equal "1h" (magit-dash--format-age 3600.0)))))

(ert-deftest magit-dash/format-status-consistent-after-cache-reset ()
  "Regression: format-status should work consistently after cache reset."
  (let ((magit-dash-gh--cache (make-hash-table :test #'equal)))
    (should (equal "" (magit-dash--format-status 0 0 nil)))
    (should (equal "↑2 ↓3 !" (substring-no-properties
                              (magit-dash--format-status 2 3 t))))
    (clrhash magit-dash-gh--cache)
    (should (equal "" (magit-dash--format-status 0 0 nil)))
    (should (equal "↑2 ↓3 !" (substring-no-properties
                              (magit-dash--format-status 2 3 t))))))

(ert-deftest magit-dash/build-entry-name-returns-string ()
  "Regression: name column must return a string, not the result of add-text-properties.
The bug was that add-text-properties returns t, not the modified string."
  (let* ((repo (magit-dash-repo--make :name "test" :path "/tmp/test"))
         (magit-dash-gh--cache (make-hash-table :test #'equal))
         (magit-dash--submodule-path-set (make-hash-table :test #'equal))
         (magit-dash--marked-paths nil)
         (magit-dash-columns
          '((name . t))))
    (cl-letf (((symbol-function 'magit-dash--get-stats-fast)
               (lambda (_)
                 (list :branch "main" :ahead 0 :behind 0 :dirty nil
                       :fetch-age nil :head-hash "abc" :recent-log ""))))
      (let* ((entry (magit-dash--build-entry repo))
             (vec (cadr entry))
             (name-col (aref vec 0)))
        (should (stringp name-col))
        (should (equal "test" (substring-no-properties name-col)))))))

(ert-deftest magit-dash/build-entry-all-columns-are-strings ()
  "All column values must be strings for tabulated-list-mode."
  (let* ((repo (magit-dash-repo--make :name "test" :path "/tmp/test"))
         (magit-dash-gh--cache (make-hash-table :test #'equal))
         (magit-dash--submodule-path-set (make-hash-table :test #'equal))
         (magit-dash-columns
          '((name . t) (branch . t) (fetched . t) (updated . nil) (ci . nil) (status . t)
            (worktree . t) (sync . nil) (cached . nil))))
    (cl-letf (((symbol-function 'magit-dash--get-stats-fast)
               (lambda (_)
                 (list :branch "main" :ahead 0 :behind 0 :dirty nil
                       :fetch-age 3600.0 :head-hash "abc123" :recent-log ""))))
      (let* ((entry (magit-dash--build-entry repo))
             (vec (cadr entry)))
        (should (= 5 (length vec)))
        (dotimes (i (length vec))
          (let ((val (aref vec i)))
            (should (stringp val))))))))

(ert-deftest magit-dash/head-hash-nil-is-valid ()
  "Repos with no commits can have nil :head-hash without being malformed."
  (let* ((repo (magit-dash-repo--make :name "empty" :path "/tmp/empty"))
         (magit-dash-repo-list (list repo))
         (magit-dash-gh--cache (make-hash-table :test #'equal))
         (messages nil))
    ;; Set up stats with nil head-hash (valid for repos with no commits)
    (magit-dash-gh--cache-set "/tmp/empty" :stats
                         (list :branch "" :head-hash nil :dirty nil
                               :behind 0 :ahead 0 :uncommitted-files nil
                               :fetch-age nil :recent-log ""))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args)
                 (push (apply #'format fmt args) messages)))
              ((symbol-function 'pop-to-buffer) (lambda (_) nil))
              ((symbol-function 'view-mode) (lambda (_) nil))
              ((symbol-function 'magit-dash--head-hash)
               (lambda (_) nil)))
      (magit-dash-cache-diagnose)
      ;; Should not report this as an error (nil is in the plist, just has nil value)
      (should (seq-some (lambda (msg) (string-match-p "0 error" msg)) messages)))))

(ert-deftest magit-dash/parse-submodules-includes-missing ()
  "parse-submodules should include uninitialized (missing) submodules."
  (cl-letf (((symbol-function 'file-directory-p)
             (lambda (path)
               ;; Only "present-mod" directory exists
               (string-match-p "present-mod" path))))
    (let* ((lines '("-abc123 external/missing-mod"
                    " def456 external/present-mod"))
           (repos (magit-dash--parse-submodules "/tmp/parent" lines)))
      (should (= 2 (length repos)))
      (let ((missing (seq-find (lambda (r) (string-match-p "missing-mod" (magit-dash-repo-name r))) repos))
            (present (seq-find (lambda (r) (string-match-p "present-mod" (magit-dash-repo-name r))) repos)))
        (should (eq 'missing (magit-dash-repo-submodule missing)))
        (should (eq t (magit-dash-repo-submodule present)))))))

(ert-deftest magit-dash/format-worktree-missing-submodule ()
  "Missing submodules should display as SUBM.EMPTY with warning face."
  (let ((repo (magit-dash-repo--make :name "test<sub>" :path "/tmp/missing"
                                   :submodule 'missing)))
    (let ((result (magit-dash--format-worktree repo)))
      (should (equal "SUBM.EMPTY" (substring-no-properties result)))
      (should (equal 'warning (get-text-property 0 'face result))))))

(ert-deftest magit-dash/format-worktree-present-submodule ()
  "Initialized submodules should display as SUBM."
  (let ((repo (magit-dash-repo--make :name "test<sub>" :path "/tmp/present"
                                   :submodule t)))
    (let ((result (magit-dash--format-worktree repo)))
      (should (equal "SUBM" (substring-no-properties result)))
      (should (equal 'magit-dash-repo-branch-face (get-text-property 0 'face result))))))

(ert-deftest magit-dash/get-stats-missing-submodule ()
  "Missing submodules should return placeholder stats without calling git."
  (let ((repo (magit-dash-repo--make :name "test<sub>" :path "/nonexistent"
                                   :submodule 'missing))
        (magit-dash-gh--cache (make-hash-table :test #'equal))
        (collect-called nil))
    (cl-letf (((symbol-function 'magit-dash--collect-stats)
               (lambda (_) (setq collect-called t) (error "Should not be called"))))
      (let ((stats (magit-dash--get-stats repo)))
        (should-not collect-called)
        (should (plist-get stats :branch))
        (should (equal "" (plist-get stats :branch)))
        (should (eq nil (plist-get stats :head-hash)))))))

(ert-deftest magit-dash/build-entry-missing-submodule-strikethrough ()
  "Missing submodules should have strikethrough face on the name."
  (let* ((repo (magit-dash-repo--make :name "parent<missing>" :path "/tmp/missing"
                                    :submodule 'missing))
         (magit-dash-gh--cache (make-hash-table :test #'equal))
         (magit-dash--submodule-path-set (make-hash-table :test #'equal))
         (magit-dash--marked-paths nil)
         (magit-dash-columns '((name . t) (branch . nil) (fetched . nil) (updated . nil) (ci . nil)
                              (status . nil) (worktree . t) (sync . nil) (cached . nil))))
    ;; Add to submodule path set so it gets the special display name
    (puthash "/tmp/missing" "parent<missing>" magit-dash--submodule-path-set)
    (cl-letf (((symbol-function 'magit-dash--get-stats-fast)
               (lambda (_)
                 (list :branch "" :ahead 0 :behind 0 :dirty nil
                       :fetch-age nil :head-hash nil :recent-log ""))))
      (let* ((entry (magit-dash--build-entry repo))
             (vec (cadr entry))
             (name-col (aref vec 0))
             (type-col (aref vec 1)))
        ;; Check name has strikethrough
        (should (stringp name-col))
        (should (equal "parent<missing>" (substring-no-properties name-col)))
        (let ((face (get-text-property 0 'face name-col)))
          (should (listp face))
          (should (member '(:strike-through t) face)))
        ;; Check type is SUBM.EMPTY
        (should (equal "SUBM.EMPTY" (substring-no-properties type-col)))))))

(ert-deftest magit-dash/parse-submodules-prefix-detection ()
  "parse-submodules should detect missing submodules by - prefix."
  (let* ((lines '("-abc123 missing/sub1"
                  "+def456 modified/sub2"
                  " 123abc current/sub3"
                  "Uabc123 conflict/sub4"))
         (repos (magit-dash--parse-submodules "/tmp/test" lines)))
    (should (= 4 (length repos)))
    ;; - prefix means missing
    (let ((missing (seq-find (lambda (r) (string-match-p "sub1" (magit-dash-repo-name r))) repos)))
      (should (eq 'missing (magit-dash-repo-submodule missing))))
    ;; Other prefixes should still create repos, marked as missing if dir doesn't exist
    (should (seq-every-p #'magit-dash-repo-p repos))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; magit-dash--repo-type-rank

(ert-deftest magit-dash/repo-type-rank-plain-repo ()
  "Plain repo (no worktree, no submodule) gets rank 0."
  (let ((r (magit-dash-repo--make :name "r" :path "/tmp/r")))
    (should (= 0 (magit-dash--repo-type-rank r)))))

(ert-deftest magit-dash/repo-type-rank-worktree ()
  "Worktree gets rank 1."
  (let ((r (magit-dash-repo--make :name "r" :path "/tmp/r" :worktree t)))
    (should (= 1 (magit-dash--repo-type-rank r)))))

(ert-deftest magit-dash/repo-type-rank-tracked-submodule ()
  "Tracked submodule (non-missing :submodule) gets rank 2."
  (let ((r (magit-dash-repo--make :name "r" :path "/tmp/r" :submodule "/tmp/parent")))
    (should (= 2 (magit-dash--repo-type-rank r)))))

(ert-deftest magit-dash/repo-type-rank-missing-submodule ()
  "Missing submodule gets rank 3."
  (let ((r (magit-dash-repo--make :name "r" :path "/tmp/r" :submodule 'missing)))
    (should (= 3 (magit-dash--repo-type-rank r)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; magit-dash--sorted-repos type-based ordering

(ert-deftest magit-dash/sorted-repos-type-order-no-hints ()
  "Without sort-hints, repos are ordered by type: repo < wt < subm < missing."
  (let* ((repo (magit-dash-repo--make :name "repo" :path "/tmp/repo"))
         (wt (magit-dash-repo--make :name "wt" :path "/tmp/wt" :worktree t))
         (subm (magit-dash-repo--make :name "subm" :path "/tmp/subm" :submodule "/p"))
         (miss (magit-dash-repo--make :name "miss" :path "/tmp/miss" :submodule 'missing))
         (magit-dash-gh--cache (make-hash-table :test #'equal))
         (result (magit-dash--sorted-repos (list miss wt repo subm))))
    (should (equal "repo" (magit-dash-repo-name (nth 0 result))))
    (should (equal "wt"   (magit-dash-repo-name (nth 1 result))))
    (should (equal "subm" (magit-dash-repo-name (nth 2 result))))
    (should (equal "miss" (magit-dash-repo-name (nth 3 result))))))

(ert-deftest magit-dash/sorted-repos-type-order-within-same-hint ()
  "Repos sharing the same sort-hint are ordered by type as secondary key."
  (let* ((repo (magit-dash-repo--make :name "repo" :path "/tmp/repo" :sort-hint 5))
         (wt (magit-dash-repo--make :name "wt" :path "/tmp/wt" :worktree t :sort-hint 5))
         (magit-dash-gh--cache (make-hash-table :test #'equal))
         (result (magit-dash--sorted-repos (list wt repo))))
    (should (equal "repo" (magit-dash-repo-name (nth 0 result))))
    (should (equal "wt"   (magit-dash-repo-name (nth 1 result))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; magit-dash--push-async

(ert-deftest magit-dash/push-async-calls-run-git-with-push ()
  "Calls --run-git with the repo path and (\"push\") args."
  (let* ((repo (magit-dash-repo--make :name "r" :path "/tmp/r"))
         (captured-path nil)
         (captured-args nil))
    (cl-letf (((symbol-function 'magit-dash--run-git)
               (lambda (path args _on-success &optional _on-error)
                 (setq captured-path path
                       captured-args args))))
      (magit-dash--push-async repo #'ignore))
    (should (equal "/tmp/r" captured-path))
    (should (equal '("push") captured-args))))

(ert-deftest magit-dash/push-async-calls-callback-ok-on-success ()
  "Callback receives `ok' when --run-git calls on-success."
  (let* ((repo (magit-dash-repo--make :name "r" :path "/tmp/r"))
         (result nil))
    (cl-letf (((symbol-function 'magit-dash--run-git)
               (lambda (_path _args on-success &optional _on-error)
                 (funcall on-success ""))))
      (magit-dash--push-async repo (lambda (status &rest _) (setq result status))))
    (should (eq 'ok result))))

(ert-deftest magit-dash/push-async-calls-callback-error-on-failure ()
  "Callback receives `error' when --run-git calls on-error."
  (let* ((repo (magit-dash-repo--make :name "r" :path "/tmp/r"))
         (result nil))
    (cl-letf (((symbol-function 'magit-dash--run-git)
               (lambda (_path _args _on-success &optional on-error)
                 (funcall on-error "remote error" 1))))
      (magit-dash--push-async repo (lambda (status &rest _) (setq result status))))
    (should (eq 'error result))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; magit-dash-push-all

(ert-deftest magit-dash/push-all-errors-when-no-repos ()
  "Signals user-error when --effective-repos returns nil."
  (cl-letf (((symbol-function 'magit-dash--effective-repos)
             (lambda () nil)))
    (should-error (magit-dash-push-all) :type 'user-error)))

(ert-deftest magit-dash/push-all-calls-batch-run-with-push-async ()
  "Calls --batch-run with the effective repos and --push-async as op-fn."
  (let* ((repo (magit-dash-repo--make :name "r" :path "/tmp/r"))
         (batch-repos nil)
         (batch-op nil))
    (cl-letf (((symbol-function 'magit-dash--effective-repos)
               (lambda () (list repo)))
              ((symbol-function 'magit-dash--batch-run)
               (lambda (repos op-fn _label &optional _done)
                 (setq batch-repos repos
                       batch-op op-fn))))
      (magit-dash-push-all))
    (should (equal (list repo) batch-repos))
    (should (eq #'magit-dash--push-async batch-op))))

;;;; Missing repos and git clone operations

(defun magit-dash-test--call-with-temp-git-repo (fn)
  "Create a temporary git repository and call FN with its path."
  (let ((dir (make-temp-file "magit-dash-test-repo-" t)))
    (unwind-protect
        (progn
          (unless (zerop (call-process "git" nil nil nil "init" "-q" dir))
            (error "git init failed in %s" dir))
          (funcall fn dir))
      (delete-directory dir t))))

(ert-deftest magit-dash/repo-missing-p-detects-missing-dir ()
  "repo-missing-p returns t for non-existent directory."
  (let ((repo (magit-dash-repo--make :name "nonexistent" :path "/tmp/definitely-not-here-12345")))
    (should (magit-dash--repo-missing-p repo))))

(ert-deftest magit-dash/repo-missing-p-detects-missing-submodule ()
  "repo-missing-p returns t for missing submodule."
  (let ((repo (magit-dash-repo--make :name "p<s>" :path "/tmp/some-path" :submodule 'missing)))
    (should (magit-dash--repo-missing-p repo))))

(ert-deftest magit-dash/format-worktree-shows-missing ()
  "format-worktree returns MISSING for un-cloned repos."
  (let ((repo (magit-dash-repo--make :name "missing-repo" :path "/tmp/definitely-not-here-12345")))
    (should (equal (substring-no-properties (magit-dash--format-worktree repo)) "MISSING"))))

(ert-deftest magit-dash/clone-repo-errors-when-destination-exists ()
  "clone-repo signals user-error when repository already exists at path."
  (magit-dash-test--call-with-temp-git-repo
   (lambda (dir)
     (let ((repo (magit-dash-repo--make :name "exists" :path dir)))
       (should-error (magit-dash-clone-repo repo) :type 'user-error)))))

(ert-deftest magit-dash/clone-repo-spawns-git-clone ()
  "clone-repo runs git clone with the specified URL and path."
  (let* ((repo (magit-dash-repo--make :name "newrepo" :path "/tmp/new-repo-test-12345"
                                      :clone-url "git@github.com:user/newrepo.git"))
         (spawned-args nil)
         (magit-dash-gh--cache (make-hash-table :test #'equal)))
    (cl-letf (((symbol-function 'magit-dash--resolve-git-dir) (lambda (_) nil))
              ((symbol-function 'make-directory) #'ignore)
              ((symbol-function 'make-process)
               (lambda (&rest plist)
                 (setq spawned-args (plist-get plist :command))
                 'dummy-proc)))
      (magit-dash-clone-repo repo "git@github.com:user/newrepo.git")
      (should (member "clone" spawned-args))
      (should (member "git@github.com:user/newrepo.git" spawned-args))
      (should (member (expand-file-name "/tmp/new-repo-test-12345") spawned-args)))))

(ert-deftest magit-dash/clone-all-missing-clones-all ()
  "clone-all-missing calls clone-repo on every missing repository."
  (let* ((r1 (magit-dash-repo--make :name "m1" :path "/tmp/missing-1"))
         (r2 (magit-dash-repo--make :name "m2" :path "/tmp/missing-2"))
         (magit-dash-repo-list (list r1 r2))
         (magit-dash--batch-all t)
         (cloned nil))
    (cl-letf (((symbol-function 'magit-dash--repo-missing-p) (lambda (_) t))
              ((symbol-function 'magit-dash-clone-repo)
               (lambda (repo &optional _url) (push (magit-dash-repo-name repo) cloned))))
      (magit-dash-clone-all-missing)
      (should (member "m1" cloned))
      (should (member "m2" cloned)))))

(ert-deftest magit-dash/has-missing-repos-p-when-nothing-marked ()
  "has-missing-repos-p returns non-nil when repos are missing even if nothing is marked and batch-all is nil."
  (let* ((r1 (magit-dash-repo--make :name "m1" :path "/tmp/missing-1"))
         (r2 (magit-dash-repo--make :name "e1" :path "/tmp/existing-1"))
         (magit-dash-repo-list (list r1 r2))
         (magit-dash--marked-paths nil)
         (magit-dash--batch-all nil))
    (cl-letf (((symbol-function 'magit-dash--repo-missing-p)
               (lambda (r) (equal (magit-dash-repo-name r) "m1"))))
      (should (magit-dash--has-missing-repos-p)))))

(ert-deftest magit-dash/has-missing-repos-p-when-none-missing ()
  "has-missing-repos-p returns nil when no repos are missing."
  (let* ((r1 (magit-dash-repo--make :name "e1" :path "/tmp/existing-1"))
         (magit-dash-repo-list (list r1))
         (magit-dash--marked-paths nil)
         (magit-dash--batch-all nil))
    (cl-letf (((symbol-function 'magit-dash--repo-missing-p) (lambda (_) nil)))
      (should-not (magit-dash--has-missing-repos-p)))))

(ert-deftest magit-dash/clone-all-missing-when-nothing-marked ()
  "clone-all-missing clones all missing repos when nothing is marked and batch-all is nil."
  (let* ((r1 (magit-dash-repo--make :name "m1" :path "/tmp/missing-1"))
         (r2 (magit-dash-repo--make :name "m2" :path "/tmp/missing-2"))
         (r3 (magit-dash-repo--make :name "e1" :path "/tmp/existing-1"))
         (magit-dash-repo-list (list r1 r2 r3))
         (magit-dash--marked-paths nil)
         (magit-dash--batch-all nil)
         (cloned nil))
    (cl-letf (((symbol-function 'magit-dash--repo-missing-p)
               (lambda (r) (member (magit-dash-repo-name r) '("m1" "m2"))))
              ((symbol-function 'magit-dash-clone-repo)
               (lambda (repo &optional _url) (push (magit-dash-repo-name repo) cloned))))
      (magit-dash-clone-all-missing)
      (should (equal (sort cloned #'string<) '("m1" "m2"))))))

(ert-deftest magit-dash/clone-all-missing-targets-marked-when-present ()
  "clone-all-missing targets only marked missing repos when marks are present."
  (let* ((r1 (magit-dash-repo--make :name "m1" :path "/tmp/missing-1"))
         (r2 (magit-dash-repo--make :name "m2" :path "/tmp/missing-2"))
         (magit-dash-repo-list (list r1 r2))
         (magit-dash--marked-paths '("/tmp/missing-1"))
         (magit-dash--batch-all nil)
         (cloned nil))
    (cl-letf (((symbol-function 'magit-dash--repo-missing-p) (lambda (_) t))
              ((symbol-function 'magit-dash-clone-repo)
               (lambda (repo &optional _url) (push (magit-dash-repo-name repo) cloned))))
      (magit-dash-clone-all-missing)
      (should (equal cloned '("m1"))))))


(ert-deftest magit-dash/update-default-directory-existing-repo ()
  "update-default-directory sets default-directory to repo path when repo exists."
  (let ((repo (magit-dash-repo--make :name "exists" :path default-directory)))
    (cl-letf (((symbol-function 'tabulated-list-get-id) (lambda () repo))
              ((symbol-function 'magit-dash--repo-missing-p) (lambda (_) nil)))
      (with-temp-buffer
        (insert (propertize " " 'tabulated-list-id repo))
        (goto-char (point-min))
        (magit-dash--update-default-directory)
        (should (equal default-directory (file-name-as-directory (expand-file-name default-directory))))))))

(ert-deftest magit-dash/update-default-directory-missing-repo ()
  "update-default-directory sets default-directory to parent directory when repo is missing."
  (let* ((missing-path "/tmp/nonexistent-parent-dir-12345/missing-repo-dir")
         (repo (magit-dash-repo--make :name "missing" :path missing-path)))
    (cl-letf (((symbol-function 'tabulated-list-get-id) (lambda () repo))
              ((symbol-function 'magit-dash--repo-missing-p) (lambda (_) t)))
      (with-temp-buffer
        (insert (propertize " " 'tabulated-list-id repo))
        (goto-char (point-min))
        (magit-dash--update-default-directory)
        (should (equal default-directory "/tmp/nonexistent-parent-dir-12345/"))))))

(ert-deftest magit-dash/update-default-directory-fallback ()
  "update-default-directory falls back to ~/ when no repo at point."
  (cl-letf (((symbol-function 'tabulated-list-get-id) (lambda () nil)))
    (with-temp-buffer
      (magit-dash--update-default-directory)
      (should (equal default-directory (file-name-as-directory (expand-file-name "~/")))))))

(ert-deftest magit-dash/bootstrap-repo-errors-when-no-upstream ()
  "bootstrap-repo signals user-error when repo has no upstream :repo."
  (let ((repo (magit-dash-repo--make :name "no-up" :path "/tmp/no-up-test")))
    (cl-letf (((symbol-function 'magit-dash--repo-at-point) (lambda () repo))
              ((symbol-function 'magit-dash--repo-at-point-p) (lambda () t)))
      (should-error (magit-dash-bootstrap-repo repo) :type 'user-error))))

(ert-deftest magit-dash/bootstrap-repo-errors-when-repo-exists ()
  "bootstrap-repo signals user-error when destination repository already exists."
  (magit-dash-test--call-with-temp-git-repo
   (lambda (dir)
     (let ((repo (magit-dash-repo--make :name "exists" :path dir :repo "/srv/git/exists.git")))
       (should-error (magit-dash-bootstrap-repo repo) :type 'user-error)))))

(ert-deftest magit-dash/bootstrap-repo-delegates-to-clone-repo ()
  "bootstrap-repo calls clone-repo with upstream repo and destination."
  (let* ((repo (magit-dash-repo--make :name "boot" :path "/tmp/boot-target" :repo "/srv/git/boot.git"))
         (cloned-repo nil)
         (cloned-url nil))
    (cl-letf (((symbol-function 'magit-dash--resolve-git-dir) (lambda (_) nil))
              ((symbol-function 'magit-dash-clone-repo)
               (lambda (r url &optional _on-complete)
                 (setq cloned-repo r)
                 (setq cloned-url url))))
      (magit-dash-bootstrap-repo repo)
      (should (eq cloned-repo repo))
      (should (equal cloned-url "/srv/git/boot.git")))))

(ert-deftest magit-dash/bootstrap-marked-errors-when-none-missing ()
  "bootstrap-marked signals user-error when no missing repos with upstream :repo exist."
  (let* ((r1 (magit-dash-repo--make :name "exists" :path "/tmp/r1" :repo "/srv/git/r1.git"))
         (r2 (magit-dash-repo--make :name "no-upstream" :path "/tmp/r2"))
         (magit-dash-repo-list (list r1 r2)))
    (cl-letf (((symbol-function 'magit-dash--repo-missing-p)
               (lambda (r) (equal (magit-dash-repo-name r) "no-upstream"))))
      (should-error (magit-dash-bootstrap-marked) :type 'user-error))))

(ert-deftest magit-dash/bootstrap-marked-clones-missing-repos ()
  "bootstrap-marked batch clones all missing repositories that have :repo set."
  (let* ((r1 (magit-dash-repo--make :name "m1" :path "/tmp/m1" :repo "/srv/git/m1.git"))
         (r2 (magit-dash-repo--make :name "m2" :path "/tmp/m2" :repo "/srv/git/m2.git"))
         (r3 (magit-dash-repo--make :name "m3" :path "/tmp/m3")) ;; no :repo
         (magit-dash-repo-list (list r1 r2 r3))
         (magit-dash--batch-all t)
         (batch-repos nil))
    (cl-letf (((symbol-function 'magit-dash--repo-missing-p) (lambda (r) (member r (list r1 r2 r3))))
              ((symbol-function 'magit-dash--batch-run)
               (lambda (repos _fn _label _cb)
                 (setq batch-repos (mapcar #'magit-dash-repo-name repos)))))
      (magit-dash-bootstrap-marked)
      (should (equal (sort batch-repos #'string<) '("m1" "m2"))))))


(ert-deftest magit-dash/has-missing-bootstrap-repos-p-behavior ()
  "has-missing-bootstrap-repos-p requires batch to be enabled and matching missing repos."
  (let* ((r1 (magit-dash-repo--make :name "m1" :path "/tmp/m1" :repo "/srv/git/m1.git"))
         (r2 (magit-dash-repo--make :name "m2" :path "/tmp/m2"))
         (magit-dash-repo-list (list r1 r2)))
    (cl-letf (((symbol-function 'magit-dash--repo-missing-p)
               (lambda (r) (equal (magit-dash-repo-name r) "m1"))))
      ;; No marks targets all repos, so missing repo r1 with :repo matches -> t
      (let ((magit-dash--marked-paths nil))
        (should (magit-dash--has-missing-bootstrap-repos-p)))
      ;; Marked matching repo -> t
      (let ((magit-dash--marked-paths '("/tmp/m1")))
        (should (magit-dash--has-missing-bootstrap-repos-p)))
      ;; Marked non-matching repo -> nil
      (let ((magit-dash--marked-paths '("/tmp/m2")))
        (should-not (magit-dash--has-missing-bootstrap-repos-p))))))

(ert-deftest magit-dash/bootstrap-marked-targets-marked-only ()
  "bootstrap-marked targets only marked missing repositories when marks are present."
  (let* ((r1 (magit-dash-repo--make :name "m1" :path "/tmp/m1" :repo "/srv/git/m1.git"))
         (r2 (magit-dash-repo--make :name "m2" :path "/tmp/m2" :repo "/srv/git/m2.git"))
         (magit-dash-repo-list (list r1 r2))
         (magit-dash--marked-paths '("/tmp/m1"))
         (batch-repos nil))
    (cl-letf (((symbol-function 'magit-dash--repo-missing-p) (lambda (_) t))
              ((symbol-function 'magit-dash--batch-run)
               (lambda (repos _fn _label _cb)
                 (setq batch-repos (mapcar #'magit-dash-repo-name repos)))))
      (magit-dash-bootstrap-marked)
      (should (equal batch-repos '("m1"))))))


(ert-deftest magit-dash/validate-remote-sync-rejects-unknown-slot ()
  "validate-remote-sync signals user-error when unknown slots are present."
  (should-error (magit-dash--validate-remote-sync '(:hosts ("h1") :unknown-slot t))
                :type 'user-error)
  (should-error (magit-dash--validate-remote-sync "not-a-plist")
                :type 'user-error)
  ;; Valid slots do not signal error
  (magit-dash--validate-remote-sync '(:hosts ("h1" "h2") :branch "main" :path "/foo/bar")))

(ert-deftest magit-dash/remote-sync-target-generates-pipeline ()
  "magit-dash-remote-sync-target constructs the expected ssh and git sync pipeline."
  ;; With defaults:
  (let ((cmd (magit-dash-remote-sync-target :host "spinoza")))
    (should (string-prefix-p "ssh spinoza 'cd . && git add -A && git fetch origin && git rebase origin/$(git rev-parse --abbrev-ref HEAD)" cmd))
    (should (string-match-p "sync\.REMOTE(spinoza)" cmd))
    (should (string-match-p "git ls-files -d | xargs -r git rm --ignore-unmatch --quiet --" cmd))
    (should (string-suffix-p "git fetch origin && git rebase origin/$(git rev-parse --abbrev-ref HEAD)" cmd)))
  ;; With explicit branch, path, and symbol host:
  (let ((cmd (magit-dash-remote-sync-target :host 'deleuze :path "/home/tychoish/src/blog" :branch "master")))
    (should (string-prefix-p "ssh deleuze 'cd /home/tychoish/src/blog && git add -A && git fetch origin && git rebase origin/master" cmd))
    (should (string-match-p "sync\.REMOTE(deleuze)" cmd))
    (should (string-suffix-p "git fetch origin && git rebase origin/master" cmd))))

;;;; Operation Guarding Tests

(ert-deftest magit-dash/op-start-and-finish ()
  "magit-dash--op-start creates tracking struct and op-finish updates history."
  (let ((magit-dash--active-operations (make-hash-table :test #'equal))
        (magit-dash--operation-history nil)
        (magit-dash--operation-counter 0)
        (repo (magit-dash-repo--make :name "test-repo" :path "/tmp/test-repo")))
    (let ((op (magit-dash--op-start repo "sync")))
      (should op)
      (should (equal "op-1" (magit-dash-operation-id op)))
      (should (equal "test-repo" (magit-dash-operation-repo-name op)))
      (should (eq :running (magit-dash-operation-status op)))
      (should (magit-dash--op-running-p "/tmp/test-repo"))
      ;; Second start on same repo returns nil (guard triggered)
      (should-not (magit-dash--op-start repo "sync"))
      ;; Finish operation
      (magit-dash--op-finish op 'ok)
      (should-not (magit-dash--op-running-p "/tmp/test-repo"))
      (should (= 1 (length magit-dash--operation-history)))
      (should (eq 'ok (magit-dash-operation-status (car magit-dash--operation-history)))))))

(ert-deftest magit-dash/guarded-op-run-prevents-concurrency ()
  "magit-dash--guarded-op-run skips execution when operation is in flight."
  (let ((magit-dash--active-operations (make-hash-table :test #'equal))
        (magit-dash--operation-history nil)
        (repo (magit-dash-repo--make :name "r" :path "/tmp/r"))
        (called nil))
    (let ((op (magit-dash--op-start repo "sync")))
      (magit-dash--guarded-op-run
       repo "sync"
       (lambda (_r _cb) (setq called t))
       (lambda (status text)
         (should (eq status 'skipped))
         (should (equal text "operation already in progress"))))
      (should-not called)
      (magit-dash--op-finish op 'ok))))

(ert-deftest magit-dash/stop-and-reset-operations ()
  "stop-operations cancels running ops and reset-operations clears state."
  (let ((magit-dash--active-operations (make-hash-table :test #'equal))
        (magit-dash--operation-history nil)
        (magit-dash--operation-counter 0)
        (repo (magit-dash-repo--make :name "r" :path "/tmp/r")))
    (magit-dash--op-start repo "sync")
    (should (= 1 (hash-table-count magit-dash--active-operations)))
    (magit-dash-stop-operations)
    (should (= 0 (hash-table-count magit-dash--active-operations)))
    (should (= 1 (length magit-dash--operation-history)))
    (should (eq :cancelled (magit-dash-operation-status (car magit-dash--operation-history))))
    (magit-dash-reset-operations)
    (should (null magit-dash--operation-history))
    (should (= 0 magit-dash--operation-counter))))

;;;; Batch Toggle and Effective Repos Tests

(ert-deftest magit-dash/batch-all-active-p-behavior ()
  "batch-all-active-p renders false when repos are marked."
  (let ((magit-dash--marked-paths nil)
        (magit-dash--batch-all t))
    (should (magit-dash--batch-all-active-p))
    (setq magit-dash--marked-paths '("/tmp/r1"))
    ;; Render false when repos are marked
    (should-not (magit-dash--batch-all-active-p))))

(ert-deftest magit-dash/effective-repos-no-marks-returns-all ()
  "effective-repos returns all visible repos when no repos are marked."
  (let ((magit-dash-repo-list (list (magit-dash-repo--make :name "r1" :path "/tmp/r1")))
        (magit-dash--marked-paths nil))
    (should (equal (magit-dash--effective-repos) magit-dash-repo-list))))

(ert-deftest magit-dash/effective-repos-filtered-view-returns-only-visible ()
  "effective-repos returns only rows actually visible in the dashboard buffer."
  (with-temp-buffer
    (magit-dash-mode)
    (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1"))
           (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2"))
           (r3 (magit-dash-repo--make :name "r3" :path "/tmp/r3"))
           (magit-dash-repo-list (list r1 r2 r3))
           (magit-dash--marked-paths nil))
      (setq tabulated-list-format [("Name" 10 t)])
      (tabulated-list-init-header)
      ;; Only r1 and r3 are in the printed view (e.g. filtered view)
      (setq tabulated-list-entries (list (list r1 ["r1"])
                                         (list r3 ["r3"])))
      (tabulated-list-print t)
      (should (equal (magit-dash--effective-repos) (list r1 r3)))
      ;; If r2 was marked outside view, it is not in effective-repos
      (setq magit-dash--marked-paths '("/tmp/r2"))
      (should (null (magit-dash--effective-repos)))
      ;; If r1 is marked, only r1 is returned
      (setq magit-dash--marked-paths '("/tmp/r1"))
      (should (equal (magit-dash--effective-repos) (list r1))))))

(ert-deftest magit-dash/build-format-name-column-is-constant ()
  "The Name column title in `magit-dash--build-format' remains \"Name\"."
  (let ((magit-dash--marked-paths nil))
    (should (equal "Name" (car (aref (magit-dash--build-format nil) 0))))
    (setq magit-dash--marked-paths '("/tmp/r1"))
    (should (equal "Name" (car (aref (magit-dash--build-format nil) 0))))))

(ert-deftest magit-dash/transient-menu-batch-group-title-indicates-all-or-marked ()
  "Batch group title indicates \"Batch (all)\" when nothing marked and \"Batch (marked)\" when repos marked."
  (let ((magit-dash--marked-paths nil))
    (should (equal "Batch (all)" (magit-dash--batch-group-title)))
    (should (equal "Batch (all)" (magit-dash--name-column-title)))
    (setq magit-dash--marked-paths '("/tmp/r1"))
    (should (equal "Batch (marked)" (magit-dash--batch-group-title)))
    (should (equal "Batch (marked)" (magit-dash--name-column-title))))
  (let* ((layout (get 'magit-dash-menu 'transient--layout))
         (rows (aref layout 2))
         (row2 (aref (nth 1 rows) 2))
         (batch-col (seq-find (lambda (col)
                                (eq (plist-get (aref col 1) :description)
                                    'magit-dash--batch-group-title))
                              (if (vectorp row2) (append row2 nil) row2))))
    (should batch-col)))

(ert-deftest magit-dash/unmark-all-clears-marked-paths ()
  "unmark-all sets `magit-dash--marked-paths' to nil."
  (let ((magit-dash--marked-paths '("/tmp/r1" "/tmp/r2")))
    (magit-dash-unmark-all)
    (should (null magit-dash--marked-paths))))

;;;; Default Sync Tests

(ert-deftest magit-dash/default-sync-async-checks-branch ()
  "default-sync-async skips when branch is not in sync-branches."
  (let ((repo (magit-dash-repo--make :name "r" :path "/tmp/r" :sync-branches '("main")))
        (result nil))
    (cl-letf (((symbol-function 'magit-dash--current-branch) (lambda (_) "feature")))
      (magit-dash--default-sync-async
       repo
       (lambda (status text)
         (setq result (cons status text)))))
    (should (eq (car result) 'skipped))
    (should (string-match-p "not in sync-branches" (cdr result)))))

(ert-deftest magit-dash/register-with-remote-sync-generates-commands ()
  "magit-dash-register splices sync-HOST commands and stores :remote-sync."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register
     :name "test-rs"
     :path "/tmp/test-rs"
     :remote-sync '(:hosts ("deleuze" "spinoza") :branch "main")
     :commands '((custom-cmd . "echo hello")))
    (let ((repo (car magit-dash-repo-list)))
      (should repo)
      (should (equal (magit-dash-repo-remote-sync repo)
                     '(:hosts ("deleuze" "spinoza") :branch "main")))
      ;; Check commands contains custom-cmd, sync-deleuze, and sync-spinoza
      (let ((cmds (magit-dash-repo-commands repo)))
        (should (assq 'custom-cmd cmds))
        (should (assq 'sync-deleuze cmds))
        (should (assq 'sync-spinoza cmds))
        (let ((del-cmd (cdr (assq 'sync-deleuze cmds))))
          (should (string-match-p "ssh deleuze" del-cmd))
          (should (string-match-p "origin/main" del-cmd)))
        (let ((spin-cmd (cdr (assq 'sync-spinoza cmds))))
          (should (string-match-p "ssh spinoza" spin-cmd))
          (should (string-match-p "origin/main" spin-cmd)))))))

(ert-deftest magit-dash/register-rejects-invalid-remote-sync ()
  "magit-dash-register signals user-error when invalid :remote-sync is passed."
  (let ((magit-dash-repo-list nil))
    (should-error
     (magit-dash-register
      :name "invalid-rs"
      :path "/tmp/invalid-rs"
      :remote-sync '(:bad-slot t))
     :type 'user-error)))


(ert-deftest magit-dash/validate-remote-sync-merge-method ()
  "validate-remote-sync verifies :merge-method is 'merge or 'rebase."
  (should-error (magit-dash--validate-remote-sync '(:hosts ("h1") :merge-method squash))
                :type 'user-error)
  (magit-dash--validate-remote-sync '(:hosts ("h1") :merge-method merge))
  (magit-dash--validate-remote-sync '(:hosts ("h1") :merge-method rebase)))

(ert-deftest magit-dash/remote-sync-target-with-merge-method ()
  "magit-dash-remote-sync-target uses git merge when merge-method is 'merge."
  (let ((cmd (magit-dash-remote-sync-target :host "spinoza" :branch "main" :merge-method 'merge)))
    (should (string-prefix-p "ssh spinoza 'cd . && git add -A && git fetch origin && git merge origin/main" cmd))
    (should (string-match-p "git add -A && git fetch origin && git merge origin/main" cmd))
    (should (string-suffix-p "git fetch origin && git merge origin/main" cmd))))

(ert-deftest magit-dash/clone-repo-missing-dir-runs-in-parent ()
  "magit-dash-clone-repo executes make-process with default-directory set to parent dir."
  (let* ((tmp-parent (make-temp-file "magit-dash-test-parent-" t))
         (repo-path (expand-file-name "nonexistent-repo" tmp-parent))
         (repo (magit-dash-repo--make :name "test-clone" :path repo-path))
         (captured-dir nil))
    (unwind-protect
        (cl-letf (((symbol-function 'magit-dash--resolve-git-dir) (lambda (_) nil))
                  ((symbol-function 'magit-git-executable) (lambda () "git"))
                  ((symbol-function 'make-process)
                   (lambda (&rest plist)
                     (setq captured-dir default-directory)
                     (generate-new-buffer " *mock-proc*"))))
          (magit-dash-clone-repo repo "git@github.com:foo/bar.git")
          (should (equal (file-name-as-directory tmp-parent)
                         (file-name-as-directory (or captured-dir "")))))
      (delete-directory tmp-parent t))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; Refresh fetch and sync on refresh

(ert-deftest magit-dash/refresh-fetch-custom-defaults ()
  "Verify default values for refresh fetch and intervals."
  (should (eq t magit-dash-refresh-fetch))
  (should (= 600 magit-dash-refresh-fetch-min-interval))
  (should (= 3600 magit-dash-refresh-sync-min-interval)))

(ert-deftest magit-dash/register-sync-on-refresh ()
  "Registering with :sync-on-refresh or aliases sets sync-on-refresh flag."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "r1" :path "/tmp/r1" :sync-on-refresh t)
    (should (magit-dash-repo-sync-on-refresh (car magit-dash-repo-list)))
    (should (magit-dash-repo-auto-sync-on-refresh (car magit-dash-repo-list)))
    (should (magit-dash-repo-refresh-sync (car magit-dash-repo-list))))
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "r2" :path "/tmp/r2" :auto-sync-on-refresh t)
    (should (magit-dash-repo-sync-on-refresh (car magit-dash-repo-list))))
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "r3" :path "/tmp/r3" :refresh-sync t)
    (should (magit-dash-repo-sync-on-refresh (car magit-dash-repo-list))))
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "r4" :path "/tmp/r4" :fetch-on-refresh t)
    (should (magit-dash-repo-fetch-on-refresh (car magit-dash-repo-list)))))

(ert-deftest magit-dash/refresh-fetch-eligible-p ()
  "magit-dash--refresh-fetch-eligible-p identifies eligible repositories."
  (cl-letf (((symbol-function 'file-directory-p) (lambda (_) t)))
    (let ((r-plain (magit-dash-repo--make :name "plain" :path "/tmp/plain"))
          (r-fetch (magit-dash-repo--make :name "fetch" :path "/tmp/fetch" :auto-fetch t))
          (r-pull (magit-dash-repo--make :name "pull" :path "/tmp/pull" :auto-pull t))
          (r-sync-refresh (magit-dash-repo--make :name "sr" :path "/tmp/sr" :sync-on-refresh t))
          (r-fetch-refresh (magit-dash-repo--make :name "fr" :path "/tmp/fr" :fetch-on-refresh t))
          (r-remote-sync (magit-dash-repo--make :name "rs" :path "/tmp/rs" :remote-sync '(:hosts ("h"))))
          (r-hooks (magit-dash-repo--make :name "hk" :path "/tmp/hk" :hooks '(:fetch (:operation ignore))))
          (r-sync-hooks (magit-dash-repo--make :name "shk" :path "/tmp/shk" :hooks '(:sync (:operation ignore)))))
      (should-not (magit-dash--refresh-fetch-eligible-p r-plain))
      (should (magit-dash--refresh-fetch-eligible-p r-fetch))
      (should (magit-dash--refresh-fetch-eligible-p r-pull))
      (should (magit-dash--refresh-fetch-eligible-p r-sync-refresh))
      (should (magit-dash--refresh-fetch-eligible-p r-fetch-refresh))
      (should (magit-dash--refresh-fetch-eligible-p r-remote-sync))
      (should (magit-dash--refresh-fetch-eligible-p r-hooks))
      (should (magit-dash--refresh-fetch-eligible-p r-sync-hooks))))
  ;; Missing submodule or nonexistent directory is not eligible
  (let ((r-missing-dir (magit-dash-repo--make :name "no-dir" :path "/nonexistent/path/dir" :auto-fetch t))
        (r-missing-subm (magit-dash-repo--make :name "no-subm" :path "/tmp/subm" :auto-fetch t :submodule 'missing)))
    (should-not (magit-dash--refresh-fetch-eligible-p r-missing-dir))
    (should-not (magit-dash--refresh-fetch-eligible-p r-missing-subm))))

(ert-deftest magit-dash/refresh-sync-eligible-p ()
  "magit-dash--refresh-sync-eligible-p identifies sync-on-refresh repositories."
  (cl-letf (((symbol-function 'file-directory-p) (lambda (_) t)))
    (let ((r-plain (magit-dash-repo--make :name "plain" :path "/tmp/plain"))
          (r-fetch (magit-dash-repo--make :name "fetch" :path "/tmp/fetch" :auto-fetch t))
          (r-sync-refresh (magit-dash-repo--make :name "sr" :path "/tmp/sr" :sync-on-refresh t))
          (r-missing-subm (magit-dash-repo--make :name "subm" :path "/tmp/subm" :sync-on-refresh t :submodule 'missing)))
      (should-not (magit-dash--refresh-sync-eligible-p r-plain))
      (should-not (magit-dash--refresh-sync-eligible-p r-fetch))
      (should (magit-dash--refresh-sync-eligible-p r-sync-refresh))
      (should-not (magit-dash--refresh-sync-eligible-p r-missing-subm)))))

(ert-deftest magit-dash/repo-fetch-interval-elapsed-p ()
  "Test fetch interval threshold logic based on FETCH_HEAD and in-memory timestamp."
  (let ((repo (magit-dash-repo--make :name "r" :path "/tmp/r-fetch-interval"))
        (magit-dash--repo-last-fetch-attempts (make-hash-table :test #'equal)))
    ;; 1. Never fetched, never attempted -> elapsed (t)
    (cl-letf (((symbol-function 'magit-dash--fetch-age) (lambda (_) nil)))
      (should (magit-dash--repo-fetch-interval-elapsed-p repo 600)))
    ;; 2. FETCH_HEAD is older than interval (e.g. 700s >= 600s) -> elapsed (t)
    (cl-letf (((symbol-function 'magit-dash--fetch-age) (lambda (_) 700.0)))
      (should (magit-dash--repo-fetch-interval-elapsed-p repo 600)))
    ;; 3. FETCH_HEAD was updated recently (e.g. 100s < 600s) -> not elapsed (nil)
    (cl-letf (((symbol-function 'magit-dash--fetch-age) (lambda (_) 100.0)))
      (should-not (magit-dash--repo-fetch-interval-elapsed-p repo 600)))
    ;; 4. FETCH_HEAD is old (800s), but in-memory fetch attempt was 30s ago -> not elapsed (nil)
    (cl-letf (((symbol-function 'magit-dash--fetch-age) (lambda (_) 800.0)))
      (puthash (expand-file-name "/tmp/r-fetch-interval") (- (float-time) 30.0)
               magit-dash--repo-last-fetch-attempts)
      (should-not (magit-dash--repo-fetch-interval-elapsed-p repo 600)))
    ;; 5. In-memory fetch attempt was 700s ago, FETCH_HEAD age 800s -> elapsed (t)
    (cl-letf (((symbol-function 'magit-dash--fetch-age) (lambda (_) 800.0)))
      (puthash (expand-file-name "/tmp/r-fetch-interval") (- (float-time) 700.0)
               magit-dash--repo-last-fetch-attempts)
      (should (magit-dash--repo-fetch-interval-elapsed-p repo 600)))))

(ert-deftest magit-dash/repo-sync-interval-elapsed-p ()
  "Test sync interval threshold logic based on in-memory timestamp."
  (let ((repo (magit-dash-repo--make :name "r" :path "/tmp/r-sync-interval"))
        (magit-dash--repo-last-sync-attempts (make-hash-table :test #'equal)))
    ;; 1. Never synced -> elapsed (t)
    (should (magit-dash--repo-sync-interval-elapsed-p repo 3600))
    ;; 2. Synced recently (500s < 3600s) -> not elapsed (nil)
    (puthash (expand-file-name "/tmp/r-sync-interval") (- (float-time) 500.0)
             magit-dash--repo-last-sync-attempts)
    (should-not (magit-dash--repo-sync-interval-elapsed-p repo 3600))
    ;; 3. Synced 4000s ago (>= 3600s) -> elapsed (t)
    (puthash (expand-file-name "/tmp/r-sync-interval") (- (float-time) 4000.0)
             magit-dash--repo-last-sync-attempts)
    (should (magit-dash--repo-sync-interval-elapsed-p repo 3600))))

(ert-deftest magit-dash/refresh-fetch-or-sync-triggers-sync ()
  "Repositories with :sync-on-refresh trigger auto-sync when sync interval has elapsed."
  (let* ((repo (magit-dash-repo--make :name "sync-repo" :path "/tmp/sync-repo"
                                     :sync-on-refresh t :auto-fetch t))
         (magit-dash--repo-last-sync-attempts (make-hash-table :test #'equal))
         (magit-dash--repo-last-fetch-attempts (make-hash-table :test #'equal))
         (sync-called nil)
         (fetch-called nil))
    (cl-letf (((symbol-function 'file-directory-p) (lambda (_) t))
              ((symbol-function 'gen-run-async)
               (lambda (worker items &rest plist)
                 (dolist (item items)
                   (funcall worker item (lambda (&rest _) nil)))
                 (when-let* ((cb (plist-get plist :on-done)))
                   (funcall cb))
                 (lambda (&optional _) nil)))
              ((symbol-function 'magit-dash--auto-sync-async)
               (lambda (_r cb) (setq sync-called t) (funcall cb 'ok)))
              ((symbol-function 'magit-dash--run-operation)
               (lambda (_r _op cb) (setq fetch-called t) (funcall cb 'ok)))
              ((symbol-function 'magit-dash--collect-stats-async) (lambda (_r cb) (funcall cb nil))))
      (magit-dash--refresh-fetch-or-sync-async (list repo))
      (should sync-called)
      (should-not fetch-called)
      ;; Both sync and fetch attempt timestamps recorded
      (should (gethash (expand-file-name "/tmp/sync-repo") magit-dash--repo-last-sync-attempts))
      (should (gethash (expand-file-name "/tmp/sync-repo") magit-dash--repo-last-fetch-attempts)))))

(ert-deftest magit-dash/refresh-sync-falls-back-to-fetch ()
  "When sync interval has not elapsed but fetch interval has, sync-on-refresh repos do a fetch."
  (let* ((repo (magit-dash-repo--make :name "sync-repo" :path "/tmp/sync-repo"
                                     :sync-on-refresh t :auto-fetch t))
         (magit-dash--repo-last-sync-attempts (make-hash-table :test #'equal))
         (magit-dash--repo-last-fetch-attempts (make-hash-table :test #'equal))
         (sync-called nil)
         (fetch-called nil))
    ;; Synced 900s ago (15 minutes ago, so < 1 hour sync interval, but > 10 min fetch interval)
    (puthash (expand-file-name "/tmp/sync-repo") (- (float-time) 900.0)
             magit-dash--repo-last-sync-attempts)
    (cl-letf (((symbol-function 'file-directory-p) (lambda (_) t))
              ((symbol-function 'gen-run-async)
               (lambda (worker items &rest plist)
                 (dolist (item items)
                   (funcall worker item (lambda (&rest _) nil)))
                 (when-let* ((cb (plist-get plist :on-done)))
                   (funcall cb))
                 (lambda (&optional _) nil)))
              ((symbol-function 'magit-dash--fetch-age) (lambda (_) 900.0))
              ((symbol-function 'magit-dash--auto-sync-async)
               (lambda (_r cb) (setq sync-called t) (funcall cb 'ok)))
              ((symbol-function 'magit-dash--run-operation)
               (lambda (_r _op cb) (setq fetch-called t) (funcall cb 'ok)))
              ((symbol-function 'magit-dash--collect-stats-async) (lambda (_r cb) (funcall cb nil))))
      (magit-dash--refresh-fetch-or-sync-async (list repo))
      (should-not sync-called)
      (should fetch-called))))

(ert-deftest magit-dash/refresh-fetch-triggers-fetch-for-auto-fetch-repo ()
  "Repositories with auto-fetch trigger fetch when interval has elapsed."
  (let* ((repo (magit-dash-repo--make :name "fetch-repo" :path "/tmp/fetch-repo"
                                     :auto-fetch t))
         (magit-dash--repo-last-sync-attempts (make-hash-table :test #'equal))
         (magit-dash--repo-last-fetch-attempts (make-hash-table :test #'equal))
         (fetch-called nil))
    (cl-letf (((symbol-function 'file-directory-p) (lambda (_) t))
              ((symbol-function 'gen-run-async)
               (lambda (worker items &rest plist)
                 (dolist (item items)
                   (funcall worker item (lambda (&rest _) nil)))
                 (when-let* ((cb (plist-get plist :on-done)))
                   (funcall cb))
                 (lambda (&optional _) nil)))
              ((symbol-function 'magit-dash--fetch-age) (lambda (_) 800.0))
              ((symbol-function 'magit-dash--run-operation)
               (lambda (_r op cb)
                 (when (eq op :fetch) (setq fetch-called t))
                 (funcall cb 'ok)))
              ((symbol-function 'magit-dash--collect-stats-async) (lambda (_r cb) (funcall cb nil))))
      (magit-dash--refresh-fetch-or-sync-async (list repo))
      (should fetch-called)
      (should (gethash (expand-file-name "/tmp/fetch-repo") magit-dash--repo-last-fetch-attempts)))))

(ert-deftest magit-dash/refresh-fetch-disabled-setting ()
  "When `magit-dash-refresh-fetch' is nil, automatic fetch is skipped."
  (let* ((repo (magit-dash-repo--make :name "fetch-repo" :path "/tmp/fetch-repo"
                                     :auto-fetch t))
         (magit-dash-refresh-fetch nil)
         (fetch-called nil))
    (cl-letf (((symbol-function 'file-directory-p) (lambda (_) t))
              ((symbol-function 'magit-dash--fetch-age) (lambda (_) nil))
              ((symbol-function 'magit-dash--run-operation)
               (lambda (_r _op cb) (setq fetch-called t) (funcall cb 'ok))))
      (magit-dash--refresh-fetch-or-sync-async (list repo))
      (should-not fetch-called))))

(ert-deftest magit-dash/cache-reset-clears-attempt-tables ()
  "Cache reset functions clear in-memory fetch and sync attempt timestamps."
  (let ((magit-dash--repo-last-fetch-attempts (make-hash-table :test #'equal))
        (magit-dash--repo-last-sync-attempts (make-hash-table :test #'equal)))
    (puthash "/tmp/r1" (float-time) magit-dash--repo-last-fetch-attempts)
    (puthash "/tmp/r1" (float-time) magit-dash--repo-last-sync-attempts)
    (magit-dash-cache-reset "/tmp/r1")
    (should-not (gethash "/tmp/r1" magit-dash--repo-last-fetch-attempts))
    (should-not (gethash "/tmp/r1" magit-dash--repo-last-sync-attempts))

    (puthash "/tmp/r2" (float-time) magit-dash--repo-last-fetch-attempts)
    (puthash "/tmp/r2" (float-time) magit-dash--repo-last-sync-attempts)
    (magit-dash-cache-reset)
    (should (= 0 (hash-table-count magit-dash--repo-last-fetch-attempts)))
    (should (= 0 (hash-table-count magit-dash--repo-last-sync-attempts)))))

(ert-deftest magit-dash/refresh-calls-refresh-fetch-or-sync-async ()
  "magit-dash-refresh invokes magit-dash--refresh-fetch-or-sync-async."
  (let* ((repo (magit-dash-repo--make :name "r1" :path "/tmp/r1"))
         (magit-dash-repo-list (list repo))
         (called-repos nil))
    (cl-letf (((symbol-function 'magit-dash--discover-worktrees) (lambda (&rest _) nil))
              ((symbol-function 'magit-dash--discover-submodules) (lambda (&rest _) nil))
              ((symbol-function 'magit-dash--populate-stats-async) (lambda (_) nil))
              ((symbol-function 'tabulated-list-print) (lambda (&rest _) nil))
              ((symbol-function 'tabulated-list-init-header) (lambda () nil))
              ((symbol-function 'magit-dash--refresh-fetch-or-sync-async)
               (lambda (repos &rest _) (setq called-repos repos))))
      (with-temp-buffer
        (magit-dash-mode)
        (magit-dash-refresh)))
    (should (= 1 (length called-repos)))
    (should (eq repo (car called-repos)))))

(ert-deftest magit-dash/hard-refresh-preserves-hidden-attempts ()
  "Hard refresh retains attempt timestamps outside the visible repository set."
  (let ((magit-dash--repo-last-fetch-attempts (make-hash-table :test #'equal))
        (magit-dash--repo-last-sync-attempts (make-hash-table :test #'equal))
        (magit-dash-repo-list nil))
    (puthash "/tmp/r1" (float-time) magit-dash--repo-last-fetch-attempts)
    (puthash "/tmp/r1" (float-time) magit-dash--repo-last-sync-attempts)
    (cl-letf (((symbol-function 'magit-dash-refresh) (lambda () nil)))
      (magit-dash-hard-refresh))
    (should (= 1 (hash-table-count magit-dash--repo-last-fetch-attempts)))
    (should (= 1 (hash-table-count magit-dash--repo-last-sync-attempts)))))


;;;; GitHub Account and Host settings

(ert-deftest magit-dash/repo-gh-account-and-host-slots ()
  "magit-dash-repo struct supports :gh-account and :gh-host slots and aliases."
  (let ((default-repo (magit-dash-repo--make :name "r-def" :path "/tmp/r-def"))
        (custom-repo (magit-dash-repo--make :name "r-cust" :path "/tmp/r-cust"
                                            :gh-account "my-user"
                                            :gh-host "github.corp.example.com")))
    (should (null (magit-dash-repo-gh-account default-repo)))
    (should (equal "github.com" (magit-dash-repo-gh-host default-repo)))
    (should (equal "my-user" (magit-dash-repo-gh-account custom-repo)))
    (should (equal "my-user" (magit-dash-repo-account custom-repo)))
    (should (equal "github.corp.example.com" (magit-dash-repo-gh-host custom-repo)))
    (should (equal "github.corp.example.com" (magit-dash-repo-host custom-repo)))))

(ert-deftest magit-dash/register-gh-account-and-host ()
  "magit-dash-register sets :gh-account and :gh-host slots."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "r" :path "/tmp/r"
                         :gh-account "octocat"
                         :gh-host "github.example.com")
    (let ((repo (car magit-dash-repo-list)))
      (should (equal "octocat" (magit-dash-repo-gh-account repo)))
      (should (equal "github.example.com" (magit-dash-repo-gh-host repo))))))

(ert-deftest magit-dash/register-gh-host-fallback-multi-github-host ()
  "magit-dash-register falls back to `magit-dash-multi-github-host' when unspecified."
  (let ((magit-dash-repo-list nil)
        (magit-dash-multi-github-host "ghe.internal.net"))
    (magit-dash-register :name "r" :path "/tmp/r" :gh-account "devuser")
    (let ((repo (car magit-dash-repo-list)))
      (should (equal "devuser" (magit-dash-repo-gh-account repo)))
      (should (equal "ghe.internal.net" (magit-dash-repo-gh-host repo))))))

(ert-deftest magit-dash/batch-sync-auto-sync-double-guard-fix ()
  "Batch sync invokes auto-sync pipeline without being blocked by guarded-op-run double guard."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1" :auto-fetch t))
         (magit-dash-repo-list (list r1))
         (magit-dash--batch-all t)
         (operation-called nil))
    (cl-letf (((symbol-function 'magit-dash--run-operation)
               (lambda (_repo op on-complete)
                 (when (eq op :sync)
                   (setq operation-called t))
                 (funcall on-complete 'ok))))
      (magit-dash-sync-all)
      (should operation-called))))


;;;; Single Row and Scoped Refresh tests

(ert-deftest magit-dash/old-refresh-sync-recollects-after-completion ()
  "A superseded sync completion recollects after changing the repo."
  (let* ((repo (magit-dash-repo--make :name "r" :path "/tmp/r"
                                      :sync-on-refresh t :include-ci t))
         (magit-dash-gh--cache-requests (make-hash-table :test #'equal))
         (magit-dash--refresh-guards (make-hash-table :test #'equal))
         (magit-dash--repo-last-sync-attempts (make-hash-table :test #'equal))
         (magit-dash--repo-last-fetch-attempts (make-hash-table :test #'equal))
         callback queried done)
    (puthash "/tmp/r" (magit-dash-gh--cache-request "/tmp/r" :refresh)
             magit-dash--refresh-guards)
    (cl-letf (((symbol-function 'file-directory-p) (lambda (_) t))
              ((symbol-function 'gen-run-async)
               (lambda (worker items &rest _)
                 (funcall worker (car items) (lambda () (setq done t)))))
              ((symbol-function 'magit-dash--auto-sync-async)
               (lambda (_repo cb) (setq callback cb)))
              ((symbol-function 'magit-dash--collect-stats-async)
               (lambda (&rest _) (setq queried t)))
              ((symbol-function 'magit-dash-gh-ci-fetch)
               (lambda (&rest _) (setq queried t))))
      (magit-dash--refresh-fetch-or-sync-async (list repo))
      (magit-dash-gh--cache-request "/tmp/r" :refresh)
      (funcall callback 'ok)
      (should done)
      (should queried))))

(ert-deftest magit-dash/refresh-repo-preserves-cache-and-populates-stats ()
  "Refresh-repo retains cached fields and recollects only the target repo."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1"))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2"))
         (magit-dash-repo-list (list r1 r2))
         (magit-dash-gh--cache (make-hash-table :test #'equal))
         (magit-dash--repo-last-fetch-attempts (make-hash-table :test #'equal))
         (magit-dash--repo-last-sync-attempts (make-hash-table :test #'equal))
         (populated nil))
    (magit-dash-gh--cache-set "/tmp/r1" :stats '(:branch "main"))
    (magit-dash-gh--cache-set "/tmp/r1" :pr-counts '(:open 2))
    (magit-dash-gh--cache-set "/tmp/r1" :ci-status '(:status "success"))
    (magit-dash-gh--cache-set "/tmp/r2" :stats '(:branch "dev"))
    (puthash (expand-file-name "/tmp/r1") (float-time) magit-dash--repo-last-fetch-attempts)
    (puthash (expand-file-name "/tmp/r1") (float-time) magit-dash--repo-last-sync-attempts)
    (puthash (expand-file-name "/tmp/r2") (float-time) magit-dash--repo-last-fetch-attempts)
    (cl-letf (((symbol-function 'magit-dash--populate-stats-async)
               (lambda (repos) (setq populated repos)))
              ((symbol-function 'magit-dash--refresh-fetch-or-sync-async)
               (lambda (&rest _) nil)))
      (magit-dash-refresh-repo r1)
      (should (equal '(:branch "main") (magit-dash-gh--cache-get "/tmp/r1" :stats)))
      (should (equal '(:open 2) (magit-dash-gh--cache-get "/tmp/r1" :pr-counts)))
      (should (equal '(:status "success") (magit-dash-gh--cache-get "/tmp/r1" :ci-status)))
      (should (null (gethash (expand-file-name "/tmp/r1") magit-dash--repo-last-fetch-attempts)))
      (should (null (gethash (expand-file-name "/tmp/r1") magit-dash--repo-last-sync-attempts)))
      ;; r2 completely untouched
      (should (equal '(:branch "dev") (magit-dash-gh--cache-get "/tmp/r2" :stats)))
      (should (gethash (expand-file-name "/tmp/r2") magit-dash--repo-last-fetch-attempts))
      ;; only r1 was passed to async populate
      (should (equal (list r1) populated)))))

(ert-deftest magit-dash/refresh-repo-targets-point-when-unmarked ()
  "Refresh-repo targets repo at point when nothing is marked."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1"))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2"))
         (magit-dash-repo-list (list r1 r2))
         (magit-dash--marked-paths nil)
         (refreshed nil))
    (cl-letf (((symbol-function 'magit-dash--repo-at-point) (lambda () r1))
              ((symbol-function 'magit-dash--refresh-repos)
               (lambda (repos _force) (setq refreshed repos))))
      (magit-dash-refresh-repo)
      (should (equal (list r1) refreshed)))))

(ert-deftest magit-dash/refresh-repo-targets-marked-when-marks-exist ()
  "Refresh-repo targets marked repos when marks are present."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1"))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2"))
         (magit-dash-repo-list (list r1 r2))
         (magit-dash--marked-paths (list "/tmp/r2"))
         (refreshed nil))
    (cl-letf (((symbol-function 'magit-dash--refresh-repos)
               (lambda (repos _force) (setq refreshed repos))))
      (magit-dash-refresh-repo)
      (should (equal (list r2) refreshed)))))

(ert-deftest magit-dash/refresh-repo-by-tag ()
  "Refresh-repo by tag refreshes only repos matching tag."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1" :tags '(work core)))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2" :tags '(personal)))
         (magit-dash-repo-list (list r1 r2))
         (refreshed nil))
    (cl-letf (((symbol-function 'magit-dash--refresh-repos)
               (lambda (repos _force) (setq refreshed repos))))
      (magit-dash-refresh-repo 'work)
      (should (equal (list r1) refreshed)))))

(ert-deftest magit-dash/refresh-marked-command ()
  "magit-dash-refresh-marked errors without marks and refreshes marked repos."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1"))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2"))
         (magit-dash-repo-list (list r1 r2))
         (magit-dash--marked-paths nil)
         (refreshed nil))
    (should-error (magit-dash-refresh-marked) :type 'user-error)
    (setq magit-dash--marked-paths (list "/tmp/r1"))
    (cl-letf (((symbol-function 'magit-dash--refresh-repos)
               (lambda (repos _force) (setq refreshed repos))))
      (magit-dash-refresh-marked)
      (should (equal (list r1) refreshed)))))

(ert-deftest magit-dash/keybinding-r-bound-to-refresh-repo ()
  "Key binding r in `magit-dash-mode-map' is bound to `magit-dash-refresh-repo'."
  (should (eq (lookup-key magit-dash-mode-map (kbd "r")) #'magit-dash-refresh-repo))
  (should-not (eq (lookup-key magit-dash-mode-map (kbd "R")) #'magit-dash-refresh-repo))
  (should (fboundp 'magit-dash-refresh-row))
  (should (eq (symbol-function 'magit-dash-refresh-row) #'magit-dash-refresh-repo)))

(ert-deftest magit-dash/keymap-rationalized-combinations ()
  "Test rationalized key combinations in `magit-dash-mode-map'."
  (let ((m magit-dash-mode-map))
    ;; Refresh
    (should (eq (lookup-key m (kbd "r")) #'magit-dash-refresh-repo))
    ;; Uppercase legacy magit-dash commands removed
    (should-not (eq (lookup-key m (kbd "R")) #'magit-dash-refresh-repo))
    (should-not (eq (lookup-key m (kbd "G")) #'magit-dash-stage-all))
    (should-not (eq (lookup-key m (kbd "F")) #'magit-dash-fetch-all))
    (should-not (eq (lookup-key m (kbd "U")) #'magit-dash-pull-all))
    (should-not (eq (lookup-key m (kbd "P")) #'magit-dash-push))
    (should-not (eq (lookup-key m (kbd "S")) #'magit-dash-sync-all))
    (should-not (eq (lookup-key m (kbd "A")) #'magit-dash-commit-all))
    (should-not (eq (lookup-key m (kbd "L")) #'magit-dash-magit-log-full))
    (should-not (eq (lookup-key m (kbd "T")) #'magit-dash-toggle-column))
    (should-not (eq (lookup-key m (kbd "W")) #'magit-dash-worktree-add))
    (should-not (eq (lookup-key m (kbd "Q")) #'magit-dash-agent-shell-queue))
    (should-not (eq (lookup-key m (kbd "Z")) #'magit-dash-agent-shell-new))
    (should-not (eq (lookup-key m (kbd "B")) #'magit-dash-switch-branch))
    (should-not (eq (lookup-key m (kbd "C")) #'magit-dash-commit))
    (should (eq (lookup-key m (kbd "g")) #'magit-dash-refresh))
    (should (eq (lookup-key m (kbd "M-r")) #'magit-dash-hard-refresh))
    (should-not (lookup-key m (kbd "C-c")))
    ;; Fetch
    (should (eq (lookup-key m (kbd "f f")) #'magit-dash-fetch))
    (should (eq (lookup-key m (kbd "f a")) #'magit-dash-fetch-all))
    ;; Pull
    (should (eq (lookup-key m (kbd "u u")) #'magit-dash-pull))
    (should (eq (lookup-key m (kbd "u a")) #'magit-dash-pull-all))
    ;; Push & PR
    (should (eq (lookup-key m (kbd "p p")) #'magit-dash-push))
    (should (eq (lookup-key m (kbd "p a")) #'magit-dash-push-all))
    (should (eq (lookup-key m (kbd "p r")) #'magit-dash-pr-views-menu))
    ;; Commit
    (should (eq (lookup-key m (kbd "c c")) #'magit-dash-magit-commit))
    (should (eq (lookup-key m (kbd "c a")) #'magit-dash-commit-all))
    (should (eq (lookup-key m (kbd "c o")) #'magit-dash-commit))
    ;; Sync & Stage
    (should (eq (lookup-key m (kbd "s s")) #'magit-dash-sync))
    (should (eq (lookup-key m (kbd "s a")) #'magit-dash-sync-all))
    (should (eq (lookup-key m (kbd "s t")) #'magit-dash-stage-all))
    (should (eq (lookup-key m (kbd "s m")) #'magit-dash-stage-all-all))
    ;; Branch & Buffer & Bootstrap
    (should (eq (lookup-key m (kbd "b b")) #'magit-dash-visit-buffer))
    (should (eq (lookup-key m (kbd "b s")) #'magit-dash-switch-branch))
    (should (eq (lookup-key m (kbd "b r")) #'magit-dash-bootstrap-repo))
    (should (eq (lookup-key m (kbd "b c")) #'magit-dash-clone-repo))
    ;; Log
    (should (eq (lookup-key m (kbd "l l")) #'magit-dash-magit-log))
    (should (eq (lookup-key m (kbd "l f")) #'magit-dash-magit-log-full))
    ;; Worktree
    (should (eq (lookup-key m (kbd "w w")) #'magit-dash-open-worktree-dispatch))
    (should (eq (lookup-key m (kbd "w a")) #'magit-dash-worktree-add))
    (should (eq (lookup-key m (kbd "w r")) #'magit-dash-worktree-from-pr))
    (should (eq (lookup-key m (kbd "w k")) #'magit-dash-worktree-delete))
    ;; Agent shell
    (should (eq (lookup-key m (kbd "a a")) #'magit-dash-auto-sync))
    (should (eq (lookup-key m (kbd "a o")) #'magit-dash-agent-shell))
    (should (eq (lookup-key m (kbd "a n")) #'magit-dash-agent-shell-new))
    (should (eq (lookup-key m (kbd "a q")) #'magit-dash-agent-shell-queue))
    ;; Tag & Toggle
    (should (eq (lookup-key m (kbd "t t")) #'magit-dash-filter-by-tag))
    (should (eq (lookup-key m (kbd "t a")) #'magit-dash-add-tag))
    (should (eq (lookup-key m (kbd "t c")) #'magit-dash-toggle-column))
    ;; Mark & Menu
    (should (eq (lookup-key m (kbd "*")) #'magit-dash-unmark-all))
    (should (eq (lookup-key m (kbd "m t")) #'magit-dash-mark-by-tag))
    (should (eq (lookup-key m (kbd "m c")) #'magit-dash-unmark-all))
    (should (eq (lookup-key m (kbd "m m")) #'magit-dash-menu))
    (should (eq (lookup-key m (kbd "?")) #'magit-dash-menu))))

(ert-deftest magit-dash/transient-menu-refresh-actions ()
  "Transient menu includes refresh actions for marked and by-tag, not row."
  (let* ((suffixes (test-magit-dash--all-transient-suffixes 'magit-dash-menu))
         (rr (seq-find (lambda (s) (equal "rr" (plist-get s :key))) suffixes))
         (rm (seq-find (lambda (s) (equal "rm" (plist-get s :key))) suffixes))
         (rt (seq-find (lambda (s) (equal "rt" (plist-get s :key))) suffixes)))
    (should-not rr)
    (should rm)
    (should (eq (plist-get rm :command) 'magit-dash-refresh-marked))
    (should rt)
    (should (eq (plist-get rt :command) 'magit-dash-refresh-by-tag))))

;;; Gen async refresh and cooperative throttling tests

(ert-deftest magit-dash/discover-submodules-async ()
  "Test that `magit-dash--discover-submodules' uses `gen-run-async'."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/fake/r1"))
         (r2 (magit-dash-repo--make :name "r2" :path "/fake/r2"))
         (magit-dash-repo-list (list r1 r2))
         (gen-called nil)
         (gen-concurrency nil)
         (done-called nil))
    (cl-letf (((symbol-function 'file-directory-p) (lambda (_) t))
              ((symbol-function 'gen-run-async)
               (lambda (_worker items &rest plist)
                 (setq gen-called items
                       gen-concurrency (plist-get plist :concurrency))
                 (when-let* ((cb (plist-get plist :on-done)))
                   (funcall cb))
                 (lambda (&optional _) nil))))
      (magit-dash--discover-submodules (lambda () (setq done-called t)))
      (should (equal gen-called (list r1 r2)))
      (should (= gen-concurrency magit-dash-max-concurrent-jobs))
      (should done-called))))

(ert-deftest magit-dash/rebuild-submodule-path-set ()
  "Test that `magit-dash--rebuild-submodule-path-set' populates path set from cache."
  (let* ((r1 (magit-dash-repo--make :name "main" :path "/fake/main"))
         (sm (magit-dash-repo--make :name "subm" :path "/fake/main/subm" :submodule t))
         (magit-dash-repo-list (list r1))
         (magit-dash-gh--cache (make-hash-table :test #'equal)))
    (magit-dash-gh--cache-set "/fake/main" :submodules (list sm))
    (magit-dash--rebuild-submodule-path-set)
    (should (hash-table-p magit-dash--submodule-path-set))
    (should (equal (gethash "/fake/main/subm" magit-dash--submodule-path-set) "subm"))))

(ert-deftest magit-dash/populate-stats-async-concurrency ()
  "Test that `magit-dash--populate-stats-async' uses bounded concurrency."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/fake/r1"))
         (r2 (magit-dash-repo--make :name "r2" :path "/fake/r2"))
         (magit-dash-repo-list (list r1 r2))
         (passed-concurrency nil)
         (passed-delay nil)
         (done-called nil))
    (cl-letf (((symbol-function 'magit-dash-gh--cache-get) (lambda (&rest _) nil))
              ((symbol-function 'magit-dash--head-hash) (lambda (_) "head"))
              ((symbol-function 'gen-run-async)
               (lambda (_worker _items &rest plist)
                 (setq passed-concurrency (plist-get plist :concurrency)
                       passed-delay (plist-get plist :delay))
                 (when-let* ((cb (plist-get plist :on-done)))
                   (funcall cb))
                 (lambda (&optional _) nil))))
      (let ((handle (magit-dash--populate-stats-async (list r1 r2) (lambda () (setq done-called t)))))
        (should (functionp handle))
        (should (= passed-concurrency magit-dash-max-concurrent-jobs))
        (should (equal passed-delay magit-dash-queue-yield-delay))
        (should done-called)))))

(ert-deftest magit-dash/gh-ci-fetch-batch-concurrency ()
  "Test that `magit-dash-gh-ci-fetch-batch' filters and uses CI concurrency."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/fake/r1" :include-ci t))
         (r2 (magit-dash-repo--make :name "r2" :path "/fake/r2" :include-ci nil))
         (passed-items nil)
         (passed-concurrency nil))
    (cl-letf (((symbol-function 'gen-run-async)
               (lambda (_worker items &rest plist)
                 (setq passed-items items
                       passed-concurrency (plist-get plist :concurrency))
                 (lambda (&optional _) nil))))
      (magit-dash-gh-ci-fetch-batch (list r1 r2))
      (should (equal passed-items (list r1)))
      (should (= passed-concurrency magit-dash-max-concurrent-ci-jobs)))))

(ert-deftest magit-dash/ci-concurrency-default-calculation ()
  "Test that `magit-dash-max-concurrent-ci-jobs' defaults to 1.5x CPU cores (min 2)."
  (should (>= magit-dash-max-concurrent-ci-jobs 2))
  (when (fboundp 'num-processors)
    (should (= magit-dash-max-concurrent-ci-jobs
               (max 2 (round (* 1.5 (num-processors))))))))

(ert-deftest magit-dash/refresh-fetch-or-sync-async-concurrency ()
  "Test that `magit-dash--refresh-fetch-or-sync-async' uses network concurrency."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/fake/r1" :sync-on-refresh t))
         (passed-items nil)
         (passed-concurrency nil))
    (cl-letf (((symbol-function 'file-directory-p) (lambda (_) t))
              ((symbol-function 'magit-dash--refresh-sync-eligible-p) (lambda (_) t))
              ((symbol-function 'magit-dash--repo-sync-interval-elapsed-p) (lambda (_) t))
              ((symbol-function 'gen-run-async)
               (lambda (_worker items &rest plist)
                 (setq passed-items items
                       passed-concurrency (plist-get plist :concurrency))
                 (lambda (&optional _) nil))))
      (magit-dash--refresh-fetch-or-sync-async (list r1))
      (should (equal passed-items (list r1)))
      (should (= passed-concurrency magit-dash-max-concurrent-network-jobs)))))

(ert-deftest magit-dash/cancel-refresh-jobs ()
  "Test that `magit-dash--cancel-refresh-jobs' invokes handle with :cancel and resets."
  (let* ((cancelled nil)
         (magit-dash--refresh-cancel-handle
          (lambda (&optional action)
            (setq cancelled action))))
    (magit-dash--cancel-refresh-jobs)
    (should (eq cancelled :cancel))
    (should (null magit-dash--refresh-cancel-handle))))

(ert-deftest magit-dash/stop-operations-cancels-refresh ()
  "Test that `magit-dash-stop-operations' cancels in-flight refresh jobs."
  (let* ((refresh-cancelled nil)
         (magit-dash--active-operations (make-hash-table :test #'equal))
         (magit-dash--refresh-cancel-handle
          (lambda (&optional action)
            (when (eq action :cancel)
              (setq refresh-cancelled t)))))
    (magit-dash-stop-operations)
    (should refresh-cancelled)
    (should (null magit-dash--refresh-cancel-handle))))

(ert-deftest magit-dash/quit-window-cancels-refresh ()
  "Test that `magit-dash--quit-window-advice' cancels refresh in `magit-dash-mode'."
  (let* ((cancelled nil)
         (magit-dash--refresh-cancel-handle
          (lambda (&optional action)
            (when (eq action :cancel)
              (setq cancelled t)))))
    (with-temp-buffer
      (magit-dash-mode)
      (cl-letf (((symbol-function 'delete-window) #'ignore))
        (magit-dash--quit-window-advice (lambda (&rest _) nil))))
    (should cancelled)))

(ert-deftest magit-dash/refresh-cancels-previous-jobs ()
  "Test that `magit-dash-refresh' cancels previous refresh jobs."
  (magit-dash-test--with-refresh-stubs
   (let* ((cancelled nil)
          (magit-dash--refresh-cancel-handle
           (lambda (&optional action)
             (when (eq action :cancel)
               (setq cancelled t))))
          (magit-dash-repo-list nil))
     (cl-letf (((symbol-function 'magit-dash-gh-ci-fetch-batch) (lambda (&rest _) nil)))
       (with-temp-buffer
         (magit-dash-mode)
         (magit-dash-refresh))
       (should cancelled)))))

(ert-deftest magit-dash/transient-menus-selector-conventions ()
  "Ensure all transient menu selectors are 1 or 2 lowercase letters or symbols."
  (let ((prefixes '(magit-dash-menu
                    magit-dash-pr-dashboard-menu
                    magit-dash-pr-views-menu
                    magit-dash-gh-menu
                    magit-dash-status-ci-menu
                    magit-dash-status-pr-menu
                    magit-dash-dispatch
                    magit-dash-bump-submodules-menu))
        (violations nil))
    (cl-labels ((walk (elem)
                  (cond
                   ((vectorp elem)
                    (seq-mapcat #'walk elem))
                   ((and (listp elem) (memq (car elem) '(transient-suffix transient-switch transient-argument)))
                    (list (plist-get (cdr elem) :key)))
                   ((listp elem)
                    (seq-mapcat #'walk elem))
                   (t nil))))
      (dolist (p prefixes)
        (when-let* ((layout (get p 'transient--layout)))
          (dolist (k (walk layout))
            (unless (or (string-match-p "^[a-z]\\{1,2\\}$" k)
                        (string-match-p "^-[a-z]\\{1,2\\}$" k)
                        (string-match-p "^[-/=_.!]$" k)
                        (string-match-p "^C-[a-z]$" k)
                        (member k '("RET" "SPC")))
              (push (list p k) violations))))))
    (should (null violations))))

;;; Stage-all operation and commands

(ert-deftest magit-dash/hook-operations-includes-stage-all ()
  "Test that `:stage-all' and `:stage' are registered in hook operations."
  (should (memq :stage-all magit-dash--hook-operations))
  (should (memq :stage magit-dash--hook-operations)))

(ert-deftest magit-dash/stage-all-git-readd-behavior ()
  "Test that `magit-dash--stage-all' stages untracked, modified, and deleted files."
  (let* ((tmp-dir (file-name-as-directory (make-temp-file "magit-dash-stage-" t)))
         (default-directory tmp-dir))
    (unwind-protect
        (progn
          (process-lines "git" "init" "-q")
          (process-lines "git" "config" "user.email" "test@example.com")
          (process-lines "git" "config" "user.name" "Test")
          ;; Initial commit
          (with-temp-file (expand-file-name "tracked.txt" tmp-dir)
            (insert "initial content\n"))
          (with-temp-file (expand-file-name "to-delete.txt" tmp-dir)
            (insert "to delete\n"))
          (process-lines "git" "add" "tracked.txt" "to-delete.txt")
          (process-lines "git" "commit" "-qm" "initial commit")

          ;; Make changes: untracked file, modified file, deleted file
          (with-temp-file (expand-file-name "untracked.txt" tmp-dir)
            (insert "new untracked\n"))
          (with-temp-file (expand-file-name "tracked.txt" tmp-dir)
            (insert "modified content\n"))
          (delete-file (expand-file-name "to-delete.txt" tmp-dir))

          ;; Verify dirty state before stage-all
          (let ((before-lines (process-lines "git" "status" "--porcelain")))
            (should (seq-find (lambda (l) (string-prefix-p " D" l)) before-lines))
            (should (seq-find (lambda (l) (string-prefix-p " M" l)) before-lines))
            (should (seq-find (lambda (l) (string-prefix-p "??" l)) before-lines)))

          ;; Run stage-all
          (should (magit-dash--stage-all tmp-dir))

          ;; Verify staged state after stage-all
          (let ((after-lines (process-lines "git" "status" "--porcelain")))
            (should (seq-find (lambda (l) (string-prefix-p "D " l)) after-lines))
            (should (seq-find (lambda (l) (string-prefix-p "M " l)) after-lines))
            (should (seq-find (lambda (l) (string-prefix-p "A " l)) after-lines))
            ;; Ensure no remaining unstaged or untracked changes
            (should-not (seq-find (lambda (l) (string-prefix-p " " l)) after-lines))
            (should-not (seq-find (lambda (l) (string-prefix-p "??" l)) after-lines))))
      (delete-directory tmp-dir t))))

(ert-deftest magit-dash/stage-all-async-calls-ls-files-and-add ()
  "Test that `magit-dash--stage-all-async' handles deleted files and git add -A."
  (let* ((repo (magit-dash-repo--make :name "r" :path "/fake/r"))
         (git-cmds nil)
         (result nil))
    (cl-letf (((symbol-function 'magit-dash--run-git)
               (lambda (_path args on-success &optional _on-error)
                 (push (car args) git-cmds)
                 (cond
                  ((equal args '("ls-files" "-d"))
                   (funcall on-success "del1.txt\ndel2.txt\n"))
                  ((equal (car args) "rm")
                   (funcall on-success ""))
                  ((equal args '("add" "-A"))
                   (funcall on-success ""))))))
      (magit-dash--stage-all-async repo (lambda (status) (setq result status))))
    (should (eq result 'ok))
    (should (member "ls-files" git-cmds))
    (should (member "rm" git-cmds))
    (should (member "add" git-cmds))))

(ert-deftest magit-dash/stage-all-in-magit-status-refreshes ()
  "Test that `magit-dash-stage-all' inside a git repository refreshes Magit."
  (let* ((staged-path nil)
         (refreshed nil))
    (cl-letf (((symbol-function 'magit-dash--current-repo-or-path)
               (lambda () "/mock/repo/"))
              ((symbol-function 'magit-dash--stage-all)
               (lambda (path) (setq staged-path path) t))
              ((symbol-function 'magit-refresh)
               (lambda () (setq refreshed t))))
      (magit-dash-stage-all)
      (should (equal "/mock/repo/" staged-path))
      (should refreshed))))

(ert-deftest magit-dash/stage-all-in-dashboard-marked-dispatches-batch ()
  "Test that `magit-dash-stage-all' in dashboard with marks delegates to batch."
  (let* ((batch-called nil))
    (cl-letf (((symbol-function 'derived-mode-p)
               (lambda (mode) (eq mode 'magit-dash-mode)))
              ((symbol-function 'magit-dash--has-marks-p)
               (lambda () t))
              ((symbol-function 'magit-dash-stage-all-all)
               (lambda () (setq batch-called t))))
      (magit-dash-stage-all)
      (should batch-called))))

(ert-deftest magit-dash/stage-all-all-batch-runs-operation ()
  "Test that `magit-dash-stage-all-all' runs `:stage-all' operation on effective repos."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/mock/r1"))
         (batch-repos nil)
         (batch-label nil))
    (cl-letf (((symbol-function 'magit-dash--effective-repos)
               (lambda () (list r1)))
              ((symbol-function 'magit-dash--batch-run)
               (lambda (repos _op label &optional _on-done)
                 (setq batch-repos repos
                       batch-label label))))
      (magit-dash-stage-all-all)
      (should (equal (list r1) batch-repos))
      (should (equal "magit-dash stage-all" batch-label)))))

(ert-deftest magit-dash/dispatch-menu-includes-stage-all ()
  "Test that `magit-dash-dispatch' includes 'a' for `magit-dash-stage-all'."
  (let* ((suffixes (test-magit-dash--all-transient-suffixes 'magit-dash-dispatch))
         (stage-suffix (seq-find (lambda (s) (equal "a" (plist-get s :key))) suffixes)))
    (should stage-suffix)
    (should (eq (plist-get stage-suffix :command) 'magit-dash-stage-all))))

(ert-deftest magit-dash/menu-includes-batch-stage-all ()
  "Test that `magit-dash-menu' includes 'ta' for `magit-dash-stage-all-all'."
  (let* ((suffixes (test-magit-dash--all-transient-suffixes 'magit-dash-menu))
         (batch-stage (seq-find (lambda (s) (equal "ta" (plist-get s :key))) suffixes)))
    (should batch-stage)
    (should (eq (plist-get batch-stage :command) 'magit-dash-stage-all-all))))


;;;; Single-line and targeted refresh operations

(ert-deftest magit-dash/on-magit-post-refresh-updates-row ()
  "magit-post-refresh hook triggers magit-dash-refresh-repo for matching repo."
  (let* ((magit-dash-buffer-name (generate-new-buffer-name " *magit-dash-test*"))
         (repo (magit-dash-repo--make :name "my-repo" :path "/tmp/my-repo"))
         (magit-dash-repo-list (list repo))
         (refreshed-repo nil)
         (dash-buf (get-buffer-create magit-dash-buffer-name)))
    (unwind-protect
        (progn
          (with-current-buffer dash-buf
            (magit-dash-mode)
            (setq tabulated-list-entries (list (list repo []))))
        (cl-letf (((symbol-function 'magit-toplevel)
                   (lambda () "/tmp/my-repo/"))
                  ((symbol-function 'magit-dash-refresh-repo)
                   (lambda (target &optional _force _quiet)
                     (setq refreshed-repo target))))
          (magit-dash--on-magit-post-refresh)
          (should (eq refreshed-repo repo))))
      (kill-buffer dash-buf))))

(ert-deftest magit-dash/on-magit-post-refresh-skips-when-buffer-dead ()
  "magit-post-refresh hook does nothing when magit-dash buffer is not live."
  (let* ((magit-dash-buffer-name " *magit-dash-test-nonexistent-buffer*")
         (repo (magit-dash-repo--make :name "my-repo" :path "/tmp/my-repo"))
         (magit-dash-repo-list (list repo))
         (refreshed nil))
    (cl-letf (((symbol-function 'magit-toplevel)
               (lambda () "/tmp/my-repo/"))
              ((symbol-function 'magit-dash-refresh-repo)
               (lambda (&rest _) (setq refreshed t))))
      (magit-dash--on-magit-post-refresh)
      (should-not refreshed))))

(ert-deftest magit-dash/maybe-refresh-target-only-refreshes-target ()
  "magit-dash--maybe-refresh with a target only refreshes that target."
  (let* ((magit-dash-buffer-name (generate-new-buffer-name " *magit-dash-test*"))
         (repo (magit-dash-repo--make :name "r1" :path "/tmp/r1"))
         (refreshed-target nil)
         (full-refreshed nil)
         (dash-buf (get-buffer-create magit-dash-buffer-name)))
    (unwind-protect
        (cl-letf (((symbol-function 'magit-dash-refresh-repo)
                   (lambda (target &optional _force _quiet)
                     (setq refreshed-target target)))
                  ((symbol-function 'magit-dash-refresh)
                   (lambda () (setq full-refreshed t))))
          (magit-dash--maybe-refresh repo)
          (should (eq refreshed-target repo))
          (should-not full-refreshed)
          ;; And without target, performs full refresh
          (setq refreshed-target nil)
          (magit-dash--maybe-refresh)
          (should-not refreshed-target)
          (should full-refreshed))
      (kill-buffer dash-buf))))

(ert-deftest magit-dash/commit-refreshes-target-repo ()
  "magit-dash-commit refreshes the single repo on successful auto-commit."
  (let* ((repo (magit-dash-repo--make :name "r1" :path "/tmp/r1" :auto-commit t))
         (refreshed-repo nil))
    (cl-letf (((symbol-function 'magit-dash--repo-at-point) (lambda () repo))
              ((symbol-function 'magit-dash--auto-commit) (lambda (_) t))
              ((symbol-function 'magit-dash-refresh-repo)
               (lambda (r &optional _force _quiet) (setq refreshed-repo r))))
      (magit-dash-commit)
      (should (eq refreshed-repo repo)))))

(ert-deftest magit-dash/batch-run-refreshes-each-row ()
  "batch-run refreshes the repo row as each repo in the batch completes."
  (let* ((magit-dash-buffer-name (generate-new-buffer-name " *magit-dash-test*"))
         (r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1"))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2"))
         (repos (list r1 r2))
         (refreshed-repos nil)
         (dash-buf (get-buffer-create magit-dash-buffer-name)))
    (unwind-protect
        (cl-letf (((symbol-function 'magit-dash-refresh-repo)
                   (lambda (r &optional _force _quiet)
                     (push r refreshed-repos))))
          (magit-dash--batch-run
           repos
           (lambda (_repo cb) (funcall cb 'ok))
           "test")
          (should (= 2 (length refreshed-repos)))
          (should (member r1 refreshed-repos))
          (should (member r2 refreshed-repos)))
      (kill-buffer dash-buf))))

;;;; which-key integration and prefix naming

(defvar which-key-replacement-alist)
(defvar which-key-mode)

(ert-deftest magit-dash/keymap-prefix-names-defined ()
  "Prefix keys in `magit-dash-mode-map' have descriptive group names via `keymap-set'."
  (let ((m magit-dash-mode-map))
    (should (equal "fetch" (cadr (assoc ?f (cdr m)))))
    (should (equal "pull" (cadr (assoc ?u (cdr m)))))
    (should (equal "push/pr" (cadr (assoc ?p (cdr m)))))
    (should (equal "commit" (cadr (assoc ?c (cdr m)))))
    (should (equal "sync/stage" (cadr (assoc ?s (cdr m)))))
    (should (equal "branch/buffer" (cadr (assoc ?b (cdr m)))))
    (should (equal "log" (cadr (assoc ?l (cdr m)))))
    (should (equal "worktree" (cadr (assoc ?w (cdr m)))))
    (should (equal "agent/autosync" (cadr (assoc ?a (cdr m)))))
    (should (equal "tag/toggle" (cadr (assoc ?t (cdr m)))))
    (should (equal "mark/menu" (cadr (assoc ?m (cdr m)))))
    (should (equal "hide" (cadr (assoc ?h (cdr m)))))
    (should (equal "command" (cadr (assoc ?x (cdr m)))))
    (should (equal "ci" (cadr (assoc ?C (cdr m)))))))

(ert-deftest magit-dash/which-key-default-abbreviation-is-strip ()
  "Test that default abbreviation setting is 'strip."
  (should (eq (eval (car (get 'magit-dash-which-key-abbreviate-commands 'standard-value))) 'strip)))

(ert-deftest magit-dash/which-key-register-replacements-md ()
  "Test which-key replacement rules when configured with 'md abbreviation."
  (let ((which-key-replacement-alist nil)
        (magit-dash-which-key-abbreviate-commands 'md))
    (magit-dash--which-key-register-replacements)
    (let ((rules (alist-get 'magit-dash-mode which-key-replacement-alist)))
      (should rules)
      (should (equal 6 (length rules)))
      (should (equal (cdr (assoc (cons nil "\\`magit-dash-\\(.*\\)") rules))
                     '(nil . "md-\\1"))))))

(ert-deftest magit-dash/which-key-register-replacements-strip ()
  "Test which-key replacement rules when configured with 'strip."
  (let ((which-key-replacement-alist nil)
        (magit-dash-which-key-abbreviate-commands 'strip))
    (magit-dash--which-key-register-replacements)
    (let ((rules (alist-get 'magit-dash-mode which-key-replacement-alist)))
      (should rules)
      (should (equal (cdr (assoc (cons nil "\\`magit-dash-\\(.*\\)") rules))
                     '(nil . "\\1"))))))

(ert-deftest magit-dash/which-key-register-replacements-disabled ()
  "Test that which-key replacements are not registered when disabled."
  (let ((which-key-replacement-alist nil)
        (magit-dash-which-key-abbreviate-commands nil))
    (magit-dash--which-key-register-replacements)
    (should-not which-key-replacement-alist)))

(ert-deftest magit-dash/which-key-sync-timer-adjusts-delay ()
  "Test `magit-dash--which-key-sync-timer' calls `which-key--start-timer' with mode delay."
  (let ((timer-calls nil)
        (which-key-mode t)
        (magit-dash-which-key-idle-delay 0.05)
        (window-selection-change-functions (copy-sequence window-selection-change-functions)))
    (save-window-excursion
      (cl-letf (((symbol-function 'which-key--start-timer)
                 (lambda (&optional delay _secondary) (push delay timer-calls))))
        (with-temp-buffer
          (set-window-buffer (selected-window) (current-buffer))
          (magit-dash-mode)
          ;; magit-dash-mode enters setup which calls which-key--start-timer with 0.05
          (should (equal timer-calls '(0.05)))
          ;; Switching window to a non-magit-dash buffer restores default (nil argument)
          (with-temp-buffer
            (set-window-buffer (selected-window) (current-buffer))
            (magit-dash--which-key-sync-timer)
            (should (equal timer-calls '(nil 0.05)))))))))

(ert-deftest magit-dash/which-key-setup-registers-and-adds-hook ()
  "Test `magit-dash--which-key-setup' runs without error and hooks window change."
  (let ((which-key-replacement-alist nil)
        (which-key-mode t)
        (magit-dash-which-key-idle-delay 0.05)
        (window-selection-change-functions nil)
        (timer-started nil))
    (cl-letf (((symbol-function 'which-key--start-timer)
               (lambda (&optional delay _secondary) (setq timer-started delay))))
      (with-temp-buffer
        (magit-dash-mode)
        (should (memq 'magit-dash--which-key-sync-timer window-selection-change-functions))
        (should (alist-get 'magit-dash-mode which-key-replacement-alist))))))

(ert-deftest magit-dash/refresh-does-not-corrupt-other-buffers ()
  "magit-dash-refresh from an arbitrary buffer does not overwrite it."
  (with-temp-buffer
    (insert "arbitrary content\nline 2")
    (magit-dash-refresh)
    (should (equal (buffer-string) "arbitrary content\nline 2"))
    (should-not (bound-and-true-p tabulated-list-format))))

(ert-deftest magit-dash/refresh-redirects-to-dashboard-buffer ()
  "magit-dash-refresh from non-dashboard buffer refreshes live magit-dash buffer."
  (let* ((dash-buf (get-buffer-create magit-dash-buffer-name))
         (other (generate-new-buffer "*other-buffer*"))
         (refresh-called nil))
    (unwind-protect
        (progn
          (with-current-buffer dash-buf
            (magit-dash-mode))
          (with-current-buffer other
            (insert "untouched text")
            (cl-letf (((symbol-function 'magit-dash--cancel-refresh-jobs) #'ignore)
                      ((symbol-function 'magit-dash--discover-worktrees) #'ignore)
                      ((symbol-function 'magit-dash--discover-submodules) (lambda (&rest _) (lambda (&rest _) nil)))
                      ((symbol-function 'magit-dash--rebuild-submodule-path-set) #'ignore)
                      ((symbol-function 'tabulated-list-init-header) #'ignore)
                      ((symbol-function 'tabulated-list-print) (lambda (&rest _) (setq refresh-called t)))
                      ((symbol-function 'magit-dash--refresh-repos) (lambda (&rest _) (lambda (&rest _) nil))))
              (magit-dash-refresh)
              (should (equal (buffer-string) "untouched text"))
              (should-not (bound-and-true-p tabulated-list-format))))
          (should refresh-called))
      (kill-buffer dash-buf)
      (kill-buffer other))))

(ert-deftest magit-dash/queue-yield-delay-default ()
  "Queue yield delay should default to at least 0.02s (0.05s)."
  (should (>= magit-dash-queue-yield-delay 0.02)))

(ert-deftest magit-dash/refresh-dim-overlay-and-cancel-revert ()
  "Test that buffer is dimmed during refresh and cancellation reverts to stale entries."
  (let ((buf (get-buffer-create magit-dash-buffer-name)))
    (unwind-protect
        (with-current-buffer buf
          (magit-dash-mode)
          (setq tabulated-list-format [("Name" 10 t) ("Branch" 10 t) ("Status" 10 t)])
          (tabulated-list-init-header)
          (setq tabulated-list-entries '((#s(magit-dash-repo :name "r1" :path "/fake/r1") ["r1" "main" "clean"])))
          (tabulated-list-print t)
          ;; Dim buffer
          (magit-dash--dim-buffer buf)
          (should (overlayp magit-dash--dim-overlay))
          (should (eq (overlay-get magit-dash--dim-overlay 'face) 'magit-dash-dim-overlay))
          (should (equal magit-dash--stale-entries tabulated-list-entries))
          ;; Modify entries to simulate in-flight modifications
          (setq tabulated-list-entries '((#s(magit-dash-repo :name "r1" :path "/fake/r1") ["r1" "main" "dirty"])))
          ;; Cancel refresh should revert to stale entries and remove overlay
          (magit-dash--cancel-refresh-jobs)
          (should-not magit-dash--dim-overlay)
          (should-not magit-dash--stale-entries)
          (should (equal (aref (cadar tabulated-list-entries) 2) "clean")))
      (kill-buffer buf))))

(ert-deftest magit-dash/push-all-skips-unpushable-test ()
  "Push all skips repositories without commits ahead or detached HEAD."
  (let ((r-ahead (magit-dash-repo--make :name "ahead-repo" :path "/fake/ahead"))
        (r-clean (magit-dash-repo--make :name "clean-repo" :path "/fake/clean"))
        (r-detached (magit-dash-repo--make :name "detached-repo" :path "/fake/detached")))
    (cl-letf (((symbol-function 'magit-dash-gh--cache-get)
               (lambda (path key)
                 (when (eq key :stats)
                   (pcase path
                     ("/fake/ahead" (list :branch "main" :ahead 2))
                     ("/fake/clean" (list :branch "main" :ahead 0))
                     ("/fake/detached" (list :branch "" :ahead 0)))))))
      (should (magit-dash--repo-pushable-p r-ahead))
      (should-not (magit-dash--repo-pushable-p r-clean))
      (should-not (magit-dash--repo-pushable-p r-detached))
      ;; push-all filters down to only pushable repos
      (cl-letf (((symbol-function 'magit-dash--effective-repos)
                 (lambda () (list r-ahead r-clean r-detached)))
                ((symbol-function 'magit-dash--maybe-refresh) #'ignore)
                ((symbol-function 'magit-dash--batch-run)
                 (lambda (repos op label on-done)
                   (should (equal repos (list r-ahead))))))
        (magit-dash-push-all)))))

(ert-deftest magit-dash/prioritize-repos-test ()
  "Refresh and pull prioritize: 1. failing CI, 2. pending status, 3. recently changed."
  (let ((r-failing-ci (magit-dash-repo--make :name "failing-ci" :path "/fake/ci-fail"))
        (r-pending-dirty (magit-dash-repo--make :name "dirty-repo" :path "/fake/dirty"))
        (r-pending-ahead (magit-dash-repo--make :name "ahead-repo" :path "/fake/ahead"))
        (r-recent-clean (magit-dash-repo--make :name "recent-clean" :path "/fake/recent"))
        (r-older-clean (magit-dash-repo--make :name "older-clean" :path "/fake/older")))
    (cl-letf (((symbol-function 'magit-dash-gh--cache-get)
               (lambda (path key)
                 (pcase (cons path key)
                   ('("/fake/ci-fail" . :ci-status) '(:conclusion "failure"))
                   ('("/fake/dirty" . :stats) '(:dirty t :commit-ts 100))
                   ('("/fake/ahead" . :stats) '(:ahead 1 :commit-ts 200))
                   ('("/fake/recent" . :stats) '(:dirty nil :ahead 0 :commit-ts 5000))
                   ('("/fake/older" . :stats) '(:dirty nil :ahead 0 :commit-ts 1000))
                   (_ nil))))
              ((symbol-function 'magit-dash--get-stats-fast)
               (lambda (r)
                 (magit-dash-gh--cache-get (magit-dash-repo-path r) :stats))))
      (let ((sorted (magit-dash--sort-repos-by-priority
                     (list r-older-clean r-pending-dirty r-failing-ci r-recent-clean r-pending-ahead))))
        ;; 1. Failing CI first
        (should (eq (nth 0 sorted) r-failing-ci))
        ;; 2. Pending status items next (ahead or dirty, sorted by ts)
        (should (eq (nth 1 sorted) r-pending-ahead))
        (should (eq (nth 2 sorted) r-pending-dirty))
        ;; 3. Clean repos by recent timestamp
        (should (eq (nth 3 sorted) r-recent-clean))
        (should (eq (nth 4 sorted) r-older-clean))))))

;;;; Worktree, CI, and Tag Filtering Enhancements

(ert-deftest magit-dash/transient-menu-worktree-in-second-row ()
  "Worktree group is located in the second row of `magit-dash-menu'."
  (let* ((layout (get 'magit-dash-menu 'transient--layout))
         (rows (aref layout 2))
         (row1 (aref (nth 0 rows) 2))
         (row2 (aref (nth 0 rows) 2))
         (row3 (aref (nth 1 rows) 2))
         (row1-cols (if (vectorp row1) (append row1 nil) row1))
         (row2-cols (if (vectorp row2) (append row2 nil) row2))
         (row3-cols (if (vectorp row3) (append row3 nil) row3))
         (find-col (lambda (cols title)
                     (seq-find (lambda (col)
                                 (equal (plist-get (aref col 1) :description) title))
                               cols))))
    ;; Row 1 has Navigate, CI, Upstream, Agent Shell, Cache, but NOT Worktree
    (should (funcall find-col row1-cols "Navigate"))
    (should (funcall find-col row1-cols "CI"))
    (should-not (funcall find-col row1-cols "Worktree"))
    ;; Row 2 has Repository, Worktree, and Batch
    (should (funcall find-col row2-cols "Repository"))
    (should (funcall find-col row3-cols "Worktree"))))

(ert-deftest magit-dash/ci-direct-keybindings-and-menu ()
  "CI operations are directly accessible via C and c key prefixes in `magit-dash-mode-map'."
  (let ((m magit-dash-mode-map))
    ;; C prefix
    (should (eq (lookup-key m (kbd "C f")) #'magit-dash-gh-ci-fetch-at-point))
    (should (eq (lookup-key m (kbd "C o")) #'magit-dash-gh-ci-open-at-point))
    (should (eq (lookup-key m (kbd "C x")) #'magit-dash-gh-ci-fix-at-point))
    (should (eq (lookup-key m (kbd "C w")) #'magit-dash-gh-workflow-run))
    (should (eq (lookup-key m (kbd "C c")) #'magit-dash-ci-menu))
    (should (eq (lookup-key m (kbd "C ?")) #'magit-dash-ci-menu))
    ;; c prefix
    (should (eq (lookup-key m (kbd "c f")) #'magit-dash-gh-ci-fetch-at-point))
    (should (eq (lookup-key m (kbd "c x")) #'magit-dash-gh-ci-fix-at-point))
    (should (eq (lookup-key m (kbd "c w")) #'magit-dash-gh-workflow-run))
    (should (eq (lookup-key m (kbd "c i")) #'magit-dash-ci-menu))
    ;; magit-dash-ci-menu transient layout
    (let ((suffixes (test-magit-dash--all-transient-suffixes 'magit-dash-ci-menu)))
      (should (seq-find (lambda (s) (equal "f" (plist-get s :key))) suffixes))
      (should (seq-find (lambda (s) (equal "o" (plist-get s :key))) suffixes))
      (should (seq-find (lambda (s) (equal "x" (plist-get s :key))) suffixes))
      (should (seq-find (lambda (s) (equal "w" (plist-get s :key))) suffixes)))))

(ert-deftest magit-dash/tag-and-label-configuration ()
  "Registering repos supports :tag, :tags, :label, and :labels with strings or symbols."
  (let ((magit-dash-repo-list nil))
    ;; Singular symbol tag
    (magit-dash-register :name "r1" :path "/tmp/r1" :tag 'work)
    (should (equal '(work) (magit-dash-repo-tags (car magit-dash-repo-list))))
    (should (equal '(work) (magit-dash-repo-labels (car magit-dash-repo-list))))
    ;; String label and symbols in labels
    (magit-dash-register :name "r2" :path "/tmp/r2" :label "infra" :labels '(backend "api"))
    (let ((r2 (seq-find (lambda (r) (equal (magit-dash-repo-name r) "r2")) magit-dash-repo-list)))
      (should (equal '(infra backend api) (magit-dash-repo-tags r2))))))

(ert-deftest magit-dash/filter-by-tag-narrowing ()
  "Filtering by tag allows narrowing (filtering down) with multiple tags."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1" :tags '(work backend)))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2" :tags '(work frontend)))
         (r3 (magit-dash-repo--make :name "r3" :path "/tmp/r3" :tags '(personal frontend)))
         (magit-dash-repo-list (list r1 r2 r3)))
    ;; Matching single tag
    (should (magit-dash--repo-matches-tag-filter-p r1 'work))
    (should (magit-dash--repo-matches-tag-filter-p r2 'work))
    (should-not (magit-dash--repo-matches-tag-filter-p r3 'work))
    ;; Narrowed list of tags (filtering down)
    (should (magit-dash--repo-matches-tag-filter-p r1 '(work backend)))
    (should-not (magit-dash--repo-matches-tag-filter-p r2 '(work backend)))
    ;; Filter interaction
    (with-temp-buffer
      (magit-dash-mode)
      (dashux-mode -1)
      (setq-local magit-dash--tag-filter nil)
      ;; First filter down: work
      (cl-letf (((symbol-function 'magit-dash--read-tag) (lambda (&rest _) 'work))
                ((symbol-function 'magit-dash-refresh) #'ignore))
        (magit-dash-filter-by-tag)
        (should (equal magit-dash--tag-filter '(work))))
      ;; Narrow further: backend
      (cl-letf (((symbol-function 'magit-dash--read-tag) (lambda (&rest _) 'backend))
                ((symbol-function 'magit-dash-refresh) #'ignore))
        (magit-dash-filter-by-tag)
        (should (equal magit-dash--tag-filter '(work backend))))
      ;; Clear filter
      (cl-letf (((symbol-function 'magit-dash--read-tag) (lambda (&rest _) 'clear))
                ((symbol-function 'magit-dash-refresh) #'ignore))
        (magit-dash-filter-by-tag)
        (should-not magit-dash--tag-filter)))))

(ert-deftest magit-dash/repo-worktree-and-submodule-defaults ()
  "Repositories can configure hide/show for worktrees and submodules by default."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "r1" :path "/tmp/r1" :show-worktrees nil :show-submodules t)
    (magit-dash-register :name "r2" :path "/tmp/r2" :hide-worktrees t :hide-submodules t)
    (magit-dash-register :name "r3" :path "/tmp/r3" :show-worktrees t)
    (let ((r1 (seq-find (lambda (r) (equal (magit-dash-repo-name r) "r1")) magit-dash-repo-list))
          (r2 (seq-find (lambda (r) (equal (magit-dash-repo-name r) "r2")) magit-dash-repo-list))
          (r3 (seq-find (lambda (r) (equal (magit-dash-repo-name r) "r3")) magit-dash-repo-list)))
      (should (null (magit-dash-repo-show-worktrees r1)))
      (should (eq t (magit-dash-repo-show-submodules r1)))
      (should-not (magit-dash--repo-show-worktrees-p r1))
      (should (magit-dash--repo-show-submodules-p r1))

      (should (null (magit-dash-repo-show-worktrees r2)))
      (should (null (magit-dash-repo-show-submodules r2)))
      (should-not (magit-dash--repo-show-worktrees-p r2))
      (should-not (magit-dash--repo-show-submodules-p r2))

      (should (eq t (magit-dash-repo-show-worktrees r3)))
      (should (magit-dash--repo-show-worktrees-p r3)))))

(ert-deftest magit-dash/toggle-worktrees-per-repo ()
  "Toggling worktrees operates specifically on the target repository."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1" :show-worktrees t))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2" :show-worktrees t))
         (magit-dash-repo-list (list r1 r2))
         (magit-dash--repo-worktrees-visibility (make-hash-table :test #'equal)))
    (should (magit-dash--repo-show-worktrees-p r1))
    (should (magit-dash--repo-show-worktrees-p r2))
    ;; Toggle r1 off
    (cl-letf (((symbol-function 'magit-dash-refresh) #'ignore))
      (magit-dash-toggle-worktrees r1))
    (should-not (magit-dash--repo-show-worktrees-p r1))
    (should (magit-dash--repo-show-worktrees-p r2)) ; r2 remains visible!
    ;; Toggle r1 back on
    (cl-letf (((symbol-function 'magit-dash-refresh) #'ignore))
      (magit-dash-toggle-worktrees r1))
    (should (magit-dash--repo-show-worktrees-p r1))))

(ert-deftest magit-dash/toggle-worktrees-from-worktree-row ()
  "Toggling worktrees while point is on a worktree row toggles its parent repo."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1" :show-worktrees t))
         (wt (magit-dash-repo--make :name "r1@wt" :path "/tmp/r1-wt" :worktree t :parent "/tmp/r1"))
         (magit-dash-repo-list (list r1))
         (magit-dash--repo-worktrees-visibility (make-hash-table :test #'equal)))
    (cl-letf (((symbol-function 'magit-dash-refresh) #'ignore))
      (magit-dash-toggle-worktrees wt))
    (should-not (magit-dash--repo-show-worktrees-p r1))))

;;;; Unpushed / Marked Filtering and Dedicated Views

(ert-deftest magit-dash/repo-ahead-p-checks-stats-and-porcelain ()
  "magit-dash--repo-ahead-p returns non-nil when repo has unpushed commits."
  (let ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1"))
        (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2"))
        (magit-dash-gh--cache (make-hash-table :test #'equal)))
    (magit-dash-gh--cache-set "/tmp/r1" :stats (list :ahead 2 :branch "main"))
    (magit-dash-gh--cache-set "/tmp/r2" :stats (list :ahead 0 :branch "main"))
    (should (magit-dash--repo-ahead-p r1))
    (should-not (magit-dash--repo-ahead-p r2))))

(ert-deftest magit-dash/repo-dirty-p-checks-stats-and-porcelain ()
  "magit-dash--repo-dirty-p returns non-nil when repo has uncommitted changes."
  (let ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1"))
        (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2"))
        (magit-dash-gh--cache (make-hash-table :test #'equal)))
    (magit-dash-gh--cache-set "/tmp/r1" :stats (list :dirty t))
    (magit-dash-gh--cache-set "/tmp/r2" :stats (list :dirty nil))
    (should (magit-dash--repo-dirty-p r1))
    (should-not (magit-dash--repo-dirty-p r2))))

(ert-deftest magit-dash/repo-matches-predicate-filter-p ()
  "magit-dash--repo-matches-predicate-filter-p supports unpushed, dirty, :paths, and functions."
  (let ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1"))
        (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2"))
        (magit-dash-gh--cache (make-hash-table :test #'equal)))
    (magit-dash-gh--cache-set "/tmp/r1" :stats (list :ahead 1 :dirty nil :branch "main"))
    (magit-dash-gh--cache-set "/tmp/r2" :stats (list :ahead 0 :dirty t :branch "main"))
    ;; nil filter matches everything
    (should (magit-dash--repo-matches-predicate-filter-p r1 nil))
    (should (magit-dash--repo-matches-predicate-filter-p r2 nil))
    ;; 'unpushed filter
    (should (magit-dash--repo-matches-predicate-filter-p r1 'unpushed))
    (should-not (magit-dash--repo-matches-predicate-filter-p r2 'unpushed))
    ;; 'dirty filter
    (should-not (magit-dash--repo-matches-predicate-filter-p r1 'dirty))
    (should (magit-dash--repo-matches-predicate-filter-p r2 'dirty))
    ;; (:paths . ...) filter
    (should (magit-dash--repo-matches-predicate-filter-p r1 '(:paths "/tmp/r1")))
    (should-not (magit-dash--repo-matches-predicate-filter-p r2 '(:paths "/tmp/r1")))
    ;; custom predicate function
    (should (magit-dash--repo-matches-predicate-filter-p r1 (lambda (r) (equal (magit-dash-repo-name r) "r1"))))
    (should-not (magit-dash--repo-matches-predicate-filter-p r2 (lambda (r) (equal (magit-dash-repo-name r) "r1"))))))

(ert-deftest magit-dash/filter-unpushed-toggles-in-buffer ()
  "magit-dash-filter-unpushed toggles predicate filter in current buffer."
  (let ((buf (generate-new-buffer " *magit-dash-filter-test*")))
    (unwind-protect
        (with-current-buffer buf
          (magit-dash-mode)
          (dashux-mode -1)
          (cl-letf (((symbol-function 'magit-dash-refresh) #'ignore))
            ;; Turn filter on
            (magit-dash-filter-unpushed nil)
            (should (eq magit-dash--predicate-filter 'unpushed))
            ;; Turn filter off (toggle)
            (magit-dash-filter-unpushed nil)
            (should-not magit-dash--predicate-filter)))
      (kill-buffer buf))))

(ert-deftest magit-dash/view-buffer-names-embed-the-view ()
  "The default list is [all]; each named view gets its own buffer name."
  (should (equal magit-dash-buffer-name "*magit-dash-repos[all]*"))
  (should (equal (magit-dash-view-buffer-name "all") magit-dash-buffer-name))
  (should (equal (magit-dash-view-buffer-name "work") "*magit-dash-repos[work]*"))
  (should-not (equal (magit-dash-view-buffer-name "a")
                     (magit-dash-view-buffer-name "b"))))

(ert-deftest magit-dash/filter-unpushed-opens-view-buffer ()
  "magit-dash-filter-unpushed with non-nil new-buffer creates dedicated view buffer."
  (let ((view-buf nil))
    (unwind-protect
        (cl-letf (((symbol-function 'magit-dash-refresh) #'ignore)
                  ((symbol-function 'pop-to-buffer-same-window) #'ignore))
          (setq view-buf (magit-dash-filter-unpushed t))
          (should (buffer-live-p view-buf))
          (should (equal (buffer-name view-buf) "*magit-dash-repos[unpushed]*"))
          (with-current-buffer view-buf
            (should (derived-mode-p 'magit-dash-mode))
            (should (eq magit-dash--predicate-filter 'unpushed))
            (should (equal magit-dash--view-name "unpushed"))))
      (when (and view-buf (buffer-live-p view-buf))
        (kill-buffer view-buf)))))

(ert-deftest magit-dash/filter-marked-filters-or-opens-view ()
  "magit-dash-filter-marked filters marked repos or creates view buffer."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1"))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2"))
         (magit-dash-repo-list (list r1 r2))
         (magit-dash--marked-paths (list "/tmp/r1"))
         (buf (generate-new-buffer " *magit-dash-marked-test*"))
         (view-buf nil))
    (unwind-protect
        (progn
          (with-current-buffer buf
            (magit-dash-mode)
            (dashux-mode -1)
            (setq magit-dash--marked-paths (list "/tmp/r1"))
            (cl-letf (((symbol-function 'magit-dash-refresh) #'ignore))
              (magit-dash-filter-marked nil)
              (should (equal magit-dash--predicate-filter '(:paths "/tmp/r1")))))
          (cl-letf (((symbol-function 'magit-dash-refresh) #'ignore)
                    ((symbol-function 'pop-to-buffer-same-window) #'ignore))
            (setq view-buf (magit-dash-filter-marked t))
            (should (buffer-live-p view-buf))
            (should (equal (buffer-name view-buf) "*magit-dash-repos[marked]*"))
            (with-current-buffer view-buf
              (should (derived-mode-p 'magit-dash-mode))
              (should (equal magit-dash--predicate-filter '(:paths "/tmp/r1"))))))
      (when (buffer-live-p buf) (kill-buffer buf))
      (when (and view-buf (buffer-live-p view-buf)) (kill-buffer view-buf)))))

(ert-deftest magit-dash/filter-marked-errors-when-none-marked ()
  "magit-dash-filter-marked signals user-error when no repos marked."
  (let ((magit-dash--marked-paths nil))
    (should-error (magit-dash-filter-marked) :type 'user-error)))

(ert-deftest magit-dash/mark-unpushed-marks-ahead-repos ()
  "magit-dash-mark-unpushed adds ahead repos to magit-dash--marked-paths."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1"))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2"))
         (magit-dash-repo-list (list r1 r2))
         (magit-dash--marked-paths nil)
         (magit-dash-gh--cache (make-hash-table :test #'equal)))
    (magit-dash-gh--cache-set "/tmp/r1" :stats (list :ahead 1 :branch "main"))
    (magit-dash-gh--cache-set "/tmp/r2" :stats (list :ahead 0 :branch "main"))
    (cl-letf (((symbol-function 'magit-dash-refresh) #'ignore))
      (magit-dash-mark-unpushed))
    (should (equal magit-dash--marked-paths (list "/tmp/r1")))))

(ert-deftest magit-dash/clear-filter-resets-all-filters ()
  "magit-dash-clear-filter resets predicate and tag filters in current buffer."
  (let ((buf (generate-new-buffer " *magit-dash-clear-test*")))
    (unwind-protect
        (with-current-buffer buf
          (magit-dash-mode)
          (dashux-mode -1)
          (setq magit-dash--predicate-filter 'unpushed)
          (setq magit-dash--tag-filter 'work)
          (setq magit-dash--view-name "unpushed")
          (cl-letf (((symbol-function 'magit-dash-refresh) #'ignore))
            (magit-dash-clear-filter)
            (should-not magit-dash--predicate-filter)
            (should-not magit-dash--tag-filter)
            (should-not magit-dash--view-name)))
      (kill-buffer buf))))

;;;; Tagged Repository Groups

(ert-deftest magit-dash/repos-for-tag-retrieves-matching-repos ()
  "magit-dash--repos-for-tag returns repos matching tag symbol or string."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1" :tags '(work core)))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2" :tags '(personal)))
         (magit-dash-repo-list (list r1 r2)))
    (should (equal (magit-dash--repos-for-tag 'work t) (list r1)))
    (should (equal (magit-dash--repos-for-tag "work" t) (list r1)))
    (should (equal (magit-dash--repos-for-tag 'personal t) (list r2)))
    (should-not (magit-dash--repos-for-tag 'other t))))

(ert-deftest magit-dash/group-open-view-creates-tagged-view-buffer ()
  "magit-dash-group-open-view opens view buffer filtered to tag."
  (let ((view-buf nil))
    (unwind-protect
        (cl-letf (((symbol-function 'magit-dash-refresh) #'ignore)
                  ((symbol-function 'pop-to-buffer-same-window) #'ignore))
          (setq view-buf (magit-dash-group-open-view 'work))
          (should (buffer-live-p view-buf))
          (should (equal (buffer-name view-buf) "*magit-dash-repos[work]*"))
          (with-current-buffer view-buf
            (should (derived-mode-p 'magit-dash-mode))
            (should (eq magit-dash--tag-filter 'work))
            (should (equal magit-dash--view-name "work"))))
      (when (and view-buf (buffer-live-p view-buf))
        (kill-buffer view-buf)))))

(ert-deftest magit-dash/group-run-command-dispatches-across-tag ()
  "magit-dash-group-run-command runs command on every repo in tag group."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1" :tags '(infra)))
         (r2 (magit-dash-repo--make :name "r2" :path "/tmp/r2" :tags '(infra)))
         (r3 (magit-dash-repo--make :name "r3" :path "/tmp/r3" :tags '(other)))
         (magit-dash-repo-list (list r1 r2 r3))
         (executed-repos nil))
    (cl-letf (((symbol-function 'magit-dash--execute-command-on-repo)
               (lambda (repo cmd bg)
                 (push (cons (magit-dash-repo-name repo) cmd) executed-repos))))
      (magit-dash-group-run-command 'infra "make test" nil)
      (should (= 2 (length executed-repos)))
      (should (member '("r1" . "make test") executed-repos))
      (should (member '("r2" . "make test") executed-repos)))))

(ert-deftest magit-dash/group-operations-dispatch-batch ()
  "magit-dash-group-* batch operations dispatch on tag group repos."
  (let* ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1" :tags '(sync-grp) :auto-fetch t))
         (magit-dash-repo-list (list r1))
         (batch-dispatches nil))
    (cl-letf (((symbol-function 'magit-dash--batch-run)
               (lambda (repos op-fn label &optional on-all-done)
                 (push (list repos label) batch-dispatches))))
      (magit-dash-group-auto-sync 'sync-grp)
      (magit-dash-group-fetch 'sync-grp)
      (magit-dash-group-pull 'sync-grp)
      (magit-dash-group-stage-all 'sync-grp)
      (should (= 4 (length batch-dispatches)))
      (should-error (magit-dash-group-fetch 'nonexistent) :type 'user-error))))

(ert-deftest magit-dash/group-menu-is-defined ()
  "magit-dash-group-menu is a defined command/transient prefix."
  (should (commandp 'magit-dash-group-menu)))

;;;; Template Commit Message for Autosync & Novel Repos

(ert-deftest magit-dash/repo-novel-p-detects-unborn-branch ()
  "magit-dash--repo-novel-p returns non-nil only when repo has no HEAD hash."
  (let ((r1 (magit-dash-repo--make :name "r1" :path "/tmp/r1")))
    (cl-letf (((symbol-function 'magit-dash--head-hash) (lambda (_) nil)))
      (should (magit-dash--repo-novel-p r1)))
    (cl-letf (((symbol-function 'magit-dash--head-hash) (lambda (_) "1234abc")))
      (should-not (magit-dash--repo-novel-p r1)))))

(ert-deftest magit-dash/format-commit-message-format-spec ()
  "magit-dash--format-commit-message expands %r, %h, %b, %s."
  (let ((repo (magit-dash-repo--make :name "myrepo" :path "/tmp/myrepo" :branch "main"))
        (magit-dash-sync-trigger 'timer))
    (cl-letf (((symbol-function 'sprite-system-name) (lambda () "testhost.local")))
      (let ((msg (magit-dash--format-commit-message
                  "[%h] %r branch=%b: %s" repo)))
        (should (equal msg "[testhost.local] myrepo branch=main: timer"))))))

(ert-deftest magit-dash/format-commit-message-legacy-fallback ()
  "magit-dash--format-commit-message safely handles legacy positional %s."
  (let ((repo (magit-dash-repo--make :name "myrepo" :path "/tmp/myrepo")))
    (let ((msg (magit-dash--format-commit-message "autosync: %s" repo)))
      (should (equal msg "autosync: myrepo")))))

(ert-deftest magit-dash/commit-message-for-repo-novel-and-standard ()
  "magit-dash--commit-message-for-repo selects appropriate default templates."
  (let ((repo (magit-dash-repo--make :name "test-repo" :path "/tmp/test-repo" :auto-commit t))
        (magit-dash-auto-commit-novel-message-template "init novel %r: %s")
        (magit-dash-auto-commit-message-template "sync standard %r: %s")
        (magit-dash-sync-trigger 'timer))
    ;; Novel repo
    (cl-letf (((symbol-function 'magit-dash--repo-novel-p) (lambda (_) t)))
      (should (equal (magit-dash--commit-message-for-repo repo)
                     "init novel test-repo: timer")))
    ;; Existing repo
    (cl-letf (((symbol-function 'magit-dash--repo-novel-p) (lambda (_) nil)))
      (should (equal (magit-dash--commit-message-for-repo repo)
                     "sync standard test-repo: timer")))))

(ert-deftest magit-dash/commit-message-for-repo-custom-templates ()
  "magit-dash--commit-message-for-repo respects repo custom template strings and functions."
  (let ((r-str (magit-dash-repo--make :name "r1" :path "/tmp/r1"
                                     :auto-commit "custom chore(%r): %s"))
        (r-fn (magit-dash-repo--make :name "r2" :path "/tmp/r2"
                                    :auto-commit (lambda (r) (format "dynamic %s" (magit-dash-repo-name r)))))
        (magit-dash-sync-trigger 'manual))
    (should (equal (magit-dash--commit-message-for-repo r-str)
                   "custom chore(r1): manual"))
    (should (equal (magit-dash--commit-message-for-repo r-fn)
                   "dynamic r2"))))

(ert-deftest magit-dash/register-accepts-auto-commit-template ()
  "magit-dash-register accepts and stores :auto-commit-template."
  (let ((magit-dash-repo-alist nil)
        (magit-dash-repo-list nil))
    (magit-dash-register :name "templated-repo"
                         :path "/tmp/templated-repo"
                         :auto-commit-template "ci(%r): autosync %s")
    (let ((repo (seq-find (lambda (r) (equal (magit-dash-repo-name r) "templated-repo"))
                          magit-dash-repo-list)))
      (should repo)
      (should (equal (magit-dash-repo-auto-commit repo) "ci(%r): autosync %s")))))

;;;; Batch registration and freshness column

(ert-deftest magit-dash/register-batch-shorthand-specs-and-names ()
  "register-batch accepts paths, pairs, triples and plists, and returns the names."
  (let ((magit-dash-repo-list nil))
    (should (equal '("a" "b" "c" "d")
                   (magit-dash-register-batch
                    :defaults '(:auto-fetch t :auto-push t)
                    :repos '("/tmp/a" ("b" "/tmp/bb") ("c" "/tmp/cc" "org/c")
                             (:name "d" :path "/tmp/dd" :auto-push nil)))))
    (should (= 4 (length magit-dash-repo-list)))
    (let ((c (seq-find (lambda (r) (equal "c" (magit-dash-repo-name r))) magit-dash-repo-list))
          (d (seq-find (lambda (r) (equal "d" (magit-dash-repo-name r))) magit-dash-repo-list)))
      (should (string-suffix-p "org/c" (magit-dash-repo-repo c)))
      (should (magit-dash-repo-auto-fetch c))
      (should (magit-dash-repo-auto-push c))
      (should-not (magit-dash-repo-auto-push d)))))

(ert-deftest magit-dash/register-batch-validates-before-registering ()
  "An invalid spec or a missing path registers nothing."
  (let ((magit-dash-repo-list nil))
    (should-error (magit-dash-register-batch :repos '("/tmp/a" 42)) :type 'user-error)
    (should-error (magit-dash-register-batch :repos '("/tmp/a" (:name "nopath")))
                  :type 'user-error)
    (should-not magit-dash-repo-list)))

(ert-deftest magit-dash/register-batch-returns-only-registered-names ()
  "Skipped (already registered or ignored) entries are not in the returned names."
  (let ((magit-dash-repo-list nil))
    (magit-dash-register :name "a" :path "/tmp/a")
    (should (equal '("b")
                   (magit-dash-register-batch
                    :repos '("/tmp/a" ("b" "/tmp/b") (:name "c" :path "/tmp/c" :ignore t)))))))

(ert-deftest magit-dash/normalize-registration-spec-forms ()
  "Each shorthand form normalizes to a register plist; junk signals."
  (should (equal '(:name "x" :path "/p/x/") (magit-dash--normalize-registration-spec "/p/x/")))
  (should (equal '(:name "n" :path "/p") (magit-dash--normalize-registration-spec '("n" "/p"))))
  (should (equal '(:name "n" :path "/p" :repo "o/n")
                 (magit-dash--normalize-registration-spec '("n" "/p" "o/n"))))
  (should (equal '(:name "n" :sort-hint 1)
                 (magit-dash--normalize-registration-spec '(:name "n" :sort-hint 1))))
  (should-error (magit-dash--normalize-registration-spec 42) :type 'user-error))

(ert-deftest magit-dash/freshness-column-registered-alongside-why ()
  "The freshness column is defined, off by default, and does not displace `why'."
  (should (memq 'freshness magit-dash--all-columns))
  (should (memq 'why magit-dash--all-columns))
  (should (assq 'freshness magit-dash--column-defs))
  (should (assq 'why magit-dash--column-defs))
  (should (null (cdr (assq 'freshness (default-value 'magit-dash-columns))))))

(ert-deftest magit-dash/format-freshness ()
  (should (equal "5m ⇒ 2h"
                 (magit-dash--format-freshness '(:fetch-age 300 :updated-age 7200))))
  (should (equal "┄ ⇒ ┄" (magit-dash--format-freshness nil))))

(ert-deftest magit-dash/refresh-stale-faces-dims-aged-rows ()
  "Re-evaluating stale faces dims rows that aged past the threshold."
  (let* ((repo (magit-dash-repo--make :name "r" :path "/tmp/stale-refresh-r"))
         (stats (list :branch "main" :fetched-at (float-time))))
    (cl-letf (((symbol-function 'magit-dash--get-stats-fast) (lambda (_r) stats))
              ((symbol-function 'magit-dash--active-columns) (lambda () '(name branch))))
      (with-temp-buffer
        (magit-dash-mode)
        (setq tabulated-list-entries (list (magit-dash--build-entry repo)))
        (magit-dash--print)
        (should (= 0 (magit-dash-test--face-count
                      (aref (cadr (car tabulated-list-entries)) 0) 'magit-dash-stale)))
        (setq stats (list :branch "main"
                          :fetched-at (- (float-time) (magit-dash-pr-cache-stale-seconds) 60)))
        (magit-dash--refresh-stale-faces (current-buffer))
        (should (= 1 (magit-dash-test--face-count
                      (aref (cadr (car tabulated-list-entries)) 0) 'magit-dash-stale)))))
    ;; A row whose first string cell is "" still detects dimming on later cells.
    (should (magit-dash--entry-dimmed-p
             (list repo (vector "" (propertize "main" 'face 'magit-dash-stale)))))
    (should-not (magit-dash--entry-dimmed-p
                 (list repo (vector "" "main"))))))

;;;; Worktree tooltips (branch + path)

(ert-deftest magit-dash/worktree-tooltip-prefers-stats-and-falls-back ()
  "worktree-tooltip formats branch and abbreviated path, preferring stats."
  (let* ((magit-dash-gh--cache (make-hash-table :test #'equal))
         (wt-path (expand-file-name "~/wt-tooltip-test"))
         (abbr (abbreviate-file-name wt-path))
         (repo (magit-dash-repo--make :name "r@feat" :path wt-path
                                      :worktree t :branch "struct-branch"))
         (no-branch-repo (magit-dash-repo--make :name "r" :path wt-path
                                                :worktree t :branch nil)))
    ;; Uses stats :branch when provided and non-empty
    (let ((tip (magit-dash--worktree-tooltip repo '(:branch "live-branch"))))
      (should (string-match-p "live-branch" tip))
      (should (string-match-p (regexp-quote abbr) tip)))
    ;; Falls back to cached stats when STATS arg is omitted
    (magit-dash-gh--cache-set wt-path :stats '(:branch "cached-branch"))
    (let ((tip (magit-dash--worktree-tooltip repo)))
      (should (string-match-p "cached-branch" tip))
      (should (string-match-p (regexp-quote abbr) tip)))
    ;; Falls back to struct :branch when stats :branch is empty or placeholder
    (clrhash magit-dash-gh--cache)
    (dolist (stats '(nil (:branch "") (:branch "…") (:branch "?")))
      (let ((tip (magit-dash--worktree-tooltip repo stats)))
        (should (string-match-p "struct-branch" tip))
        (should (string-match-p (regexp-quote abbr) tip))))
    ;; Handles missing/empty branch gracefully
    (let ((tip (magit-dash--worktree-tooltip no-branch-repo '(:branch ""))))
      (should (equal abbr tip)))))

(ert-deftest magit-dash/build-entry-applies-worktree-tooltip-to-cells ()
  "Worktree entries carry branch+path help-echo on name, branch, and WT."
  (let ((magit-dash-columns
         '((name . t) (branch . t) (fetched . nil) (ci . nil) (status . nil)
           (worktree . t) (sync . nil) (cached . nil)))
        (magit-dash-gh--cache (make-hash-table :test #'equal))
        (wt-path (expand-file-name "~/wt-cells-test")))
    (cl-letf (((symbol-function 'magit-dash--get-stats-fast)
               (lambda (_) (list :branch "feat/cool" :ahead 0 :behind 0 :dirty nil
                                 :fetch-age nil :head-hash "abc" :recent-log ""
                                 :remote-origin nil :uncommitted-files nil))))
      (let* ((wt-repo (magit-dash-repo--make :name "r@feat/cool" :path wt-path
                                             :worktree t :branch "old"))
             (wt-entry (magit-dash--build-entry wt-repo))
             (cells (cadr wt-entry))
             (abbr (abbreviate-file-name wt-path)))
        (dolist (idx '(0 1 2))
          (let ((tip (get-text-property 0 'help-echo (aref cells idx))))
            (should (stringp tip))
            (should (string-match-p "feat/cool" tip))
            (should (string-match-p (regexp-quote abbr) tip)))))
      ;; Non-worktree repos do not get worktree tooltips
      (let* ((plain (magit-dash-repo--make :name "main" :path "/tmp/plain"))
             (plain-cells (cadr (magit-dash--build-entry plain))))
        (dolist (idx '(0 1 2))
          (should-not (get-text-property 0 'help-echo (aref plain-cells idx))))))))

(ert-deftest magit-dash/print-entry-strips-help-echo-faces ()
  "Printed table rows strip face properties from `help-echo' tooltips."
  (let* ((repo (magit-dash-repo--make :name "main" :path "/tmp/plain-tooltip"))
         (magit-dash-repo-list (list repo))
         (magit-dash-columns
          '((name . t) (branch . t) (fetched . nil) (ci . nil) (status . nil)
            (worktree . nil) (sync . nil) (cached . nil)))
         (magit-dash-gh--cache (make-hash-table :test #'equal)))
    (cl-letf (((symbol-function 'magit-dash--get-stats-fast)
               (lambda (_) (list :branch "main" :ahead 0 :behind 0 :dirty nil
                                 :fetched-at 1.0))))
      (with-temp-buffer
        (magit-dash-mode)
        (setq tabulated-list-entries (list (magit-dash--build-entry repo)))
        (tabulated-list-print t)
        (goto-char (point-min))
        ;; Buffer text preserves its own face properties.
        (should (memq 'magit-dash-repo-name-face
                      (ensure-list (get-text-property (point) 'face))))
        ;; Every `help-echo' tooltip string is free of embedded faces.
        (let ((pos (point-min))
              (seen nil))
          (while (< pos (point-max))
            (let ((he (get-text-property pos 'help-echo)))
              (when (stringp he)
                (push he seen)
                (should-not (text-property-not-all 0 (length he) 'face nil he))
                (should-not (text-property-not-all 0 (length he) 'font-lock-face nil he))))
            (setq pos (next-single-property-change pos 'help-echo nil (point-max))))
          (should (seq-some (lambda (s) (string= s "Name: main")) seen))
          (should (seq-some (lambda (s) (string= s "Branch: main")) seen)))))))

;;;; Opening existing vs default dashboard

(ert-deftest magit-dash/open-switches-to-first-open-dashboard ()
  "magit-dash-open switches to an existing view without creating [all]."
  (let* ((magit-dash-buffer-name "*magit-dash-repos[all-test]*")
         (foo-name (magit-dash-view-buffer-name "foo-open-test"))
         (foo-buf (get-buffer-create foo-name))
         (same-calls nil)
         (pop-calls nil)
         (refreshed nil))
    (unwind-protect
        (progn
          (with-current-buffer foo-buf
            (magit-dash-mode)
            (setf (dashux-state-name dashux--current) "foo-open-test")
            (setq dashux--base (dashux-copy-state dashux--current))
            (dashux--sync-buffer-name))
          (cl-letf (((symbol-function 'magit-dash-refresh)
                     (lambda (&rest _) (setq refreshed t)))
                    ((symbol-function 'pop-to-buffer-same-window)
                     (lambda (b &rest _) (push b same-calls)))
                    ((symbol-function 'pop-to-buffer)
                     (lambda (b &rest _) (push b pop-calls))))
            (let ((current-prefix-arg nil))
              (magit-dash-open))
            (should (equal same-calls (list foo-buf)))
            (should-not pop-calls)
            (should-not refreshed)
            (should-not (get-buffer magit-dash-buffer-name))))
      (when (buffer-live-p foo-buf) (kill-buffer foo-buf))
      (when-let* ((all-buf (get-buffer magit-dash-buffer-name)))
        (kill-buffer all-buf)))))

(ert-deftest magit-dash/open-creates-all-when-none-open ()
  "magit-dash-open creates and refreshes [all] when no dashboard is open."
  (require 'magit-dash-actionable)
  (let* ((magit-dash-buffer-name "*magit-dash-repos[all-create-test]*")
         (existing-dash (seq-filter
                         (lambda (b)
                           (and (not (string-prefix-p " " (buffer-name b)))
                                (eq (buffer-local-value 'major-mode b) 'magit-dash-mode)))
                         (buffer-list)))
         (actions-buf (get-buffer-create "*magit-dash-actions-open-test*"))
         (foo-buf (get-buffer-create (magit-dash-view-buffer-name "mru-test")))
         (same-calls nil)
         (pop-calls nil)
         (refreshed nil))
    (unwind-protect
        (progn
          ;; Ensure an actionable-mode buffer does not block opening the full dashboard
          (with-current-buffer actions-buf
            (magit-dash-actionable-mode))
          (with-current-buffer foo-buf
            (magit-dash-mode))
          ;; With both open, magit-dash-mode is preferred over actionable-mode
          (cl-letf (((symbol-function 'buffer-list)
                     (lambda (&rest _) (list actions-buf foo-buf))))
            (should (eq foo-buf (magit-dash--first-open-dashboard))))
          ;; With only actionable-mode open, magit-dash-open creates [all]
          (cl-letf (((symbol-function 'buffer-list)
                     (lambda (&rest _)
                       (seq-difference (list actions-buf (current-buffer)) existing-dash)))
                    ((symbol-function 'magit-dash-refresh)
                     (lambda (&rest _) (setq refreshed t)))
                    ((symbol-function 'pop-to-buffer-same-window)
                     (lambda (b &rest _) (push b same-calls)))
                    ((symbol-function 'pop-to-buffer)
                     (lambda (b &rest _) (push b pop-calls))))
            (let ((current-prefix-arg nil))
              (magit-dash-open))
            (let ((all-buf (get-buffer magit-dash-buffer-name)))
              (should (buffer-live-p all-buf))
              (should refreshed)
              (should (equal same-calls (list all-buf)))
              (should-not pop-calls))))
      (when (buffer-live-p actions-buf) (kill-buffer actions-buf))
      (when (buffer-live-p foo-buf) (kill-buffer foo-buf))
      (when-let* ((all-buf (get-buffer magit-dash-buffer-name)))
        (kill-buffer all-buf)))))

(ert-deftest magit-dash/open-prefix-arg-pops-other-window-only ()
  "Prefix arg and magit-dash-open-other-window call pop-to-buffer only."
  (should (commandp 'magit-dash-open-other-window))
  (let* ((magit-dash-buffer-name "*magit-dash-repos[all-prefix-test]*")
         (foo-buf (get-buffer-create (magit-dash-view-buffer-name "prefix-test")))
         (same-calls nil)
         (pop-calls nil))
    (unwind-protect
        (progn
          (with-current-buffer foo-buf
            (magit-dash-mode))
          (cl-letf (((symbol-function 'magit-dash-refresh) #'ignore)
                    ((symbol-function 'pop-to-buffer-same-window)
                     (lambda (b &rest _) (push b same-calls)))
                    ((symbol-function 'pop-to-buffer)
                     (lambda (b &rest _) (push b pop-calls))))
            ;; Prefix arg on existing dashboard
            (let ((current-prefix-arg '(4)))
              (magit-dash-open))
            (should (equal pop-calls (list foo-buf)))
            (should-not same-calls)
            ;; magit-dash-open-other-window when no dashboard is open
            (kill-buffer foo-buf)
            (setq pop-calls nil same-calls nil)
            (cl-letf (((symbol-function 'magit-dash--first-open-dashboard) #'ignore))
              (magit-dash-open-other-window))
            (let ((all-buf (get-buffer magit-dash-buffer-name)))
              (should (buffer-live-p all-buf))
              (should (equal pop-calls (list all-buf)))
              (should-not same-calls))))
      (when (buffer-live-p foo-buf) (kill-buffer foo-buf))
      (when-let* ((all-buf (get-buffer magit-dash-buffer-name)))
        (kill-buffer all-buf)))))

;;;; Toggle Branch column between branch name and worktree name

(ert-deftest magit-dash/branch-column-shows-worktree-name-when-toggled ()
  "When enabled, Branch column displays worktree name for worktrees only."
  (let ((magit-dash-columns
         '((name . t) (branch . t) (fetched . nil) (ci . nil) (status . nil)
           (worktree . t) (sync . nil) (cached . nil)))
        (magit-dash-gh--cache (make-hash-table :test #'equal))
        (magit-dash-render-branch-name-as-basename nil)
        (wt-pr (magit-dash-repo--make :name "r@feat/x"
                                      :path "/tmp/r/.wt/pr-42"
                                      :worktree t :branch "feat/x"))
        (wt-cr (magit-dash-repo--make :name "r@other"
                                      :path "/tmp/r/.wt/cr/7/"
                                      :worktree t :branch "other"))
        (wt-sib (magit-dash-repo--make :name "r@sib"
                                       :path "/tmp/r--sib-wt"
                                       :worktree t :branch "sib"))
        (plain (magit-dash-repo--make :name "r" :path "/tmp/r" :branch "main")))
    (cl-letf (((symbol-function 'magit-dash--get-stats-fast)
               (lambda (r)
                 (list :branch (magit-dash-repo-branch r)
                       :ahead 0 :behind 0 :dirty nil :fetch-age nil
                       :head-hash "abc" :recent-log "" :remote-origin nil
                       :uncommitted-files nil))))
      ;; Off by default: shows branch names
      (let ((magit-dash-branch-show-worktree-name nil))
        (should (equal "feat/x" (substring-no-properties
                                 (aref (cadr (magit-dash--build-entry wt-pr)) 1))))
        (should (equal "main" (substring-no-properties
                               (aref (cadr (magit-dash--build-entry plain)) 1)))))
      ;; On: worktrees show worktree name, non-worktree shows branch, tooltip stays intact
      (let ((magit-dash-branch-show-worktree-name t))
        (let* ((entry (magit-dash--build-entry wt-pr))
               (branch-cell (aref (cadr entry) 1))
               (tip (get-text-property 0 'help-echo branch-cell)))
          (should (equal "pr-42" (substring-no-properties branch-cell)))
          (should (string-match-p "feat/x" tip))
          (should (string-match-p "/tmp/r/\\.wt/pr-42" tip)))
        (should (equal "cr/7" (substring-no-properties
                               (aref (cadr (magit-dash--build-entry wt-cr)) 1))))
        (should (equal "r--sib-wt" (substring-no-properties
                                    (aref (cadr (magit-dash--build-entry wt-sib)) 1))))
        (should (equal "main" (substring-no-properties
                               (aref (cadr (magit-dash--build-entry plain)) 1))))))))

(ert-deftest magit-dash/build-format-aligns-branch-width-with-worktree-name ()
  "magit-dash--build-format sizes the Branch column using the active formatter."
  (let* ((magit-dash-columns '((name . t) (branch . t)))
         (magit-dash-gh--cache (make-hash-table :test #'equal))
         (wt (magit-dash-repo--make :name "r@a"
                                    :path "/tmp/r/.wt/very-long-worktree-name"
                                    :worktree t :branch "a")))
    (cl-letf (((symbol-function 'window-width) (lambda (&rest _) 200)))
      (let ((magit-dash-branch-show-worktree-name nil))
        (let* ((fmt (magit-dash--build-format (list wt)))
               (branch-col (aref fmt 1)))
          (should (= 8 (cadr branch-col)))))
      (let ((magit-dash-branch-show-worktree-name t))
        (let* ((fmt (magit-dash--build-format (list wt)))
               (branch-col (aref fmt 1)))
          (should (= (1+ (length "very-long-worktree-name"))
                     (cadr branch-col))))))))

(ert-deftest magit-dash/toggle-branch-worktree-name-command-and-bindings ()
  "magit-dash-toggle-branch-worktree-name toggles, refreshes, and is bound."
  (let ((magit-dash-branch-show-worktree-name nil)
        (refreshes 0))
    (cl-letf (((symbol-function 'magit-dash-refresh)
               (lambda (&rest _) (setq refreshes (1+ refreshes))))
              ((symbol-function 'message) #'ignore))
      (magit-dash-toggle-branch-worktree-name)
      (should magit-dash-branch-show-worktree-name)
      (should (= refreshes 1))
      (magit-dash-toggle-branch-worktree-name)
      (should-not magit-dash-branch-show-worktree-name)
      (should (= refreshes 2))))
  (should (eq (lookup-key magit-dash-mode-map (kbd "t b"))
              #'magit-dash-toggle-branch-worktree-name))
  (let* ((suffixes (test-magit-dash--all-transient-suffixes 'magit-dash-menu))
         (nw (seq-find (lambda (s) (equal "nw" (plist-get s :key))) suffixes)))
    (should nw)
    (should (eq (plist-get nw :command) 'magit-dash-toggle-branch-worktree-name))))

(ert-deftest magit-dash/group-grep-and-lint-delegate-targets ()
  "Group grep and lint pass normalized tag repo lists to grepx and builder."
  (let ((repo (magit-dash-repo--make :name "alpha" :path "/tmp/src/alpha"))
        (grep-call nil)
        (lint-call nil))
    (cl-letf (((symbol-function 'magit-dash--repos-for-tag)
               (lambda (tag all-reg)
                 (should (eq tag 'emacs))
                 (should all-reg)
                 (list repo)))
              ((symbol-function 'grepx-multi)
               (lambda (pattern targets &rest _args)
                 (setq grep-call (list pattern targets))))
              ((symbol-function 'builder-elisp-lint-sweep-dashboard)
               (lambda (targets &optional rules)
                 (setq lint-call (list targets rules)))))
      (magit-dash-group-grep 'emacs "gethash")
      (should (equal (car grep-call) "gethash"))
      (should (equal (cadr grep-call)
                     '((:name "alpha" :path "/tmp/src/alpha"))))
      (magit-dash-group-lint 'emacs '(style-gethash))
      (should (equal (car lint-call)
                     '((:name "alpha" :path "/tmp/src/alpha"))))
      (should (equal (cadr lint-call) '(style-gethash))))))
