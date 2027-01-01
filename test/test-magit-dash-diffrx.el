;;; test-magit-dash-diffrx.el --- ERT tests for magit-dash-diffrx -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Tests for `magit-dash-diffrx' and state-dir/versioned review files:
;; transient menus, routes out, write-protected raw JSON, state-dir storage,
;; independent/comment-free reviews, alternating comment faces, and GFM
;; comment composition mode.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'transient)
(let* ((test-dir (file-name-directory (or load-file-name buffer-file-name)))
       (root (file-name-directory (directory-file-name test-dir))))
  (add-to-list 'load-path root)
  (add-to-list 'load-path test-dir))
(require 'magit-dash-review)
(require 'magit-dash-review-hitl)
(require 'magit-dash-diffrx)

(defun magit-dash-diffrx-test/git (dir &rest args)
  "Run git ARGS in DIR and return trimmed output."
  (with-temp-buffer
    (let ((exit (apply #'call-process "git" nil t nil "-C" (expand-file-name dir)
                       "-c" "user.name=t" "-c" "user.email=t@t"
                       "-c" "commit.gpgsign=false" args)))
      (unless (zerop exit)
        (error "git %S failed in %s: %s" args dir (buffer-string)))
      (string-trim (buffer-string)))))

(defun magit-dash-diffrx-test/make-repo ()
  "Create a throwaway git repository on main with one commit."
  (let ((dir (file-name-as-directory (make-temp-file "mdtest-repo-" t))))
    (magit-dash-diffrx-test/git dir "init" "-q" "-b" "main")
    (with-temp-file (expand-file-name "a.txt" dir) (insert "a\n"))
    (magit-dash-diffrx-test/git dir "add" ".")
    (magit-dash-diffrx-test/git dir "commit" "-q" "-m" "init")
    dir))

(defmacro magit-dash-diffrx-test/with-temp-dir (&rest body)
  "Run BODY with `default-directory' in a fresh temporary directory."
  (declare (indent 0))
  `(let* ((dir (file-name-as-directory (make-temp-file "md-diffrx-test-" t)))
          (magic-mode-alist magic-mode-alist))
     (unwind-protect
         (let ((default-directory dir))
           ,@body)
       (delete-directory dir t))))

(defun magit-dash-diffrx-test/transient-keys (prefix)
  "Collect all key strings defined in transient PREFIX layout."
  (let ((layout (get prefix 'transient--layout))
        (keys nil))
    (cl-labels ((walk (node)
                  (cond
                   ((vectorp node)
                    (seq-do #'walk (append node nil)))
                   ((and (consp node) (eq (car node) 'transient-suffix))
                    (when-let* ((k (plist-get (cdr node) :key)))
                      (push k keys)))
                   ((listp node)
                    (seq-do #'walk node)))))
      (walk layout))
    (nreverse keys)))

;;; Experience 1: Transient Menus

(ert-deftest magit-dash-diffrx-test/transient-keys-unique ()
  "Every key in each diffrx transient prefix is unique and lowercase."
  (dolist (prefix '(magit-dash-diffrx-overview-menu
                    magit-dash-diffrx-file-menu
                    magit-dash-diffrx-raw-menu))
    (let ((keys (magit-dash-diffrx-test/transient-keys prefix)))
      (should (> (length keys) 3))
      (should (= (length keys) (length (seq-uniq keys #'equal))))
      (seq-do (lambda (k)
                (unless (equal k "RET")
                  (let ((case-fold-search nil))
                    (should-not (string-match-p "[A-Z]" k)))))
              keys))))

(ert-deftest magit-dash-diffrx-test/mode-binds-and-restores-keys ()
  "Enabling and disabling `magit-dash-diffrx-mode' binds and restores keys."
  (skip-unless (locate-library "diff-review"))
  (require 'diff-review)
  (magit-dash-diffrx-mode -1)
  (let ((orig-overview-q (keymap-lookup diff-review-mode-map "?"))
        (orig-overview-om (keymap-lookup diff-review-mode-map "o m"))
        (orig-file-q (keymap-lookup diff-review-file-command-map "?"))
        (orig-file-b (keymap-lookup diff-review-file-command-map "b"))
        (orig-file-gm (keymap-lookup diff-review-file-command-map "g m")))
    (unwind-protect
        (progn
          (magit-dash-diffrx-mode 1)
          (should (eq (keymap-lookup diff-review-mode-map "?")
                      #'magit-dash-diffrx-overview-menu))
          (should (eq (keymap-lookup diff-review-mode-map "b")
                      #'magit-dash-review-open-backend))
          (should (eq (keymap-lookup diff-review-mode-map "o m")
                      #'magit-dash-diffrx-open-magit))
          (should (eq (keymap-lookup diff-review-mode-map "r n")
                      #'magit-dash-diffrx-new-review))
          (should (eq (keymap-lookup diff-review-file-command-map "?")
                      #'magit-dash-diffrx-file-menu))
          (should (eq (keymap-lookup diff-review-file-command-map "b")
                      #'magit-dash-review-open-backend))
          (should (eq (keymap-lookup diff-review-file-command-map "g m")
                      #'magit-dash-diffrx-open-magit))
          (magit-dash-diffrx-mode -1)
          (should (equal (keymap-lookup diff-review-mode-map "?") orig-overview-q))
          (should (equal (keymap-lookup diff-review-mode-map "o m") orig-overview-om))
          (should (equal (keymap-lookup diff-review-file-command-map "?") orig-file-q))
          (should (equal (keymap-lookup diff-review-file-command-map "b") orig-file-b))
          (should (equal (keymap-lookup diff-review-file-command-map "g m") orig-file-gm)))
      (magit-dash-diffrx-mode -1))))

;;; Experience 2: Routes Out & Protected Raw JSON

(ert-deftest magit-dash-diffrx-test/raw-mode-is-read-only-and-has-exit ()
  "Raw JSON buffers are write-protected and advertise safe routes out."
  (skip-unless (locate-library "diff-review"))
  (require 'diff-review)
  (unwind-protect
      (progn
        (magit-dash-diffrx-mode 1)
        (with-temp-buffer
          (insert "{\"format\": \"diff-review/1\"}\n")
          (setq buffer-read-only nil)
          (setq header-line-format nil)
          (diff-review-raw-mode 1)
          (should buffer-read-only)
          (should (stringp header-line-format))
          (should (string-match-p "back to review" header-line-format))
          (should (string-match-p "code-review" header-line-format))
          (diff-review-raw-mode -1)
          (should-not buffer-read-only)
          (should-not header-line-format)))
    (magit-dash-diffrx-mode -1)))

(ert-deftest magit-dash-diffrx-test/open-backend-from-raw-and-branch ()
  "`magit-dash-review-open-backend' works from raw JSON and branch reviews."
  (magit-dash-diffrx-test/with-temp-dir
    (let ((file (expand-file-name "review/branch.json" default-directory))
          (started-url nil))
      (make-directory (file-name-directory file) t)
      (with-temp-file file
        (insert "{\"format\": \"diff-review/1\", \"root\": \""
                default-directory
                "\", \"base\": \"main\", \"head\": \"feat-x\", \"viewed\": {}, \"comments\": []}\n"))
      (with-temp-buffer
        (setq buffer-file-name file)
        (setq-local diff-review-raw-mode t)
        (cl-letf (((symbol-function 'code-review-start)
                   (lambda (u) (setq started-url u)))
                  ((symbol-function 'magit-dash-gh--call-process)
                   (lambda (_args _dir)
                     (cons 0 "{\"url\":\"https://github.com/o/r/pull/99\"}"))))
          (magit-dash-review-open-backend)
          (should (equal started-url "https://github.com/o/r/pull/99")))))))

;;; Experience 3: State Directory, Naming, Versioning, Independent & Clean Reviews

(ert-deftest magit-dash-diffrx-test/state-directory-storage-and-trust ()
  "Setting `magit-dash-review-directory' keeps review JSON outside `.git/'."
  (magit-dash-diffrx-test/with-temp-dir
    (let* ((repo-a (magit-dash-diffrx-test/make-repo))
           (repo-b (magit-dash-diffrx-test/make-repo))
           (state-dir (expand-file-name "state/diff-review/" default-directory))
           (magit-dash-review-directory state-dir))
      (unwind-protect
          (let ((file-a (magit-dash-review-file repo-a 10 "o/a"))
                (file-b (magit-dash-review-file repo-b 10 "o/b")))
            (should (magit-dash-review--path-under-p file-a state-dir))
            (should (magit-dash-review--path-under-p file-b state-dir))
            (should-not (magit-dash-review--path-under-p file-a (expand-file-name ".git" repo-a)))
            (should-not (equal file-a file-b))
            (should (equal (magit-dash-review--trusted-worktree file-a repo-a repo-a)
                           repo-a))
            (should-not (equal (magit-dash-review--trusted-worktree file-a repo-b repo-a)
                               repo-b))
            ;; HITL sanitization accepts state-dir files and rejects traversal.
            (let ((clean (magit-dash-review-hitl-sanitize-target
                          (list :review-file file-a :path "a.txt" :line 1))))
              (should (equal (plist-get clean :review-file) (expand-file-name file-a))))
            (should-error
             (magit-dash-review-hitl-sanitize-target
              (list :review-file (concat (file-name-directory file-a) "../escape.json")
                    :path "a.txt" :line 1)))
            (should-error
             (magit-dash-review-hitl-sanitize-target
              (list :review-file (expand-file-name "../../outside.json" (file-name-directory file-a))
                    :path "a.txt" :line 1))))
        (delete-directory repo-a t)
        (delete-directory repo-b t)))))

(ert-deftest magit-dash-diffrx-test/relocate-worktree-in-state-dir ()
  "`magit-dash-review-json-relocate-worktree' updates files in state directory."
  (magit-dash-diffrx-test/with-temp-dir
    (let* ((repo (magit-dash-diffrx-test/make-repo))
           (state-dir (expand-file-name "state/diff-review/" default-directory))
           (magit-dash-review-directory state-dir))
      (unwind-protect
          (let* ((wt-old (expand-file-name ".wt/pr-5/" repo))
                 (wt-new (expand-file-name ".wt/pr-5-renamed/" repo))
                 (file (magit-dash-review-file repo 5 "o/r"))
                 (data (make-hash-table :test #'equal))
                 (md (make-hash-table :test #'equal)))
            (setf (map-elt md "worktree") wt-old)
            (setf (map-elt data "format") "diff-review/1")
            (setf (map-elt data "root") wt-old)
            (setf (map-elt data "magit_dash") md)
            (magit-dash-review-json-write-file file data :missing)
            (should (= (magit-dash-review-json-relocate-worktree repo wt-old wt-new) 1))
            (let ((reloaded (magit-dash-review-json-read-file file)))
              (should (equal (map-elt reloaded "root") wt-new))
              (should (equal (map-elt (map-elt reloaded "magit_dash") "worktree") wt-new))))
        (delete-directory repo t)))))

(ert-deftest magit-dash-diffrx-test/pr-fresh-and-no-comments ()
  "`magit-dash-review-pr' supports `:fresh' versioning and `:no-comments'."
  (magit-dash-diffrx-test/with-temp-dir
    (let* ((repo (magit-dash-diffrx-test/make-repo))
           (state-dir (expand-file-name "state/diff-review/" default-directory))
           (magit-dash-review-directory state-dir)
           (wt-dir (expand-file-name ".wt/pr-12" repo))
           (fetched-threads 0))
      (unwind-protect
          (progn
            (magit-dash-diffrx-test/git repo "worktree" "add" "-q" "-b" "feat-12" wt-dir)
            (cl-letf (((symbol-function 'diff-review-find-file) (lambda (&rest _) nil))
                      ((symbol-function 'magit-dash-review--fetch-pr-metadata)
                       (lambda (&rest _)
                         '((number . 12) (headRefName . "feat-12") (baseRefName . "main")
                           (headRefOid . "111") (baseRefOid . "000")
                           (url . "https://github.com/o/r/pull/12"))))
                      ((symbol-function 'magit-dash-pr--find-corroborated-worktree)
                       (lambda (&rest _) `((path . ,wt-dir))))
                      ((symbol-function 'magit-dash-pr-fetch-threads-graphql)
                       (lambda (&rest _)
                         (setq fetched-threads (1+ fetched-threads))
                         nil)))
              (let ((f1 (magit-dash-review-pr '(:repo "o/r" :number 12) repo))
                    (f2 (magit-dash-review-pr '(:repo "o/r" :number 12) repo
                                             '(:fresh t :no-comments t))))
                (should (= fetched-threads 1))
                (should-not (equal f1 f2))
                (should (file-exists-p f1))
                (should (file-exists-p f2))
                (let* ((d2 (magit-dash-review-json-read-file f2))
                       (md2 (map-elt d2 "magit_dash")))
                  (should (equal (length (map-elt d2 "comments")) 0))
                  (should (eq (map-elt md2 "skip_remote_comments") t))))))
        (delete-directory repo t)))))

(ert-deftest magit-dash-diffrx-test/fresh-and-new-independent-reviews ()
  "`magit-dash-diffrx-fresh-review' and `new-review' create separate files."
  (magit-dash-diffrx-test/with-temp-dir
    (let* ((repo (magit-dash-diffrx-test/make-repo))
           (state-dir (expand-file-name "state/diff-review/" default-directory))
           (magit-dash-review-directory state-dir)
           (orig (magit-dash-review-file repo 33 "o/r"))
           (data (make-hash-table :test #'equal))
           (md (make-hash-table :test #'equal))
           (c (make-hash-table :test #'equal))
           (viewed (make-hash-table :test #'equal))
           (opened nil))
      (unwind-protect
          (progn
            (setf (map-elt c "id") "old1")
            (setf (map-elt c "body") "Old comment")
            (setf (map-elt viewed "a.txt") "deadbeef")
            (setf (map-elt md "repo") "o/r")
            (setf (map-elt md "number") 33)
            (setf (map-elt data "format") "diff-review/1")
            (setf (map-elt data "root") repo)
            (setf (map-elt data "base") "main")
            (setf (map-elt data "head") "feat")
            (setf (map-elt data "viewed") viewed)
            (setf (map-elt data "comments") (vector c))
            (setf (map-elt data "magit_dash") md)
            (magit-dash-review-json-write-file orig data :missing)
            (with-temp-buffer
              (setq buffer-file-name orig)
              (setq-local diff-review-raw-mode t)
              (cl-letf (((symbol-function 'diff-review-find-file)
                         (lambda (f &rest _) (push f opened) f)))
                (let ((fresh (magit-dash-diffrx-fresh-review))
                      (custom (magit-dash-diffrx-new-review "HEAD~1" "HEAD" "diff2" nil)))
                  (should-not (equal fresh orig))
                  (should-not (equal custom orig))
                  (should-not (equal fresh custom))
                  (let ((fd (magit-dash-review-json-read-file fresh))
                        (cd (magit-dash-review-json-read-file custom)))
                    (should (equal (length (map-elt fd "comments")) 0))
                    (should (zerop (hash-table-count (map-elt fd "viewed"))))
                    (should (eq (map-elt (map-elt fd "magit_dash") "skip_remote_comments") t))
                    (should (equal (map-elt cd "base") "HEAD~1"))
                    (should (equal (map-elt cd "head") "HEAD")))))))
        (delete-directory repo t)))))

(ert-deftest magit-dash-diffrx-test/native-branch-file-redirected ()
  "Native `diff-review--branch-file' and `range-file' use `magit-dash-review-directory'."
  (skip-unless (locate-library "diff-review"))
  (require 'diff-review)
  (magit-dash-diffrx-test/with-temp-dir
    (let* ((repo (magit-dash-diffrx-test/make-repo))
           (state-dir (expand-file-name "state/diff-review/" default-directory))
           (magit-dash-review-directory state-dir))
      (unwind-protect
          (progn
            (magit-dash-diffrx-mode 1)
            (let ((bf (diff-review--branch-file repo "feat"))
                  (rf (diff-review--range-file repo "HEAD" "HEAD")))
              (should (magit-dash-review--path-under-p bf state-dir))
              (should (magit-dash-review--path-under-p rf state-dir))))
        (magit-dash-diffrx-mode -1)
        (delete-directory repo t)))))

;;; Experience 4: Alternating Comment Visual Distinction

(ert-deftest magit-dash-diffrx-test/alternating-comments-and-toggle ()
  "Consecutive comment threads alternate faces and toggle cleanly."
  (skip-unless (locate-library "diff-review"))
  (require 'diff-review)
  (should (stringp (magit-dash-diffrx--compute-shade "#ffffff" t 6)))
  (should (stringp (magit-dash-diffrx--compute-shade "#101010" nil 8)))
  (magit-dash-diffrx-test/with-temp-dir
    (let* ((repo (magit-dash-diffrx-test/make-repo))
           (review-file (expand-file-name ".git/review/worktree.json" repo)))
      (unwind-protect
          (progn
            (with-temp-file (expand-file-name "a.txt" repo)
              (insert "line1\nline2\nline3\nline4\nline5\n"))
            (magit-dash-diffrx-test/git repo "add" "a.txt")
            (magit-dash-diffrx-test/git repo "commit" "-q" "-m" "five lines")
            (with-temp-file (expand-file-name "a.txt" repo)
              (insert "line1\nline2 changed\nline3\nline4 changed\nline5\n"))
            (let ((c1 (make-hash-table :test #'equal))
                  (c2 (make-hash-table :test #'equal))
                  (data (make-hash-table :test #'equal)))
              (setf (map-elt c1 "id") "c1")
              (setf (map-elt c1 "path") "a.txt")
              (setf (map-elt c1 "lines") [2 2])
              (setf (map-elt c1 "author") "alice")
              (setf (map-elt c1 "body") "First thread")
              (setf (map-elt c2 "id") "c2")
              (setf (map-elt c2 "path") "a.txt")
              (setf (map-elt c2 "lines") [4 4])
              (setf (map-elt c2 "author") "bob")
              (setf (map-elt c2 "body") "Second thread")
              (setf (map-elt data "format") "diff-review/1")
              (setf (map-elt data "root") repo)
              (setf (map-elt data "base") "HEAD")
              (setf (map-elt data "viewed") (make-hash-table :test #'equal))
              (setf (map-elt data "comments") (vector c1 c2))
              (magit-dash-review-json-write-file review-file data :missing))
            (magit-dash-diffrx-mode 1)
            (let ((rev-buf (diff-review-find-file review-file)))
              (unwind-protect
                  (with-current-buffer rev-buf
                    (let ((fbuf (diff-review--open 0)))
                      (with-current-buffer fbuf
                        (let* ((ovs (diff-review--thread-overlays))
                               (s0 (overlay-get (nth 0 ovs) 'after-string))
                               (s1 (overlay-get (nth 1 ovs) 'after-string)))
                          (should (= (length ovs) 2))
                          (should (eq (get-text-property 1 'face s0)
                                      'magit-dash-diffrx-comment-even))
                          (should (eq (get-text-property 1 'face s1)
                                      'magit-dash-diffrx-comment-odd))
                          (magit-dash-diffrx-toggle-comments)
                          (should-not (overlay-get (car (diff-review--thread-overlays)) 'after-string))
                          (magit-dash-diffrx-toggle-comments)
                          (should (stringp (overlay-get (car (diff-review--thread-overlays)) 'after-string)))))))
                (when (buffer-live-p rev-buf)
                  (kill-buffer rev-buf)))))
        (magit-dash-diffrx-mode -1)
        (delete-directory repo t)))))

;;; Experience 5: Real Mode in Comment Buffer

(ert-deftest magit-dash-diffrx-test/comment-buffer-uses-gfm-mode ()
  "`diff-review--read-body' configures `gfm-mode' or `markdown-mode' when available."
  (skip-unless (and (locate-library "diff-review")
                    (locate-library "markdown-mode")))
  (require 'diff-review)
  (require 'markdown-mode)
  (unwind-protect
      (progn
        (magit-dash-diffrx-mode 1)
        (let ((edit-buf nil)
              (seen-mode nil)
              (seen-header nil))
          (cl-letf (((symbol-function 'pop-to-buffer)
                     (lambda (buf &rest _) (setq edit-buf buf)))
                    ((symbol-function 'recursive-edit)
                     (lambda ()
                       (with-current-buffer edit-buf
                         (setq seen-mode major-mode)
                         (setq seen-header header-line-format)
                         (goto-char (point-max))
                         (insert "Looks **good** to me.")
                         (cl-letf (((symbol-function 'quit-window)
                                    (lambda (&rest _) (kill-buffer)))
                                   ((symbol-function 'exit-recursive-edit) #'ignore))
                           (string-edit-done))))))
            (let ((body (diff-review--read-body "Comment on a.txt:1")))
              (should (memq seen-mode '(gfm-mode markdown-mode)))
              (should (stringp seen-header))
              (should (string-match-p "submit" seen-header))
              (should (equal body "Looks **good** to me."))))))
    (magit-dash-diffrx-mode -1)))

(ert-deftest magit-dash-diffrx-test/comment-buffer-writable-after-font-lock ()
  "Font-locking `gfm-mode' must not make `string-edit' prompt read-only at end."
  (skip-unless (and (locate-library "diff-review")
                    (locate-library "markdown-mode")))
  (require 'diff-review)
  (require 'markdown-mode)
  (unwind-protect
      (progn
        (magit-dash-diffrx-mode 1)
        (let ((edit-buf nil))
          (cl-letf (((symbol-function 'pop-to-buffer)
                     (lambda (buf &rest _) (setq edit-buf buf)))
                    ((symbol-function 'recursive-edit)
                     (lambda ()
                       (with-current-buffer edit-buf
                         (font-lock-mode 1)
                         (font-lock-ensure)
                         (goto-char (point-max))
                         (insert "Looks **good** to me.")
                         (font-lock-ensure)
                         (goto-char (point-max))
                         (insert "\nMore.")
                         (cl-letf (((symbol-function 'quit-window)
                                    (lambda (&rest _) (kill-buffer)))
                                   ((symbol-function 'exit-recursive-edit) #'ignore))
                           (string-edit-done))))))
            (let ((body (diff-review--read-body "Comment on a.txt:1")))
              (should (equal body "Looks **good** to me.\nMore."))))))
    (magit-dash-diffrx-mode -1)))

;;; Experience 6: File-Only Comments (Overview, In-File, Command, code-review Deferral)

(defun magit-dash-diffrx-test/write-file-only-review (repo)
  "Write a changed file and review JSON with file-only and review comments.
Creates fixtures inside REPO."
  (with-temp-file (expand-file-name "a.txt" repo)
    (insert "line1\nline2\nline3\n"))
  (magit-dash-diffrx-test/git repo "add" "a.txt")
  (magit-dash-diffrx-test/git repo "commit" "-q" "-m" "three lines")
  (with-temp-file (expand-file-name "a.txt" repo)
    (insert "line1 changed\nline2\nline3\n"))
  (let ((review-file (expand-file-name ".git/review/fileonly.json" repo))
        (c-file (make-hash-table :test #'equal))
        (c-rev (make-hash-table :test #'equal))
        (r1 (make-hash-table :test #'equal))
        (data (make-hash-table :test #'equal)))
    (setf (map-elt r1 "author") "bob")
    (setf (map-elt r1 "at") "2026-12-04T13:35:00Z")
    (setf (map-elt r1 "body") "Reply on file.")
    (setf (map-elt c-file "id") "f1")
    (setf (map-elt c-file "path") "a.txt")
    (setf (map-elt c-file "author") "alice")
    (setf (map-elt c-file "at") "2026-12-04T13:33:00Z")
    (setf (map-elt c-file "body") "First line.\nSecond file-only line.")
    (setf (map-elt c-file "replies") (vector r1))
    (setf (map-elt c-rev "id") "rev1")
    (setf (map-elt c-rev "author") "carol")
    (setf (map-elt c-rev "at") "2026-12-04T13:34:00Z")
    (setf (map-elt c-rev "body") "Review-wide body.")
    (setf (map-elt c-rev "replies") [])
    (setf (map-elt data "format") "diff-review/1")
    (setf (map-elt data "root") repo)
    (setf (map-elt data "base") "HEAD")
    (setf (map-elt data "viewed") (make-hash-table :test #'equal))
    (setf (map-elt data "comments") (vector c-file c-rev))
    (magit-dash-review-json-write-file review-file data :missing)
    review-file))

(ert-deftest magit-dash-diffrx-test/file-only-overview-renders-and-edits ()
  "File-only threads draw in full in the overview and support reply/resolve/delete."
  (skip-unless (locate-library "diff-review"))
  (require 'diff-review)
  (magit-dash-diffrx-test/with-temp-dir
    (let* ((repo (magit-dash-diffrx-test/make-repo))
           (review-file (magit-dash-diffrx-test/write-file-only-review repo)))
      (unwind-protect
          (progn
            (magit-dash-diffrx-mode 1)
            (let ((rev-buf (diff-review-find-file review-file)))
              (unwind-protect
                  (with-current-buffer rev-buf
                    (should (string-match-p "2 comments, 2 open" (buffer-string)))
                    (should (string-match-p "Second file-only line\\." (buffer-string)))
                    (should (string-match-p "Reply on file\\." (buffer-string)))
                    ;; Reply, resolve, and fold work on file-only thread from overview.
                    (goto-char (point-min))
                    (search-forward "  a.txt  ")
                    (beginning-of-line)
                    (magit-section-toggle (magit-current-section))
                    (should (invisible-p (save-excursion (forward-line 1) (point))))
                    (magit-section-toggle (magit-current-section))
                    (should-not (invisible-p (save-excursion (forward-line 1) (point))))
                    (cl-letf (((symbol-function 'diff-review--read-body)
                               (lambda (&rest _) "Overview reply."))
                              ((symbol-function 'y-or-n-p)
                               (lambda (&rest _) t)))
                      (diff-review-reply)
                      (should (string-match-p "Overview reply\\." (buffer-string)))
                      (goto-char (point-min))
                      (search-forward "  a.txt  ")
                      (beginning-of-line)
                      (diff-review-toggle-resolved)
                      (should (string-match-p "2 comments, 1 open" (buffer-string)))
                      ;; Review-wide thread also supports reply/resolve from overview.
                      (goto-char (point-min))
                      (search-forward "  review  ")
                      (beginning-of-line)
                      (diff-review-toggle-resolved)
                      (should (string-match-p "2 comments, 0 open" (buffer-string)))
                      ;; Delete file-only thread from overview.
                      (goto-char (point-min))
                      (search-forward "  a.txt  ")
                      (beginning-of-line)
                      (diff-review-delete-comment)
                      (should (string-match-p "1 comment, 0 open" (buffer-string)))))
                (when (buffer-live-p rev-buf)
                  (kill-buffer rev-buf)))))
        (magit-dash-diffrx-mode -1)
        (delete-directory repo t)))))

(ert-deftest magit-dash-diffrx-test/file-only-in-file-overlay-and-actions ()
  "File-only threads draw above line 1 in file buffers and support reply/resolve/delete."
  (skip-unless (locate-library "diff-review"))
  (require 'diff-review)
  (magit-dash-diffrx-test/with-temp-dir
    (let* ((repo (magit-dash-diffrx-test/make-repo))
           (review-file (magit-dash-diffrx-test/write-file-only-review repo)))
      (unwind-protect
          (progn
            (magit-dash-diffrx-mode 1)
            (let ((rev-buf (diff-review-find-file review-file)))
              (unwind-protect
                  (with-current-buffer rev-buf
                    (let ((fbuf (diff-review--open 0)))
                      (with-current-buffer fbuf
                        (goto-char (point-min))
                        (diff-review--track-threads)
                        (let* ((ovs (diff-review--thread-overlays))
                               (ov (car ovs))
                               (before (overlay-get ov 'before-string)))
                          (should (= (length ovs) 1))
                          (should (overlay-get ov 'magit-dash-diffrx-file-only))
                          (should (= (overlay-start ov) (point-min)))
                          (should (= (overlay-end ov) (point-min)))
                          (should-not (overlay-get ov 'after-string))
                          (should-not (overlay-get ov 'face))
                          (should (stringp before))
                          (should-not (string-match-p "line 1" before))
                          (should (string-match-p "Second file-only line\\." before))
                          (should (string-match-p "Reply on file\\." before))
                          ;; Hide/show comments works on file-only before-string too.
                          (magit-dash-diffrx-toggle-comments)
                          (should-not (overlay-get (car (diff-review--thread-overlays)) 'before-string))
                          (magit-dash-diffrx-toggle-comments)
                          (should (stringp (overlay-get (car (diff-review--thread-overlays)) 'before-string)))
                          ;; Reply, resolve, and delete from the file buffer at line 1.
                          (cl-letf (((symbol-function 'diff-review--read-body)
                                     (lambda (&rest _) "In-file reply."))
                                    ((symbol-function 'y-or-n-p)
                                     (lambda (&rest _) t)))
                            (diff-review-reply)
                            (should (string-match-p "In-file reply\\."
                                                    (overlay-get (car (diff-review--thread-overlays)) 'before-string)))
                            (diff-review-toggle-resolved)
                            (should (eq (map-elt (overlay-get (car (diff-review--thread-overlays)) 'diff-review-comment)
                                                 "resolved")
                                        t))
                            (diff-review-delete-comment)
                            (should (null (diff-review--thread-overlays))))))))
                (when (buffer-live-p rev-buf)
                  (kill-buffer rev-buf)))))
        (magit-dash-diffrx-mode -1)
        (delete-directory repo t)))))

(ert-deftest magit-dash-diffrx-test/comment-file-command ()
  "`magit-dash-diffrx-comment-file' adds a comment with path and no lines or blob."
  (skip-unless (locate-library "diff-review"))
  (require 'diff-review)
  (magit-dash-diffrx-test/with-temp-dir
    (let* ((repo (magit-dash-diffrx-test/make-repo))
           (review-file (expand-file-name ".git/review/cmd.json" repo)))
      (unwind-protect
          (progn
            (with-temp-file (expand-file-name "a.txt" repo)
              (insert "alpha\nbeta\n"))
            (let ((data (make-hash-table :test #'equal)))
              (setf (map-elt data "format") "diff-review/1")
              (setf (map-elt data "root") repo)
              (setf (map-elt data "base") "HEAD")
              (setf (map-elt data "viewed") (make-hash-table :test #'equal))
              (setf (map-elt data "comments") [])
              (magit-dash-review-json-write-file review-file data :missing))
            (magit-dash-diffrx-mode 1)
            (should (eq (keymap-lookup diff-review-file-command-map "f")
                        #'magit-dash-diffrx-comment-file))
            (should (eq (keymap-lookup diff-review-mode-map "c f")
                        #'magit-dash-diffrx-comment-file))
            (let ((rev-buf (diff-review-find-file review-file)))
              (unwind-protect
                  (with-current-buffer rev-buf
                    (let ((fbuf (diff-review--open 0)))
                      (with-current-buffer fbuf
                        (cl-letf (((symbol-function 'diff-review--read-body)
                                   (lambda (&rest _) "Whole file note.")))
                          (magit-dash-diffrx-comment-file)))
                      (let* ((saved (magit-dash-review-json-read-file review-file))
                             (comments (append (map-elt saved "comments") nil))
                             (c (car comments)))
                        (should (= (length comments) 1))
                        (should (equal (map-elt c "path") "a.txt"))
                        (should (equal (map-elt c "body") "Whole file note."))
                        (should-not (map-contains-key c "lines"))
                        (should-not (map-contains-key c "blob")))
                      ;; Also works from the overview file line.
                      (with-current-buffer rev-buf
                        (goto-char (point-min))
                        (search-forward "a.txt")
                        (beginning-of-line)
                        (cl-letf (((symbol-function 'diff-review--read-body)
                                   (lambda (&rest _) "From overview.")))
                          (magit-dash-diffrx-comment-file))
                        (should (= (length (map-elt (magit-dash-review-json-read-file review-file)
                                                    "comments"))
                                   2)))))
                (when (buffer-live-p rev-buf)
                  (kill-buffer rev-buf)))))
        (magit-dash-diffrx-mode -1)
        (delete-directory repo t)))))

(defvar code-review-mode-map)

(ert-deftest magit-dash-diffrx-test/code-review-navigation-and-deferral ()
  "`magit-dash-diffrx-mode' binds `b' in `code-review-mode-map' and honors `magit-dash-diffrx-code-review-defer'."
  (let* ((cr-map (make-sparse-keymap))
         (code-review-mode-map cr-map)
         (orig-cr (featurep 'code-review))
         (orig-add (and (fboundp 'code-review-comment-add-or-edit)
                        (symbol-function 'code-review-comment-add-or-edit)))
         (orig-single (and (fboundp 'code-review-submit-single-diff-comment-at-point)
                           (symbol-function 'code-review-submit-single-diff-comment-at-point)))
         (orig-sugg (and (fboundp 'code-review-comment-code-suggestion)
                         (symbol-function 'code-review-comment-code-suggestion)))
         (called-native 0)
         (opened-dr 0))
    (unwind-protect
        (progn
          (provide 'code-review)
          (fset 'code-review-comment-add-or-edit (lambda (&rest _) (setq called-native (1+ called-native))))
          (fset 'code-review-submit-single-diff-comment-at-point (lambda (&rest _) nil))
          (fset 'code-review-comment-code-suggestion (lambda (&rest _) nil))
          (magit-dash-diffrx-mode -1)
          (magit-dash-diffrx-mode 1)
          (should (eq (keymap-lookup cr-map "b") #'magit-dash-diffrx-open-diff-review))
          (with-temp-buffer
            (let ((major-mode 'code-review-mode))
              (cl-letf (((symbol-function 'magit-dash-diffrx-open-diff-review)
                         (lambda () (setq opened-dr (1+ opened-dr)))))
                (let ((magit-dash-diffrx-code-review-defer nil))
                  (code-review-comment-add-or-edit)
                  (should (= called-native 1))
                  (should (= opened-dr 0)))
                (let ((magit-dash-diffrx-code-review-defer t))
                  (code-review-comment-add-or-edit)
                  (should (= called-native 1))
                  (should (= opened-dr 1))))))
          (magit-dash-diffrx-mode -1)
          (should-not (keymap-lookup cr-map "b")))
      (magit-dash-diffrx-mode -1)
      (unless orig-cr
        (setq features (delq 'code-review features)))
      (if orig-add (fset 'code-review-comment-add-or-edit orig-add)
        (fmakunbound 'code-review-comment-add-or-edit))
      (if orig-single (fset 'code-review-submit-single-diff-comment-at-point orig-single)
        (fmakunbound 'code-review-submit-single-diff-comment-at-point))
      (if orig-sugg (fset 'code-review-comment-code-suggestion orig-sugg)
        (fmakunbound 'code-review-comment-code-suggestion)))))

(defclass magit-dash-diffrx-test--pr ()
  ((owner :initarg :owner)
   (repo :initarg :repo)
   (number :initarg :number)))

(defclass magit-dash-diffrx-test--section ()
  ((value :initarg :value)
   (parent :initarg :parent :initform nil)))

(ert-deftest magit-dash-diffrx-test/open-diff-review-from-code-review ()
  "`magit-dash-diffrx-open-diff-review' opens the PR's review and jumps to the file and line at point."
  (let* ((repo (make-temp-file "magit-dash-diffrx-cr-" t))
         (orig-cr (featurep 'code-review))
         (opened-review nil)
         (opened-idx nil)
         (jumped-line nil)
         (rev-buf (generate-new-buffer " *diffrx-cr-rev*"))
         (file-buf (generate-new-buffer " *diffrx-cr-file*"))
         (pr (magit-dash-diffrx-test--pr :owner "owner" :repo "repo" :number 42))
         (hunk-sec (magit-dash-diffrx-test--section
                    :value nil
                    :parent (magit-dash-diffrx-test--section :value "b/lisp/foo.el"))))
    (unwind-protect
        (progn
          (provide 'code-review)
          (with-temp-buffer
            (let ((major-mode 'code-review-mode)
                  (default-directory repo))
              (cl-letf (((symbol-function 'code-review-db-get-pullreq)
                         (lambda () pr))
                        ((symbol-function 'magit-current-section)
                         (lambda () hunk-sec))
                        ((symbol-function 'magit-file-section-p)
                         (lambda (s) (stringp (slot-value s 'value))))
                        ((symbol-function 'code-review--resolve-worktree-position)
                         (lambda () (cons "lisp/foo.el" 17)))
                        ((symbol-function 'magit-dash-review-file)
                         (lambda (_dir _num _slug)
                           (let ((f (expand-file-name "review.json" repo)))
                             (unless (file-exists-p f)
                               (write-region "{}" nil f))
                             f)))
                        ((symbol-function 'diff-review-find-file)
                         (lambda (f) (setq opened-review f) rev-buf))
                        ((symbol-function 'diff-review--file-index)
                         (lambda (p) (and (equal p "lisp/foo.el") 3)))
                        ((symbol-function 'diff-review--open)
                         (lambda (idx) (setq opened-idx idx) file-buf))
                        ((symbol-function 'diff-review--goto-line)
                         (lambda (l) (setq jumped-line l))))
                (magit-dash-diffrx-open-diff-review)
                (should (equal opened-review (expand-file-name "review.json" repo)))
                (should (= opened-idx 3))
                (should (= jumped-line 17))))))
      (unless orig-cr
        (setq features (delq 'code-review features)))
      (when (buffer-live-p rev-buf) (kill-buffer rev-buf))
      (when (buffer-live-p file-buf) (kill-buffer file-buf))
      (delete-directory repo t))))

;;; Experience 7: Uncommitted and/or Unpushed Review

(defun magit-dash-diffrx-test/make-repo-with-origin ()
  "Create a throwaway git repo with a bare origin and tracking main branch.
Returns (REPO . ORIGIN)."
  (let* ((origin (file-name-as-directory (make-temp-file "mdtest-origin-" t)))
         (repo (magit-dash-diffrx-test/make-repo)))
    (magit-dash-diffrx-test/git origin "init" "-q" "--bare" "-b" "main")
    (magit-dash-diffrx-test/git repo "remote" "add" "origin" origin)
    (magit-dash-diffrx-test/git repo "push" "-q" "-u" "origin" "main")
    (cons repo origin)))

(ert-deftest magit-dash-diffrx-test/uncommitted-clean-and-untracked-errors ()
  "Command signals clear `user-error' messages when nothing is diffable."
  (magit-dash-diffrx-test/with-temp-dir
    (let* ((repo (magit-dash-diffrx-test/make-repo))
           (pair (magit-dash-diffrx-test/make-repo-with-origin))
           (tracked-repo (car pair))
           (origin (cdr pair))
           (state-dir (expand-file-name "state/diff-review/" default-directory))
           (magit-dash-review-directory state-dir))
      (unwind-protect
          (progn
            ;; Clean repo with no upstream.
            (let ((err (should-error
                        (magit-dash-diff-review-uncommitted nil repo)
                        :type 'user-error)))
              (should (string-match-p "no upstream" (error-message-string err))))
            ;; Untracked file only.
            (with-temp-file (expand-file-name "new.txt" repo) (insert "hi\n"))
            (let ((err (should-error
                        (magit-dash-diff-review-uncommitted nil repo)
                        :type 'user-error)))
              (should (string-match-p "1 untracked file" (error-message-string err))))
            ;; Clean repo up to date with upstream.
            (let ((err (should-error
                        (magit-dash-diff-review-uncommitted nil tracked-repo)
                        :type 'user-error)))
              (should (string-match-p "up to date with origin/main"
                                      (error-message-string err))))
            ;; Explicit unpushed scope without upstream.
            (let ((err (should-error
                        (magit-dash-diff-review-uncommitted 'unpushed repo)
                        :type 'user-error)))
              (should (string-match-p "no upstream" (error-message-string err)))))
        (delete-directory repo t)
        (delete-directory tracked-repo t)
        (delete-directory origin t)))))

(ert-deftest magit-dash-diffrx-test/uncommitted-and-unpushed-scopes ()
  "Command writes the expected review JSON for worktree, unpushed, and both."
  (magit-dash-diffrx-test/with-temp-dir
    (let* ((pair (magit-dash-diffrx-test/make-repo-with-origin))
           (repo (car pair))
           (origin (cdr pair))
           (state-dir (expand-file-name "state/diff-review/" default-directory))
           (magit-dash-review-directory state-dir)
           (opened nil))
      (unwind-protect
          (cl-letf (((symbol-function 'diff-review-find-file)
                     (lambda (f &rest _) (push f opened) f)))
            ;; 1. Uncommitted tracked change only (staged + unstaged).
            (with-temp-file (expand-file-name "a.txt" repo) (insert "staged\n"))
            (magit-dash-diffrx-test/git repo "add" "a.txt")
            (let* ((f (magit-dash-diff-review-uncommitted nil repo))
                   (d (magit-dash-review-json-read-file f))
                   (ds (map-elt d "diff_source")))
              (should (equal (map-elt d "base") "HEAD"))
              (should-not (map-contains-key d "head"))
              (should (equal (map-elt ds "kind") "worktree")))
            ;; 2. Commit it -> unpushed only.
            (magit-dash-diffrx-test/git repo "commit" "-q" "-m" "local commit")
            (let* ((f (magit-dash-diff-review-uncommitted nil repo))
                   (d (magit-dash-review-json-read-file f))
                   (ds (map-elt d "diff_source")))
              (should (equal (map-elt d "base") "origin/main"))
              (should (equal (map-elt d "head") "HEAD"))
              (should (equal (map-elt ds "kind") "unpushed"))
              (should (equal (map-elt ds "upstream") "origin/main")))
            ;; 3. Add unstaged change -> both uncommitted and unpushed.
            (with-temp-file (expand-file-name "a.txt" repo) (insert "wip\n"))
            (let* ((f (magit-dash-diff-review-uncommitted nil repo))
                   (d (magit-dash-review-json-read-file f))
                   (ds (map-elt d "diff_source"))
                   (c (make-hash-table :test #'equal)))
              (should (equal (map-elt d "base") "origin/main"))
              (should-not (map-contains-key d "head"))
              (should (equal (map-elt ds "kind") "worktree+unpushed"))
              (should (equal (map-elt ds "upstream") "origin/main"))
              ;; Reopening preserves existing comments and viewed entries.
              (setf (map-elt c "id") "keep1")
              (setf (map-elt c "body") "Keep me")
              (setf (map-elt d "comments") (vector c))
              (setf (map-elt (map-elt d "viewed") "a.txt") "abc")
              (magit-dash-review-json-write-file f d (cdr (magit-dash-review-json-read-with-stamp f)))
              (let* ((f2 (magit-dash-diff-review-uncommitted 'both repo))
                     (d2 (magit-dash-review-json-read-file f2)))
                (should (equal f f2))
                (should (= (length (map-elt d2 "comments")) 1))
                (should (equal (map-elt (map-elt d2 "viewed") "a.txt") "abc"))))
            ;; 4. Explicit uncommitted scope ignores unpushed commits.
            (let* ((f (magit-dash-diff-review-uncommitted 'uncommitted repo))
                   (d (magit-dash-review-json-read-file f)))
              (should (equal (map-elt d "base") "HEAD"))
              (should-not (map-contains-key d "head"))
              (should (equal (map-elt (map-elt d "diff_source") "kind") "worktree")))
            (should (= (length opened) 5)))
        (delete-directory repo t)
        (delete-directory origin t)))))

(ert-deftest magit-dash-diffrx-test/uncommitted-bindings ()
  "`magit-dash-diff-review-uncommitted' is wired into menus and keymaps."
  (should (member "ru" (magit-dash-diffrx-test/transient-keys
                        'magit-dash-diffrx-overview-menu)))
  (should (member "gu" (magit-dash-diffrx-test/transient-keys
                        'magit-dash-diffrx-file-menu)))
  (when (locate-library "diff-review")
    (require 'diff-review)
    (unwind-protect
        (progn
          (magit-dash-diffrx-mode 1)
          (should (eq (keymap-lookup diff-review-mode-map "r u")
                      #'magit-dash-diff-review-uncommitted))
          (should (eq (keymap-lookup diff-review-file-command-map "g u")
                      #'magit-dash-diff-review-uncommitted)))
      (magit-dash-diffrx-mode -1))))

;;; Experience 8: Open Recently Saved Review (ACR)

(ert-deftest magit-dash-diffrx-test/open-recent-empty-errors ()
  "`magit-dash-diffrx-open-recent' signals `user-error' when no files exist."
  (magit-dash-diffrx-test/with-temp-dir
    (let ((magit-dash-review-directory (expand-file-name "empty/" default-directory))
          (magit-dash-repo-list nil))
      (cl-letf (((symbol-function 'magit-dash-diffrx--all-review-dirs)
                 (lambda (&optional extra) extra)))
        (should-error (magit-dash-diffrx-open-recent (list magit-dash-review-directory))
                      :type 'user-error)))))

(ert-deftest magit-dash-diffrx-test/open-recent-lists-sorted-and-dispatches ()
  "Lists saved JSON across dirs most-recent first and opens with right loader."
  (magit-dash-diffrx-test/with-temp-dir
    (let* ((state-dir (expand-file-name "state/" default-directory))
           (patch-dir (expand-file-name "patches/" state-dir))
           (repo (magit-dash-diffrx-test/make-repo))
           (git-review-dir (expand-file-name ".git/review/" repo))
           (f-pr (expand-file-name "repo-a/pr-7.json" state-dir))
           (f-patch (expand-file-name "fix-deadbeef.json" patch-dir))
           (f-wt (expand-file-name "worktree-main.json" git-review-dir))
           (f-bad (expand-file-name "repo-a/broken.json" state-dir))
           (f-dot (expand-file-name "repo-a/.hidden.json" state-dir))
           (f-wt-sub (expand-file-name "repo-a/worktrees/skip.json" state-dir))
           (magit-dash-review-directory state-dir)
           (magit-dash-repo-list nil)
           (seen-table nil)
           (seen-sort nil)
           (opened-dr nil)
           (opened-patch nil))
      (unwind-protect
          (progn
            ;; Write PR review (oldest).
            (let ((d (make-hash-table :test #'equal))
                  (md (make-hash-table :test #'equal))
                  (c (make-hash-table :test #'equal)))
              (setf (map-elt md "repo") "org/repo-a")
              (setf (map-elt md "number") 7)
              (setf (map-elt c "id") "c1")
              (setf (map-elt d "format") "diff-review/1")
              (setf (map-elt d "root") repo)
              (setf (map-elt d "base") "main")
              (setf (map-elt d "head") "feat-7")
              (setf (map-elt d "viewed") (make-hash-table :test #'equal))
              (setf (map-elt d "comments") (vector c))
              (setf (map-elt d "magit_dash") md)
              (magit-dash-review-json-write-file f-pr d :missing))
            ;; Write worktree review in <repo>/.git/review/ (middle).
            (let ((d (make-hash-table :test #'equal))
                  (v (make-hash-table :test #'equal)))
              (setf (map-elt v "a.txt") "111")
              (setf (map-elt d "format") "diff-review/1")
              (setf (map-elt d "root") repo)
              (setf (map-elt d "base") "0123456789abcdef0123456789abcdef01234567")
              (setf (map-elt d "viewed") v)
              (setf (map-elt d "comments") [])
              (magit-dash-review-json-write-file f-wt d :missing))
            ;; Write patch-backed review (newest).
            (let ((d (make-hash-table :test #'equal))
                  (ds (make-hash-table :test #'equal)))
              (setf (map-elt ds "kind") "patch-file")
              (setf (map-elt ds "patch_path") (expand-file-name "fix.patch" patch-dir))
              (setf (map-elt d "format") "diff-review/1")
              (setf (map-elt d "root") repo)
              (setf (map-elt d "base") "patch")
              (setf (map-elt d "viewed") (make-hash-table :test #'equal))
              (setf (map-elt d "comments") [])
              (setf (map-elt d "diff_source") ds)
              (magit-dash-review-json-write-file f-patch d :missing))
            ;; Write unreadable JSON and files that must be skipped.
            (with-temp-file f-bad (insert "{not json"))
            (with-temp-file f-dot (insert "{}"))
            (make-directory (file-name-directory f-wt-sub) t)
            (with-temp-file f-wt-sub (insert "{}"))
            ;; Set deterministic mtimes (patch > wt > pr > bad).
            (set-file-times f-bad (seconds-to-time 1700000100))
            (set-file-times f-pr (seconds-to-time 1700000200))
            (set-file-times f-wt (seconds-to-time 1700000300))
            (set-file-times f-patch (seconds-to-time 1700000400))
            (cl-letf (((symbol-function 'magit-dash-diffrx--all-review-dirs)
                       (lambda (&optional _extra)
                         (list state-dir patch-dir git-review-dir)))
                      ((symbol-function 'annotated-completing-read)
                       (lambda (table &rest args)
                         (setq seen-table table)
                         (setq seen-sort (plist-get args :sort-fn))
                         (caar table)))
                      ((symbol-function 'diff-review-find-file)
                       (lambda (f &rest _) (push f opened-dr)))
                      ((symbol-function 'magit-dash-patch-review-open)
                       (lambda (f) (push f opened-patch))))
              (magit-dash-diffrx-open-recent)
              ;; Newest first, dotfiles and worktrees/ excluded.
              (should (= (length seen-table) 4))
              (should (eq seen-sort #'identity))
              (should (string-match-p "fix-deadbeef\\'" (car (nth 0 seen-table))))
              (should (string-match-p "\\[patch-file\\] fix\\.patch" (cdr (nth 0 seen-table))))
              (should (string-match-p "worktree-main\\'" (car (nth 1 seen-table))))
              (should (string-match-p "worktree<-01234567" (cdr (nth 1 seen-table))))
              (should (string-match-p "1v" (cdr (nth 1 seen-table))))
              (should (string-match-p "org/repo-a/pr-7\\'" (car (nth 2 seen-table))))
              (should (string-match-p "\\[pr\\] PR#7  1c  0v" (cdr (nth 2 seen-table))))
              (should (string-match-p "\\[unreadable\\]" (cdr (nth 3 seen-table))))
              ;; Patch-backed review routed to patch loader.
              (should (equal opened-patch (list (file-truename f-patch))))
              (should (null opened-dr)))
            ;; Non-patch review routed to diff-review-find-file.
            (cl-letf (((symbol-function 'magit-dash-diffrx--all-review-dirs)
                       (lambda (&optional _extra) (list git-review-dir)))
                      ((symbol-function 'annotated-completing-read)
                       (lambda (table &rest _) (caar table)))
                      ((symbol-function 'diff-review-find-file)
                       (lambda (f &rest _) (push f opened-dr)))
                      ((symbol-function 'magit-dash-patch-review-open)
                       (lambda (f) (push f opened-patch))))
              (magit-dash-diffrx-open-recent)
              (should (equal opened-dr (list (file-truename f-wt))))))
        (delete-directory repo t)))))

(ert-deftest magit-dash-diffrx-test/open-recent-disambiguates-labels ()
  "Duplicate display labels across directories receive unique suffixes."
  (magit-dash-diffrx-test/with-temp-dir
    (let* ((d1 (expand-file-name "a/same/" default-directory))
           (d2 (expand-file-name "b/same/" default-directory))
           (f1 (expand-file-name "pr-1.json" d1))
           (f2 (expand-file-name "pr-1.json" d2)))
      (make-directory d1 t)
      (make-directory d2 t)
      (with-temp-file f1 (insert "{}"))
      (with-temp-file f2 (insert "{}"))
      (let ((entries (magit-dash-diffrx--build-recent-entries (list f1 f2))))
        (should (equal (mapcar #'car entries) '("same/pr-1" "same/pr-1 (2)")))
        (should (equal (cddr (nth 0 entries)) f1))
        (should (equal (cddr (nth 1 entries)) f2))))))

(ert-deftest magit-dash-diffrx-test/open-recent-bindings ()
  "`magit-dash-diffrx-open-recent' is wired into diffrx menus and keymaps."
  (should (member "ro" (magit-dash-diffrx-test/transient-keys
                        'magit-dash-diffrx-overview-menu)))
  (should (member "go" (magit-dash-diffrx-test/transient-keys
                        'magit-dash-diffrx-file-menu)))
  (should (member "o" (magit-dash-diffrx-test/transient-keys
                       'magit-dash-diffrx-raw-menu)))
  (when (locate-library "diff-review")
    (require 'diff-review)
    (unwind-protect
        (progn
          (magit-dash-diffrx-mode 1)
          (should (eq (keymap-lookup diff-review-mode-map "r o")
                      #'magit-dash-diffrx-open-recent))
          (should (eq (keymap-lookup diff-review-file-command-map "g o")
                      #'magit-dash-diffrx-open-recent)))
      (magit-dash-diffrx-mode -1))))

(ert-deftest magit-dash-diffrx/review-discovery-shared-filter ()
  "Both collectors exclude nested worktrees and return unique newest files."
  (magit-dash-diffrx-test/with-temp-dir
    (let* ((old (expand-file-name "repo/old.json" dir))
           (new (expand-file-name "repo/new.json" dir))
           (alias (expand-file-name "alias.json" dir)))
      (seq-do (lambda (name)
                (let ((file (expand-file-name name dir)))
                  (make-directory (file-name-directory file) t)
                  (write-region "{}" nil file nil 'silent)))
              '("repo/old.json" "repo/new.json" "repo/.hidden.json"
                "worktrees/top.json" "repo/worktrees/nested.json"
                "repo/other.txt"))
      (set-file-times old (seconds-to-time 100))
      (set-file-times new (seconds-to-time 200))
      (make-symbolic-link new alias)
      (cl-letf (((symbol-function 'magit-dash-review-dirs)
                 (lambda (_) (list dir (expand-file-name "repo" dir))))
                ((symbol-function 'magit-dash-diffrx--all-review-dirs)
                 (lambda (&optional _) (list dir dir))))
        (should (equal (magit-dash-review-list-files dir) (list new old)))
        (should (equal (magit-dash-diffrx--list-all-review-files)
                       (list new old)))))))

(ert-deftest magit-dash-diffrx/analysis-commands-available ()
  "Analysis commands are interactive even before their library is loaded."
  (cl-letf (((symbol-function 'magit-dash-review-analysis-refresh) nil)
            ((symbol-function 'magit-dash-review-analysis-mode) nil))
    (load "magit-dash-diffrx" nil t)
    (should (commandp 'magit-dash-review-analysis-refresh))
    (should (commandp 'magit-dash-review-analysis-mode))))

(provide 'test-magit-dash-diffrx)
;;; test-magit-dash-diffrx.el ends here
