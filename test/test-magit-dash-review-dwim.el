;;; test-magit-dash-review-dwim.el --- Commit review context -*- lexical-binding: t; -*-

;;; Commentary:
;; Resolve immutable review ranges in real temporary Git repositories.

;;; Code:

(add-to-list 'load-path
             (file-name-directory (or load-file-name buffer-file-name)))
(eval-when-compile
  (when (bound-and-true-p byte-compile-current-file)
    (add-to-list 'load-path (file-name-directory byte-compile-current-file))))
(require 'test-helper)
(require 'ert)
(require 'cl-lib)
(require 'magit-dash)

(ert-deftest magit-dash-review-dwim-prefix-uses-dashboard-repository ()
  (let* ((root (magit-dash-test--make-repo))
         (storage (make-temp-file "md-review-" t))
         (repo (magit-dash-repo--make :name "selected" :path root))
         prompted opened)
    (unwind-protect
        (with-temp-buffer
          (magit-dash-mode)
          (setq default-directory temporary-file-directory)
          (cl-letf (((symbol-function 'magit-dash--repo-at-point) (lambda () repo))
                    ((symbol-function 'magit-diff--dwim)
                     (lambda () (ert-fail "Prefix must prompt")))
                    ((symbol-function 'magit-read-range)
                     (lambda (&rest _)
                       (setq prompted default-directory)
                       "HEAD"))
                    ((symbol-function 'magit-dash-review-dir) (lambda (_) storage))
                    ((symbol-function 'diff-review-find-file)
                     (lambda (file) (setq opened file))))
            (let ((current-prefix-arg '(4)))
              (call-interactively #'magit-dash-diffrx-review-dwim))
            (should (equal root prompted))
            (should (file-exists-p opened))))
      (delete-directory root t)
      (delete-directory storage t))))

(ert-deftest magit-dash-review-dwim-current-committed-diff ()
  (let* ((root (magit-dash-test--make-repo))
         (storage (make-temp-file "md-review-" t))
         (first (magit-dash-test--git root "rev-parse" "HEAD"))
         (second (magit-dash-test--commit root "second.txt"))
         opened)
    (unwind-protect
        (with-temp-buffer
          (magit-diff-mode)
          (setq default-directory root
                magit-buffer-diff-type 'committed
                magit-buffer-diff-range (concat first ".." second))
          (cl-letf (((symbol-function 'magit-dash-review-dir) (lambda (_) storage))
                    ((symbol-function 'diff-review-find-file)
                     (lambda (file) (setq opened file))))
            (magit-dash-diffrx-review-dwim)
            (let ((data (magit-dash-review-json-read-file opened)))
              (should (equal first (map-elt data "base")))
              (should (equal second (map-elt data "head"))))))
      (delete-directory root t)
      (delete-directory storage t))))

(ert-deftest magit-dash-review-dwim-menu-integration ()
  (let ((previous (get 'magit-diff 'transient--layout)))
    (unwind-protect
        (progn
          (when (ignore-errors (transient-get-suffix 'magit-diff "v"))
            (transient-remove-suffix 'magit-diff "v"))
          (magit-dash-global--setup-magit)
          (magit-dash-global--setup-magit)
          (let* ((suffix (transient-get-suffix 'magit-diff "v"))
                 (properties (if (integerp (car suffix)) (nth 2 suffix) (cdr suffix))))
            (should (eq 'magit-dash-diffrx-review-dwim
                        (plist-get properties :command))))
          (magit-dash-global--teardown-magit)
          (should-not (ignore-errors (transient-get-suffix 'magit-diff "v"))))
      (put 'magit-diff 'transient--layout previous))))

(ert-deftest magit-dash-review-dwim-preserves-existing-magit-binding ()
  (let ((previous (get 'magit-diff 'transient--layout)))
    (unwind-protect
        (progn
          (when (ignore-errors (transient-get-suffix 'magit-diff "v"))
            (transient-remove-suffix 'magit-diff "v"))
          (transient-append-suffix 'magit-diff "d" '("v" "Existing review" ignore))
          (magit-dash-global--setup-magit)
          (should (transient-get-suffix 'magit-diff 'magit-dash-diffrx-review-dwim))
          (let* ((suffix (transient-get-suffix 'magit-diff "v"))
                 (properties (if (integerp (car suffix)) (nth 2 suffix) (cdr suffix))))
            (should (eq 'ignore (plist-get properties :command))))
          (magit-dash-global--teardown-magit)
          (should (transient-get-suffix 'magit-diff "v"))
          (should-not (ignore-errors
                        (transient-get-suffix 'magit-diff
                                              'magit-dash-diffrx-review-dwim))))
      (put 'magit-diff 'transient--layout previous))))

(ert-deftest magit-dash-review-dwim-commit-and-range ()
  (let* ((root (magit-dash-test--make-repo))
         (default-directory root)
         (storage (make-temp-file "md-review-" t))
         (first (magit-dash-test--git root "rev-parse" "HEAD"))
         (second (magit-dash-test--commit root "second.txt"))
         (third (magit-dash-test--commit root "third.txt"))
         opened)
    (unwind-protect
        (cl-letf (((symbol-function 'magit-dash-review-dir) (lambda (_) storage))
                  ((symbol-function 'diff-review-find-file)
                   (lambda (file) (setq opened file))))
          (cl-letf (((symbol-function 'magit-diff--dwim)
                     (lambda () (cons 'commit second))))
            (magit-dash-diffrx-review-dwim))
          (let ((data (magit-dash-review-json-read-file opened)))
            (should (equal first (map-elt data "base")))
            (should (equal second (map-elt data "head")))
            (setf (map-elt data "comments") [((body . "Keep this comment"))])
            (magit-dash-review-json-write-file opened data))
          (let ((previous opened))
            (magit-dash-diffrx-review-dwim second)
            (should (equal previous opened))
            (should (= 1 (length (map-elt (magit-dash-review-json-read-file opened)
                                         "comments")))))
          (magit-dash-diffrx-review-dwim (concat first ".." third))
          (let ((data (magit-dash-review-json-read-file opened)))
            (should (equal first (map-elt data "base")))
            (should (equal third (map-elt data "head")))))
      (delete-directory root t)
      (delete-directory storage t))))

(ert-deftest magit-dash-review-dwim-root-commit-and-invalid-input ()
  (let* ((root (magit-dash-test--make-repo))
         (default-directory root)
         (storage (make-temp-file "md-review-" t))
         opened)
    (unwind-protect
        (cl-letf (((symbol-function 'magit-dash-review-dir) (lambda (_) storage))
                  ((symbol-function 'diff-review-find-file)
                   (lambda (file) (setq opened file))))
          (magit-dash-diffrx-review-dwim "HEAD")
          (let ((data (magit-dash-review-json-read-file opened)))
            (should (equal "a.txt\n.gitignore"
                           (string-join
                            (sort (split-string
                                   (magit-dash-test--git
                                    root "diff" "--name-only"
                                    (map-elt data "base") (map-elt data "head"))
                                   "\n" t)
                                  #'string-greaterp)
                            "\n"))))
          (should-error (magit-dash-diffrx-review-dwim "missing-ref") :type 'user-error)
          (should-error (magit-dash-diffrx-review-dwim "HEAD..missing-ref")
                        :type 'user-error))
      (delete-directory root t)
      (delete-directory storage t))))

(ert-deftest magit-dash-review-dwim-three-dot-uses-merge-base ()
  (let* ((root (magit-dash-test--make-repo))
         (default-directory root)
         (storage (make-temp-file "md-review-" t))
         (base (magit-dash-test--git root "rev-parse" "HEAD"))
         (main (magit-dash-test--commit root "main.txt"))
         opened)
    (unwind-protect
        (progn
          (magit-dash-test--git root "checkout" "-q" "-b" "side" base)
          (let ((head (magit-dash-test--commit root "side.txt")))
            (cl-letf (((symbol-function 'magit-dash-review-dir) (lambda (_) storage))
                      ((symbol-function 'diff-review-find-file)
                       (lambda (file) (setq opened file))))
              (magit-dash-diffrx-review-dwim (concat main "..." head))
              (let ((data (magit-dash-review-json-read-file opened)))
                (should (equal base (map-elt data "base")))
                (should (equal head (map-elt data "head")))
                (should (equal "three-dot"
                               (map-elt (map-elt data "diff_source") "range_mode")))))))
      (delete-directory root t)
      (delete-directory storage t))))

(ert-deftest magit-dash-review-dwim-log-batch-and-reverse-order ()
  (let* ((root (magit-dash-test--make-repo))
         (default-directory root)
         (storage (make-temp-file "md-review-" t))
         (first (magit-dash-test--git root "rev-parse" "HEAD"))
         (second (magit-dash-test--commit root "second.txt"))
         (third (magit-dash-test--commit root "third.txt"))
         opened)
    (unwind-protect
        (with-temp-buffer
          (magit-log-mode)
          (setq default-directory root)
          (cl-letf (((symbol-function 'magit-dash-review-dir) (lambda (_) storage))
                    ((symbol-function 'diff-review-find-file)
                     (lambda (file) (setq opened file)))
                    ((symbol-function 'magit-region-values)
                     (lambda (&rest _) (list second third)))
                    ((symbol-function 'magit-diff-arguments)
                     (lambda () '(("-U5" "-w") nil))))
            (magit-dash-diffrx-review-dwim)
            (let* ((data (magit-dash-review-json-read-file opened))
                   (ds (map-elt data "diff_source")))
              (should (equal first (map-elt data "base")))
              (should (equal third (map-elt data "head")))
              (should (equal "git-range" (map-elt ds "kind")))
              (should (equal "batch" (map-elt ds "range_mode")))
              (should (equal (vector second third) (map-elt ds "commits")))
              (should (equal ["-U5" "-w"] (map-elt ds "diff_args"))))))
      (delete-directory root t)
      (delete-directory storage t))))

(ert-deftest magit-dash-review-dwim-log-rejects-non-contiguous-and-dedups-branch ()
  (let* ((root (magit-dash-test--make-repo))
         (default-directory root)
         (first (magit-dash-test--git root "rev-parse" "HEAD"))
         (second (magit-dash-test--commit root "second.txt"))
         (third (magit-dash-test--commit root "third.txt")))
    (unwind-protect
        (with-temp-buffer
          (magit-log-mode)
          (setq default-directory root)
          ;; Selecting first and third while skipping second must signal user-error.
          (cl-letf (((symbol-function 'magit-region-values)
                     (lambda (&rest _) (list third first))))
            (should-error (magit-dash-diffrx--resolve-log-region) :type 'user-error))
          ;; Branch header + commit header pointing to same SHA collapses to nil (single commit).
          (magit-dash-test--git root "branch" "topic" second)
          (cl-letf (((symbol-function 'magit-region-values)
                     (lambda (&rest _) (list "topic" second))))
            (should-not (magit-dash-diffrx--resolve-log-region)))
          ;; Contiguous two-commit region still resolves.
          (cl-letf (((symbol-function 'magit-region-values)
                     (lambda (&rest _) (list third second))))
            (let ((batch (magit-dash-diffrx--resolve-log-region)))
              (should (equal first (plist-get batch :base)))
              (should (equal third (plist-get batch :head)))
              (should (equal (vector second third) (plist-get batch :commits))))))
      (delete-directory root t))))

(provide 'test-magit-dash-review-dwim)
;;; test-magit-dash-review-dwim.el ends here
