;;; test-magit-dash-patch-review.el --- ERT tests for magit-dash-patch-review -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Unit tests for unified diff parsing, LEFT/RIGHT anchoring, destructive
;; keymap stripping, JSON persistence (omitting `resolved' when open),
;; digest mismatch warnings, and agent round-trip rendering.

;;; Code:

(require 'ert)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'magit-dash-patch-review)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)

(defconst magit-dash-patch-review-test--sample
  "diff --git a/src/foo.el b/src/foo.el
index 1111111..2222222 100644
--- a/src/foo.el
+++ b/src/foo.el
@@ -10,4 +10,5 @@
 (defun foo ()
-  (old-impl)
+  (new-impl)
+  (log-call)
   t)
")

(ert-deftest magit-dash-patch-review/parse-diff-sides-and-lines ()
  "Parser tracks LEFT/RIGHT sides and old/new line numbers accurately."
  (let* ((parsed (magit-dash-patch-review-parse-diff magit-dash-patch-review-test--sample))
         (removed (seq-find (lambda (e) (eq (plist-get e :kind) 'removed)) parsed))
         (added (seq-filter (lambda (e) (eq (plist-get e :kind) 'added)) parsed))
         (ctx (seq-find (lambda (e) (eq (plist-get e :kind) 'context)) parsed)))
    (should removed)
    (should (equal (plist-get removed :path) "src/foo.el"))
    (should (equal (plist-get removed :side) "LEFT"))
    (should (= (plist-get removed :old-line) 11))
    (should-not (plist-get removed :new-line))
    (should (= (length added) 2))
    (should (equal (plist-get (car added) :side) "RIGHT"))
    (should (= (plist-get (car added) :new-line) 11))
    (should (= (plist-get (cadr added) :new-line) 12))
    (should ctx)
    (should (equal (plist-get ctx :side) "RIGHT"))
    (should (= (plist-get ctx :new-line) 10))
    (should (string-prefix-p "@@ -10,4 +10,5 @@" (plist-get removed :hunk-header)))))

(ert-deftest magit-dash-patch-review/parse-deleted-and-added-files ()
  "Parser resolves paths when old or new side is /dev/null."
  (let* ((diff "diff --git a/old.txt b/old.txt
--- a/old.txt
+++ /dev/null
@@ -1,2 +0,0 @@
-gone
-bye
\\ No newline at end of file
diff --git a/new.txt b/new.txt
--- /dev/null
+++ b/new.txt
@@ -0,0 +1,1 @@
+hello
")
         (parsed (magit-dash-patch-review-parse-diff diff))
         (rm (seq-find (lambda (e) (eq (plist-get e :kind) 'removed)) parsed))
         (add (seq-find (lambda (e) (eq (plist-get e :kind) 'added)) parsed)))
    (should (equal (plist-get rm :path) "old.txt"))
    (should (equal (plist-get rm :side) "LEFT"))
    (should (= (plist-get rm :old-line) 1))
    (should (equal (plist-get add :path) "new.txt"))
    (should (equal (plist-get add :side) "RIGHT"))
    (should (= (plist-get add :new-line) 1))))

(ert-deftest magit-dash-patch-review/keymap-strips-destructive-diff-mode-keys ()
  "Destructive diff-mode bindings must not inherit into patch-review mode."
  (should-not (keymap-parent magit-dash-patch-review-mode-map))
  (should-not (eq (keymap-lookup magit-dash-patch-review-mode-map "C-c C-a") 'diff-apply-hunk))
  (should-not (eq (keymap-lookup magit-dash-patch-review-mode-map "k") 'diff-hunk-kill))
  (should (eq (keymap-lookup magit-dash-patch-review-mode-map "c") 'magit-dash-patch-review-comment))
  (should (eq (keymap-lookup magit-dash-patch-review-mode-map "s") 'magit-dash-patch-review-suggest)))

(ert-deftest magit-dash-patch-review/file-roundtrip-and-reopen-omits-resolved ()
  "Creating, commenting, resolving, reopening, and reloading preserves JSON."
  (let* ((tmp (make-temp-file "md-patch-" t))
         (magit-dash-review-directory tmp)
         (patch-file (expand-file-name "change.patch" tmp))
         buf)
    (unwind-protect
        (progn
          (with-temp-file patch-file
            (insert magit-dash-patch-review-test--sample))
          (save-window-excursion
            (setq buf (magit-dash-patch-review-file patch-file)))
          (with-current-buffer buf
            (should (derived-mode-p 'magit-dash-patch-review-mode))
            (should buffer-read-only)
            (should (file-exists-p magit-dash-patch-review--file))
            (should (string-prefix-p (file-truename (magit-dash-patch-review-dir))
                                     (file-truename magit-dash-patch-review--file)))
            ;; Move to removed line (-  (old-impl)) on line 7.
            (goto-char (point-min))
            (search-forward "-  (old-impl)")
            (let ((anchor (magit-dash-patch-review--anchor-at-point)))
              (should (equal (plist-get anchor :path) "src/foo.el"))
              (should (equal (plist-get anchor :diff-side) "LEFT"))
              (should (equal (plist-get anchor :lines) [11 11]))
              (should (string-match-p "old-impl" (plist-get anchor :diff-hunk)))
              (let ((c (magit-dash-patch-review--make-comment
                        anchor "Keep fallback" "redline")))
                (magit-dash-patch-review--modify-comments
                 (lambda (comments) (vconcat comments (vector c))))))
            (let* ((data (magit-dash-review-json-read-file magit-dash-patch-review--file))
                   (comments (map-elt data "comments"))
                   (first-c (aref comments 0)))
              (should (= (length comments) 1))
              (should (equal (map-elt first-c "diff_side") "LEFT"))
              (should (equal (map-elt first-c "kind") "redline"))
              (should-not (map-contains-key first-c "resolved"))
              (should (= (length magit-dash-patch-review--overlays) 1)))
            ;; Resolve then reopen -> resolved key omitted again.
            (goto-char (point-min))
            (search-forward "-  (old-impl)")
            (magit-dash-patch-review-toggle-resolved)
            (should (eq (map-elt (aref (map-elt (magit-dash-review-json-read-file
                                                 magit-dash-patch-review--file)
                                                "comments")
                                       0)
                                 "resolved")
                        t))
            (magit-dash-patch-review-toggle-resolved)
            (should-not (map-contains-key
                         (aref (map-elt (magit-dash-review-json-read-file
                                         magit-dash-patch-review--file)
                                        "comments")
                               0)
                         "resolved"))))
      (when (buffer-live-p buf) (kill-buffer buf))
      (delete-directory tmp t))))

(ert-deftest magit-dash-patch-review/extract-findings-repoless ()
  "extract-findings reads embedded diff_hunk and patch metadata without git."
  (let* ((tmp (make-temp-file "md-patch-findings-" t))
         (magit-dash-review-directory tmp)
         (patch-file (expand-file-name "change.patch" tmp))
         (json-file (expand-file-name "patches/test.json" tmp))
         (data (make-hash-table :test #'equal))
         (ds (make-hash-table :test #'equal))
         (c (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (make-directory (file-name-directory json-file) t)
          (with-temp-file patch-file
            (insert magit-dash-patch-review-test--sample))
          (setf (map-elt ds "kind") "patch-file"
                (map-elt ds "patch_path") patch-file
                (map-elt c "id") "p1"
                (map-elt c "path") "src/foo.el"
                (map-elt c "lines") [11 11]
                (map-elt c "diff_side") "LEFT"
                (map-elt c "kind") "redline"
                (map-elt c "severity") "high"
                (map-elt c "suggestion") "  (fallback)"
                (map-elt c "author") "reviewer"
                (map-elt c "body") "Restore fallback"
                (map-elt c "replies") []
                (map-elt data "format") "diff-review/1"
                (map-elt data "base") "patch"
                (map-elt data "diff_source") ds
                (map-elt data "viewed") (make-hash-table :test #'equal)
                (map-elt data "comments") (vector c))
          (magit-dash-review-json-write-file json-file data)
          (let* ((findings (magit-dash-review-extract-findings json-file t))
                 (f (car findings))
                 (prompt (magit-dash-review--format-remediation-prompt findings json-file)))
            (should (= (length findings) 1))
            (should (equal (plist-get f :diff-side) "LEFT"))
            (should (equal (plist-get f :kind) "redline"))
            (should (equal (plist-get f :severity) "high"))
            (should (equal (plist-get f :suggestion) "  (fallback)"))
            (should (string-match-p "old-impl" (plist-get f :hunk)))
            (should (string-match-p "magit_dash_review_reply" prompt))
            (should-not (string-match-p "emacsclient" prompt))))
      (delete-directory tmp t))))

(ert-deftest magit-dash-patch-review/digest-mismatch-warns ()
  "Opening a modified patch warns about patch_sha256 mismatch."
  (let* ((tmp (make-temp-file "md-patch-digest-" t))
         (magit-dash-review-directory tmp)
         (patch-file (expand-file-name "change.patch" tmp))
         buf warnings)
    (unwind-protect
        (progn
          (with-temp-file patch-file
            (insert magit-dash-patch-review-test--sample))
          (save-window-excursion
            (setq buf (magit-dash-patch-review-file patch-file)))
          (let ((json-file (buffer-local-value 'magit-dash-patch-review--file buf)))
            (kill-buffer buf)
            (with-temp-file patch-file
              (insert (concat magit-dash-patch-review-test--sample "+extra\n")))
            (magit-dash-test-capturing-warnings warnings
              (save-window-excursion
                (setq buf (magit-dash-patch-review-open json-file)))
              (should (seq-some (lambda (w) (string-match-p "digest changed" w)) warnings)))))
      (when (buffer-live-p buf) (kill-buffer buf))
      (delete-directory tmp t))))

(provide 'test-magit-dash-patch-review)
;;; test-magit-dash-patch-review.el ends here
