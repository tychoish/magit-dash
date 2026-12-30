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
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-helper)
(require 'magit-dash-patch-review)
(require 'magit-dash-mcp)
(require 'hitl-plan)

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

(ert-deftest magit-dash-patch-review/parse-crlf-quoted-diff-u-footer-and-linear ()
  "Parser handles CRLF, quoted C-escaped paths, plain diff -u, format-patch footers, and scales linearly."
  ;; 1. CRLF + quoted path with space, tab, quote, and UTF-8 octal escape.
  (let* ((crlf-diff (concat "diff --git \"a/my dir/file\\t\\\"\\303\\251\\\".el\" \"b/my dir/file\\t\\\"\\303\\251\\\".el\"\r\n"
                            "--- \"a/my dir/file\\t\\\"\\303\\251\\\".el\"\t2026-01-01\r\n"
                            "+++ \"b/my dir/file\\t\\\"\\303\\251\\\".el\"\t2026-01-02\r\n"
                            "@@ -1,2 +1,2 @@\r\n"
                            " ctx\r\n"
                            "-old\r\n"
                            "+new\r\n"
                            "-- \r\n"
                            "2.45.0\r\n"))
         (parsed (magit-dash-patch-review-parse-diff crlf-diff))
         (rm (seq-find (lambda (e) (eq (plist-get e :kind) 'removed)) parsed))
         (footer (aref parsed 7)))
    (should rm)
    (should (equal (plist-get rm :path) "my dir/file\t\"é\".el"))
    (should (equal (plist-get rm :side) "LEFT"))
    (should (eq (plist-get footer :kind) 'other)))
  ;; 2. Plain `diff -u' multi-file patch exits in-hunk when counts hit 0.
  (let* ((plain "--- one.txt\n+++ one.txt\n@@ -1,1 +1,1 @@\n-a\n+b\n--- two.txt\n+++ two.txt\n@@ -1,1 +1,1 @@\n-c\n+d\n")
         (parsed (magit-dash-patch-review-parse-diff plain))
         (second-hdr (aref parsed 5))
         (second-rm (aref parsed 8)))
    (should (eq (plist-get second-hdr :kind) 'file-header))
    (should (equal (plist-get second-hdr :path) "two.txt"))
    (should (eq (plist-get second-rm :kind) 'removed))
    (should (equal (plist-get second-rm :path) "two.txt")))
  ;; 3. Linear time on a 5000-line patch.
  (let* ((lines (make-list 5000 "+line"))
         (big (concat "diff --git a/big.txt b/big.txt\n--- a/big.txt\n+++ b/big.txt\n"
                      "@@ -0,0 +1,5000 @@\n"
                      (string-join lines "\n") "\n"))
         (t0 (float-time))
         (parsed (magit-dash-patch-review-parse-diff big))
         (elapsed (- (float-time) t0)))
    (should (= (plist-get (aref parsed 5003) :new-line) 5000))
    (should (< elapsed 1.0))))

(ert-deftest magit-dash-patch-review/ux-polish-face-regions-multicomment-and-buffer-names ()
  "Verify suggestion face survival, region validation, multi-comment cycling, indent, SHA buffer names, and empty file guard."
  (let* ((tmp (make-temp-file "md-patch-ux-" t))
         (magit-dash-review-directory tmp)
         (dir-a (expand-file-name "a" tmp))
         (dir-b (expand-file-name "b" tmp))
         (pa (expand-file-name "same.patch" dir-a))
         (pb (expand-file-name "same.patch" dir-b))
         (empty-p (expand-file-name "empty.patch" tmp))
         (two-hunk "diff --git a/x.el b/x.el\n--- a/x.el\n+++ b/x.el\n@@ -1,2 +1,2 @@\n-old1\n+new1\n ctx1\n@@ -10,1 +10,1 @@\n-old2\n+new2\n")
         buf-a buf-b)
    (unwind-protect
        (progn
          (make-directory dir-a t)
          (make-directory dir-b t)
          (with-temp-file pa (insert two-hunk))
          (with-temp-file pb (insert (concat two-hunk " \n")))
          (with-temp-file empty-p (insert "  \n"))
          ;; Empty patch rejected.
          (should-error (magit-dash-patch-review-file empty-p) :type 'user-error)
          ;; Same-named patches get distinct buffers with short SHA.
          (save-window-excursion
            (setq buf-a (magit-dash-patch-review-file pa))
            (setq buf-b (magit-dash-patch-review-file pb)))
          (should-not (eq buf-a buf-b))
          (should-not (equal (buffer-name buf-a) (buffer-name buf-b)))
          (should (string-match-p "<[0-9a-f]\\{8\\}>" (buffer-name buf-a)))
          (with-current-buffer buf-a
            ;; Mixed LEFT/RIGHT region rejected.
            (goto-char (point-min))
            (search-forward "-old1")
            (set-mark (line-beginning-position))
            (search-forward "+new1")
            (let ((transient-mark-mode t))
              (activate-mark)
              (should-error (magit-dash-patch-review--anchor-at-point) :type 'user-error)
              (deactivate-mark))
            ;; Multi-hunk region rejected.
            (goto-char (point-min))
            (search-forward "-old1")
            (set-mark (line-beginning-position))
            (search-forward "-old2")
            (let ((transient-mark-mode t))
              (activate-mark)
              (should-error (magit-dash-patch-review--anchor-at-point) :type 'user-error)
              (deactivate-mark))
            ;; Suggestion face survives thread background; multiline reply has hanging indent.
            (let* ((c (make-hash-table :test #'equal))
                   (r (make-hash-table :test #'equal)))
              (setf (map-elt r "author") "bob"
                    (map-elt r "body") "first line\nsecond line"
                    (map-elt c "id") "s1"
                    (map-elt c "path") "x.el"
                    (map-elt c "lines") [1 1]
                    (map-elt c "diff_side") "RIGHT"
                    (map-elt c "kind") "suggestion"
                    (map-elt c "suggestion") "better"
                    (map-elt c "author") "alice"
                    (map-elt c "body") "Consider this"
                    (map-elt c "replies") (vector r))
              (let* ((rendered (magit-dash-patch-review--format-comment c 0))
                     (pos (string-match "better" rendered))
                     (face-prop (get-text-property pos 'face rendered)))
                (should (and (listp face-prop)
                             (memq 'magit-dash-patch-review-suggestion face-prop)))
                (should (string-match-p "    ↳ bob: first line\n      second line" rendered))))
            ;; Multiple comments on same line cycle with N/P and prompt when ambiguous.
            (goto-char (point-min))
            (search-forward "+new1")
            (cl-letf (((symbol-function 'read-string-from-buffer) (lambda (_p _s) "first"))
                      ((symbol-function 'read-string) (lambda (_p) "first")))
              (magit-dash-patch-review-comment))
            (cl-letf (((symbol-function 'read-string-from-buffer) (lambda (_p _s) "second"))
                      ((symbol-function 'read-string) (lambda (_p) "second")))
              (magit-dash-patch-review-comment))
            (should (= (length magit-dash-patch-review--overlays) 2))
            (setq magit-dash-patch-review--active-comment-id nil)
            (let* ((prompted nil)
                   (picked (cl-letf (((symbol-function 'completing-read)
                                      (lambda (_p cands &rest _)
                                        (setq prompted t)
                                        (cadr cands))))
                             (magit-dash-patch-review--comment-id-at-point))))
              (should prompted)
              (should (stringp picked)))
            (let ((id1 (overlay-get (car magit-dash-patch-review--overlays)
                                    'magit-dash-patch-review-comment))
                  (id2 (overlay-get (cadr magit-dash-patch-review--overlays)
                                    'magit-dash-patch-review-comment)))
              (setq magit-dash-patch-review--active-comment-id id1)
              (magit-dash-patch-review-next-comment)
              (should (equal magit-dash-patch-review--active-comment-id id2))
              (magit-dash-patch-review-previous-comment)
              (should (equal magit-dash-patch-review--active-comment-id id1)))))
      (when (buffer-live-p buf-a) (kill-buffer buf-a))
      (when (buffer-live-p buf-b) (kill-buffer buf-b))
      (delete-directory tmp t))))

(ert-deftest magit-dash-patch-review/buffer-commands-live-refresh-escalate-and-journey ()
  "Cover patch-review-buffer, interactive commands, live refresh, escalate, and end-to-end journey."
  (let* ((tmp (make-temp-file "md-patch-e2e-" t))
         (magit-dash-review-directory tmp)
         (repo (magit-dash-test--make-repo))
         (src-buf (generate-new-buffer "*diff-src*"))
         (empty-buf (generate-new-buffer "*diff-empty*"))
         (svc (mcpkit-get-service 'magit-dash))
         (tools (mcpkit-service-tools svc))
         (add-h (mcpkit-tool-handler (gethash "magit_dash_review_add_comment" tools)))
         buf region-buf dispatched-args json-buf escalated-args got)
    (unwind-protect
        (progn
          ;; Empty buffer rejected.
          (with-current-buffer empty-buf (insert "   \n"))
          (should-error (magit-dash-patch-review-buffer empty-buf) :type 'user-error)
          ;; Full buffer snapshot (UTF-8 unix coding).
          (with-current-buffer src-buf
            (insert magit-dash-patch-review-test--sample))
          (save-window-excursion
            (setq buf (magit-dash-patch-review-buffer src-buf "snap")))
          (should (buffer-live-p buf))
          ;; Region snapshot.
          (with-current-buffer src-buf
            (goto-char (point-min))
            (set-mark (point))
            (goto-char (point-max))
            (let ((transient-mark-mode t))
              (activate-mark)
              (save-window-excursion
                (setq region-buf (magit-dash-patch-review-buffer src-buf "snap-reg")))))
          (should (buffer-live-p region-buf))
          (with-current-buffer buf
            (let ((snap (buffer-local-value 'magit-dash-patch-review--patch-file buf))
                  (rf (buffer-local-value 'magit-dash-patch-review--file buf)))
              (should (file-exists-p snap))
              (should-not (string-match-p "\r" (with-temp-buffer
                                                 (insert-file-contents-literally snap)
                                                 (buffer-string))))
              ;; 1. Agent adds a draft redline via MCP -> live refresh updates buffer!
              (funcall add-h
                       (list :review_file rf
                             :path "src/foo.el"
                             :lines [11 11]
                             :diff_side "LEFT"
                             :kind "redline"
                             :suggestion "  (keep-old)"
                             :severity "high"
                             :body "Agent redline")
                       (lambda (e r) (setq got (list e r))))
              (should (null (car got)))
              (should (= (length magit-dash-patch-review--overlays) 1))
              ;; 2. Human reply with auto-resolve = t leaves resolved omitted.
              (goto-char (point-min))
              (search-forward "-  (old-impl)")
              (let ((magit-dash-review-agent-auto-resolve t))
                (cl-letf (((symbol-function 'read-string-from-buffer) (lambda (_p _s) "Human reply"))
                          ((symbol-function 'read-string) (lambda (_p) "Human reply")))
                  (magit-dash-patch-review-reply)))
              (let* ((data (magit-dash-review-json-read-file rf))
                     (c0 (aref (map-elt data "comments") 0)))
                (should (= (length (map-elt c0 "replies")) 1))
                (should-not (map-contains-key c0 "resolved")))
              ;; 3. External append-reply triggers live refresh on patch-review buffer.
              (let ((cid (map-elt (aref (map-elt magit-dash-patch-review--data "comments") 0) "id")))
                (magit-dash-review-append-reply rf cid "agent-shell" "Follow-up reply" 'keep)
                (let ((ov-str (overlay-get (car magit-dash-patch-review--overlays) 'after-string)))
                  (should (string-match-p "Follow-up reply" ov-str))))
              ;; 4. Comment-file, suggest, open-json, send-to-agent, stage-hitl, refresh, delete.
              (goto-char (point-min))
              (search-forward "diff --git")
              (cl-letf (((symbol-function 'read-string-from-buffer) (lambda (_p _s) "File note"))
                        ((symbol-function 'read-string) (lambda (_p) "File note")))
                (magit-dash-patch-review-comment-file))
              (goto-char (point-min))
              (search-forward "+  (new-impl)")
              (cl-letf (((symbol-function 'read-string-from-buffer) (lambda (p _s) (if (string-match-p "Suggested" p) "  (better)" "Use better")))
                        ((symbol-function 'read-string) (lambda (p) (if (string-match-p "Suggested" p) "  (better)" "Use better"))))
                (magit-dash-patch-review-suggest))
              (should (= (length magit-dash-patch-review--overlays) 3))
              ;; Navigation across distinct lines (file comment sits on line 1).
              (goto-char (point-min))
              (setq magit-dash-patch-review--active-comment-id nil)
              (should-error (magit-dash-patch-review-previous-comment) :type 'user-error)
              (magit-dash-patch-review-next-comment)
              (magit-dash-patch-review-next-comment)
              (should-error (magit-dash-patch-review-next-comment) :type 'user-error)
              (magit-dash-patch-review-previous-comment)
              (magit-dash-patch-review-previous-comment)
              (should-error (magit-dash-patch-review-previous-comment) :type 'user-error)
              ;; open-json.
              (save-window-excursion
                (setq json-buf (magit-dash-patch-review-open-json)))
              (should (equal (buffer-file-name json-buf) rf))
              ;; send-to-agent & stage-hitl.
              (cl-letf (((symbol-function 'magit-dash-review-send-to-agent)
                         (lambda (mode f) (setq dispatched-args (list mode f)))))
                (magit-dash-patch-review-send-to-agent 'workflow)
                (should (equal dispatched-args (list 'workflow rf))))
              (let ((plan (let ((hitl-plan-directory (expand-file-name "plans" tmp))
                                (hitl-plan--store (make-hash-table :test #'equal)))
                            (magit-dash-patch-review-stage-hitl))))
                (should plan)
                (should (eq (hitl-plan-domain plan) 'code-review)))
              ;; extract-findings + remediation prompt preserves LEFT redline & suggestion.
              (let* ((findings (magit-dash-review-extract-findings rf nil))
                     (prompt (magit-dash-review--format-remediation-prompt findings rf)))
                (should (string-match-p "side: LEFT" prompt))
                (should (string-match-p "kind: redline" prompt))
                (should (string-match-p "severity: high" prompt))
                (should (string-match-p "keep-old" prompt)))
              ;; delete-comment.
              (goto-char (point-min))
              (search-forward "+  (new-impl)")
              (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
                (magit-dash-patch-review-delete-comment))
              (should (= (length magit-dash-patch-review--overlays) 2))
              ;; escalate refusal (base is "patch").
              (cl-letf (((symbol-function 'diff-review-find-file)
                         (lambda (&rest args) (setq escalated-args args))))
                (should-error (magit-dash-patch-review-escalate) :type 'user-error)
                ;; escalate refusal when base is invalid rev.
                (setf (map-elt magit-dash-patch-review--data "root") repo
                      (map-elt magit-dash-patch-review--data "base") "no-such-rev")
                (should-error (magit-dash-patch-review-escalate) :type 'user-error)
                ;; escalate success with real repo and HEAD base.
                (setf (map-elt magit-dash-patch-review--data "base") "HEAD"
                      (map-elt magit-dash-patch-review--data "head") "HEAD")
                (magit-dash-patch-review-escalate)
                (should (equal escalated-args (list rf repo "HEAD" "HEAD")))))))
      (when (buffer-live-p buf) (kill-buffer buf))
      (when (buffer-live-p region-buf) (kill-buffer region-buf))
      (when (buffer-live-p json-buf) (kill-buffer json-buf))
      (when (buffer-live-p src-buf) (kill-buffer src-buf))
      (when (buffer-live-p empty-buf) (kill-buffer empty-buf))
      (delete-directory tmp t)
      (delete-directory repo t))))

(ert-deftest magit-dash-patch-review/open-rejects-bad-patch-path ()
  "magit-dash-patch-review-open rejects symlinked, TRAMP, and outside patch_path."
  (let* ((tmp (make-temp-file "md-patch-sec-" t))
         (magit-dash-review-directory nil)
         (patches-dir (expand-file-name "patches" tmp))
         (outside-dir (expand-file-name "outside" tmp))
         (outside-patch (expand-file-name "secret.patch" outside-dir))
         (symlink-patch (expand-file-name "link.patch" patches-dir))
         (json-file (expand-file-name "r.json" patches-dir)))
    (unwind-protect
        (progn
          (make-directory patches-dir t)
          (make-directory outside-dir t)
          (with-temp-file outside-patch (insert "diff --git a/x b/x\n"))
          (make-symbolic-link outside-patch symlink-patch)
          (dolist (bad (list symlink-patch outside-patch "/ssh:host:/tmp/x.patch"))
            (with-temp-file json-file
              (insert (format "{\"format\":\"diff-review/1\",\"base\":\"patch\",\"viewed\":{},\"diff_source\":{\"kind\":\"patch-file\",\"patch_path\":%S},\"comments\":[]}\n"
                              bad)))
            (should-error (magit-dash-patch-review-open json-file))))
      (delete-directory tmp t))))

(provide 'test-magit-dash-patch-review)
;;; test-magit-dash-patch-review.el ends here
