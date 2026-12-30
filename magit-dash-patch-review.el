;;; magit-dash-patch-review.el --- Redline arbitrary unified diffs as diff-review/1 JSON -*- lexical-binding: t; -*-

;; Author: tychoish
;; Maintainer: tychoish
;; Version: 0.1
;; Keywords: vc, tools, diff, review

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Read-only unified-diff review front end derived from `diff-mode' with
;; destructive editing/apply keybindings stripped (mirroring
;; `agent-shell-diff-mode').  Stores annotations, LEFT/RIGHT side anchors,
;; embedded `diff_hunk' snippets, suggestions, and replies in standard
;; `diff-review/1' JSON files under `magit-dash-patch-review-dir'.
;;
;; Works on arbitrary `.patch'/`.diff' files, `diff-mode' / `magit-diff-mode'
;; buffers, active regions, and repo-less diffs without modifying
;; `diff-review' or `code-review'.

;;; Code:

(require 'map)
(require 'seq)
(require 'subr-x)
(require 'diff-mode)
(require 'transient)
(require 'logx)
(require 'magit-dash-review-json)
(require 'magit-dash-review)

(defvar magit-dash-review-directory)
(defvar magit-buffer-diff-args)
(defvar magit-buffer-diff-range)
(defvar magit-buffer-revision)

(declare-function diff-review-find-file "diff-review" (file &optional root base head))
(declare-function magit-dash-diffrx--read-body-advice "magit-dash-diffrx" (orig &rest args))
(declare-function magit-dash-review-stage-hitl "magit-dash-review-hitl" (review-file &optional default-op))
(declare-function magit-toplevel "magit-git" (&optional directory))
(declare-function read-string-from-buffer "string-edit" (prompt string))
(declare-function sprite-state-path "sprite" (&optional subpath))

;;; Faces

(defface magit-dash-patch-review-comment-even
  '((((background dark))  :background "#2c2f33" :extend t)
    (((background light)) :background "#efefef" :extend t))
  "Background face for even-indexed inline comment threads."
  :group 'magit-dash-review)

(defface magit-dash-patch-review-comment-odd
  '((((background dark))  :background "#383c42" :extend t)
    (((background light)) :background "#e2e2e2" :extend t))
  "Background face for odd-indexed inline comment threads."
  :group 'magit-dash-review)

(defface magit-dash-patch-review-suggestion
  '((t :inherit diff-added :extend t))
  "Face for structured suggestion replacement lines."
  :group 'magit-dash-review)

;;; Buffer-Local State

(defvar-local magit-dash-patch-review--file nil
  "Absolute path to the backing `diff-review/1' JSON file.")

(defvar-local magit-dash-patch-review--patch-file nil
  "Absolute path to the unified diff file or snapshot shown in this buffer.")

(defvar-local magit-dash-patch-review--data nil
  "Parsed `diff-review/1' hash table for the current buffer.")

(defvar-local magit-dash-patch-review--lines nil
  "Vector of per-line metadata plists from `magit-dash-patch-review-parse-diff'.")

(defvar-local magit-dash-patch-review--overlays nil
  "List of inline comment overlays owned by `magit-dash-patch-review-mode'.")

(defvar-local magit-dash-patch-review--mismatch-warned nil
  "Non-nil after warning about a `patch_sha256' mismatch in this buffer.")

(defvar-local magit-dash-patch-review--active-comment-id nil
  "Comment ID selected when multiple threads share the current line.")

;;; Storage Helpers

(defun magit-dash-patch-review-dir ()
  "Return centralized directory for patch review JSON files and snapshots."
  (file-name-as-directory
   (expand-file-name
    "patches"
    (or (and (boundp 'magit-dash-review-directory) magit-dash-review-directory)
        (if (fboundp 'sprite-state-path)
            (sprite-state-path "magit-dash-review")
          (expand-file-name "magit-dash-review" user-emacs-directory))))))

(defun magit-dash-patch-review--slug (name)
  "Sanitize NAME into a filesystem-safe slug."
  (let ((clean (replace-regexp-in-string
                "\\`-+\\|-+\\'" ""
                (replace-regexp-in-string
                 "[^A-Za-z0-9._-]+" "-"
                 (or name "patch")))))
    (if (string-empty-p clean) "patch" clean)))

(defun magit-dash-patch-review--json-path (slug sha256)
  "Return centralized review JSON path for SLUG and SHA256."
  (expand-file-name
   (format "%s-%s.json"
           (magit-dash-patch-review--slug slug)
           (substring sha256 0 8))
   (magit-dash-patch-review-dir)))

(defun magit-dash-patch-review--snapshot-path (slug sha256)
  "Return centralized immutable patch snapshot path for SLUG and SHA256."
  (expand-file-name
   (format "%s-%s.patch"
           (magit-dash-patch-review--slug slug)
           (substring sha256 0 8))
   (magit-dash-patch-review-dir)))

(defun magit-dash-patch-review--sha256 (text)
  "Return hex SHA-256 digest of UTF-8 TEXT."
  (secure-hash 'sha256 (encode-coding-string (or text "") 'utf-8)))

;;; Unified Diff Parser

(defun magit-dash-patch-review--unescape-c-string (str)
  "Decode git C-style escape sequences inside quoted string STR as UTF-8."
  (let ((len (length str))
        (i 0)
        (bytes nil))
    (while (< i len)
      (let ((ch (aref str i)))
        (if (and (= ch ?\\) (< (1+ i) len))
            (let ((next (aref str (1+ i))))
              (cond
               ((and (>= next ?0) (<= next ?7))
                (let ((end (min len (+ i 4)))
                      (j (+ i 2))
                      (val (- next ?0)))
                  (while (and (< j end)
                              (>= (aref str j) ?0)
                              (<= (aref str j) ?7))
                    (setq val (+ (* val 8) (- (aref str j) ?0))
                          j (1+ j)))
                  (push (logand val #xff) bytes)
                  (setq i j)))
               (t
                (push (pcase next
                        (?n ?\n) (?r ?\r) (?t ?\t) (?b ?\b)
                        (?f ?\f) (?v ?\v) (?a ?\a) (?\\ ?\\)
                        (?\" ?\") (_ next))
                      bytes)
                (setq i (+ i 2)))))
          (if (<= ch #x7f)
              (push ch bytes)
            (seq-do (lambda (b) (push b bytes))
                    (string-to-list (encode-coding-string (string ch) 'utf-8))))
          (setq i (1+ i)))))
    (decode-coding-string (apply #'unibyte-string (nreverse bytes)) 'utf-8)))

(defun magit-dash-patch-review--read-quoted-token (str start)
  "Read a double-quoted token in STR starting at START.
Returns (TOKEN . END-INDEX), or nil if no closing quote exists."
  (let ((len (length str))
        (i (1+ start))
        (escaped nil)
        (done nil))
    (while (and (< i len) (not done))
      (let ((ch (aref str i)))
        (cond
         (escaped (setq escaped nil))
         ((= ch ?\\) (setq escaped t))
         ((= ch ?\") (setq done t)))
        (setq i (1+ i))))
    (when done
      (cons (magit-dash-patch-review--unescape-c-string
             (substring str (1+ start) (1- i)))
            i))))

(defun magit-dash-patch-review--strip-path (raw)
  "Strip git diff `a/'/`b/' prefixes and C quotes from RAW path.
Returns nil for `/dev/null' or empty input."
  (when (and (stringp raw) (not (string-empty-p raw)))
    (let ((unquoted
           (if (string-prefix-p "\"" raw)
               (car (magit-dash-patch-review--read-quoted-token raw 0))
             (car (split-string raw "\t")))))
      (cond
       ((or (null unquoted) (string-empty-p unquoted) (equal unquoted "/dev/null"))
        nil)
       ((or (string-prefix-p "a/" unquoted) (string-prefix-p "b/" unquoted))
        (substring unquoted 2))
       (t unquoted)))))

(defun magit-dash-patch-review--split-diff-git-paths (rest)
  "Split the path pair in REST (text after `diff --git ') into (OLD . NEW)."
  (cond
   ((string-prefix-p "\"" rest)
    (when-let* ((first (magit-dash-patch-review--read-quoted-token rest 0))
                (after (string-trim-left (substring rest (cdr first)))))
      (cons (car first)
            (if (string-prefix-p "\"" after)
                (car (magit-dash-patch-review--read-quoted-token after 0))
              after))))
   ((string-match "\\`\\([^ ]+\\) \\(.+\\)\\'" rest)
    (let ((left (match-string 1 rest))
          (right (match-string 2 rest)))
      (if (and (not (string-prefix-p "\"" right))
               (string-match "\\`\\(a/.+\\) \\(b/.+\\)\\'" rest))
          (cons (match-string 1 rest) (match-string 2 rest))
        (cons left right))))))

(defconst magit-dash-patch-review--hunk-re
  "^@@ -\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? \\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@"
  "Regexp matching unified diff hunk headers.")

(defun magit-dash-patch-review--parse-git-diff-header (line buf-line)
  "Parse a `diff --git' header LINE at BUF-LINE; return (OLD NEW ENTRY)."
  (let* ((pair (magit-dash-patch-review--split-diff-git-paths (substring line 11)))
         (old-path (and pair (magit-dash-patch-review--strip-path (car pair))))
         (new-path (and pair (magit-dash-patch-review--strip-path (cdr pair))))
         (path (or new-path old-path)))
    (list old-path path (list :kind 'file-header :path path :line buf-line))))

(defun magit-dash-patch-review-parse-diff (text)
  "Parse unified diff TEXT into a vector of per-line metadata plists.
Index N corresponds to 1-indexed line (1+ N) of TEXT.  Each plist carries
keys `:kind' (`file-header', `hunk-header', `added', `removed', `context',
`meta', `other'), `:path', `:side' (`LEFT' or `RIGHT' or nil), `:old-line',
`:new-line', `:hunk-header', `:hunk-start', `:hunk-end', and `:line'."
  (let* ((lines (split-string (or text "") "\r?\n"))
         (count (length lines))
         (result (make-vector count nil))
         (current-path nil)
         (old-path nil)
         (old-rem 0)
         (new-rem 0)
         (hunk-header nil)
         (hunk-start nil)
         (hunk-indices nil)
         (old-line 0)
         (new-line 0)
         (idx 0)
         (finalize-hunk
          (lambda (end-idx)
            (when hunk-indices
              (seq-do (lambda (i)
                        (setf (aref result i)
                              (plist-put (aref result i) :hunk-end end-idx)))
                      hunk-indices)
              (setq hunk-indices nil)))))
    (seq-do
     (lambda (line)
       (let* ((buf-line (1+ idx))
              (in-hunk (or (> old-rem 0) (> new-rem 0)))
              (entry nil))
         (cond
          ((and hunk-indices (string-prefix-p "\\ No newline" line))
           (push idx hunk-indices)
           (setq entry (list :kind 'meta
                             :path current-path
                             :hunk-header hunk-header
                             :hunk-start hunk-start
                             :line buf-line)))
          ((string-prefix-p "diff --git " line)
           (funcall finalize-hunk (max 1 idx))
           (let ((parsed (magit-dash-patch-review--parse-git-diff-header line buf-line)))
             (setq old-rem 0
                   new-rem 0
                   hunk-header nil
                   hunk-start nil
                   old-path (nth 0 parsed)
                   current-path (nth 1 parsed)
                   entry (nth 2 parsed))))
          ((and (not in-hunk) (string-prefix-p "--- " line))
           (funcall finalize-hunk (max 1 idx))
           (setq old-path (magit-dash-patch-review--strip-path (substring line 4)))
           (when (and old-path (null current-path))
             (setq current-path old-path))
           (setq entry (list :kind 'file-header :path current-path :line buf-line)))
          ((and (not in-hunk) (string-prefix-p "+++ " line))
           (let ((new-path (magit-dash-patch-review--strip-path (substring line 4))))
             (setq current-path (or new-path old-path current-path)))
           (setq entry (list :kind 'file-header :path current-path :line buf-line)))
          ((and (not in-hunk) (string-prefix-p "Binary files " line))
           (funcall finalize-hunk (max 1 idx))
           (setq entry (list :kind 'meta :path current-path :line buf-line)))
          ((and (not in-hunk) (string-match magit-dash-patch-review--hunk-re line))
           (funcall finalize-hunk (max 1 idx))
           (setq old-line (string-to-number (match-string 1 line))
                 old-rem (if (match-string 2 line) (string-to-number (match-string 2 line)) 1)
                 new-line (string-to-number (match-string 3 line))
                 new-rem (if (match-string 4 line) (string-to-number (match-string 4 line)) 1)
                 hunk-header line
                 hunk-start buf-line
                 hunk-indices (list idx)
                 entry (list :kind 'hunk-header
                             :path current-path
                             :hunk-header hunk-header
                             :hunk-start hunk-start
                             :line buf-line)))
          ((and in-hunk (> old-rem 0) (string-prefix-p "-" line))
           (push idx hunk-indices)
           (setq entry (list :kind 'removed
                             :path current-path
                             :side "LEFT"
                             :old-line old-line
                             :new-line nil
                             :hunk-header hunk-header
                             :hunk-start hunk-start
                             :line buf-line)
                 old-line (1+ old-line)
                 old-rem (1- old-rem)))
          ((and in-hunk (> new-rem 0) (string-prefix-p "+" line))
           (push idx hunk-indices)
           (setq entry (list :kind 'added
                             :path current-path
                             :side "RIGHT"
                             :old-line nil
                             :new-line new-line
                             :hunk-header hunk-header
                             :hunk-start hunk-start
                             :line buf-line)
                 new-line (1+ new-line)
                 new-rem (1- new-rem)))
          ((and in-hunk (> old-rem 0) (> new-rem 0)
                (or (string-prefix-p " " line) (string-empty-p line)))
           (push idx hunk-indices)
           (setq entry (list :kind 'context
                             :path current-path
                             :side "RIGHT"
                             :old-line old-line
                             :new-line new-line
                             :hunk-header hunk-header
                             :hunk-start hunk-start
                             :line buf-line)
                 old-line (1+ old-line)
                 new-line (1+ new-line)
                 old-rem (1- old-rem)
                 new-rem (1- new-rem)))
          (t
           (funcall finalize-hunk (max 1 idx))
           (setq old-rem 0
                 new-rem 0
                 entry (list :kind 'other :path current-path :line buf-line))))
         (setf (aref result idx) entry)
         (setq idx (1+ idx))))
     lines)
    (funcall finalize-hunk count)
    result))

(defun magit-dash-patch-review--slice-hunk (text start-line end-line)
  "Return lines START-LINE through END-LINE (1-indexed inclusive) of TEXT."
  (when (and (stringp text) (integerp start-line) (integerp end-line))
    (let* ((lines (split-string text "\r?\n"))
           (lo (max 0 (1- start-line)))
           (hi (min (length lines) end-line)))
      (when (< lo hi)
        (string-join (seq-subseq lines lo hi) "\n")))))

(defun magit-dash-patch-review-extract-hunk (patch-text path lines &optional side)
  "Extract the unified diff hunk snippet for PATH, LINES, and SIDE from PATCH-TEXT."
  (when (and (stringp patch-text) (stringp path) (not (string-empty-p path)))
    (let* ((parsed (magit-dash-patch-review-parse-diff patch-text))
           (target-side (or side "RIGHT"))
           (first-l (cond
                     ((vectorp lines) (and (>= (length lines) 1) (aref lines 0)))
                     ((consp lines) (car lines))))
           (last-l (cond
                    ((vectorp lines) (and (>= (length lines) 2) (aref lines 1)))
                    ((consp lines) (or (cadr lines) (car lines)))
                    (t first-l)))
           (match (seq-find
                   (lambda (entry)
                     (and (equal (plist-get entry :path) path)
                          (plist-get entry :hunk-start)
                          (if (not (integerp first-l))
                              (eq (plist-get entry :kind) 'hunk-header)
                            (let ((lnum (if (equal target-side "LEFT")
                                            (plist-get entry :old-line)
                                          (plist-get entry :new-line))))
                              (and (integerp lnum)
                                   (>= lnum first-l)
                                   (<= lnum (or last-l first-l)))))))
                   parsed)))
      (when match
        (or (magit-dash-patch-review--slice-hunk
             patch-text
             (plist-get match :hunk-start)
             (or (plist-get match :hunk-end) (plist-get match :hunk-start)))
            "")))))

;;; Anchoring & Comment Formatting

(defun magit-dash-patch-review--entry-at-line (line)
  "Return parsed metadata plist for 1-indexed buffer LINE."
  (when (and magit-dash-patch-review--lines
             (integerp line)
             (>= line 1)
             (<= line (length magit-dash-patch-review--lines)))
    (aref magit-dash-patch-review--lines (1- line))))

(defun magit-dash-patch-review--validate-region-entries (beg-line end-line first)
  "Ensure every line in BEG-LINE..END-LINE shares FIRST's file, hunk, and side."
  (let ((path (plist-get first :path))
        (hunk-start (plist-get first :hunk-start))
        (side (plist-get first :side)))
    (seq-do
     (lambda (line)
       (let ((entry (magit-dash-patch-review--entry-at-line line)))
         (unless (and entry (memq (plist-get entry :kind) '(added removed context)))
           (user-error "Region must stay within a single hunk"))
         (unless (equal (plist-get entry :path) path)
           (user-error "Region cannot span multiple files"))
         (unless (equal (plist-get entry :hunk-start) hunk-start)
           (user-error "Region cannot span multiple hunks"))
         (unless (equal (plist-get entry :side) side)
           (user-error "Region cannot mix LEFT and RIGHT diff lines"))))
     (number-sequence beg-line end-line))))

(defun magit-dash-patch-review--anchor-at-point ()
  "Compute comment anchor plist from point or active region in patch buffer.
Returns (:path PATH :lines [FIRST LAST] :diff-side SIDE :diff-hunk SNIPPET)."
  (let* ((beg (if (use-region-p) (region-beginning) (point)))
         (end (if (use-region-p) (region-end) (point)))
         (beg-line (line-number-at-pos beg))
         (end-line (line-number-at-pos (if (and (use-region-p)
                                                (> end beg)
                                                (= (save-excursion (goto-char end) (point))
                                                   (save-excursion (goto-char end) (line-beginning-position))))
                                           (1- end)
                                         end)))
         (e1 (magit-dash-patch-review--entry-at-line beg-line))
         (e2 (magit-dash-patch-review--entry-at-line end-line)))
    (unless (and e1 (plist-get e1 :path))
      (user-error "Point is not on a file or hunk line"))
    (cond
     ((memq (plist-get e1 :kind) '(added removed context))
      (when (> end-line beg-line)
        (magit-dash-patch-review--validate-region-entries beg-line end-line e1))
      (let* ((side (plist-get e1 :side))
             (line-key (if (equal side "LEFT") :old-line :new-line))
             (l1 (plist-get e1 line-key))
             (l2 (and e2 (plist-get e2 line-key)))
             (first-l (if (and l1 l2) (min l1 l2) l1))
             (last-l (if (and l1 l2) (max l1 l2) l1))
             (hunk (magit-dash-patch-review--slice-hunk
                    (buffer-substring-no-properties (point-min) (point-max))
                    (plist-get e1 :hunk-start)
                    (or (plist-get e1 :hunk-end) (plist-get e1 :hunk-start)))))
        (list :path (plist-get e1 :path)
              :lines (vector first-l last-l)
              :diff-side side
              :diff-hunk (or hunk ""))))
     (t
      (when (and (> end-line beg-line)
                 (or (null e2) (not (equal (plist-get e2 :path) (plist-get e1 :path)))))
        (user-error "Region cannot span multiple files"))
      (list :path (plist-get e1 :path)
            :lines nil
            :diff-side nil
            :diff-hunk nil)))))

(defun magit-dash-patch-review--find-anchor-buf-line (comment)
  "Find 1-indexed buffer line where COMMENT should attach, or nil."
  (let* ((path (map-elt comment "path"))
         (lines (map-elt comment "lines"))
         (side (or (map-elt comment "diff_side") "RIGHT"))
         (first-l (cond
                   ((vectorp lines) (and (>= (length lines) 1) (aref lines 0)))
                   ((consp lines) (car lines))))
         (last-l (cond
                  ((vectorp lines) (and (>= (length lines) 2) (aref lines 1)))
                  ((consp lines) (or (cadr lines) (car lines)))
                  (t first-l)))
         (target-l (or last-l first-l)))
    (cond
     ((not (and (stringp path) (not (string-empty-p path))))
      1)
     ((integerp target-l)
      (let* ((line-key (if (equal side "LEFT") :old-line :new-line))
             (hit (seq-find (lambda (entry)
                              (and (equal (plist-get entry :path) path)
                                   (equal (plist-get entry line-key) target-l)))
                            magit-dash-patch-review--lines)))
        (if hit
            (plist-get hit :line)
          (when-let* ((hdr (seq-find (lambda (entry)
                                       (and (equal (plist-get entry :path) path)
                                            (eq (plist-get entry :kind) 'file-header)))
                                     magit-dash-patch-review--lines)))
            (plist-get hdr :line)))))
     (t
      (when-let* ((hdr (seq-find (lambda (entry)
                                   (and (equal (plist-get entry :path) path)
                                        (eq (plist-get entry :kind) 'file-header)))
                                 magit-dash-patch-review--lines)))
        (plist-get hdr :line))))))

(defun magit-dash-patch-review--comment-face (index)
  "Return alternating comment face for INDEX."
  (cond
   ((and (zerop (mod index 2)) (facep 'magit-dash-diffrx-comment-even))
    'magit-dash-diffrx-comment-even)
   ((zerop (mod index 2))
    'magit-dash-patch-review-comment-even)
   ((facep 'magit-dash-diffrx-comment-odd)
    'magit-dash-diffrx-comment-odd)
   (t
    'magit-dash-patch-review-comment-odd)))

(defun magit-dash-patch-review--format-reply (reply)
  "Format REPLY hash table with hanging indentation for multiline bodies."
  (let* ((r-author (or (map-elt reply "author") "?"))
         (r-lines (split-string (or (map-elt reply "body") "") "\r?\n"))
         (first (format "    ↳ %s: %s" r-author (car r-lines)))
         (rest (cdr r-lines)))
    (if rest
        (concat first "\n"
                (mapconcat (lambda (l) (concat "      " l)) rest "\n"))
      first)))

(defun magit-dash-patch-review--format-comment (comment index)
  "Format COMMENT hash table as a propertized inline thread string with INDEX."
  (let* ((face (magit-dash-patch-review--comment-face index))
         (id (or (map-elt comment "id") "?"))
         (author (or (map-elt comment "author") "reviewer"))
         (body (or (map-elt comment "body") ""))
         (side (map-elt comment "diff_side"))
         (lines (map-elt comment "lines"))
         (path (map-elt comment "path"))
         (kind (map-elt comment "kind"))
         (severity (map-elt comment "severity"))
         (suggestion (map-elt comment "suggestion"))
         (resolved-p (eq (map-elt comment "resolved") t))
         (replies (append (or (map-elt comment "replies") []) nil))
         (loc (cond
               ((and (vectorp lines) (>= (length lines) 2) (/= (aref lines 0) (aref lines 1)))
                (format "%s L%d-%d" (or side "RIGHT") (aref lines 0) (aref lines 1)))
               ((and (vectorp lines) (>= (length lines) 1))
                (format "%s L%d" (or side "RIGHT") (aref lines 0)))
               (path "file")
               (t "review")))
         (badges (string-join
                  (delq nil
                        (list (format "[%s]" loc)
                              (and kind (not (equal kind "comment")) (format "[%s]" kind))
                              (and severity (format "[%s]" severity))
                              (and resolved-p "[resolved]")))
                  " "))
         (header (format "  ▸ %s %s (%s)\n" badges author id))
         (body-lines (mapconcat (lambda (l) (concat "    " l))
                                (split-string body "\r?\n")
                                "\n"))
         (sugg-text (when (and (stringp suggestion) (not (string-empty-p suggestion)))
                      (concat "\n    suggestion:\n"
                              (propertize
                               (mapconcat (lambda (l) (concat "    + " l))
                                          (split-string suggestion "\r?\n")
                                          "\n")
                               'face 'magit-dash-patch-review-suggestion))))
         (reply-text (when replies
                       (concat "\n"
                               (mapconcat #'magit-dash-patch-review--format-reply
                                          replies
                                          "\n"))))
         (full (concat header body-lines (or sugg-text "") (or reply-text "") "\n")))
    (add-face-text-property 0 (length full) face t full)
    full))

;;; Overlay Rendering

(defun magit-dash-patch-review--clear-overlays ()
  "Delete all overlays owned by the current patch review buffer."
  (seq-do #'delete-overlay magit-dash-patch-review--overlays)
  (setq magit-dash-patch-review--overlays nil))

(defun magit-dash-patch-review--check-digest ()
  "Warn once if backing patch digest diverges from `diff_source.patch_sha256'."
  (when (and (not magit-dash-patch-review--mismatch-warned)
             (hash-table-p magit-dash-patch-review--data))
    (let* ((ds (map-elt magit-dash-patch-review--data "diff_source"))
           (expected (and (hash-table-p ds) (map-elt ds "patch_sha256")))
           (actual (magit-dash-patch-review--sha256
                    (buffer-substring-no-properties (point-min) (point-max)))))
      (when (and (stringp expected)
                 (not (string-empty-p expected))
                 (not (equal expected actual)))
        (setq magit-dash-patch-review--mismatch-warned t)
        (logx-warn :cat 'magit-dash.patch-review
                   :msg (format "Patch digest changed (expected %s, got %s); line anchors may be stale"
                                (substring expected 0 (min 8 (length expected)))
                                (substring actual 0 (min 8 (length actual))))
                   :echo t)))))

(defun magit-dash-patch-review--refresh-overlays ()
  "Parse the current patch buffer and render inline comment overlays."
  (magit-dash-patch-review--clear-overlays)
  (setq magit-dash-patch-review--lines
        (magit-dash-patch-review-parse-diff
         (buffer-substring-no-properties (point-min) (point-max))))
  (magit-dash-patch-review--check-digest)
  (let ((comments (append (or (and (hash-table-p magit-dash-patch-review--data)
                                   (map-elt magit-dash-patch-review--data "comments"))
                              [])
                          nil))
        (idx 0))
    (seq-do
     (lambda (comment)
       (let* ((buf-line (or (magit-dash-patch-review--find-anchor-buf-line comment) 1))
              (pos (save-excursion
                     (goto-char (point-min))
                     (forward-line (1- buf-line))
                     (line-end-position)))
              (before-p (not (map-elt comment "lines")))
              (ov-pos (if before-p
                          (save-excursion
                            (goto-char (point-min))
                            (forward-line (1- buf-line))
                            (line-beginning-position))
                        pos))
              (ov (make-overlay ov-pos ov-pos nil t nil))
              (raw-text (magit-dash-patch-review--format-comment comment idx))
              (text (if before-p raw-text (concat "\n" (string-trim-right raw-text "\n")))))
         (overlay-put ov 'magit-dash-patch-review-comment (map-elt comment "id"))
         (overlay-put ov 'evaporate nil)
         (overlay-put ov (if before-p 'before-string 'after-string) text)
         (push ov magit-dash-patch-review--overlays)
         (setq idx (1+ idx))))
     comments)
    (setq magit-dash-patch-review--overlays (nreverse magit-dash-patch-review--overlays))))

;;; JSON Persistence (CAS + omit `resolved' when open)

(defun magit-dash-patch-review--modify-comments (mutator)
  "Apply MUTATOR to the comments vector in the backing JSON with CAS retry.
MUTATOR receives the current comments vector and returns the updated vector."
  (unless magit-dash-patch-review--file
    (user-error "No backing review JSON file"))
  (let ((file magit-dash-patch-review--file)
        (attempt 0)
        (done nil))
    (while (not done)
      (setq attempt (1+ attempt))
      (let* ((pair (magit-dash-review-json-read-with-stamp file))
             (data (car pair))
             (stamp (cdr pair))
             (comments (or (map-elt data "comments") []))
             (updated (funcall mutator comments)))
        (setf (map-elt data "comments") updated)
        (condition-case err
            (progn
              (magit-dash-review-json-write-file file data stamp)
              (setq magit-dash-patch-review--data data
                    done t))
          (magit-dash-review-json-conflict
           (when (>= attempt 3)
             (signal (car err) (cdr err)))))))
    (magit-dash-patch-review--refresh-overlays)))

(defun magit-dash-patch-review--read-body (prompt)
  "Read a non-empty comment or suggestion body with PROMPT."
  (let* ((body (cond
                ((and (fboundp 'magit-dash-diffrx--read-body-advice)
                      (fboundp 'read-string-from-buffer))
                 (magit-dash-diffrx--read-body-advice #'read-string-from-buffer prompt ""))
                ((fboundp 'read-string-from-buffer)
                 (read-string-from-buffer prompt ""))
                (t
                 (read-string prompt))))
         (trimmed (string-trim (or body ""))))
    (when (string-empty-p trimmed)
      (user-error "Comment body cannot be empty"))
    trimmed))

(defun magit-dash-patch-review--comment-ids-at-line ()
  "Return ordered list of comment IDs anchored on the current line."
  (let* ((bol (line-beginning-position))
         (eol (min (1+ (line-end-position)) (point-max)))
         (ovs (seq-filter (lambda (ov)
                            (and (overlay-get ov 'magit-dash-patch-review-comment)
                                 (>= (overlay-start ov) bol)
                                 (< (overlay-start ov) eol)))
                          magit-dash-patch-review--overlays)))
    (seq-map (lambda (ov) (overlay-get ov 'magit-dash-patch-review-comment)) ovs)))

(defun magit-dash-patch-review--comment-id-at-point ()
  "Return comment ID anchored near point, or signal `user-error'.
When multiple threads share the line, uses the active thread or prompts."
  (let ((ids (magit-dash-patch-review--comment-ids-at-line)))
    (cond
     ((null ids)
      (user-error "No comment thread at point"))
     ((null (cdr ids))
      (setq magit-dash-patch-review--active-comment-id (car ids)))
     ((member magit-dash-patch-review--active-comment-id ids)
      magit-dash-patch-review--active-comment-id)
     (t
      (let* ((comments (append (or (and (hash-table-p magit-dash-patch-review--data)
                                        (map-elt magit-dash-patch-review--data "comments"))
                                   [])
                               nil))
             (choices (seq-map
                       (lambda (id)
                         (let* ((c (seq-find (lambda (x) (equal (map-elt x "id") id)) comments))
                                (author (or (and c (map-elt c "author")) "?"))
                                (first-line (car (split-string (or (and c (map-elt c "body")) "") "\r?\n"))))
                           (cons (format "%s — %s: %s" id author first-line) id)))
                       ids))
             (pick (completing-read "Select comment thread: " (seq-map #'car choices) nil t))
             (chosen (cdr (assoc pick choices))))
        (setq magit-dash-patch-review--active-comment-id chosen))))))

(defun magit-dash-patch-review--make-comment (anchor body &optional kind suggestion severity)
  "Build a `diff-review/1' comment hash table from ANCHOR and BODY."
  (let ((c (make-hash-table :test #'equal))
        (now (format-time-string "%FT%T%:z")))
    (setf (map-elt c "id")
          (substring (secure-hash 'sha1 (format "%S-%s-%d" anchor now (random #xffffff))) 0 12))
    (when-let* ((path (plist-get anchor :path)))
      (setf (map-elt c "path") path))
    (when-let* ((lines (plist-get anchor :lines)))
      (setf (map-elt c "lines") lines))
    (when-let* ((side (plist-get anchor :diff-side)))
      (setf (map-elt c "diff_side") side))
    (when-let* ((hunk (plist-get anchor :diff-hunk)))
      (unless (string-empty-p hunk)
        (setf (map-elt c "diff_hunk") hunk)))
    (setf (map-elt c "kind") (or kind "comment"))
    (when (and (stringp suggestion) (not (string-empty-p suggestion)))
      (setf (map-elt c "suggestion") suggestion))
    (when (and (stringp severity) (not (string-empty-p severity)))
      (setf (map-elt c "severity") severity))
    (setf (map-elt c "origin") "local")
    (setf (map-elt c "author") (or user-login-name "reviewer"))
    (setf (map-elt c "at") now)
    (setf (map-elt c "body") body)
    (setf (map-elt c "replies") [])
    c))

;;; Interactive Review Commands

(defun magit-dash-patch-review-comment ()
  "Add an inline comment or LEFT/RIGHT redline at point or active region."
  (interactive)
  (let* ((anchor (magit-dash-patch-review--anchor-at-point))
         (kind (if (equal (plist-get anchor :diff-side) "LEFT") "redline" "comment"))
         (body (magit-dash-patch-review--read-body
                (format "Comment on %s%s: "
                        (plist-get anchor :path)
                        (if-let* ((lines (plist-get anchor :lines)))
                            (format " (%s L%d-%d)"
                                    (plist-get anchor :diff-side)
                                    (aref lines 0) (aref lines 1))
                          ""))))
         (comment (magit-dash-patch-review--make-comment anchor body kind)))
    (when (use-region-p) (deactivate-mark))
    (magit-dash-patch-review--modify-comments
     (lambda (comments) (vconcat comments (vector comment))))))

(defun magit-dash-patch-review-comment-file ()
  "Add a file-only comment (path without lines) for the file at point."
  (interactive)
  (let* ((entry (magit-dash-patch-review--entry-at-line (line-number-at-pos)))
         (path (and entry (plist-get entry :path))))
    (unless path
      (user-error "No file at point"))
    (let* ((anchor (list :path path :lines nil :diff-side nil :diff-hunk nil))
           (body (magit-dash-patch-review--read-body (format "File comment on %s: " path)))
           (comment (magit-dash-patch-review--make-comment anchor body "comment")))
      (magit-dash-patch-review--modify-comments
       (lambda (comments) (vconcat comments (vector comment)))))))

(defun magit-dash-patch-review-suggest ()
  "Add a structured suggestion comment with replacement text at point or region."
  (interactive)
  (let* ((anchor (magit-dash-patch-review--anchor-at-point))
         (replacement (magit-dash-patch-review--read-body "Suggested replacement: "))
         (body (magit-dash-patch-review--read-body "Rationale: "))
         (comment (magit-dash-patch-review--make-comment
                   anchor body "suggestion" replacement)))
    (when (use-region-p) (deactivate-mark))
    (magit-dash-patch-review--modify-comments
     (lambda (comments) (vconcat comments (vector comment))))))

(defun magit-dash-patch-review-reply ()
  "Reply to the comment thread at point."
  (interactive)
  (let* ((id (magit-dash-patch-review--comment-id-at-point))
         (body (magit-dash-patch-review--read-body (format "Reply to %s: " id))))
    (magit-dash-review-append-reply
     magit-dash-patch-review--file id (or user-login-name "reviewer") body 'keep)
    (magit-dash-patch-review-refresh)))

(defun magit-dash-patch-review-toggle-resolved ()
  "Toggle resolved state of the comment thread at point.
Omits the `resolved' key when reopening so unmodified `diff-review' stays clean."
  (interactive)
  (let ((id (magit-dash-patch-review--comment-id-at-point)))
    (magit-dash-patch-review--modify-comments
     (lambda (comments)
       (let ((target (seq-find (lambda (c) (equal (map-elt c "id") id)) comments)))
         (unless target
           (user-error "Comment %s not found" id))
         (if (eq (map-elt target "resolved") t)
             (map-delete target "resolved")
           (setf (map-elt target "resolved") t))
         comments)))))

(defun magit-dash-patch-review-delete-comment ()
  "Delete the comment thread at point after confirmation."
  (interactive)
  (let ((id (magit-dash-patch-review--comment-id-at-point)))
    (when (y-or-n-p (format "Delete comment %s? " id))
      (magit-dash-patch-review--modify-comments
       (lambda (comments)
         (vconcat (seq-remove (lambda (c) (equal (map-elt c "id") id)) comments)))))))

(defun magit-dash-patch-review--sorted-overlays ()
  "Return patch-review overlays sorted by buffer start position."
  (sort (copy-sequence magit-dash-patch-review--overlays)
        (lambda (a b) (< (overlay-start a) (overlay-start b)))))

(defun magit-dash-patch-review-next-comment ()
  "Jump to the next inline comment thread, cycling multiple on one line."
  (interactive)
  (let* ((sorted (magit-dash-patch-review--sorted-overlays))
         (bol (line-beginning-position))
         (eol (min (1+ (line-end-position)) (point-max)))
         (here (seq-filter (lambda (ov)
                             (and (>= (overlay-start ov) bol) (< (overlay-start ov) eol)))
                           sorted))
         (here-ids (seq-map (lambda (ov) (overlay-get ov 'magit-dash-patch-review-comment)) here))
         (cur-pos (and magit-dash-patch-review--active-comment-id
                       (seq-position here-ids magit-dash-patch-review--active-comment-id)))
         (next (cond
                ((and cur-pos (< (1+ cur-pos) (length here)))
                 (nth (1+ cur-pos) here))
                (t
                 (seq-find (lambda (ov) (>= (overlay-start ov) eol)) sorted)))))
    (if next
        (let ((id (overlay-get next 'magit-dash-patch-review-comment)))
          (goto-char (overlay-start next))
          (setq magit-dash-patch-review--active-comment-id id)
          (message "Comment %s" id))
      (user-error "No next comment"))))

(defun magit-dash-patch-review-previous-comment ()
  "Jump to the previous inline comment thread, cycling multiple on one line."
  (interactive)
  (let* ((sorted (magit-dash-patch-review--sorted-overlays))
         (bol (line-beginning-position))
         (eol (min (1+ (line-end-position)) (point-max)))
         (here (seq-filter (lambda (ov)
                             (and (>= (overlay-start ov) bol) (< (overlay-start ov) eol)))
                           sorted))
         (here-ids (seq-map (lambda (ov) (overlay-get ov 'magit-dash-patch-review-comment)) here))
         (cur-pos (and magit-dash-patch-review--active-comment-id
                       (seq-position here-ids magit-dash-patch-review--active-comment-id)))
         (prev (cond
                ((and cur-pos (> cur-pos 0))
                 (nth (1- cur-pos) here))
                (t
                 (car (last (seq-filter (lambda (ov) (< (overlay-start ov) bol)) sorted)))))))
    (if prev
        (let ((id (overlay-get prev 'magit-dash-patch-review-comment)))
          (goto-char (overlay-start prev))
          (setq magit-dash-patch-review--active-comment-id id)
          (message "Comment %s" id))
      (user-error "No previous comment"))))

(defun magit-dash-patch-review-refresh ()
  "Reload backing review JSON and refresh inline overlays."
  (interactive)
  (when (and magit-dash-patch-review--file
             (file-readable-p magit-dash-patch-review--file))
    (setq magit-dash-patch-review--data
          (magit-dash-review-json-read-file magit-dash-patch-review--file)))
  (magit-dash-patch-review--refresh-overlays))

(defun magit-dash-patch-review-send-to-agent (&optional mode)
  "Send unresolved findings from this patch review to an agent."
  (interactive
   (list (cond
          ((equal current-prefix-arg '(16)) 'asq-per-file)
          (current-prefix-arg 'hitl)
          (t 'workflow))))
  (unless magit-dash-patch-review--file
    (user-error "No backing review JSON file"))
  (magit-dash-review-send-to-agent mode magit-dash-patch-review--file))

(defun magit-dash-patch-review-stage-hitl ()
  "Stage unresolved findings from this patch review as a `code-review' HITL plan."
  (interactive)
  (unless magit-dash-patch-review--file
    (user-error "No backing review JSON file"))
  (magit-dash-review-stage-hitl magit-dash-patch-review--file 'send-to-agent))

(defun magit-dash-patch-review-open-json ()
  "Open the backing `diff-review/1' JSON file."
  (interactive)
  (unless magit-dash-patch-review--file
    (user-error "No backing review JSON file"))
  (find-file magit-dash-patch-review--file))

(defun magit-dash-patch-review-escalate ()
  "Escalate this patch review to full `diff-review' when a local git repo matches."
  (interactive)
  (let* ((data magit-dash-patch-review--data)
         (root (and (hash-table-p data) (map-elt data "root")))
         (base (and (hash-table-p data) (map-elt data "base")))
         (head (and (hash-table-p data) (map-elt data "head"))))
    (unless (and (fboundp 'diff-review-find-file)
                 (stringp magit-dash-patch-review--file)
                 (file-readable-p magit-dash-patch-review--file)
                 (stringp root) (file-directory-p root)
                 (zerop (call-process "git" nil nil nil "-C" root
                                      "rev-parse" "--is-inside-work-tree"))
                 (stringp base) (not (string-empty-p base)) (not (equal base "patch"))
                 (zerop (call-process "git" nil nil nil "-C" root
                                      "rev-parse" "--verify" "--end-of-options"
                                      (concat base "^{tree}"))))
      (user-error "Cannot escalate to diff-review: no matching git repository and base revision"))
    (diff-review-find-file magit-dash-patch-review--file root base head)))

;;; Keymap, Transient Menu, and Mode Definition

(defvar-keymap magit-dash-patch-review-mode-map
  :doc "Read-only keymap for `magit-dash-patch-review-mode'."
  "n" #'diff-hunk-next
  "p" #'diff-hunk-prev
  "f" #'diff-file-next
  "b" #'diff-file-prev
  "N" #'magit-dash-patch-review-next-comment
  "P" #'magit-dash-patch-review-previous-comment
  "c" #'magit-dash-patch-review-comment
  "C" #'magit-dash-patch-review-comment-file
  "s" #'magit-dash-patch-review-suggest
  "r" #'magit-dash-patch-review-reply
  "x" #'magit-dash-patch-review-toggle-resolved
  "D" #'magit-dash-patch-review-delete-comment
  "e" #'magit-dash-patch-review-send-to-agent
  "h" #'magit-dash-patch-review-stage-hitl
  "B" #'magit-dash-patch-review-escalate
  "J" #'magit-dash-patch-review-open-json
  "g" #'magit-dash-patch-review-refresh
  "?" #'magit-dash-patch-review-menu
  "q" #'quit-window)

(transient-define-prefix magit-dash-patch-review-menu ()
  "Actions for `magit-dash-patch-review-mode'."
  [["Navigate"
    ("n" "Next hunk"           diff-hunk-next)
    ("p" "Previous hunk"       diff-hunk-prev)
    ("f" "Next file"           diff-file-next)
    ("b" "Previous file"       diff-file-prev)
    ("N" "Next comment"        magit-dash-patch-review-next-comment)
    ("P" "Previous comment"    magit-dash-patch-review-previous-comment)]
   ["Annotate"
    ("c" "Comment / redline"   magit-dash-patch-review-comment)
    ("C" "Comment on file"     magit-dash-patch-review-comment-file)
    ("s" "Suggest replacement" magit-dash-patch-review-suggest)
    ("r" "Reply to thread"     magit-dash-patch-review-reply)
    ("x" "Resolve / reopen"    magit-dash-patch-review-toggle-resolved)
    ("D" "Delete comment"      magit-dash-patch-review-delete-comment)]
   ["Handoff & View"
    ("e" "Send to agent"       magit-dash-patch-review-send-to-agent)
    ("h" "Stage HITL plan"     magit-dash-patch-review-stage-hitl)
    ("B" "Open in diff-review" magit-dash-patch-review-escalate)
    ("J" "Open raw JSON"       magit-dash-patch-review-open-json)
    ("g" "Refresh overlays"    magit-dash-patch-review-refresh)
    ("q" "Quit menu"           transient-quit-one)]])

(define-derived-mode magit-dash-patch-review-mode diff-mode "Patch-Review"
  "Read-only unified-diff reviewer storing annotations in `diff-review/1' JSON.
\\{magit-dash-patch-review-mode-map}"
  ;; Clear parent map every time the mode activates so diff-mode's destructive
  ;; apply/kill/reverse bindings never leak in (same pattern as agent-shell-diff).
  (set-keymap-parent magit-dash-patch-review-mode-map nil)
  (setq buffer-read-only t)
  (setq-local truncate-lines t))

(set-keymap-parent magit-dash-patch-review-mode-map nil)

;;; Entry Points

(defun magit-dash-patch-review--ensure-json (json-file patch-file sha256 kind &optional root base head diff-args)
  "Load existing JSON-FILE or create a new `diff-review/1' file for PATCH-FILE."
  (if (file-exists-p json-file)
      (magit-dash-review-json-read-file json-file)
    (let ((data (make-hash-table :test #'equal))
          (source (make-hash-table :test #'equal)))
      (setf (map-elt source "kind") kind
            (map-elt source "patch_path") (expand-file-name patch-file)
            (map-elt source "patch_sha256") sha256)
      (when diff-args
        (setf (map-elt source "diff_args") (vconcat diff-args)))
      (setf (map-elt data "format") "diff-review/1"
            (map-elt data "root") (or root (file-name-directory (expand-file-name patch-file)))
            (map-elt data "base") (or base "patch")
            (map-elt data "viewed") (make-hash-table :test #'equal)
            (map-elt data "comments") []
            (map-elt data "diff_source") source)
      (when head
        (setf (map-elt data "head") head))
      (make-directory (file-name-directory json-file) t)
      (magit-dash-review-json-write-file json-file data :missing)
      data)))

(defun magit-dash-patch-review--show-buffer (name patch-text json-file patch-file data)
  "Display PATCH-TEXT in a patch-review buffer named NAME.
Backed by JSON-FILE, PATCH-FILE, and parsed DATA."
  (let ((buf (get-buffer-create name)))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert patch-text))
      (magit-dash-patch-review-mode)
      (setq magit-dash-patch-review--file (expand-file-name json-file)
            magit-dash-patch-review--patch-file (expand-file-name patch-file)
            magit-dash-patch-review--data data
            magit-dash-patch-review--mismatch-warned nil)
      (goto-char (point-min))
      (magit-dash-patch-review--refresh-overlays))
    (pop-to-buffer buf)
    buf))

;;;###autoload
(defun magit-dash-patch-review-file (patch-file &optional root)
  "Open unified diff PATCH-FILE in `magit-dash-patch-review-mode'.
Review JSON is stored centrally under `magit-dash-patch-review-dir'."
  (interactive "fPatch or diff file: ")
  (let* ((expanded (expand-file-name patch-file))
         (text (with-temp-buffer
                 (insert-file-contents expanded)
                 (buffer-substring-no-properties (point-min) (point-max))))
         (sha256 (magit-dash-patch-review--sha256 text))
         (slug (file-name-sans-extension (file-name-nondirectory expanded)))
         (json-file (magit-dash-patch-review--json-path slug sha256)))
    (when (string-empty-p (string-trim text))
      (user-error "Patch file is empty: %s" expanded))
    (let ((data (magit-dash-patch-review--ensure-json
                 json-file expanded sha256 "patch-file" root)))
      (magit-dash-patch-review--show-buffer
       (format "*patch-review: %s <%s>*" (file-name-nondirectory expanded) (substring sha256 0 8))
       text json-file expanded data))))

;;;###autoload
(defun magit-dash-patch-review-buffer (&optional buffer name)
  "Snapshot unified diff from BUFFER (or active region) and open for review.
Snapshots both the patch text and its `diff-review/1' JSON centrally under
`magit-dash-patch-review-dir'."
  (interactive)
  (let* ((src (or buffer (current-buffer)))
         (text (with-current-buffer src
                 (if (use-region-p)
                     (buffer-substring-no-properties (region-beginning) (region-end))
                   (buffer-substring-no-properties (point-min) (point-max)))))
         (root (with-current-buffer src
                 (and (fboundp 'magit-toplevel) (ignore-errors (magit-toplevel)))))
         (diff-args (with-current-buffer src
                      (and (boundp 'magit-buffer-diff-args)
                           (listp magit-buffer-diff-args)
                           (copy-sequence magit-buffer-diff-args))))
         (sha256 (magit-dash-patch-review--sha256 text))
         (slug (or name (magit-dash-patch-review--slug (buffer-name src))))
         (snap-file (magit-dash-patch-review--snapshot-path slug sha256))
         (json-file (magit-dash-patch-review--json-path slug sha256)))
    (when (string-empty-p (string-trim text))
      (user-error "Buffer has no diff content to review"))
    (make-directory (file-name-directory snap-file) t)
    (unless (file-exists-p snap-file)
      (let ((coding-system-for-write 'utf-8-unix))
        (with-temp-file snap-file
          (insert text))))
    (let ((data (magit-dash-patch-review--ensure-json
                 json-file snap-file sha256 "buffer" root nil nil diff-args)))
      (magit-dash-patch-review--show-buffer
       (format "*patch-review: %s <%s>*" slug (substring sha256 0 8))
       text json-file snap-file data))))

;;;###autoload
(defun magit-dash-patch-review-open (review-file)
  "Open an existing patch-backed `diff-review/1' REVIEW-FILE."
  (interactive "fReview JSON file: ")
  (let* ((expanded (expand-file-name review-file))
         (data (magit-dash-review-json-read-file expanded))
         (ds (map-elt data "diff_source"))
         (raw-patch (and (hash-table-p ds) (map-elt ds "patch_path")))
         (patch-file (and (stringp raw-patch)
                          (magit-dash-review-json-validate-patch-file
                           raw-patch
                           (magit-dash-review-json-patch-allowed-dirs expanded data)
                           t))))
    (unless patch-file
      (user-error "Review file %s does not reference a valid diff_source.patch_path" expanded))
    (let* ((text (with-temp-buffer
                   (insert-file-contents patch-file)
                   (buffer-substring-no-properties (point-min) (point-max))))
           (sha256 (or (and (stringp (map-elt ds "patch_sha256"))
                            (>= (length (map-elt ds "patch_sha256")) 8)
                            (map-elt ds "patch_sha256"))
                       (magit-dash-patch-review--sha256 text))))
      (when (string-empty-p (string-trim text))
        (user-error "Patch file is empty: %s" patch-file))
      (magit-dash-patch-review--show-buffer
       (format "*patch-review: %s <%s>*" (file-name-nondirectory patch-file) (substring sha256 0 8))
       text expanded patch-file data))))

(provide 'magit-dash-patch-review)
;;; magit-dash-patch-review.el ends here
