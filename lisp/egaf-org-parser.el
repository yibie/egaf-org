;;; egaf-org-parser.el --- Fast single-pass Org block & inline parser -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Fast single-pass Org-mode parser that converts an Org buffer or string into
;; typed block plists with exact buffer offsets (`:beg' and `:end') for atomic
;; writeback, plus rich inline span lists for `egaf-rich-text'.
;;
;; Deliberately avoids `org-element-parse-buffer' so 10,000+ line documents
;; parse in tens of milliseconds without blocking interactive GPU frames.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

;;;; Default TODO keywords

(defconst egaf-org-parser-default-todo '("TODO" "NEXT" "WAITING" "HOLD")
  "Default active TODO keywords when buffer does not declare `#+TODO:'.")

(defconst egaf-org-parser-default-done '("DONE" "CANCELLED" "CANCELED")
  "Default completed TODO keywords when buffer does not declare `#+TODO:'.")

;;;; Image & Link Helpers

(defconst egaf-org-parser-image-extensions
  '("png" "jpg" "jpeg" "gif" "webp" "svg" "bmp" "avif")
  "File extensions recognized as inline images.")

(defun egaf-org-parser--image-path-p (target)
  "Return non-nil when link TARGET points to an image file or image URL."
  (when (and (stringp target) (not (string-empty-p target)))
    (let* ((clean (replace-regexp-in-string "^file:" "" target))
           (no-query (car (split-string clean "[?#]")))
           (ext (downcase (or (file-name-extension no-query) ""))))
      (member ext egaf-org-parser-image-extensions))))

(defun egaf-org-parser--resolve-image-path (target base-dir)
  "Resolve image TARGET against BASE-DIR, keeping http(s) URLs verbatim."
  (let ((clean (replace-regexp-in-string "^file:" "" (string-trim target))))
    (cond
     ((string-match-p "\\`https?://" clean) clean)
     ((file-name-absolute-p clean) (expand-file-name clean))
     (base-dir (expand-file-name clean base-dir))
     (t clean))))

;;;; Inline Markup Parser

(defconst egaf-org-parser--inline-regexp
  (concat
   ;; 1: Org link [[target][label]] or [[target]]
   "\\(\\[\\[\\([^]\n]+\\)\\]\\(?:\\[\\([^]\n]+\\)\\]\\)?\\]\\)"
   "\\|"
   ;; 4: Active timestamp <2026-12-13 ...>
   "\\(<[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}[^>\n]*>\\)"
   "\\|"
   ;; 5: Inactive timestamp [2026-12-13 ...]
   "\\(\\[[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}[^]\n]*\\]\\)"
   "\\|"
   ;; 6: Inline LaTeX \(...\)
   "\\(\\\\(\\([^\n]+?\\)\\\\)\\)"
   "\\|"
   ;; 8: Inline LaTeX $...$ (non-space boundaries)
   "\\(\\$\\([^ \t\n$][^$\n]*?\\)\\$\\)"
   "\\|"
   ;; 10: Code ~...~ or =...=
   "\\([~=]\\([^ \t\n~=]\\(?:[^~\n=]*?[^ \t\n~=]\\)?\\)[~=]\\)"
   "\\|"
   ;; 12: Bold *...*
   "\\(\\*\\([^ \t\n*]\\(?:[^*\n]*?[^ \t\n*]\\)?\\)\\*\\)"
   "\\|"
   ;; 14: Italic /.../
   "\\(/\\([^ \t\n/]\\(?:[^/\n]*?[^ \t\n/]\\)?\\)/\\)"
   "\\|"
   ;; 16: Strikethrough +...+
   "\\(\\+\\([^ \t\n+]\\(?:[^+\n]*?[^ \t\n+]\\)?\\)\\+\\)")
  "Combined regexp for fast single-pass Org inline span tokenization.")

(defun egaf-org-parse-inline (text)
  "Parse Org inline markup in TEXT into a list of typed span plists.
Each span is a plist with `:kind' in `(text bold italic code strike link
timestamp latex-inline)'."
  (if (or (null text) (string-empty-p text))
      nil
    (let ((pos 0)
          (len (length text))
          (spans nil))
      (while (< pos len)
        (if (string-match egaf-org-parser--inline-regexp text pos)
            (let ((m-beg (match-beginning 0))
                  (m-end (match-end 0)))
              ;; Guard against mid-word false positives for /italic/ *bold* +strike+
              (let* ((delim-match (or (match-beginning 12)
                                      (match-beginning 14)
                                      (match-beginning 16)))
                     (prev-ch (and (> m-beg 0) (aref text (1- m-beg))))
                     (bad-boundary
                      (and delim-match prev-ch
                           (string-match-p "[[:alnum:]_:]" (char-to-string prev-ch)))))
                (if bad-boundary
                    (progn
                      (push (list :kind 'text :text (substring text pos (1+ m-beg))) spans)
                      (setq pos (1+ m-beg)))
                  (when (> m-beg pos)
                    (push (list :kind 'text :text (substring text pos m-beg)) spans))
                  (cond
                   ((match-beginning 1)
                    (let ((target (match-string 2 text))
                          (label (match-string 3 text)))
                      (push (list :kind 'link
                                  :target target
                                  :label (or label target)
                                  :text (or label target))
                            spans)))
                   ((match-beginning 4)
                    (push (list :kind 'timestamp
                                :text (match-string 4 text)
                                :active t)
                          spans))
                   ((match-beginning 5)
                    (push (list :kind 'timestamp
                                :text (match-string 5 text)
                                :active nil)
                          spans))
                   ((match-beginning 6)
                    (push (list :kind 'latex-inline
                                :text (match-string 7 text))
                          spans))
                   ((match-beginning 8)
                    (push (list :kind 'latex-inline
                                :text (match-string 9 text))
                          spans))
                   ((match-beginning 10)
                    (push (list :kind 'code
                                :text (match-string 11 text))
                          spans))
                   ((match-beginning 12)
                    (push (list :kind 'bold
                                :text (match-string 13 text))
                          spans))
                   ((match-beginning 14)
                    (push (list :kind 'italic
                                :text (match-string 15 text))
                          spans))
                   ((match-beginning 16)
                    (push (list :kind 'strike
                                :text (match-string 17 text))
                          spans)))
                  (setq pos m-end))))
          (push (list :kind 'text :text (substring text pos len)) spans)
          (setq pos len)))
      (nreverse spans))))

;;;; Heading Parser

(defun egaf-org-parser--parse-heading (line beg end line-no todo-kws done-kws)
  "Parse Org heading LINE at BEG..END (LINE-NO) using TODO-KWS and DONE-KWS."
  (when (string-match "\\`\\(\\*+\\)[ \t]+\\(.*\\)\\'" line)
    (let* ((level (length (match-string 1 line)))
           (rest (string-trim-right (match-string 2 line)))
           (tags nil)
           (todo nil)
           (done-p nil)
           (priority nil)
           (all-kws (append todo-kws done-kws)))
      ;; Extract trailing :tag1:tag2:
      (when (string-match "[ \t]+:\\([[:alnum:]_@#%:]+\\):\\'" rest)
        (let ((tag-beg (match-beginning 0))
              (tag-str (match-string 1 rest)))
          (setq tags (split-string tag-str ":" t))
          (setq rest (string-trim-right (substring rest 0 tag-beg)))))
      ;; Extract leading TODO keyword
      (when (string-match "\\`\\([A-Z][A-Z0-9_-]*\\)\\(?:[ \t]+\\(.*\\)\\|\\'\\)" rest)
        (let ((cand (match-string 1 rest)))
          (when (member cand all-kws)
            (setq todo cand)
            (setq done-p (and (member cand done-kws) t))
            (setq rest (or (match-string 2 rest) "")))))
      ;; Extract leading priority [#A]
      (when (string-match "\\`\\[#\\([A-Za-z0-9]\\)\\][ \t]*\\(.*\\)\\'" rest)
        (setq priority (upcase (match-string 1 rest)))
        (setq rest (match-string 2 rest)))
      (list :type 'heading
            :level (min level 6)
            :todo todo
            :done-p done-p
            :priority priority
            :title rest
            :spans (egaf-org-parse-inline rest)
            :tags tags
            :raw line
            :beg beg
            :end end
            :line line-no))))

;;;; Table Parser

(defun egaf-org-parser--split-table-row (line)
  "Split an Org table row LINE into trimmed cell strings."
  (let* ((trimmed (string-trim line))
         (inner (if (string-prefix-p "|" trimmed) (substring trimmed 1) trimmed))
         (inner (if (string-suffix-p "|" inner)
                    (substring inner 0 (1- (length inner)))
                  inner)))
    (mapcar #'string-trim (split-string inner "|"))))

(defun egaf-org-parser--parse-table (lines beg end line-no tblfm)
  "Parse raw Org table LINES (BEG..END, LINE-NO, optional TBLFM) into a block."
  (let ((parsed-rows nil)
        (has-hline nil)
        (hline-idx nil)
        (idx 0))
    (dolist (ln lines)
      (if (string-match-p "\\`[ \t]*|[-+]+|[ \t]*\\'" ln)
          (unless has-hline
            (setq has-hline t)
            (setq hline-idx idx))
        (push (egaf-org-parser--split-table-row ln) parsed-rows)
        (setq idx (1+ idx))))
    (setq parsed-rows (nreverse parsed-rows))
    (let* ((ncols (apply #'max 0 (mapcar #'length parsed-rows)))
           (headers (if (and has-hline (= hline-idx 1) parsed-rows)
                        (car parsed-rows)
                      (cl-loop for i from 1 to ncols
                               collect (format "Col %d" i))))
           (data-rows (if (and has-hline (= hline-idx 1))
                          (cdr parsed-rows)
                        parsed-rows))
           (row-plists nil)
           (row-id 0))
      ;; Normalize header count
      (when (< (length headers) ncols)
        (setq headers (append headers
                              (cl-loop for i from (1+ (length headers)) to ncols
                                       collect (format "Col %d" i)))))
      (dolist (r data-rows)
        (setq row-id (1+ row-id))
        (let ((cells (cl-loop for c from 0 below ncols
                              collect (or (nth c r) "")))
              (pl nil))
          (cl-loop for c from (1- ncols) downto 0 do
                   (setq pl (cons (intern (format ":c%d" c))
                                  (cons (nth c cells) pl))))
          (push (append (list :id row-id :cells cells) pl) row-plists)))
      (list :type 'table
            :headers headers
            :rows (nreverse row-plists)
            :ncols ncols
            :tblfm tblfm
            :raw (string-join (if tblfm (append lines (list tblfm)) lines) "\n")
            :beg beg
            :end end
            :line line-no))))

;;;; Callout Detection inside Quote Blocks

(defun egaf-org-parser--detect-callout (kind body)
  "Detect Craft/GitHub-style callout prefix like `[!TIP]' in quote BODY.
Returns `(EFFECTIVE-KIND TITLE CLEAN-BODY)'."
  (if (and (eq kind 'quote)
           (string-match "\\`[ \t]*\\[!\\(NOTE\\|TIP\\|IMPORTANT\\|WARNING\\|CAUTION\\)\\][ \t]*\\([^\n]*\\)\n?\\(\\(?:.\\|\n\\)*\\)\\'" body))
      (let* ((tag (downcase (match-string 1 body)))
             (title (string-trim (match-string 2 body)))
             (rest (string-trim (match-string 3 body))))
        (list (intern tag)
              (if (string-empty-p title) (capitalize tag) title)
              rest))
    (list kind nil (string-trim body))))

;;;; Main Single-Pass Buffer Parser

(defun egaf-org-parser--parse-todo-keyword-line (val)
  "Parse `#+TODO: TODO NEXT | DONE CANCELLED' value VAL into `(ACTIVE . DONE)'."
  (let* ((parts (split-string val "|"))
         (clean (lambda (s)
                  (mapcar (lambda (tok)
                            (replace-regexp-in-string "([^)]*)\\'" "" tok))
                          (split-string (string-trim (or s "")) "[ \t]+" t)))))
    (if (= (length parts) 2)
        (cons (funcall clean (car parts))
              (funcall clean (cadr parts)))
      (cons (funcall clean (car parts)) nil))))

(defcustom egaf-org-stream-threshold 524288
  "Buffer character count above which `egaf-org' uses two-tier streaming mode.
Default is 512K characters (~0.5–1 MB): builds a full TOC via fast C-level
regexp scanning and parses only the active ~24 KB reading chunk on demand."
  :type 'integer
  :group 'egaf-org)

(defcustom egaf-org-stream-chunk-chars 24000
  "Target character size for each on-demand parsed chunk in streaming mode."
  :type 'integer
  :group 'egaf-org)

(defun egaf-org-parse-buffer (&optional buffer)
  "Parse Org BUFFER (defaults to current buffer) into a document plist.
Automatically switches to two-tier streaming mode when BUFFER exceeds
`egaf-org-stream-threshold' characters."
  (with-current-buffer (or buffer (current-buffer))
    (if (> (buffer-size) egaf-org-stream-threshold)
        (egaf-org-parse-buffer-stream (current-buffer) (point-min))
      (egaf-org-parse-region (current-buffer) (point-min) (point-max)))))

(defun egaf-org-parse-region (buffer beg end &optional todo-override done-override)
  "Parse Org BUFFER strictly within region BEG..END into a document plist.
Fast single-pass line scanner; preserves exact global `:beg' / `:end' positions."
  (with-current-buffer (or buffer (current-buffer))
    (save-excursion
      (save-restriction
        (narrow-to-region (max (point-min) beg) (min (point-max) end))
        (goto-char (point-min))
        (let* ((base-dir (and buffer-file-name
                              (file-name-directory buffer-file-name)))
               (title nil)
               (subtitle nil)
               (author nil)
               (date nil)
               (keywords nil)
               (todo-kws (copy-sequence (or todo-override egaf-org-parser-default-todo)))
               (done-kws (copy-sequence (or done-override egaf-org-parser-default-done)))
               (custom-todo-seen nil)
               (blocks nil)
               (toc nil)
               (next-id 0)
               (pending-caption nil)
               (pending-name nil)
               (word-count 0)
               (heading-count 0)
               (todo-count 0)
               (done-count 0)
               (line-no (line-number-at-pos (point-min) t)))
          (cl-labels
              ((emit (blk)
                 (setq next-id (1+ next-id))
                 (let ((b (plist-put blk :id next-id)))
                   (push b blocks)
                   (when (eq (plist-get b :type) 'heading)
                     (setq heading-count (1+ heading-count))
                     (push b toc)
                     (when (plist-get b :todo)
                       (if (plist-get b :done-p)
                           (setq done-count (1+ done-count))
                         (setq todo-count (1+ todo-count)))))
                   b))
               (count-words (str)
                 (when (stringp str)
                   (setq word-count
                         (+ word-count
                            (length (split-string str "[ \t\n]+" t)))))))
            (while (not (eobp))
              (let* ((line-beg (point))
                     (line-end (line-end-position))
                     (line (buffer-substring-no-properties line-beg line-end))
                     (cur-line line-no))
                (cond
                 ;; 1. Blank line
                 ((string-match-p "\\`[ \t]*\\'" line)
                  (setq pending-caption nil pending-name nil)
                  (forward-line 1)
                  (setq line-no (1+ line-no)))

                 ;; 2. Comment line (# ...)
                 ((string-match-p "\\`[ \t]*#\\(?:[ \t]\\|\\'\\)" line)
                  (forward-line 1)
                  (setq line-no (1+ line-no)))

                 ;; 3. Org heading (* Heading)
                 ((string-match-p "\\`\\*+[ \t]+" line)
                  (setq pending-caption nil pending-name nil)
                  (let ((h (egaf-org-parser--parse-heading
                            line line-beg line-end cur-line todo-kws done-kws)))
                    (when h
                      (count-words (plist-get h :title))
                      (emit h)))
                  (forward-line 1)
                  (setq line-no (1+ line-no)))

                 ;; 4. Horizontal rule (-----)
                 ((string-match-p "\\`[ \t]*-----+\\s-*\\'" line)
                  (setq pending-caption nil pending-name nil)
                  (emit (list :type 'hr :raw line :beg line-beg :end line-end :line cur-line))
                  (forward-line 1)
                  (setq line-no (1+ line-no)))

                 ;; 5. #+BEGIN_... blocks (src, quote, example, verse, export, tip/note/warning)
                 ((let ((case-fold-search t))
                    (string-match "\\`[ \t]*#\\+begin_\\([a-z0-9_-]+\\)[ \t]*\\(.*\\)\\'" line))
                  (let* ((blk-kind (downcase (match-string 1 line)))
                         (blk-args (string-trim (match-string 2 line)))
                         (blk-beg line-beg)
                         (blk-end line-end)
                         (body-lines nil)
                         (end-re (format "\\`[ \t]*#\\+end_%s[ \t]*\\'" (regexp-quote blk-kind)))
                         (found-end nil))
                    (forward-line 1)
                    (setq line-no (1+ line-no))
                    (while (and (not (eobp)) (not found-end))
                      (let* ((lb (point))
                             (le (line-end-position))
                             (ln (buffer-substring-no-properties lb le))
                             (case-fold-search t))
                        (if (string-match-p end-re ln)
                            (progn
                              (setq blk-end le found-end t)
                              (forward-line 1)
                              (setq line-no (1+ line-no)))
                          (push ln body-lines)
                          (setq blk-end le)
                          (forward-line 1)
                          (setq line-no (1+ line-no)))))
                    (let ((body (string-join (nreverse body-lines) "\n"))
                          (raw (buffer-substring-no-properties blk-beg blk-end)))
                      (cond
                       ((string= blk-kind "src")
                        (let* ((parts (split-string blk-args "[ \t]+" t))
                               (lang (or (car parts) "text"))
                               (hargs (string-join (cdr parts) " ")))
                          (emit (list :type 'src
                                      :lang lang
                                      :header-args hargs
                                      :code body
                                      :name pending-name
                                      :caption pending-caption
                                      :raw raw
                                      :beg blk-beg
                                      :end blk-end
                                      :line cur-line))))
                       ((and (string= blk-kind "export")
                             (string-match-p "\\`latex" (downcase blk-args)))
                        (emit (list :type 'latex
                                    :formula (string-trim body)
                                    :display t
                                    :raw raw
                                    :beg blk-beg
                                    :end blk-end
                                    :line cur-line)))
                       (t
                        (let* ((qkind (pcase blk-kind
                                        ("quote" 'quote)
                                        ("example" 'example)
                                        ("verse" 'verse)
                                        ("tip" 'tip)
                                        ("note" 'note)
                                        ("warning" 'warning)
                                        ("important" 'important)
                                        ("caution" 'caution)
                                        (_ 'quote)))
                               (det (egaf-org-parser--detect-callout qkind body))
                               (eff-kind (nth 0 det))
                               (ctitle (nth 1 det))
                               (clean-body (nth 2 det)))
                          (count-words clean-body)
                          (emit (list :type 'quote
                                      :kind eff-kind
                                      :title (or ctitle
                                                 (and (not (string-empty-p blk-args)) blk-args))
                                      :text clean-body
                                      :spans (egaf-org-parse-inline clean-body)
                                      :raw raw
                                      :beg blk-beg
                                      :end blk-end
                                      :line cur-line))))))
                    (setq pending-caption nil pending-name nil)))

                 ;; 6. Affiliated / document keywords (#+KEY: VAL)
                 ((let ((case-fold-search t))
                    (string-match "\\`[ \t]*#\\+\\([a-z0-9_-]+\\):[ \t]*\\(.*\\)\\'" line))
                  (let ((key (upcase (match-string 1 line)))
                        (val (string-trim (match-string 2 line))))
                    (push (cons key val) keywords)
                    (pcase key
                      ("TITLE" (setq title val))
                      ("SUBTITLE" (setq subtitle val))
                      ("AUTHOR" (setq author val))
                      ("DATE" (setq date val))
                      ("CAPTION" (setq pending-caption val))
                      ("NAME" (setq pending-name val))
                      ((or "TODO" "SEQ_TODO" "TYP_TODO")
                       (let ((parsed (egaf-org-parser--parse-todo-keyword-line val)))
                         (unless custom-todo-seen
                           (setq todo-kws nil done-kws nil custom-todo-seen t))
                         (setq todo-kws (append todo-kws (car parsed)))
                         (setq done-kws (append done-kws (cdr parsed)))))))
                  (forward-line 1)
                  (setq line-no (1+ line-no)))

                 ;; 7. Drawer (:PROPERTIES: ... :END:)
                 ((string-match "\\`[ \t]*:\\([A-Za-z0-9_-]+\\):[ \t]*\\'" line)
                  (let ((dname (upcase (match-string 1 line)))
                        (dbeg line-beg)
                        (dend line-end)
                        (dlines nil)
                        (found-end nil))
                    (if (string= dname "END")
                        (progn
                          (forward-line 1)
                          (setq line-no (1+ line-no)))
                      (forward-line 1)
                      (setq line-no (1+ line-no))
                      (while (and (not (eobp)) (not found-end))
                        (let* ((lb (point))
                               (le (line-end-position))
                               (ln (buffer-substring-no-properties lb le)))
                          (if (string-match-p "\\`[ \t]*:END:[ \t]*\\'" ln)
                              (progn
                                (setq dend le found-end t)
                                (forward-line 1)
                                (setq line-no (1+ line-no)))
                            (push (string-trim ln) dlines)
                            (setq dend le)
                            (forward-line 1)
                            (setq line-no (1+ line-no)))))
                      (emit (list :type 'drawer
                                  :name dname
                                  :lines (nreverse dlines)
                                  :raw (buffer-substring-no-properties dbeg dend)
                                  :beg dbeg
                                  :end dend
                                  :line cur-line)))))

                 ;; 8. Org Table (| ... |)
                 ((string-match-p "\\`[ \t]*|" line)
                  (let ((tbeg line-beg)
                        (tend line-end)
                        (tlines nil)
                        (tblfm nil))
                    (while (and (not (eobp))
                                (string-match-p
                                 "\\`[ \t]*|"
                                 (buffer-substring-no-properties
                                  (point) (line-end-position))))
                      (let ((le (line-end-position)))
                        (push (buffer-substring-no-properties (point) le) tlines)
                        (setq tend le))
                      (forward-line 1)
                      (setq line-no (1+ line-no)))
                    ;; Capture trailing #+TBLFM: lines
                    (while (and (not (eobp))
                                (let ((case-fold-search t))
                                  (string-match-p
                                   "\\`[ \t]*#\\+TBLFM:"
                                   (buffer-substring-no-properties
                                    (point) (line-end-position)))))
                      (let ((le (line-end-position)))
                        (push (buffer-substring-no-properties (point) le) tblfm)
                        (setq tend le))
                      (forward-line 1)
                      (setq line-no (1+ line-no)))
                    (emit (egaf-org-parser--parse-table
                           (nreverse tlines) tbeg tend cur-line
                           (and tblfm (string-join (nreverse tblfm) "\n"))))
                    (setq pending-caption nil pending-name nil)))

                 ;; 9. Display LaTeX block ($$ ... $$ or \[ ... \])
                 ((or (string-match-p "\\`[ \t]*\\$\\$" line)
                      (string-match-p "\\`[ \t]*\\\\\\[" line))
                  (let* ((is-dollar (string-match-p "\\`[ \t]*\\$\\$" line))
                         (lbeg line-beg)
                         (lend line-end)
                         (flines nil)
                         (done-p nil))
                    (if (and is-dollar
                             (string-match "\\`[ \t]*\\$\\$\\(.+\\)\\$\\$[ \t]*\\'" line))
                        (progn
                          (setq flines (list (string-trim (match-string 1 line)))
                                done-p t)
                          (forward-line 1)
                          (setq line-no (1+ line-no)))
                      (let ((first-inner (string-trim
                                          (replace-regexp-in-string
                                           "\\`[ \t]*\\(?:\\$\\$\\|\\\\\\[\\)" "" line))))
                        (unless (string-empty-p first-inner)
                          (push first-inner flines)))
                      (forward-line 1)
                      (setq line-no (1+ line-no))
                      (while (and (not (eobp)) (not done-p))
                        (let* ((le (line-end-position))
                               (ln (buffer-substring-no-properties (point) le)))
                          (setq lend le)
                          (if (string-match-p (if is-dollar "\\$\\$[ \t]*\\'" "\\\\][ \t]*\\'") ln)
                              (let ((inner (string-trim
                                            (replace-regexp-in-string
                                             (if is-dollar "\\$\\$[ \t]*\\'" "\\\\][ \t]*\\'")
                                             "" ln))))
                                (unless (string-empty-p inner) (push inner flines))
                                (setq done-p t))
                            (push ln flines))
                          (forward-line 1)
                          (setq line-no (1+ line-no)))))
                    (emit (list :type 'latex
                                :formula (string-join (nreverse flines) "\n")
                                :display t
                                :raw (buffer-substring-no-properties lbeg lend)
                                :beg lbeg
                                :end lend
                                :line cur-line))
                    (setq pending-caption nil pending-name nil)))

                 ;; 10. Standalone image link ([[file:foo.png]] or [[https://.../a.png]])
                 ((and (string-match "\\`[ \t]*\\[\\[\\([^]\n]+\\)\\]\\(?:\\[\\([^]\n]+\\)\\]\\)?\\][ \t]*\\'" line)
                       (egaf-org-parser--image-path-p (match-string 1 line)))
                  (let* ((target (match-string 1 line))
                         (alt (match-string 2 line))
                         (resolved (egaf-org-parser--resolve-image-path target base-dir)))
                    (emit (list :type 'image
                                :path resolved
                                :target target
                                :alt alt
                                :caption pending-caption
                                :raw line
                                :beg line-beg
                                :end line-end
                                :line cur-line))
                    (setq pending-caption nil pending-name nil)
                    (forward-line 1)
                    (setq line-no (1+ line-no))))

                 ;; 11. List block (- / + / * / 1. / 1) with optional [ ] / [X] / [-])
                 ((string-match "\\`\\([ \t]*\\)\\([-+]\\|[0-9]+[.)]\\)[ \t]+\\(.*\\)\\'" line)
                  (let ((lbeg line-beg)
                        (lend line-end)
                        (ordered (string-match-p "\\`[0-9]" (match-string 2 line)))
                        (items nil))
                    (while (and (not (eobp))
                                (let ((cur (buffer-substring-no-properties
                                            (point) (line-end-position))))
                                  (string-match
                                   "\\`\\([ \t]*\\)\\([-+]\\|[0-9]+[.)]\\)[ \t]+\\(.*\\)\\'"
                                   cur)))
                      (let* ((ibeg (point))
                             (iend (line-end-position))
                             (cur (buffer-substring-no-properties ibeg iend))
                             (indent (length (match-string 1 cur)))
                             (bullet (match-string 2 cur))
                             (body (match-string 3 cur))
                             (checkbox nil)
                             (iline line-no))
                        (when (string-match "\\`\\[\\([ Xx-]\\)\\][ \t]+\\(.*\\)\\'" body)
                          (let ((cb (match-string 1 body)))
                            (setq checkbox (pcase cb
                                             ((or "X" "x") 'checked)
                                             ("-" 'partial)
                                             (_ 'unchecked)))
                            (setq body (match-string 2 body))))
                        (count-words body)
                        (push (list :indent indent
                                    :bullet bullet
                                    :checkbox checkbox
                                    :text body
                                    :spans (egaf-org-parse-inline body)
                                    :beg ibeg
                                    :end iend
                                    :line iline)
                              items)
                        (setq lend iend)
                        (forward-line 1)
                        (setq line-no (1+ line-no))))
                    (emit (list :type 'list
                                :ordered (and ordered t)
                                :items (nreverse items)
                                :raw (buffer-substring-no-properties lbeg lend)
                                :beg lbeg
                                :end lend
                                :line cur-line))
                    (setq pending-caption nil pending-name nil)))

                 ;; 12. Paragraph (coalesce contiguous plain text lines)
                 (t
                  (let ((pbeg line-beg)
                        (pend line-end)
                        (plines (list (string-trim line))))
                    (forward-line 1)
                    (setq line-no (1+ line-no))
                    (while (and (not (eobp))
                                (let ((ln (buffer-substring-no-properties
                                           (point) (line-end-position))))
                                  (not (or (string-match-p "\\`[ \t]*\\'" ln)
                                           (string-match-p "\\`\\*+[ \t]+" ln)
                                           (string-match-p "\\`[ \t]*#\\(?:\\+\\|[ \t]\\|\\'\\)" ln)
                                           (string-match-p "\\`[ \t]*|" ln)
                                           (string-match-p "\\`[ \t]*-----+\\s-*\\'" ln)
                                           (string-match-p "\\`[ \t]*:[A-Za-z0-9_-]+:[ \t]*\\'" ln)
                                           (string-match-p "\\`[ \t]*\\(?:[-+]\\|[0-9]+[.)]\\)[ \t]+" ln)
                                           (string-match-p "\\`[ \t]*\\(?:\\$\\$\\|\\\\\\[\\)" ln)))))
                      (let ((le (line-end-position)))
                        (push (string-trim (buffer-substring-no-properties (point) le)) plines)
                        (setq pend le))
                      (forward-line 1)
                      (setq line-no (1+ line-no)))
                    (let ((text (string-join (nreverse plines) " ")))
                      (count-words text)
                      (emit (list :type 'paragraph
                                  :text text
                                  :spans (egaf-org-parse-inline text)
                                  :raw (buffer-substring-no-properties pbeg pend)
                                  :beg pbeg
                                  :end pend
                                  :line cur-line)))
                    (setq pending-caption nil pending-name nil))))))
            (list :title (or title
                             (and buffer-file-name
                                  (file-name-base buffer-file-name))
                             (buffer-name))
                  :subtitle subtitle
                  :author author
                  :date date
                  :keywords (nreverse keywords)
                  :todo-keywords todo-kws
                  :done-keywords done-kws
                  :blocks (nreverse blocks)
                  :toc (nreverse toc)
                  :stats (list :blocks next-id
                               :headings heading-count
                               :words word-count
                               :todos todo-count
                               :done done-count
                               :chars (buffer-size)))))))))

;;;; Two-Tier Streaming Index & Chunk Parser (for 10MB–100MB Org Books)

(defun egaf-org-parser--chunk-bounds (buf anchor &optional chunk-size)
  "Compute clean `(BEG . END)' bounds in BUF starting near ANCHOR.
Snaps BEG to start of line and extends END to a safe blank-line or heading
boundary so paragraphs and `#+begin_src' blocks are not split mid-line."
  (with-current-buffer buf
    (save-excursion
      (save-restriction
        (widen)
        (let* ((pmin (point-min))
               (pmax (point-max))
               (sz (max 512 (or chunk-size egaf-org-stream-chunk-chars)))
               (beg (progn
                      (goto-char (max pmin (min pmax anchor)))
                      (line-beginning-position)))
               (raw-end (min pmax (+ beg sz)))
               (end raw-end))
          (when (< raw-end pmax)
            (goto-char raw-end)
            ;; Prefer breaking right before next heading or blank line within +4KB
            (if (re-search-forward "\\(?:^\\*+[ \t]+\\|^[ \t]*$\\)"
                                   (min pmax (+ raw-end 4096)) t)
                (setq end (match-beginning 0))
              (setq end (line-end-position)))
            (when (<= end beg)
              (setq end (min pmax (max raw-end (line-end-position))))))
          (cons beg end))))))

(defun egaf-org-parse-buffer-index (buf)
  "Build lightweight metadata + full TOC index for huge Org BUF using C regex.
Scans 16MB in ~40ms and 53MB in ~135ms without parsing body blocks."
  (with-current-buffer buf
    (save-excursion
      (save-restriction
        (widen)
        (let ((title nil)
              (subtitle nil)
              (author nil)
              (date nil)
              (todo-kws (copy-sequence egaf-org-parser-default-todo))
              (done-kws (copy-sequence egaf-org-parser-default-done))
              (custom-todo-seen nil)
              (toc nil)
              (hid 0)
              (pmax (point-max)))
          ;; 1. Scan first 4096 chars for document keywords
          (goto-char (point-min))
          (let ((hdr-lim (min pmax (+ (point-min) 4096)))
                (case-fold-search t))
            (while (re-search-forward "^[ \t]*#\\+\\([a-z0-9_-]+\\):[ \t]*\\(.*\\)$" hdr-lim t)
              (let ((k (upcase (match-string-no-properties 1)))
                    (v (string-trim (match-string-no-properties 2))))
                (pcase k
                  ("TITLE" (setq title v))
                  ("SUBTITLE" (setq subtitle v))
                  ("AUTHOR" (setq author v))
                  ("DATE" (setq date v))
                  ((or "TODO" "SEQ_TODO" "TYP_TODO")
                   (let ((parsed (egaf-org-parser--parse-todo-keyword-line v)))
                     (unless custom-todo-seen
                       (setq todo-kws nil done-kws nil custom-todo-seen t))
                     (setq todo-kws (append todo-kws (car parsed)))
                     (setq done-kws (append done-kws (cdr parsed)))))))))
          ;; 2. Fast C-level heading scan across entire buffer
          (goto-char (point-min))
          (while (re-search-forward "^\\(\\*+\\)[ \t]+\\(.*\\)$" nil t)
            (setq hid (1+ hid))
            (let ((lvl (min 6 (- (match-end 1) (match-beginning 1))))
                  (hbeg (match-beginning 0))
                  (hend (match-end 0))
                  (htitle (string-trim-right (match-string-no-properties 2))))
              (push (list :id hid
                          :type 'heading
                          :level lvl
                          :title htitle
                          :beg hbeg
                          :end hend)
                    toc)))
          (setq toc (nreverse toc))
          (list :title (or title
                           (and buffer-file-name (file-name-base buffer-file-name))
                           (buffer-name))
                :subtitle subtitle
                :author author
                :date date
                :todo-keywords todo-kws
                :done-keywords done-kws
                :toc toc
                :buf-size (buffer-size)
                :headings hid))))))

(defun egaf-org-parse-stream-chunk (buf index anchor)
  "Parse only the active ~24KB chunk around ANCHOR in BUF using cached INDEX."
  (let* ((bounds (egaf-org-parser--chunk-bounds buf anchor))
         (cbeg (car bounds))
         (cend (cdr bounds))
         (chunk-doc (egaf-org-parse-region
                     buf cbeg cend
                     (plist-get index :todo-keywords)
                     (plist-get index :done-keywords)))
         (buf-sz (max 1 (or (plist-get index :buf-size)
                            (with-current-buffer buf (buffer-size)))))
         (pct (min 100 (max 0 (round (* 100.0 (/ (float cbeg) (float buf-sz)))))))
         (cstats (plist-get chunk-doc :stats)))
    (list :title (plist-get index :title)
          :subtitle (plist-get index :subtitle)
          :author (plist-get index :author)
          :date (plist-get index :date)
          :todo-keywords (plist-get index :todo-keywords)
          :done-keywords (plist-get index :done-keywords)
          :toc (plist-get index :toc)
          :blocks (plist-get chunk-doc :blocks)
          :stream-p t
          :stream-index index
          :chunk-beg cbeg
          :chunk-end cend
          :chunk-pct pct
          :buf-size buf-sz
          :stats (list :blocks (or (plist-get cstats :blocks) 0)
                       :headings (or (plist-get index :headings) 0)
                       :words (or (plist-get cstats :words) 0)
                       :todos (or (plist-get cstats :todos) 0)
                       :done (or (plist-get cstats :done) 0)
                       :chars buf-sz))))

(defun egaf-org-parse-buffer-stream (buf &optional anchor)
  "Index huge Org BUF once and parse the initial ~24KB chunk at ANCHOR."
  (let ((idx (egaf-org-parse-buffer-index buf)))
    (egaf-org-parse-stream-chunk buf idx (or anchor (with-current-buffer buf (point-min))))))

(defun egaf-org-parse-string (content &optional file-name)
  "Parse Org string CONTENT (with optional virtual FILE-NAME) into a doc plist."
  (with-temp-buffer
    (insert (or content ""))
    (let ((buffer-file-name file-name))
      (egaf-org-parse-buffer (current-buffer)))))

;;;; Outline Folding Visibility Filter

(defun egaf-org-visible-blocks (blocks collapsed-ids &optional query)
  "Filter BLOCKS by COLLAPSED-IDS (list of heading IDs) and optional search QUERY.
Collapsed headings hide all subsequent blocks until a heading of equal or
higher level (`<= level') appears."
  (let ((q (and (stringp query) (not (string-empty-p (string-trim query)))
                (downcase (string-trim query))))
        (hidden-level nil)
        (out nil))
    (dolist (blk blocks)
      (let ((ty (plist-get blk :type)))
        (if (eq ty 'heading)
            (let ((lvl (plist-get blk :level))
                  (id (plist-get blk :id)))
              ;; Exit collapsed subtree when reaching sibling or ancestor heading
              (when (and hidden-level (<= lvl hidden-level))
                (setq hidden-level nil))
              (unless hidden-level
                (when (or (null q)
                          (string-match-p (regexp-quote q)
                                          (downcase (or (plist-get blk :raw) ""))))
                  (push blk out))
                ;; If this heading itself is collapsed (and no search query active),
                ;; hide its children.
                (when (and (null q) (memq id collapsed-ids))
                  (setq hidden-level lvl))))
          ;; Non-heading block
          (unless hidden-level
            (when (or (null q)
                      (string-match-p (regexp-quote q)
                                      (downcase (or (plist-get blk :raw) ""))))
              (push blk out))))))
    (nreverse out)))

(defun egaf-org-parser-block-at-pos (blocks pos)
  "Find the block in BLOCKS containing buffer position POS, or nearest prior block."
  (cl-block found
    (let ((best nil))
      (dolist (blk blocks)
        (let ((beg (or (plist-get blk :beg) 0))
              (end (or (plist-get blk :end) 0)))
          (cond
           ((and (>= pos beg) (<= pos end))
            (cl-return-from found blk))
           ((< beg pos)
            (setq best blk))
           ((> beg pos)
            (cl-return-from found (or best blk))))))
      best)))

(provide 'egaf-org-parser)
;;; egaf-org-parser.el ends here
