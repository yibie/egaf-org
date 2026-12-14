;;; egaf-org-highlight.el --- Cached Emacs font-lock syntax highlighter -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Fast, cached syntax highlighting for `egaf-org' code blocks using Emacs's
;; built-in `font-lock' major modes.  Each `(LANG . CODE)' snippet is tokenized
;; once into semantic categories (`keyword', `string', `comment', `function',
;; `type', `constant', `variable', `builtin', `plain') per line and cached so
;; subsequent GPU frames incur zero fontification overhead.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defvar egaf-org-highlight--cache (make-hash-table :test 'equal)
  "Cache mapping `(LANG . SHA1)' to list of highlighted lines.
Each line is a list of `(TEXT . CATEGORY)' cons cells.")

(defconst egaf-org-highlight--lang-mode-alist
  '(("emacs-lisp" . emacs-lisp-mode)
    ("elisp"      . emacs-lisp-mode)
    ("lisp"       . lisp-mode)
    ("python"     . python-mode)
    ("py"         . python-mode)
    ("sh"         . sh-mode)
    ("bash"       . sh-mode)
    ("zsh"        . sh-mode)
    ("shell"      . sh-mode)
    ("js"         . js-mode)
    ("javascript" . js-mode)
    ("ts"         . js-mode)
    ("typescript" . js-mode)
    ("json"       . js-mode)
    ("c"          . c-mode)
    ("cpp"        . c++-mode)
    ("c++"        . c++-mode)
    ("css"        . css-mode)
    ("html"       . html-mode)
    ("xml"        . xml-mode)
    ("sql"        . sql-mode)
    ("ruby"       . ruby-mode)
    ("java"       . java-mode)
    ("makefile"   . makefile-mode)
    ("conf"       . conf-mode))
  "Mapping from Org src block language names to built-in Emacs major modes.")

(defun egaf-org-highlight--face-category (face)
  "Map Emacs FACE (symbol or list of symbols) to a semantic token category."
  (let ((f (if (consp face) (car face) face)))
    (cond
     ((null f) 'plain)
     ((memq f '(font-lock-comment-face font-lock-comment-delimiter-face
                font-lock-doc-face))
      'comment)
     ((memq f '(font-lock-string-face font-lock-regexp-grouping-construct
                font-lock-regexp-grouping-backslash))
      'string)
     ((memq f '(font-lock-keyword-face font-lock-negation-char-face))
      'keyword)
     ((memq f '(font-lock-function-name-face font-lock-function-call-face))
      'function)
     ((memq f '(font-lock-type-face))
      'type)
     ((memq f '(font-lock-constant-face font-lock-number-face))
      'constant)
     ((memq f '(font-lock-builtin-face font-lock-preprocessor-face))
      'builtin)
     ((memq f '(font-lock-variable-name-face font-lock-variable-use-face
                font-lock-property-name-face))
      'variable)
     (t 'plain))))

(defun egaf-org-highlight--extract-lines ()
  "Extract highlighted `(TEXT . CATEGORY)' spans per line from current buffer."
  (let ((lines nil)
        (end (point-max))
        (done nil))
    (goto-char (point-min))
    (while (not done)
      (let ((le (line-end-position))
            (pos (point))
            (spans nil))
        (if (= pos le)
            (push (cons " " 'plain) spans)
          (while (< pos le)
            (let* ((next (or (next-single-property-change pos 'face nil le) le))
                   (face (get-text-property pos 'face))
                   (cat (egaf-org-highlight--face-category face))
                   (txt (buffer-substring-no-properties pos next)))
              (if (and spans (eq (cdar spans) cat))
                  (setcar (car spans) (concat (caar spans) txt))
                (push (cons txt cat) spans))
              (setq pos next))))
        (push (nreverse spans) lines)
        (if (>= le end)
            (setq done t)
          (forward-line 1))))
    (nreverse lines)))

(defun egaf-org-highlight-lines (lang code)
  "Return cached list of highlighted lines for CODE in language LANG.
Each element is a list of `(TEXT . CATEGORY)' cons cells."
  (let* ((norm-lang (downcase (string-trim (or lang "text"))))
         (key (cons norm-lang (sha1 (or code ""))))
         (cached (gethash key egaf-org-highlight--cache)))
    (if cached
        cached
      (let* ((mode (cdr (assoc norm-lang egaf-org-highlight--lang-mode-alist)))
             (result
              (if (and mode (fboundp mode) (not (string-empty-p (or code ""))))
                  (condition-case nil
                      (with-temp-buffer
                        (insert code)
                        (delay-mode-hooks (funcall mode))
                        (font-lock-mode 1)
                        (font-lock-ensure)
                        (egaf-org-highlight--extract-lines))
                    (error
                     (mapcar (lambda (l) (list (cons (if (string-empty-p l) " " l) 'plain)))
                             (split-string (or code "") "\n"))))
                (mapcar (lambda (l) (list (cons (if (string-empty-p l) " " l) 'plain)))
                        (split-string (or code "") "\n")))))
        (when (> (hash-table-count egaf-org-highlight--cache) 256)
          (clrhash egaf-org-highlight--cache))
        (puthash key result egaf-org-highlight--cache)
        result))))

(defun egaf-org-highlight-palette (theme dark-p)
  "Return syntax color alist `(CATEGORY . HEX)' matching THEME and DARK-P."
  (let ((is-geek (eq (plist-get theme :name) 'geek)))
    (cond
     (is-geek
      '((keyword  . "#4ade80")
        (string   . "#86efac")
        (comment  . "#4d7a5b")
        (function . "#22d3ee")
        (type     . "#a3e635")
        (constant . "#34d399")
        (builtin  . "#6ee7b7")
        (variable . "#bbf7d0")))
     (dark-p
      '((keyword  . "#c084fc")
        (string   . "#86efac")
        (comment  . "#71717a")
        (function . "#60a5fa")
        (type     . "#fbbf24")
        (constant . "#fb923c")
        (builtin  . "#38bdf8")
        (variable . "#e4e4e7")))
     (t
      '((keyword  . "#7c3aed")
        (string   . "#15803d")
        (comment  . "#6b7280")
        (function . "#1d4ed8")
        (type     . "#b45309")
        (constant . "#c2410c")
        (builtin  . "#0369a1")
        (variable . "#1f2937"))))))

(provide 'egaf-org-highlight)
;;; egaf-org-highlight.el ends here
