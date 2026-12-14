;;; egaf-org-tests.el --- ERT unit tests for egaf-org -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'egaf-org-parser)
(require 'egaf-org-sync)
(require 'egaf-org-skin)
(require 'egaf-org-highlight)

(defconst egaf-org-test--sample
  "#+TITLE: Demo Doc
#+SUBTITLE: Subtitle text
#+AUTHOR: Alice
#+TODO: TODO NEXT | DONE

* TODO [#A] First Section :work:design:
A paragraph with *bold*, /italic/, ~code~, +strike+, and [[https://example.com][Example]].

- [ ] First task
- [X] Done task

#+begin_src emacs-lisp
(+ 1 2)
#+end_src

#+begin_quote
[!TIP] Pro Tip
Stay fast.
#+end_quote

| Name | Score |
|------+-------|
| A    | 98    |
| B    | 95    |

$$
a^2 + b^2 = c^2
$$

* DONE Second Section :ops:
Second body text.
")

;;;; 1. Parser Tests

(ert-deftest egaf-org-test-parse-document-structure ()
  "Verify metadata, headings, TODO/priority/tags, tables, code, callouts, and LaTeX."
  (let* ((doc (egaf-org-parse-string egaf-org-test--sample))
         (blocks (plist-get doc :blocks))
         (toc (plist-get doc :toc))
         (h1 (car toc))
         (h2 (cadr toc)))
    (should (equal (plist-get doc :title) "Demo Doc"))
    (should (equal (plist-get doc :subtitle) "Subtitle text"))
    (should (equal (plist-get doc :author) "Alice"))
    (should (= (length toc) 2))
    ;; Heading 1
    (should (equal (plist-get h1 :todo) "TODO"))
    (should (null (plist-get h1 :done-p)))
    (should (equal (plist-get h1 :priority) "A"))
    (should (equal (plist-get h1 :title) "First Section"))
    (should (equal (plist-get h1 :tags) '("work" "design")))
    ;; Heading 2
    (should (equal (plist-get h2 :todo) "DONE"))
    (should (eq (plist-get h2 :done-p) t))
    ;; Block types present
    (let ((types (mapcar (lambda (b) (plist-get b :type)) blocks)))
      (should (memq 'heading types))
      (should (memq 'paragraph types))
      (should (memq 'list types))
      (should (memq 'src types))
      (should (memq 'quote types))
      (should (memq 'table types))
      (should (memq 'latex types)))
    ;; Callout detection
    (let ((q (cl-find 'quote blocks :key (lambda (b) (plist-get b :type)))))
      (should (eq (plist-get q :kind) 'tip))
      (should (equal (plist-get q :title) "Pro Tip"))
      (should (equal (plist-get q :text) "Stay fast.")))
    ;; Table shape
    (let ((tbl (cl-find 'table blocks :key (lambda (b) (plist-get b :type)))))
      (should (equal (plist-get tbl :headers) '("Name" "Score")))
      (should (= (length (plist-get tbl :rows)) 2))
      (should (equal (plist-get (car (plist-get tbl :rows)) :c0) "A")))))

(ert-deftest egaf-org-test-parse-inline-spans ()
  "Verify inline markup tokenization for bold, italic, code, links, and math."
  (let* ((spans (egaf-org-parse-inline
                 "See *bold*, /ital/, ~fn~, [[https://gnu.org][GNU]], and $x^2$."))
         (kinds (mapcar (lambda (s) (plist-get s :kind)) spans)))
    (should (memq 'bold kinds))
    (should (memq 'italic kinds))
    (should (memq 'code kinds))
    (should (memq 'link kinds))
    (should (memq 'latex-inline kinds))
    (let ((lnk (cl-find 'link spans :key (lambda (s) (plist-get s :kind)))))
      (should (equal (plist-get lnk :target) "https://gnu.org"))
      (should (equal (plist-get lnk :label) "GNU")))))

(ert-deftest egaf-org-test-outline-folding ()
  "Collapsing H1 hides its children until H2 (sibling) appears."
  (let* ((doc (egaf-org-parse-string egaf-org-test--sample))
         (blocks (plist-get doc :blocks))
         (h1-id (plist-get (car (plist-get doc :toc)) :id))
         (vis (egaf-org-visible-blocks blocks (list h1-id))))
    ;; Should keep H1, H2, and H2's paragraph (3 blocks total)
    (should (= (length vis) 3))
    (should (equal (plist-get (nth 0 vis) :title) "First Section"))
    (should (equal (plist-get (nth 1 vis) :title) "Second Section"))))

;;;; 2. Bidirectional Sync & Atomic Writeback Tests

(ert-deftest egaf-org-test-sync-toggle-checkbox ()
  "Toggling a checkbox rewrites exact line in buffer and updates parsed doc."
  (with-temp-buffer
    (insert egaf-org-test--sample)
    (let* ((doc (egaf-org-parse-buffer (current-buffer)))
           (lst (cl-find 'list (plist-get doc :blocks)
                         :key (lambda (b) (plist-get b :type))))
           (item0 (car (plist-get lst :items)))
           (updated (egaf-org-sync-toggle-checkbox (current-buffer) item0))
           (lst2 (cl-find 'list (plist-get updated :blocks)
                          :key (lambda (b) (plist-get b :type)))))
      (should (eq (plist-get (car (plist-get lst2 :items)) :checkbox) 'checked))
      (should (string-match-p "- \\[X\\] First task" (buffer-string))))))

(ert-deftest egaf-org-test-sync-cycle-todo ()
  "Cycling TODO advances TODO -> NEXT -> DONE -> nil in-place."
  (with-temp-buffer
    (insert egaf-org-test--sample)
    (let* ((doc1 (egaf-org-parse-buffer (current-buffer)))
           (h1 (car (plist-get doc1 :toc)))
           (doc2 (egaf-org-sync-cycle-todo (current-buffer) doc1 h1))
           (h1-2 (car (plist-get doc2 :toc)))
           (doc3 (egaf-org-sync-cycle-todo (current-buffer) doc2 h1-2))
           (h1-3 (car (plist-get doc3 :toc)))
           (doc4 (egaf-org-sync-cycle-todo (current-buffer) doc3 h1-3))
           (h1-4 (car (plist-get doc4 :toc))))
      (should (equal (plist-get h1-2 :todo) "NEXT"))
      (should (equal (plist-get h1-3 :todo) "DONE"))
      (should (null (plist-get h1-4 :todo))))))

(ert-deftest egaf-org-test-sync-replace-block ()
  "Replacing a paragraph block writes back cleanly without touching neighbors."
  (with-temp-buffer
    (insert egaf-org-test--sample)
    (let* ((doc1 (egaf-org-parse-buffer (current-buffer)))
           (para (cl-find 'paragraph (plist-get doc1 :blocks)
                          :key (lambda (b) (plist-get b :type))))
           (doc2 (egaf-org-sync-replace-block (current-buffer) para "Updated Craft paragraph.")))
      (should (string-match-p "Updated Craft paragraph\\." (buffer-string)))
      (should (string-match-p "\\* DONE Second Section" (buffer-string)))
      (should (equal (plist-get (cl-find 'paragraph (plist-get doc2 :blocks)
                                         :key (lambda (b) (plist-get b :type)))
                                :text)
                     "Updated Craft paragraph.")))))

;;;; 3. Craft Skin System Tests

(ert-deftest egaf-org-test-skin-registry-and-resolve ()
  "Built-in skins resolve cleanly and `egaf-org-skin-next' cycles them."
  (dolist (sk '(craft bear notion geek editorial minimal))
    (should (memq sk (egaf-org-skin-names))))
  (let ((resolved (egaf-org-skin-resolve 'craft '(:bg "#1e1e2e" :surface "#242436" :text "#cdd6f4"))))
    (should (eq (plist-get resolved :name) 'craft))
    (should (eq (plist-get resolved :sheet-mode) t))
    (should (= (plist-get resolved :max-width) 760.0)))
  (let ((bear (egaf-org-skin-resolve 'bear '(:bg "#ffffff" :text "#18181b")))
        (geek (egaf-org-skin-resolve 'geek '(:bg "#ffffff" :text "#18181b"))))
    (should (equal (plist-get bear :accent) "#d9483b"))
    (should (equal (plist-get geek :canvas-bg) "#070b08"))
    (should (equal (plist-get geek :accent) "#22c55e"))
    (should (eq (plist-get geek :force-mono) t)))
  (should (eq (egaf-org-skin-next 'craft) 'bear)))

(ert-deftest egaf-org-test-block-at-pos ()
  "Verify `egaf-org-parser-block-at-pos' maps source buffer point to exact block."
  (with-temp-buffer
    (insert egaf-org-test--sample)
    (let* ((doc (egaf-org-parse-buffer (current-buffer)))
           (blocks (plist-get doc :blocks)))
      (goto-char (point-min))
      (search-forward "Stay fast.")
      (let ((blk (egaf-org-parser-block-at-pos blocks (point))))
        (should blk)
        (should (eq (plist-get blk :type) 'quote)))
      (goto-char (point-min))
      (search-forward "Second body text")
      (let ((blk (egaf-org-parser-block-at-pos blocks (point))))
        (should blk)
        (should (eq (plist-get blk :type) 'paragraph))))))

(ert-deftest egaf-org-test-syntax-highlight ()
  "Verify cached `font-lock' highlighter tokenizes Emacs Lisp keywords and strings."
  (let* ((lines (egaf-org-highlight-lines "emacs-lisp" "(defun foo (x)\n  \"doc\"\n  (+ x 1))"))
         (cats (cl-mapcan (lambda (ln) (mapcar #'cdr ln)) lines)))
    (should (= (length lines) 3))
    (should (memq 'keyword cats))
    (should (memq 'function cats))
    (should (memq 'comment cats))))

(ert-deftest egaf-org-test-streaming-chunk-parse ()
  "Verify two-tier streaming index + on-demand chunk jump preserves offsets."
  (with-temp-buffer
    (insert "#+TITLE: Big Book\n\n")
    (dotimes (i 80)
      (insert (format "* Chapter %d\nParagraph body for chapter %d with *bold* text.\n\n"
                      (1+ i) (1+ i))))
    (let* ((egaf-org-stream-threshold 1024)
           (egaf-org-stream-chunk-chars 1200)
           (doc (egaf-org-parse-buffer (current-buffer)))
           (toc (plist-get doc :toc))
           (idx (plist-get doc :stream-index)))
      (should (eq (plist-get doc :stream-p) t))
      (should (equal (plist-get doc :title) "Big Book"))
      (should (= (length toc) 80))
      ;; Initial chunk should parse only a subset of blocks
      (should (< (length (plist-get doc :blocks)) 80))
      ;; Jump directly to Chapter 60 via its global `:beg'
      (let* ((ch60 (nth 59 toc))
             (doc60 (egaf-org-parse-stream-chunk (current-buffer) idx (plist-get ch60 :beg)))
             (first-h (cl-find 'heading (plist-get doc60 :blocks)
                               :key (lambda (b) (plist-get b :type)))))
        (should (equal (plist-get first-h :title) "Chapter 60"))
        (should (= (plist-get first-h :beg) (plist-get ch60 :beg)))))))

(provide 'egaf-org-tests)
;;; egaf-org-tests.el ends here
