;;; egaf-org-blocks.el --- Craft-style GPU renderers for Org blocks -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Pure declarative GPU block renderers for `egaf-org'.  Every block receives
;; `(app st theme block &key ...)' and uses only public `egaf-*' primitives.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'egaf)
(require 'egaf-org-skin)
(require 'egaf-org-sync)
(require 'egaf-org-highlight)

;;;; Math & Image Dimension Helpers

(defun egaf-org-blocks--png-size (file)
  "Read `(WIDTH . HEIGHT)' in pixels from PNG FILE header in O(1), or nil."
  (when (and (stringp file) (file-readable-p file))
    (ignore-errors
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally file nil 0 24)
        (when (and (>= (buffer-size) 24)
                   (= (char-after 1) #x89)
                   (= (char-after 2) ?P)
                   (= (char-after 3) ?N)
                   (= (char-after 4) ?G))
          (let ((w (+ (ash (char-after 17) 24)
                      (ash (char-after 18) 16)
                      (ash (char-after 19) 8)
                      (char-after 20)))
                (h (+ (ash (char-after 21) 24)
                      (ash (char-after 22) 16)
                      (ash (char-after 23) 8)
                      (char-after 24))))
            (when (and (> w 0) (> h 0))
              (cons (float w) (float h)))))))))

(defconst egaf-org-blocks--math-replacements
  '(("\\\\frac{\\([^}]+\\)}{\\([^}]+\\)}" . "\\1/\\2")
    ("\\\\mathbf{\\([^}]+\\)}" . "\\1")
    ("\\\\mathcal{F}" . "ℱ")
    ("\\\\mathcal{\\([^}]+\\)}" . "\\1")
    ("\\\\nabla" . "∇")
    ("\\\\cdot" . "·")
    ("\\\\times" . "×")
    ("\\\\pm" . "±")
    ("\\\\le\\b" . "≤")
    ("\\\\ge\\b" . "≥")
    ("\\\\neq\\b" . "≠")
    ("\\\\approx\\b" . "≈")
    ("\\\\infty" . "∞")
    ("\\\\int" . "∫")
    ("\\\\sum" . "∑")
    ("\\\\prod" . "∏")
    ("\\\\partial" . "∂")
    ("\\\\alpha" . "α")
    ("\\\\beta" . "β")
    ("\\\\gamma" . "γ")
    ("\\\\delta" . "δ")
    ("\\\\varepsilon\\|\\\\epsilon" . "ε")
    ("\\\\theta" . "θ")
    ("\\\\lambda" . "λ")
    ("\\\\mu" . "μ")
    ("\\\\pi" . "π")
    ("\\\\rho" . "ρ")
    ("\\\\sigma" . "σ")
    ("\\\\omega" . "ω")
    ("\\\\Omega" . "Ω")
    ("\\\\to\\|\\\\rightarrow" . "→")
    ("\\\\," . " ")
    ("\\^2" . "²")
    ("\\^3" . "³")
    ("_0" . "₀")
    ("_1" . "₁")
    ("_2" . "₂")
    ("_i" . "ᵢ")
    ("_n" . "ₙ"))
  "Common LaTeX math commands mapped to crisp Unicode mathematical glyphs.")

(defun egaf-org-blocks--pretty-math (formula)
  "Convert common LaTeX commands in FORMULA into readable Unicode math."
  (let ((s (or formula "")))
    (dolist (pair egaf-org-blocks--math-replacements)
      (setq s (replace-regexp-in-string (car pair) (cdr pair) s t)))
    (string-trim s)))

;;;; Link Activation

(defun egaf-org-blocks--open-link (app target)
  "Open Org link TARGET from APP (URL via `browse-url' or file via Emacs)."
  (cond
   ((string-match-p "\\`https?://" target)
    (browse-url target)
    (egaf-notify app (format "Opened %s" target) :variant 'info))
   ((string-prefix-p "file:" target)
    (let ((path (substring target 5)))
      (if (file-exists-p path)
          (find-file-other-window path)
        (egaf-notify app (format "File not found: %s" path) :variant 'warning))))
   (t
    (egaf-notify app (format "Link: %s" target) :variant 'info))))

;;;; Inline Rich Text Renderer

(cl-defun egaf-org-blocks-rich-text (app theme spans &key size line-height color weight italic)
  "Render parsed inline SPANS styled with THEME.
Uses fast single-node `egaf-text' whenever SPANS contains plain text only,
falling back to multi-span `egaf-rich-text' only when rich inline formatting
is actually present."
  (let* ((base-size (float (or size (plist-get theme :body-size) 14.5)))
         (lh (float (or line-height (plist-get theme :body-line-height) 1.65)))
         (base-col (or color (plist-get theme :text)))
         (plain-only (or (null spans)
                         (and (null (cdr spans))
                              (eq (plist-get (car spans) :kind) 'text)))))
    (if plain-only
        (egaf-text (or (plist-get (car spans) :text) "")
                   :width 'fill
                   :size base-size
                   :font (plist-get theme :font-sans)
                   :line-height lh
                   :color base-col
                   :weight weight
                   :italic italic
                   :wrap t)
      (let* ((mono (plist-get theme :font-mono))
             (accent-text (plist-get theme :accent-text))
             (accent-soft (plist-get theme :accent-soft))
             (code-bg (plist-get theme :code-inline-bg))
             (card-bg (plist-get theme :card-bg))
             (muted (plist-get theme :text-muted))
             (rendered
              (mapcar
               (lambda (sp)
                 (let ((kind (plist-get sp :kind))
                       (txt (or (plist-get sp :text) "")))
                   (pcase kind
                     ('text txt)
                     ('bold (list :text txt :weight 'bold :color base-col))
                     ('italic (list :text txt :italic t :color base-col))
                     ('strike (list :text txt :color muted))
                     ('code
                      (list :text txt
                            :font mono
                            :size (max 11.5 (- base-size 1.5))
                            :color base-col
                            :bg code-bg
                            :padding '(1 5)
                            :radius 4.0))
                     ('link
                      (let ((target (plist-get sp :target))
                            (label (or (plist-get sp :label) txt)))
                        (list :text label
                              :color accent-text
                              :weight 'medium
                              :on-click (lambda (_ev)
                                          (egaf-org-blocks--open-link app target)))))
                     ('timestamp
                      (let ((act (plist-get sp :active)))
                        (list :text txt
                              :font mono
                              :size 12.0
                              :color (if act accent-text muted))))
                     ('latex-inline
                      (list :text (egaf-org-blocks--pretty-math txt)
                            :italic t
                            :size base-size
                            :color (plist-get theme :text)))
                     (_ txt))))
               spans)))
        (apply #'egaf-rich-text
               :width 'fill
               :size base-size
               :font (plist-get theme :font-sans)
               :line-height lh
               :color base-col
               :weight weight
               :italic italic
               (or rendered (list "")))))))

;;;; Pill Micro-Helper

(cl-defun egaf-org-blocks--pill (label bg fg radius &key on-click id mono size)
  "Render a Craft-style rounded pill badge with LABEL, BG, FG and RADIUS."
  (egaf-box
   :id id
   :bg bg
   :radius (float radius)
   :padding '(2 8)
   :flex-shrink 0.0
   :cursor (when on-click 'hand)
   :on-click on-click
   (egaf-text label
              :size (float (or size 11.0))
              :weight 'semibold
              :font (when mono "monospace")
              :color fg
              :ellipsis nil)))

;;;; Graphical Priority Badge (Linear / Logseq style 3-bar signal icon + grade)

(defun egaf-org-blocks--priority-node (theme prio fsize)
  "Render graphical 3-bar priority signal icon + grade for PRIO at FSIZE."
  (let* ((pair (egaf-org-skin-priority-colors theme prio))
         (bg (car pair))
         (fg (cdr pair))
         (dim (egaf-org-skin--alpha fg 0.25))
         (level (pcase prio ("A" 3) ("B" 2) (_ 1)))
         (sz (max 13.0 (* (float fsize) 0.78)))
         (icon-sz (max 12.0 (* sz 0.80))))
    (egaf-hstack
     :bg bg
     :border (egaf-org-skin--alpha fg 0.32)
     :border-width 1.0
     :radius 6.0
     :padding '(2 7)
     :gap 5.0
     :align 'center
     :flex-shrink 0.0
     ;; Real EGAF vector 3-bar priority signal meter (A=3, B=2, C=1 bars)
     (egaf-vector
      :width icon-sz :height icon-sz
      :view-box '(14 14)
      (list :line :x1 2.5 :y1 12.0 :x2 2.5 :y2 8.0
            :stroke fg :line-width 2.4)
      (list :line :x1 7.0 :y1 12.0 :x2 7.0 :y2 5.0
            :stroke (if (>= level 2) fg dim) :line-width 2.4)
      (list :line :x1 11.5 :y1 12.0 :x2 11.5 :y2 2.0
            :stroke (if (>= level 3) fg dim) :line-width 2.4))
     (egaf-text prio
                :size (max 11.5 (* sz 0.88))
                :weight 'bold
                :color fg
                :ellipsis nil))))

;;;; Individual Block Renderers

(defun egaf-org-blocks--heading-spans (app theme spans base-size base-col)
  "Convert parsed heading SPANS into `egaf-rich-text' inline span entries."
  (let ((mono (plist-get theme :font-mono))
        (accent-text (plist-get theme :accent-text))
        (code-bg (plist-get theme :code-inline-bg))
        (muted (plist-get theme :text-muted)))
    (mapcar
     (lambda (sp)
       (let ((kind (plist-get sp :kind))
             (txt (or (plist-get sp :text) "")))
         (pcase kind
           ('text txt)
           ('bold (list :text txt :weight 'bold :color base-col))
           ('italic (list :text txt :italic t :color base-col))
           ('strike (list :text txt :color muted))
           ('code (list :text txt :font mono :size (max 12.0 (- base-size 2.0))
                        :color base-col :bg code-bg :padding '(1 5) :radius 4.0))
           ('link (let ((target (plist-get sp :target))
                        (label (or (plist-get sp :label) txt)))
                    (list :text label :color accent-text :weight 'semibold
                          :on-click (lambda (_ev)
                                      (egaf-org-blocks--open-link app target)))))
           ('latex-inline (list :text (egaf-org-blocks--pretty-math txt)
                                :italic t :color base-col))
           (_ txt))))
     spans)))

(defun egaf-org-blocks--render-heading (app theme block collapsed-p active-p callbacks)
  "Render Logseq-style naturally wrapping Org heading BLOCK.
TODO status (no bullet dot, proportional size), graphical priority flag,
title text, and `#tags' all flow inside a single `egaf-rich-text' stream so
multi-line headings wrap cleanly back to the left margin."
  (let* ((bid (plist-get block :id))
         (lvl (plist-get block :level))
         (h-sizes (plist-get theme :h-sizes))
         (fsize (float (aref h-sizes (min (1- lvl) (1- (length h-sizes))))))
         (todo (plist-get block :todo))
         (done-p (plist-get block :done-p))
         (prio (plist-get block :priority))
         (tags (plist-get block :tags))
         (title-col (if done-p (plist-get theme :text-muted) (plist-get theme :text)))
         (weight (if (<= lvl 2) 'bold 'semibold))
         (top-pad (if (<= lvl 2) (plist-get theme :heading-top-gap) 8.0))
         (chev-top (max 2.0 (* (- fsize 13.0) 0.45)))
         (on-fold (plist-get callbacks :on-fold))
         (on-todo (plist-get callbacks :on-todo))
         (on-jump (plist-get callbacks :on-jump))
         (flow-items nil))
    ;; 1. TODO status badge (no bullet dot, heading-proportional size, clickable)
    (when todo
      (let ((pair (egaf-org-skin-todo-colors theme todo done-p)))
        (push (list :text todo
                    :size (max 12.5 (* fsize 0.78))
                    :weight 'bold
                    :color (cdr pair)
                    :bg (car pair)
                    :border (egaf-org-skin--alpha (cdr pair) 0.3)
                    :padding '(2 8)
                    :radius 6.0
                    :on-click (lambda (_ev) (funcall on-todo block)))
              flow-items)
        (push " " flow-items)))
    ;; 2. Graphical priority flag (proportional to heading size)
    (when prio
      (push (egaf-org-blocks--priority-node theme prio fsize) flow-items)
      (push " " flow-items))
    ;; 3. Title inline spans
    (dolist (sp (egaf-org-blocks--heading-spans app theme (plist-get block :spans) fsize title-col))
      (push sp flow-items))
    ;; 4. Natural inline trailing tags (Logseq style)
    (when tags
      (push "  " flow-items)
      (push (list :text (mapconcat (lambda (tg) (concat "#" tg)) tags "  ")
                  :size (max 11.5 (* fsize 0.56))
                  :weight 'normal
                  :color (plist-get theme :text-muted))
            flow-items))
    (setq flow-items (nreverse flow-items))
    (egaf-vstack
     :key (list 'h bid)
     :id (intern (format "egaf-org-blk-%d" bid))
     :width 'fill
     :margin (list top-pad 0 0 0)
     :padding '(4 8 4 8)
     :border-left (when active-p (plist-get theme :accent))
     :border-left-width (if active-p 2.5 0.0)
     :gap 6.0
     (egaf-hstack
      :width 'fill
      :align 'start
      :gap 6.0
      ;; Crisp vector SDF fold chevron aligned to first heading line
      (egaf-box
       :width 22.0 :height 22.0 :radius 6.0
       :margin (list chev-top 0 0 0)
       :align 'center :justify 'center :flex-shrink 0.0
       :cursor 'hand
       :hover-style (list :bg (plist-get theme :hover-bg))
       :on-click (lambda (_ev) (funcall on-fold bid))
       (egaf-icon (if collapsed-p 'chevron-right 'chevron-down)
                  :size 13.0
                  :color (if collapsed-p
                             (plist-get theme :accent-text)
                           (plist-get theme :text-muted))))
      ;; Single unified flowing rich-text heading (natural wrapping!)
      (egaf-box
       :flex 1.0 :cursor 'hand
       :on-click (lambda (_ev) (funcall on-jump block))
       (apply #'egaf-rich-text
              :width 'fill
              :size fsize
              :font (plist-get theme :font-sans)
              :line-height 1.38
              :weight weight
              :color title-col
              (or flow-items (list "")))))
     ;; Optional H1 hairline divider
     (when (and (= lvl 1) (plist-get theme :h1-divider))
       (egaf-divider :color (plist-get theme :border-subtle))))))

(defun egaf-org-blocks--render-paragraph (app theme block active-p callbacks)
  "Render Org paragraph BLOCK with Craft spacing and click-to-jump-source."
  (let ((bid (plist-get block :id))
        (on-jump (plist-get callbacks :on-jump)))
    (egaf-box
     :key (list 'p bid)
     :id (intern (format "egaf-org-blk-%d" bid))
     :width 'fill
     :padding '(4 8 4 10)
     :border-left (when active-p (plist-get theme :accent))
     :border-left-width (if active-p 2.5 0.0)
     :cursor 'hand
     :on-click (lambda (_ev) (funcall on-jump block))
     (egaf-org-blocks-rich-text app theme (plist-get block :spans)))))

(defcustom egaf-org-blocks-src-preview-lines 24
  "Maximum lines shown initially for a long `#+begin_src' block before folding.
Users can click the footer toggle to expand the full block on demand."
  :type 'integer
  :group 'egaf-org)

(defun egaf-org-blocks--render-src (app st theme block expanded-p dark-p callbacks)
  "Render Org source code BLOCK as a Craft card with cached syntax highlighting."
  (let* ((bid (plist-get block :id))
         (lang (or (plist-get block :lang) "text"))
         (code (or (plist-get block :code) ""))
         (hl-lines (egaf-org-highlight-lines lang code))
         (nlines (length hl-lines))
         (limit (max 8 egaf-org-blocks-src-preview-lines))
         (truncated-p (and (not expanded-p) (> nlines limit)))
         (shown-lines (if truncated-p (cl-subseq hl-lines 0 limit) hl-lines))
         (pal (egaf-org-highlight-palette theme dark-p))
         (mono (plist-get theme :font-mono))
         (csize (plist-get theme :code-size))
         (base-col (plist-get theme :text))
         (bname (plist-get block :name))
         (on-jump (plist-get callbacks :on-jump))
         (on-run (plist-get callbacks :on-run))
         (on-toggle-src (plist-get callbacks :on-toggle-src)))
    (egaf-vstack
     :key (list 'src bid)
     :id (intern (format "egaf-org-blk-%d" bid))
     :width 'fill
     :bg (plist-get theme :card-bg)
     :border (plist-get theme :card-border)
     :border-width 1.0
     :radius (plist-get theme :card-radius)
     :overflow 'hidden
     ;; Unified Craft code card header
     (egaf-hstack
      :width 'fill
      :padding '(8 14 2 16)
      :justify 'between
      :align 'center
      (egaf-hstack :gap 8.0 :align 'center
        (egaf-text (downcase lang)
                   :size 11.0 :font mono
                   :weight 'medium :color (plist-get theme :text-muted))
        (when bname
          (egaf-text (format "· %s" bname) :size 11.0 :color (plist-get theme :text-muted)))
        (egaf-text (format "· %d lines" nlines)
                   :size 10.5 :font "tabular" :color (plist-get theme :text-muted)))
      (egaf-hstack :gap 2.0 :align 'center :flex-shrink 0.0
        (egaf-button "Copy" :variant 'ghost :size 'xs :style st
                     :on-click (lambda (_e)
                                 (kill-new code)
                                 (egaf-notify app (format "Copied %s snippet" lang)
                                              :variant 'success)))
        (egaf-button "Run" :variant 'ghost :size 'xs :style st
                     :on-click (lambda (_e) (funcall on-run block)))
        (egaf-button "Source" :variant 'ghost :size 'xs :style st
                     :on-click (lambda (_e) (funcall on-jump block)))))
     ;; Syntax-highlighted code body (fast plain-line fallback + cached rich-text)
     (apply
      #'egaf-vstack
      :width 'fill
      :padding '(6 16 14 16)
      :gap 1.0
      (cl-loop
       for line-spans in shown-lines
       for lidx from 0
       collect
       (if (and (null (cdr line-spans))
                (eq (cdar line-spans) 'plain))
           (egaf-text (caar line-spans)
                      :key (list 'cl bid lidx)
                      :width 'fill :font mono :size csize
                      :line-height 1.52 :wrap t :color base-col)
         (apply #'egaf-rich-text
                :key (list 'cl bid lidx)
                :width 'fill :font mono :size csize
                :line-height 1.52 :color base-col
                (mapcar (lambda (sp)
                          (let* ((txt (car sp))
                                 (cat (cdr sp))
                                 (col (or (cdr (assq cat pal)) base-col)))
                            (if (eq cat 'plain)
                                txt
                              (list :text txt
                                    :color col
                                    :italic (eq cat 'comment)
                                    :weight (when (eq cat 'keyword) 'medium)))))
                        line-spans)))))
     ;; Expand / Collapse footer for long code blocks
     (when (> nlines limit)
       (egaf-hstack
        :width 'fill :justify 'center :align 'center
        :padding '(6 12)
        :border-top (plist-get theme :card-border)
        :cursor 'hand
        :on-click (lambda (_e) (when on-toggle-src (funcall on-toggle-src bid)))
        (egaf-text (if truncated-p
                       (format "▾ Show all %d lines" nlines)
                     "▴ Show less")
                   :size 11.0 :weight 'medium
                   :color (plist-get theme :text-secondary)))))))

(defun egaf-org-blocks--render-quote (app theme block callbacks)
  "Render Org quote or Craft callout card BLOCK.
Plain quotes use a minimal editorial left rule with zero background fill;
typed callouts use an ultra-soft neutral paper wash with a crisp left accent."
  (let* ((bid (plist-get block :id))
         (kind (or (plist-get block :kind) 'quote))
         (title (plist-get block :title))
         (pal (egaf-org-skin-callout-palette theme kind))
         (bg (plist-get pal :bg))
         (badge (plist-get pal :badge))
         (on-jump (plist-get callbacks :on-jump)))
    (egaf-vstack
     :key (list 'quote bid)
     :id (intern (format "egaf-org-blk-%d" bid))
     :width 'fill
     :bg bg
     :border (when bg (plist-get theme :card-border))
     :border-left (plist-get pal :bar)
     :border-width (if bg 1.0 0.0)
     :border-left-width 3.0
     :radius (if bg (plist-get theme :card-radius) 0.0)
     :padding (if bg '(14 18 14 20) '(4 16 4 18))
     :gap 6.0
     :cursor 'hand
     :on-click (lambda (_ev) (funcall on-jump block))
     (when (or badge title)
       (egaf-hstack :gap 8.0 :align 'center
         (when badge
           (egaf-text badge :size 12.0 :weight 'semibold :color (plist-get pal :fg)))
         (when (and title (not (string-equal-ignore-case (or badge "") title)))
           (egaf-text title :size 13.0 :weight 'semibold
                      :color (plist-get theme :text)))))
     (egaf-org-blocks-rich-text
      app theme (plist-get block :spans)
      :italic (eq kind 'quote)
      :color (if (eq kind 'quote)
                 (plist-get theme :text-secondary)
               (plist-get theme :text))))))

(defun egaf-org-blocks--render-table (st theme block callbacks)
  "Render Org table BLOCK as a flat Craft-style GPU table (no nested scroll).
Avoiding nested `egaf-scroll' preserves document subtree layout memoization
and prevents wheel-scroll capture when scrolling past tables."
  (let* ((bid (plist-get block :id))
         (headers (plist-get block :headers))
         (rows (plist-get block :rows))
         (ncols (max 1 (or (plist-get block :ncols) (length headers))))
         (tblfm (plist-get block :tblfm))
         (row-count (length rows))
         (visible-rows (if (> row-count 40) (cl-subseq rows 0 40) rows))
         (on-jump (plist-get callbacks :on-jump))
         (border-col (plist-get theme :card-border)))
    (egaf-vstack
     :key (list 'tbl bid)
     :id (intern (format "egaf-org-blk-%d" bid))
     :width 'fill
     :bg (plist-get theme :card-bg)
     :border border-col
     :border-width 1.0
     :radius (plist-get theme :card-radius)
     :overflow 'hidden
     ;; Header row
     (apply #'egaf-hstack
            :width 'fill
            :bg (plist-get theme :card-header-bg)
            :border-bottom border-col
            :padding '(8 12)
            :gap 10.0
            (cl-loop for i from 0 below ncols
                     collect
                     (egaf-text (or (nth i headers) (format "Col %d" (1+ i)))
                                :flex 1.0
                                :size 11.5
                                :weight 'semibold
                                :color (plist-get theme :text-secondary)
                                :ellipsis t)))
     ;; Data rows
     (apply #'egaf-vstack
            :width 'fill
            (cl-loop
             for row in visible-rows
             for ridx from 0
             collect
             (let ((cells (plist-get row :cells)))
               (apply #'egaf-hstack
                      :key (list 'tr bid ridx)
                      :width 'fill
                      :padding '(7 12)
                      :gap 10.0
                      :border-bottom (when (< ridx (1- (length visible-rows))) border-col)
                      (cl-loop for i from 0 below ncols
                               collect
                               (egaf-text (or (nth i cells) "")
                                          :flex 1.0
                                          :size 12.5
                                          :color (plist-get theme :text)
                                          :ellipsis t))))))
     ;; Footer
     (egaf-hstack
      :width 'fill :padding '(5 12) :justify 'between :align 'center
      :border-top border-col
      (egaf-text (if tblfm
                     (format "%d rows · %s" row-count tblfm)
                   (format "%d rows × %d cols%s"
                           row-count ncols
                           (if (> row-count 40) " (showing first 40)" "")))
                 :size 11.0 :font "tabular" :color (plist-get theme :text-muted)
                 :ellipsis t)
      (egaf-button "Source" :variant 'ghost :size 'xs :style st
                   :on-click (lambda (_e) (funcall on-jump block)))))))

(defun egaf-org-blocks--render-list (app st theme block callbacks)
  "Render Org bullet/ordered/checkbox list BLOCK."
  (let ((bid (plist-get block :id))
        (items (plist-get block :items))
        (on-checkbox (plist-get callbacks :on-checkbox))
        (on-jump (plist-get callbacks :on-jump)))
    (apply #'egaf-vstack
           :key (list 'list bid)
           :id (intern (format "egaf-org-blk-%d" bid))
           :width 'fill
           :gap 5.0
           :padding '(2 4)
           (cl-loop
            for item in items
            for idx from 0
            collect
            (let* ((indent (float (min 80 (* (or (plist-get item :indent) 0) 10))))
                   (cb (plist-get item :checkbox))
                   (checked-p (eq cb 'checked))
                   (bullet (plist-get item :bullet)))
              (egaf-hstack
               :key (list 'li bid idx)
               :width 'fill
               :padding (list 2 4 2 (+ 4.0 indent))
               :gap 8.0
               :align 'start
               (if cb
                   (egaf-checkbox
                    checked-p
                    :key (list 'cb bid idx)
                    :style st
                    :on-change (lambda (_v) (funcall on-checkbox item)))
                 (egaf-box :width 20.0 :padding '(3 0 0 0) :flex-shrink 0.0
                   (egaf-text (if (string-match-p "\\`[0-9]" bullet) bullet "•")
                              :size (plist-get theme :body-size)
                              :weight 'bold
                              :color (plist-get theme :accent-text))))
               (egaf-box
                :flex 1.0 :padding '(2 0 0 0) :cursor 'hand
                :on-click (lambda (_ev) (funcall on-jump item))
                (egaf-org-blocks-rich-text
                 app theme (plist-get item :spans)
                 :color (if checked-p
                            (plist-get theme :text-muted)
                          (plist-get theme :text))))))))))

(defun egaf-org-blocks--render-image (theme block callbacks)
  "Render standalone image BLOCK with optional caption."
  (let* ((bid (plist-get block :id))
         (path (plist-get block :path))
         (caption (or (plist-get block :caption) (plist-get block :alt)))
         (exists-or-url (or (string-match-p "\\`https?://" path)
                            (file-exists-p path)))
         (on-jump (plist-get callbacks :on-jump)))
    (egaf-vstack
     :key (list 'img bid)
     :id (intern (format "egaf-org-blk-%d" bid))
     :width 'fill
     :align 'center
     :gap 6.0
     :padding '(6 0)
     (if exists-or-url
         (egaf-box
          :radius (plist-get theme :card-radius)
          :border (plist-get theme :card-border)
          :border-width 1.0
          :overflow 'hidden
          :cursor 'hand
          :on-click (lambda (_ev) (funcall on-jump block))
          (egaf-image path
                      :max-width (- (plist-get theme :max-width) 80.0)
                      :max-height 380.0
                      :radius (plist-get theme :card-radius)))
       (egaf-box
        :width 'fill :padding '(14 16)
        :bg (plist-get theme :card-bg)
        :border (plist-get theme :card-border) :border-width 1.0
        :radius (plist-get theme :card-radius)
        (egaf-text (format "Image not found: %s" path)
                   :size 12.0 :color (plist-get theme :warning))))
     (when caption
       (egaf-text caption :size 12.0 :italic t
                  :color (plist-get theme :text-muted))))))

(defun egaf-org-blocks--render-latex (app theme block dark-p callbacks)
  "Render display LaTeX formula BLOCK with explicit-size PNG preview + Unicode math fallback."
  (let* ((bid (plist-get block :id))
         (formula (or (plist-get block :formula) ""))
         (cached (egaf-org-sync-latex-cached-path formula dark-p))
         (png-dims (and cached (egaf-org-blocks--png-size cached)))
         (on-jump (plist-get callbacks :on-jump)))
    (unless cached
      (egaf-org-sync-render-latex-async
       formula dark-p
       (lambda (_png)
         (egaf-update app :latex-rev (lambda (n) (1+ (or n 0)))))))
    (egaf-vstack
     :key (list 'tex bid)
     :id (intern (format "egaf-org-blk-%d" bid))
     :width 'fill
     :bg (plist-get theme :card-bg)
     :border (plist-get theme :card-border)
     :border-width 1.0
     :radius (plist-get theme :card-radius)
     :padding '(16 20)
     :align 'center
     :justify 'center
     :cursor 'hand
     :on-click (lambda (_ev) (funcall on-jump block))
     (if png-dims
         (let* ((max-w (- (plist-get theme :max-width) 120.0))
                ;; dvipng renders at 180 DPI (~1.8x logical px); scale cleanly for Retina
                (raw-w (* (car png-dims) 0.58))
                (raw-h (* (cdr png-dims) 0.58))
                (scale (if (> raw-w max-w) (/ max-w raw-w) 1.0))
                (disp-w (max 24.0 (* raw-w scale)))
                (disp-h (max 20.0 (* raw-h scale))))
           (egaf-image cached :width disp-w :height disp-h))
       (egaf-text (egaf-org-blocks--pretty-math formula)
                  :size 16.0 :italic t :wrap t :align 'center
                  :color (plist-get theme :text))))))

(defun egaf-org-blocks--parse-property-lines (lines)
  "Parse `:KEY: VALUE' drawer LINES into `(KEY . VALUE)' pairs."
  (delq nil
        (mapcar
         (lambda (ln)
           (if (string-match "\\`[ \t]*:\\([^: \t]+\\):[ \t]*\\(.*\\)\\'" ln)
               (cons (downcase (match-string 1 ln))
                     (string-trim (match-string 2 ln)))
             (unless (string-empty-p (string-trim ln))
               (cons nil (string-trim ln)))))
         lines)))

(defun egaf-org-blocks--render-drawer (theme block expanded-p properties-mode callbacks)
  "Render Org drawer BLOCK as a clean Logseq/Notion-style Key-Value property card."
  (unless (eq properties-mode 'hidden)
    (let* ((bid (plist-get block :id))
           (name (plist-get block :name))
           (lines (plist-get block :lines))
           (pairs (egaf-org-blocks--parse-property-lines lines))
           (show-body (or (eq properties-mode 'expanded) expanded-p))
           (summary-keys (delq nil (mapcar #'car pairs)))
           (on-drawer (plist-get callbacks :on-drawer)))
      (egaf-vstack
       :key (list 'drawer bid)
       :width 'fill
       :bg (when show-body (plist-get theme :card-bg))
       :border (when show-body (plist-get theme :card-border))
       :border-width (if show-body 1.0 0.0)
       :radius (if show-body 8.0 0.0)
       :padding (if show-body '(8 14 10 14) '(2 6))
       :gap 6.0
       (egaf-hstack
        :width 'fill :align 'center :gap 6.0 :cursor 'hand
        :on-click (lambda (_ev) (funcall on-drawer bid))
        (egaf-icon (if show-body 'chevron-down 'chevron-right)
                   :size 11.0 :color (plist-get theme :text-muted))
        (egaf-text (capitalize (downcase name))
                   :size 11.5 :weight 'medium :color (plist-get theme :text-muted))
        (when (and (not show-body) summary-keys)
          (egaf-text (format "· %s" (string-join summary-keys ", "))
                     :size 11.0 :color (plist-get theme :text-muted) :ellipsis t)))
       (when show-body
         (apply
          #'egaf-vstack :width 'fill :gap 4.0 :padding '(2 0 0 16)
          (mapcar
           (lambda (kv)
             (if (car kv)
                 (egaf-hstack :width 'fill :gap 12.0 :align 'center
                   (egaf-text (car kv)
                              :width 96.0 :flex-shrink 0.0
                              :size 11.5 :weight 'medium
                              :color (plist-get theme :text-muted)
                              :ellipsis t)
                   (egaf-text (cdr kv)
                              :flex 1.0 :size 12.0
                              :font (plist-get theme :font-mono)
                              :color (plist-get theme :text-secondary)
                              :wrap t))
               (egaf-text (cdr kv)
                          :width 'fill :size 12.0
                          :color (plist-get theme :text-secondary) :wrap t)))
           pairs)))))))

;;;; Main Block Dispatcher

(cl-defun egaf-org-blocks-render (app st theme block &key collapsed-ids expanded-drawers
                                      expanded-src active-id dark-p properties-mode callbacks)
  "Dispatch GPU preview rendering for Org BLOCK using THEME and CALLBACKS."
  (let ((bid (plist-get block :id))
        (btype (plist-get block :type)))
    (pcase btype
      ('heading
       (egaf-org-blocks--render-heading
        app theme block
        (and (memq bid collapsed-ids) t)
        (and active-id (= bid active-id))
        callbacks))
      ('paragraph
       (egaf-org-blocks--render-paragraph
        app theme block
        (and active-id (= bid active-id))
        callbacks))
      ('src
       (egaf-org-blocks--render-src
        app st theme block (and (memq bid expanded-src) t) dark-p callbacks))
      ('quote
       (egaf-org-blocks--render-quote app theme block callbacks))
      ('table
       (egaf-org-blocks--render-table st theme block callbacks))
      ('list
       (egaf-org-blocks--render-list app st theme block callbacks))
      ('image
       (egaf-org-blocks--render-image theme block callbacks))
      ('latex
       (egaf-org-blocks--render-latex app theme block dark-p callbacks))
      ('drawer
       (egaf-org-blocks--render-drawer
        theme block (and (memq bid expanded-drawers) t)
        (or properties-mode 'compact) callbacks))
      ('hr
       (egaf-box :key (list 'hr bid) :width 'fill :padding '(10 0)
         (egaf-divider :color (plist-get theme :border-subtle))))
      (_ nil))))

(provide 'egaf-org-blocks)
;;; egaf-org-blocks.el ends here
