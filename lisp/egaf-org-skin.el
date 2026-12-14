;;; egaf-org-skin.el --- Craft-inspired Org skin & token registry -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Extensible skin system for `egaf-org'.  Every skin composes semantic tokens
;; derived from EGAF's live OKLCH host-theme palette (`egaf-style-get'), so
;; `egaf-org' always harmonizes with the active Emacs theme while allowing
;; instant visual switching between curated typographic worlds:
;;
;; - `craft'     : Craft.do-inspired centered paper sheet, soft cards, airy rhythm
;; - `editorial' : Magazine / iA Writer editorial measure, strong heading scale
;; - `minimal'   : Distraction-free flush canvas, compact density

;;; Code:

(require 'cl-lib)

(declare-function egaf-style-get "egaf")
(declare-function egaf-color-alpha "egaf")
(declare-function egaf-color-legible "egaf")

;;;; Skin Registry

(defvar egaf-org-skin-registry nil
  "Alist of `(SKIN-SYMBOL . PLIST)' registered via `egaf-org-define-skin'.")

(defun egaf-org-define-skin (name &rest props)
  "Register or update an `egaf-org' skin named NAME with layout/style PROPS.
Supported keys:
  :label            Human-readable display name
  :aesthetic        Base EGAF aesthetic (`modern', `editorial', `terminal')
  :max-width        Centered document column max width in px (float)
  :sheet-mode       Non-nil to frame document in an elevated Craft paper sheet
  :sheet-radius     Corner radius of the document sheet
  :sheet-padding    Padding `(V H)' inside the document sheet
  :block-gap        Vertical gap between blocks in px
  :heading-top-gap  Extra top margin above H1/H2 headings
  :card-radius      Corner radius for code blocks, callouts, images, tables
  :pill-radius      Corner radius for TODO/Priority/Tag pills
  :body-size        Base paragraph font size in px
  :body-line-height Paragraph line-height multiplier
  :code-size        Code block font size in px
  :h-sizes          Vector of 6 heading sizes `[H1 H2 H3 H4 H5 H6]'
  :h1-divider       Non-nil to draw a hairline divider under H1 headings
  :toc-width        Default left TOC rail width in px"
  (let ((entry (assq name egaf-org-skin-registry)))
    (if entry
        (setcdr entry props)
      (setq egaf-org-skin-registry
            (append egaf-org-skin-registry (list (cons name props))))))
  name)

(defun egaf-org-skin-get (name)
  "Return skin plist for NAME, falling back to `craft'."
  (or (cdr (assq name egaf-org-skin-registry))
      (cdr (assq 'craft egaf-org-skin-registry))))

(defun egaf-org-skin-names ()
  "Return ordered list of registered skin symbols."
  (mapcar #'car egaf-org-skin-registry))

(defun egaf-org-skin-next (current)
  "Return the next registered skin symbol after CURRENT."
  (let* ((names (egaf-org-skin-names))
         (tail (memq current names)))
    (if (and tail (cdr tail))
        (cadr tail)
      (car names))))

;;;; Color & Token Resolution Helpers

(defun egaf-org-skin--tok (st key &optional fallback)
  "Safely read semantic token KEY from EGAF style ST with FALLBACK."
  (or (and st (fboundp 'egaf-style-get) (egaf-style-get st key))
      (and (listp st) (plist-get st key))
      fallback))

(defun egaf-org-skin--alpha (color alpha)
  "Apply ALPHA to COLOR using `egaf-color-alpha' when available."
  (if (and color (fboundp 'egaf-color-alpha))
      (egaf-color-alpha color alpha)
    color))

(defun egaf-org-skin-resolve (skin-name st)
  "Resolve SKIN-NAME against live EGAF style ST into a complete render theme."
  (let* ((spec (egaf-org-skin-get skin-name))
         (bg (or (plist-get spec :canvas-override)
                 (egaf-org-skin--tok st :bg "#18181b")))
         (bg-subtle (or (plist-get spec :canvas-override)
                        (egaf-org-skin--tok st :bg-subtle bg)))
         (surface (or (plist-get spec :sheet-override)
                      (egaf-org-skin--tok st :surface bg)))
         (border (or (plist-get spec :border-override)
                     (egaf-org-skin--tok st :border "#333338")))
         (text (or (plist-get spec :text-override)
                   (egaf-org-skin--tok st :text "#f4f4f5")))
         (text-sec (or (plist-get spec :text-sec-override)
                       (egaf-org-skin--tok st :text-secondary "#a1a1aa")))
         (text-muted (or (plist-get spec :text-muted-override)
                         (egaf-org-skin--tok st :text-muted "#71717a")))
         (accent (or (plist-get spec :accent-override)
                     (egaf-org-skin--tok st :accent "#6366f1")))
         (sheet-mode (plist-get spec :sheet-mode))
         (sheet-bg (if sheet-mode surface bg))
         ;; Never use EGAF's `:accent-text' (which is white-on-solid-button);
         ;; derive a WCAG AA 4.5:1 legible accent foreground on `sheet-bg'.
         (accent-fg (if (and (null (plist-get spec :accent-override))
                             (fboundp 'egaf-color-legible))
                        (egaf-color-legible accent sheet-bg 4.5)
                      (if (fboundp 'egaf-color-legible)
                          (egaf-color-legible accent sheet-bg 4.5)
                        accent)))
         (success (or (plist-get spec :success-override)
                      (egaf-org-skin--tok st :success "#16a34a")))
         (success-fg (if (fboundp 'egaf-color-legible)
                         (egaf-color-legible success sheet-bg 4.5)
                       success))
         (warning (egaf-org-skin--tok st :warning "#d97706"))
         (warning-fg (if (fboundp 'egaf-color-legible)
                         (egaf-color-legible warning sheet-bg 4.5)
                       warning))
         (danger (egaf-org-skin--tok st :danger "#dc2626"))
         (danger-fg (if (fboundp 'egaf-color-legible)
                        (egaf-color-legible danger sheet-bg 4.5)
                      danger))
         (font-mono (egaf-org-skin--tok st :font-mono "monospace"))
         (font-sans (if (plist-get spec :force-mono)
                        font-mono
                      (egaf-org-skin--tok st :font-sans nil))))
    (list :name skin-name
          :label (or (plist-get spec :label) (capitalize (symbol-name skin-name)))
          :desc (or (plist-get spec :desc) "")
          :swatch (or (plist-get spec :swatch) accent-fg)
          :aesthetic (or (plist-get spec :aesthetic) 'modern)
          :force-mono (plist-get spec :force-mono)
          ;; Layout geometry
          :max-width (float (or (plist-get spec :max-width) 740.0))
          :sheet-mode sheet-mode
          :sheet-radius (float (or (plist-get spec :sheet-radius) 14.0))
          :sheet-padding (or (plist-get spec :sheet-padding) '(34 40))
          :block-gap (float (or (plist-get spec :block-gap) 12.0))
          :heading-top-gap (float (or (plist-get spec :heading-top-gap) 18.0))
          :card-radius (float (or (plist-get spec :card-radius) 10.0))
          :pill-radius (float (or (plist-get spec :pill-radius) 999.0))
          :toc-width (float (or (plist-get spec :toc-width) 236.0))
          :h1-divider (plist-get spec :h1-divider)
          ;; Typography
          :font-sans font-sans
          :font-mono font-mono
          :title-size (float (or (plist-get spec :title-size) 28.0))
          :body-size (float (or (plist-get spec :body-size) 14.5))
          :body-line-height (float (or (plist-get spec :body-line-height) 1.65))
          :code-size (float (or (plist-get spec :code-size) 12.5))
          :h-sizes (or (plist-get spec :h-sizes) [22.0 18.5 15.5 14.0 13.5 13.0])
          ;; Semantic Surfaces (restrained paper hierarchy)
          :canvas-bg (if sheet-mode bg-subtle bg)
          :sheet-bg sheet-bg
          :sheet-border (or (plist-get spec :border-override)
                            (egaf-org-skin--alpha text 0.08))
          :card-bg (or (plist-get spec :card-override)
                       (egaf-org-skin--alpha text 0.032))
          :card-header-bg (or (plist-get spec :card-override)
                              (egaf-org-skin--alpha text 0.022))
          :card-border (or (plist-get spec :border-override)
                           (egaf-org-skin--alpha text 0.075))
          :hover-bg (egaf-org-skin--alpha text 0.04)
          :selected-bg (egaf-org-skin--alpha accent 0.09)
          :code-inline-bg (egaf-org-skin--alpha text 0.055)
          ;; Text & Accents (all contrast-checked against sheet-bg)
          :text text
          :text-secondary text-sec
          :text-muted text-muted
          :accent accent
          :accent-soft (egaf-org-skin--alpha accent 0.09)
          :accent-text accent-fg
          :success success-fg
          :success-soft (egaf-org-skin--alpha success 0.09)
          :warning warning-fg
          :warning-soft (egaf-org-skin--alpha warning 0.09)
          :danger danger-fg
          :danger-soft (egaf-org-skin--alpha danger 0.09)
          :border border
          :border-subtle (or (plist-get spec :border-override)
                             (egaf-org-skin--alpha text 0.08)))))

(defun egaf-org-skin-callout-palette (theme kind)
  "Return `(:bar COLOR :bg COLOR :fg COLOR :badge LABEL)' for callout KIND.
Craft aesthetic: plain quotes have no background box; callouts use an
ultra-subtle paper wash with a thin semantic accent rule."
  (let ((accent (plist-get theme :accent))
        (success (plist-get theme :success))
        (warning (plist-get theme :warning))
        (danger (plist-get theme :danger))
        (muted (plist-get theme :text-muted))
        (soft-wash (plist-get theme :card-bg)))
    (pcase kind
      ('tip       (list :bar success :bg soft-wash :fg success :badge "Tip"))
      ('note      (list :bar accent  :bg soft-wash :fg accent  :badge "Note"))
      ('important (list :bar accent  :bg soft-wash :fg accent  :badge "Important"))
      ('warning   (list :bar warning :bg soft-wash :fg warning :badge "Warning"))
      ('caution   (list :bar danger  :bg soft-wash :fg danger  :badge "Caution"))
      ('example   (list :bar muted   :bg soft-wash :fg muted   :badge "Example"))
      ('verse     (list :bar muted   :bg nil       :fg (plist-get theme :text-secondary) :badge nil))
      (_          (list :bar (plist-get theme :border-subtle)
                        :bg nil
                        :fg (plist-get theme :text-secondary)
                        :badge nil)))))

(defun egaf-org-skin-todo-colors (theme todo done-p)
  "Return `(BG . FG)' color pair for TODO keyword using THEME and DONE-P."
  (cond
   (done-p
    (cons (plist-get theme :success-soft) (plist-get theme :success)))
   ((member todo '("WAITING" "HOLD" "BLOCKED"))
    (cons (plist-get theme :warning-soft) (plist-get theme :warning)))
   (t
    (cons (plist-get theme :accent-soft) (plist-get theme :accent-text)))))

(defun egaf-org-skin-priority-colors (theme prio)
  "Return `(BG . FG)' color pair for Org priority PRIO (`A', `B', `C')."
  (pcase prio
    ("A" (cons (plist-get theme :danger-soft)  (plist-get theme :danger)))
    ("B" (cons (plist-get theme :warning-soft) (plist-get theme :warning)))
    (_   (cons (plist-get theme :card-bg)      (plist-get theme :text-muted)))))

;;;; Built-in Curated Skins

;; 1. Craft (Default): Authentic Craft.do warm paper sheet, restrained typography, airy rhythm
(egaf-org-define-skin 'craft
  :label "Craft"
  :desc "Centered paper sheet, airy rhythm, quiet typography"
  :swatch "#6366f1"
  :aesthetic 'modern
  :max-width 760.0
  :sheet-mode t
  :sheet-radius 12.0
  :sheet-padding '(40 50)
  :block-gap 14.0
  :heading-top-gap 24.0
  :card-radius 12.0
  :pill-radius 999.0
  :title-size 30.0
  :body-size 15.0
  :body-line-height 1.70
  :code-size 13.0
  :h-sizes [23.5 19.5 16.5 15.0 14.0 13.5]
  :h1-divider t
  :toc-width 228.0)

;; 2. Bear: Warm cozy notebook with Bear's signature crimson red accent
(egaf-org-define-skin 'bear
  :label "Bear"
  :desc "Warm cozy notes, Bear crimson accent, soft measure"
  :swatch "#d9483b"
  :accent-override "#d9483b"
  :aesthetic 'modern
  :max-width 700.0
  :sheet-mode nil
  :sheet-radius 0.0
  :sheet-padding '(34 40)
  :block-gap 13.0
  :heading-top-gap 22.0
  :card-radius 8.0
  :pill-radius 999.0
  :title-size 28.0
  :body-size 15.0
  :body-line-height 1.68
  :code-size 12.5
  :h-sizes [22.5 19.0 16.0 14.5 13.8 13.0]
  :h1-divider nil
  :toc-width 220.0)

;; 3. Notion: Crisp clean wiki workspace, balanced density, flush canvas
(egaf-org-define-skin 'notion
  :label "Notion"
  :desc "Clean wiki canvas, crisp hierarchy, balanced density"
  :swatch "#2eaadc"
  :accent-override "#2eaadc"
  :aesthetic 'modern
  :max-width 780.0
  :sheet-mode nil
  :sheet-radius 0.0
  :sheet-padding '(30 44)
  :block-gap 10.0
  :heading-top-gap 20.0
  :card-radius 6.0
  :pill-radius 4.0
  :title-size 32.0
  :body-size 14.5
  :body-line-height 1.58
  :code-size 12.5
  :h-sizes [24.0 19.5 16.5 15.0 14.0 13.0]
  :h1-divider nil
  :toc-width 232.0)

;; 4. Geek: Obsidian-black & phosphor-green hacker terminal skin
(egaf-org-define-skin 'geek
  :label "Geek"
  :desc "Obsidian black & phosphor green, crisp hacker terminal"
  :swatch "#22c55e"
  :canvas-override "#070b08"
  :sheet-override "#0c130e"
  :card-override "#111b14"
  :border-override "#1d3323"
  :text-override "#d4f5dd"
  :text-sec-override "#8ec99f"
  :text-muted-override "#548262"
  :accent-override "#22c55e"
  :success-override "#4ade80"
  :force-mono t
  :aesthetic 'terminal
  :max-width 800.0
  :sheet-mode t
  :sheet-radius 8.0
  :sheet-padding '(32 40)
  :block-gap 12.0
  :heading-top-gap 20.0
  :card-radius 6.0
  :pill-radius 4.0
  :title-size 26.0
  :body-size 14.0
  :body-line-height 1.62
  :code-size 13.0
  :h-sizes [21.0 17.5 15.5 14.0 13.5 13.0]
  :h1-divider t
  :toc-width 224.0)

;; 5. Editorial: Magazine / iA Writer inspired reading layout
(egaf-org-define-skin 'editorial
  :label "Editorial"
  :desc "Long-form magazine measure, generous leading"
  :swatch "#8b5cf6"
  :aesthetic 'editorial
  :max-width 680.0
  :sheet-mode nil
  :sheet-radius 0.0
  :sheet-padding '(36 32)
  :block-gap 15.0
  :heading-top-gap 24.0
  :card-radius 6.0
  :pill-radius 4.0
  :title-size 32.0
  :body-size 15.5
  :body-line-height 1.78
  :code-size 12.5
  :h-sizes [24.0 19.5 16.0 14.5 13.5 13.0]
  :h1-divider t
  :toc-width 220.0)

;; 6. Minimal: Clean distraction-free workspace
(egaf-org-define-skin 'minimal
  :label "Minimal"
  :desc "Distraction-free flush canvas, compact density"
  :swatch "#71717a"
  :aesthetic 'modern
  :max-width 820.0
  :sheet-mode nil
  :sheet-radius 0.0
  :sheet-padding '(22 28)
  :block-gap 8.0
  :heading-top-gap 14.0
  :card-radius 6.0
  :pill-radius 6.0
  :title-size 24.0
  :body-size 14.0
  :body-line-height 1.55
  :code-size 12.0
  :h-sizes [20.0 17.0 15.0 14.0 13.5 13.0]
  :h1-divider nil
  :toc-width 210.0)

(provide 'egaf-org-skin)
;;; egaf-org-skin.el ends here
