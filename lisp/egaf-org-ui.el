;;; egaf-org-ui.el --- Responsive Craft-style Org workspace UI -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Pure declarative Craft-inspired workspace view for `egaf-org':
;; - Minimalist adaptive `egaf-toolbar' (Outline toggle, Skin switcher, Theme,
;;   Source jump, live Search)
;; - Fixed-height virtualized left TOC rail (`:virtual-items', auto-hides <720px)
;; - Centered Craft paper sheet / flush reading column with windowed rendering
;;   for massive Org documents
;; - Concise tabular `egaf-statusbar'

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'egaf)
(require 'egaf-org-parser)
(require 'egaf-org-skin)
(require 'egaf-org-blocks)

(defcustom egaf-org-ui-window-size 32
  "Maximum number of visible Org blocks rendered per viewport window.
Keeps massive Org files fast on first paint while allowing instant TOC jumps."
  :type 'integer
  :group 'egaf-org)

;;;; Helpers

(defun egaf-org-ui--dark-p (st &optional theme)
  "Heuristic check whether active THEME or EGAF style ST has a dark background."
  (let ((bg (or (and theme (plist-get theme :sheet-bg))
                (and (fboundp 'egaf-style-get) (egaf-style-get st :bg)))))
    (if (and (stringp bg) (string-match "\\`#\\([0-9a-fA-F]\\{2\\}\\)\\([0-9a-fA-F]\\{2\\}\\)\\([0-9a-fA-F]\\{2\\}\\)" bg))
        (let ((r (string-to-number (match-string 1 bg) 16))
              (g (string-to-number (match-string 2 bg) 16))
              (b (string-to-number (match-string 3 bg) 16)))
          (< (+ (* 0.299 r) (* 0.587 g) (* 0.114 b)) 128.0))
      t)))

(defun egaf-org-ui--settings-drawer (app st theme open)
  "Render slide-over right-hand Settings & Theme drawer when OPEN."
  (let* ((active-skin (or (egaf-get app :skin) 'craft))
         (active-pal (or (egaf-get app :theme) 'emacs))
         (skins (egaf-org-skin-names)))
    (egaf-drawer
     open
     :key 'egaf-org-settings-drawer
     :id 'egaf-org-settings-drawer
     :side 'right
     :width 312.0
     :title "Appearance"
     :subtitle "Themes, palettes & preview behavior"
     :style st
     :on-close (lambda () (egaf-set app :settings-open nil))
     :body
     (egaf-scroll
      :key 'egaf-org-settings-scroll
      :scroll-id 'egaf-org-settings-viewport
      :flex 1.0 :width 'fill :height 'fill
      :show-scrollbar t
      (egaf-vstack
       :width 'fill :padding '(14 16 24 16) :gap 18.0
       ;; Section 1: Theme / Skin Presets
       (egaf-vstack :width 'fill :gap 8.0
         (egaf-text "THEME & SKIN" :size 10.5 :weight 'bold
                    :color (egaf-style-get st :text-muted))
         (apply
          #'egaf-vstack :width 'fill :gap 6.0
          (mapcar
           (lambda (sk)
             (let* ((spec (egaf-org-skin-get sk))
                    (label (or (plist-get spec :label) (capitalize (symbol-name sk))))
                    (desc (or (plist-get spec :desc) ""))
                    (swatch (or (plist-get spec :swatch) (egaf-style-get st :accent)))
                    (sel-p (eq sk active-skin)))
               (egaf-hstack
                :key (list 'sk-opt sk)
                :width 'fill
                :padding '(9 12)
                :gap 10.0
                :align 'center
                :radius 9.0
                :bg (if sel-p
                        (egaf-color-alpha (egaf-style-get st :accent) 0.12)
                      (egaf-color-alpha (egaf-style-get st :text) 0.03))
                :border (if sel-p
                            (egaf-style-get st :accent)
                          (egaf-style-get st :border-subtle))
                :border-width (if sel-p 1.2 1.0)
                :cursor 'hand
                :hover-style (unless sel-p
                               (list :bg (egaf-color-alpha (egaf-style-get st :text) 0.06)))
                :on-click (lambda (_ev) (egaf-set app :skin sk))
                ;; Color swatch dot
                (egaf-box :width 14.0 :height 14.0 :radius 999.0
                          :bg swatch :flex-shrink 0.0)
                ;; Name & description
                (egaf-vstack :flex 1.0 :gap 2.0
                  (egaf-text label :size 13.0 :weight 'semibold
                             :color (egaf-style-get st :text))
                  (egaf-text desc :size 11.0 :ellipsis t
                             :color (egaf-style-get st :text-muted)))
                (when sel-p
                  (egaf-text "✓" :size 13.0 :weight 'bold
                             :color (egaf-color-legible
                                     (egaf-style-get st :accent)
                                     (egaf-style-get st :surface) 4.5))))))
           skins)))
       (egaf-divider :color (egaf-style-get st :border-subtle))
       ;; Section 2: Base Color Palette
       (egaf-vstack :width 'fill :gap 8.0
         (egaf-text "COLOR MODE" :size 10.5 :weight 'bold
                    :color (egaf-style-get st :text-muted))
         (egaf-segmented '((emacs "Emacs") (light "Light") (dark "Dark"))
                         :bind :theme
                         :id 'egaf-org-palette-seg
                         :item-width 84.0)
         (egaf-text (if (eq active-skin 'geek)
                        "Geek skin uses its own obsidian-green palette."
                      "Emacs mode adapts via OKLCH to your active Emacs theme.")
                    :size 11.0 :wrap t
                    :color (egaf-style-get st :text-muted)))
       (egaf-divider :color (egaf-style-get st :border-subtle))
       ;; Section 3: Preview Behavior Toggles
       (egaf-vstack :width 'fill :gap 8.0
         (egaf-text "PREVIEW" :size 10.5 :weight 'bold
                    :color (egaf-style-get st :text-muted))
         (egaf-hstack :width 'fill :justify 'between :align 'center
           (egaf-text "Follow source cursor" :size 13.0
                      :color (egaf-style-get st :text))
           (egaf-toggle :bind :follow-cursor :style st))
         (egaf-hstack :width 'fill :justify 'between :align 'center
           (egaf-text "Show outline rail" :size 13.0
                      :color (egaf-style-get st :text))
           (egaf-toggle :bind :toc-open :style st))
         (egaf-vstack :width 'fill :gap 6.0 :padding '(4 0 0 0)
           (egaf-text "Properties drawers" :size 12.5
                      :color (egaf-style-get st :text-secondary))
           (egaf-segmented '((compact "Compact") (expanded "Expanded") (hidden "Hidden"))
                           :bind :properties-mode
                           :id 'egaf-org-props-seg
                           :item-width 84.0))))))))

(defun egaf-org-ui--toc-rail (app theme toc selected-id collapsed-ids on-jump)
  "Render fixed-row virtualized left TOC outline rail."
  (let ((toc-w (plist-get theme :toc-width)))
    (egaf-vstack
     :key 'egaf-org-toc-rail
     :width toc-w
     :height 'fill
     :bg (plist-get theme :card-header-bg)
     :border-right (plist-get theme :border-subtle)
     :flex-shrink 0.0
     ;; TOC Header
     (egaf-hstack
      :width 'fill :padding '(12 14 8 14) :justify 'between :align 'center
      (egaf-text "OUTLINE" :size 10.5 :weight 'bold
                 :color (plist-get theme :text-muted))
      (egaf-text (format "%d" (length toc))
                 :size 10.5 :font "tabular"
                 :color (plist-get theme :text-muted)))
     ;; Virtualized TOC items (28px fixed height -> 120 FPS even with 1000 headings)
     (egaf-scroll
      :key 'egaf-org-toc-scroll
      :scroll-id 'egaf-org-toc-vlist
      :flex 1.0
      :width 'fill
      :show-scrollbar t
      :virtual-items toc
      :item-height 28.0
      :overscan 8
      :empty-node
      (egaf-box :width 'fill :padding '(24 14)
        (egaf-text "No headings" :size 12.0 :color (plist-get theme :text-muted)))
      :render-item
      (lambda (h _idx)
        (let* ((hid (plist-get h :id))
               (lvl (plist-get h :level))
               (title (or (plist-get h :title) ""))
               (todo (plist-get h :todo))
               (done-p (plist-get h :done-p))
               (sel-p (and selected-id (= hid selected-id)))
               (fold-p (and (memq hid collapsed-ids) t))
               (indent (float (+ 10 (* (1- (min lvl 5)) 12)))))
          (egaf-hstack
           :key (list 'toc hid)
           :width 'fill :height 28.0
           :padding (list 0 10 0 indent)
           :align 'center :gap 5.0
           :radius 6.0
           :bg (when sel-p (plist-get theme :selected-bg))
           :hover-style (unless sel-p (list :bg (plist-get theme :hover-bg)))
           :cursor 'hand
           :on-click (lambda (_ev) (funcall on-jump h))
           (egaf-text (if fold-p "▸" (if (= lvl 1) "•" "·"))
                      :size 11.0
                      :color (if sel-p
                                 (plist-get theme :accent-text)
                               (plist-get theme :text-muted)))
           (when todo
             (egaf-text (if done-p "✓" "○")
                        :size 10.5
                        :color (if done-p
                                   (plist-get theme :success)
                                 (plist-get theme :accent-text))))
           (egaf-text title
                      :flex 1.0
                      :size (if (= lvl 1) 12.5 12.0)
                      :weight (if (or sel-p (= lvl 1)) 'semibold 'normal)
                      :color (cond
                              (sel-p (plist-get theme :accent-text))
                              (done-p (plist-get theme :text-muted))
                              (t (plist-get theme :text-secondary)))
                      :ellipsis t))))))))

(defun egaf-org-ui--doc-header (theme doc)
  "Render Craft-style document cover header (title, subtitle, meta strip)."
  (let* ((title (or (plist-get doc :title) "Untitled"))
         (subtitle (plist-get doc :subtitle))
         (author (plist-get doc :author))
         (date (plist-get doc :date))
         (stats (plist-get doc :stats))
         (words (or (plist-get stats :words) 0))
         (todos (or (plist-get stats :todos) 0))
         (done (or (plist-get stats :done) 0))
         (total-tasks (+ todos done))
         (meta-parts
          (delq nil
                (list author
                      date
                      (format "%d words" words)
                      (when (> total-tasks 0)
                        (format "%d/%d tasks done" done total-tasks))))))
    (egaf-vstack
     :key 'egaf-org-doc-header
     :width 'fill
     :gap 8.0
     :padding '(0 0 18 0)
     (egaf-text title
                :size (plist-get theme :title-size)
                :weight 'bold
                :line-height 1.25
                :wrap t
                :color (plist-get theme :text))
     (when (and subtitle (not (string-empty-p subtitle)))
       (egaf-text subtitle
                  :size 15.5
                  :line-height 1.45
                  :wrap t
                  :color (plist-get theme :text-secondary)))
     (when meta-parts
       (egaf-hstack :width 'fill :gap 8.0 :align 'center :wrap t
         (egaf-text (string-join meta-parts "  ·  ")
                    :size 12.0
                    :color (plist-get theme :text-muted))))
     (egaf-box :width 'fill :padding '(6 0 0 0)
       (egaf-divider :color (plist-get theme :border-subtle))))))

;;;; Main Workspace Renderer

(defun egaf-org-ui-render (app st vw _vh callbacks)
  "Render the full responsive Craft `egaf-org' workspace for viewport VW."
  (let* ((doc (or (egaf-get app :doc)
                  (list :title "No Org Buffer" :blocks nil :toc nil :stats nil)))
         (skin-name (or (egaf-get app :skin) 'craft))
         (theme (egaf-org-skin-resolve skin-name st))
         (dark-p (egaf-org-ui--dark-p st theme))
         (toc-open (and (egaf-get app :toc-open t) (>= vw 720.0)))
         (settings-open (and (egaf-get app :settings-open) t))
         (query (or (egaf-get app :query) ""))
         (collapsed (egaf-get app :collapsed))
         (expanded-drawers (egaf-get app :expanded-drawers))
         (expanded-src (egaf-get app :expanded-src))
         (active-id (egaf-get app :active-id))
         (follow-p (egaf-get app :follow-cursor t))
         (props-mode (or (egaf-get app :properties-mode) 'compact))
         (win-start (max 0 (or (egaf-get app :window-start) 0)))
         (_latex-rev (egaf-get app :latex-rev 0))
         (visible (egaf-org-visible-blocks (plist-get doc :blocks) collapsed query))
         (total-vis (length visible))
         (win-size (max 20 egaf-org-ui-window-size))
         (eff-start (if (>= win-start total-vis) 0 win-start))
         (slice (let ((tail (nthcdr eff-start visible)))
                  (if (> (length tail) win-size)
                      (cl-subseq tail 0 win-size)
                    tail)))
         (has-prev (> eff-start 0))
         (has-next (> total-vis (+ eff-start (length slice))))
         (stream-p (plist-get doc :stream-p))
         (chunk-beg (or (plist-get doc :chunk-beg) 1))
         (chunk-end (or (plist-get doc :chunk-end) 1))
         (chunk-pct (or (plist-get doc :chunk-pct) 0))
         (buf-size (or (plist-get doc :buf-size) 0))
         (stream-has-prev (and stream-p (> chunk-beg 1)))
         (stream-has-next (and stream-p (< chunk-end buf-size)))
         (stats (plist-get doc :stats))
         (sheet-p (and (plist-get theme :sheet-mode) (>= vw 680.0)))
         (sheet-pad (if (< vw 560.0) '(18 16) (plist-get theme :sheet-padding)))
         (doc-title (or (plist-get doc :title) "egaf-org")))
    (egaf-vstack
     :width 'fill :height 'fill
     :bg (plist-get theme :canvas-bg)
     ;; 1. Minimalist Toolbar (themes tucked cleanly into slide-over Settings drawer)
     (egaf-toolbar
      :id 'egaf-org-toolbar
      :breakpoint 720.0
      :left
      (list (egaf-button "Outline"
                         :id 'egaf-org-btn-toc
                         :variant 'ghost :size 'xs :style st
                         :active (egaf-get app :toc-open t)
                         :on-click (lambda (_e) (egaf-update app :toc-open #'not)))
            (egaf-button "Follow"
                         :id 'egaf-org-btn-follow
                         :variant 'ghost :size 'xs :style st
                         :active follow-p
                         :on-click (lambda (_e) (egaf-update app :follow-cursor #'not))))
      :center
      (egaf-text doc-title
                 :size 12.5 :weight 'medium
                 :color (egaf-style-get st :text-secondary)
                 :ellipsis t)
      :right
      (list (egaf-search-bar :bind :query
                             :id 'egaf-org-search-bar
                             :input-id 'egaf-org-search
                             :placeholder "Filter…"
                             :width (if (< vw 560.0) 112.0 154.0))
            (egaf-button "Settings"
                         :id 'egaf-org-btn-settings
                         :variant 'ghost :size 'xs :style st
                         :active settings-open
                         :on-click (lambda (_e) (egaf-update app :settings-open #'not)))))
     ;; 2. Main Body: Optional Virtualized TOC Rail + Centered Document Canvas
     (egaf-hstack
      :flex 1.0 :width 'fill :overflow 'hidden
      (when toc-open
        (egaf-org-ui--toc-rail
         app theme (plist-get doc :toc) active-id collapsed
         (plist-get callbacks :on-toc-jump)))
      (egaf-scroll
       :key 'egaf-org-doc-scroll
       :scroll-id 'egaf-org-doc-viewport
       :flex 1.0 :width 'fill :height 'fill
       :show-scrollbar t
       (egaf-vstack
        :width 'fill
        :align 'center
        :padding (if sheet-p '(24 24 48 24) '(12 16 40 16))
        (egaf-vstack
         :width 'fill
         :max-width (plist-get theme :max-width)
         :bg (plist-get theme :sheet-bg)
         :border (when sheet-p (plist-get theme :sheet-border))
         :border-width (if sheet-p 1.0 0.0)
         :radius (if sheet-p (plist-get theme :sheet-radius) 0.0)
         :padding sheet-pad
         :gap (plist-get theme :block-gap)
         ;; Document Cover Header
         (egaf-org-ui--doc-header theme doc)
         ;; Previous stream chunk / window button
         (when stream-has-prev
           (egaf-hstack :width 'fill :justify 'center :padding '(4 0)
             (egaf-button (format "↑ Previous section (at %d%%)" chunk-pct)
                          :variant 'secondary :size 'xs :style st
                          :on-click (lambda (_e)
                                      (when-let* ((fn (plist-get callbacks :on-stream-prev)))
                                        (funcall fn))))))
         (when (and (not stream-p) has-prev)
           (egaf-hstack :width 'fill :justify 'center :padding '(4 0)
             (egaf-button (format "↑ Load previous blocks (%d hidden above)" eff-start)
                          :variant 'secondary :size 'xs :style st
                          :on-click (lambda (_e)
                                      (egaf-set app :window-start
                                                (max 0 (- eff-start win-size)))))))
         ;; Rendered visible blocks
         (if (null slice)
             (egaf-empty-state
              (if (string-empty-p query) "Empty Org Document" "No Matching Blocks")
              :subtitle (if (string-empty-p query)
                            "Press g to open the .org buffer and start writing."
                          (format "No blocks matched \"%s\"." query))
              :style st)
           (apply #'egaf-vstack :width 'fill :gap (plist-get theme :block-gap)
                  (delq nil
                        (mapcar
                         (lambda (blk)
                           (egaf-org-blocks-render
                            app st theme blk
                            :collapsed-ids collapsed
                            :expanded-drawers expanded-drawers
                            :expanded-src expanded-src
                            :active-id active-id
                            :dark-p dark-p
                            :properties-mode props-mode
                            :callbacks callbacks))
                         slice))))
         ;; Next stream chunk / window button
         (when (and (not stream-p) has-next)
           (egaf-hstack :width 'fill :justify 'center :padding '(8 0 0 0)
             (egaf-button (format "↓ Load more blocks (%d remaining)"
                                  (- total-vis (+ eff-start (length slice))))
                          :variant 'secondary :size 'xs :style st
                          :on-click (lambda (_e)
                                      (egaf-set app :window-start
                                                (+ eff-start win-size))
                                      (egaf-scroll-to app 'egaf-org-doc-viewport 0.0 t)))))
         (when stream-has-next
           (egaf-hstack :width 'fill :justify 'center :padding '(10 0 0 0)
             (egaf-button (format "↓ Next section (from %d%%)"
                                  (min 100 (round (* 100.0 (/ (float chunk-end) (max 1.0 (float buf-size)))))))
                          :variant 'secondary :size 'xs :style st
                          :on-click (lambda (_e)
                                      (when-let* ((fn (plist-get callbacks :on-stream-next)))
                                        (funcall fn))))))))))
     ;; 3. Concise Statusbar
     (egaf-statusbar
      :left (egaf-text ", Settings · f Follow · o Outline · / Filter · g Source · Click block to jump"
                       :size 11.0 :color (plist-get theme :text-muted) :ellipsis t)
      :right (egaf-text (if stream-p
                            (format "%s · Stream %d%% · %d headings · %.1f MB"
                                    (plist-get theme :label)
                                    chunk-pct
                                    (or (plist-get stats :headings) 0)
                                    (/ (float buf-size) 1048576.0))
                          (format "%s · %d/%d blocks · %d words"
                                  (plist-get theme :label)
                                  (length slice)
                                  total-vis
                                  (or (plist-get stats :words) 0)))
                        :size 11.0 :font "tabular" :ellipsis nil
                        :color (plist-get theme :text-secondary)))
     ;; 4. Slide-over Appearance & Settings Drawer
     (egaf-org-ui--settings-drawer app st theme settings-open))))

(provide 'egaf-org-ui)
;;; egaf-org-ui.el ends here
