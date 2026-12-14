;;; egaf-org.el --- Craft-style GPU skin & fast renderer for Org-mode -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; Author: egaf-org contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (egaf "0.1"))
;; Keywords: outlines, org, faces, gpu
;; URL: https://github.com/emacs-gfx/egaf
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `egaf-org' is a Craft-inspired, 120 FPS GPU-accelerated skin & live
;; document workspace for Org-mode built on EGAF (`emacs-gfx/egaf').
;;
;; Public commands:
;; - `M-x egaf-org-open'   : Open the current `.org' buffer in `egaf-org'
;; - `M-x egaf-org-sample' : Open the bundled Craft showcase `.org' document
;; - `M-x egaf-org-mode'   : Minor mode in `org-mode' binding `C-c v' to open
;;
;; Public customization & skin API:
;; - `egaf-org-default-theme' : Defaults to `emacs' (OKLCH host-theme fusion)
;; - `egaf-org-default-skin'  : Defaults to `craft' (`craft', `editorial', `minimal')
;; - `egaf-org-define-skin'   : Register custom Org skins in `init.el'

;;; Code:

(eval-and-compile
  (dolist (f (list (bound-and-true-p byte-compile-current-file)
                   (and load-file-name
                        (not (string-suffix-p ".eln" load-file-name))
                        load-file-name)
                   (locate-library "egaf-org")
                   buffer-file-name))
    (when-let* ((d (and (stringp f)
                        (expand-file-name "lisp" (file-name-directory f)))))
      (when (file-directory-p d)
        (add-to-list 'load-path d)))))

(require 'cl-lib)
(require 'subr-x)
(require 'egaf)
(require 'egaf-org-parser)
(require 'egaf-org-sync)
(require 'egaf-org-skin)
(require 'egaf-org-blocks)
(require 'egaf-org-ui)

;;;; Customization

(defgroup egaf-org nil
  "Craft-style GPU skin and fast renderer for Org-mode."
  :group 'org
  :prefix "egaf-org-")

(defcustom egaf-org-default-theme 'emacs
  "Default EGAF color palette (`emacs', `dark', or `light')."
  :type '(choice (const emacs) (const dark) (const light))
  :group 'egaf-org)

(defcustom egaf-org-default-skin 'craft
  "Default Org visual skin (`craft', `editorial', `minimal', or custom)."
  :type 'symbol
  :group 'egaf-org)

(defcustom egaf-org-show-outline t
  "When non-nil, show the collapsible left TOC outline rail by default."
  :type 'boolean
  :group 'egaf-org)

(defcustom egaf-org-follow-cursor t
  "When non-nil, preview scrolls automatically to follow source `.org' point."
  :type 'boolean
  :group 'egaf-org)

(defcustom egaf-org-preview-window-ratio 0.5
  "Fraction of frame width used for the right-hand side-by-side preview window."
  :type 'number
  :group 'egaf-org)

;;;; Internal State & Callbacks

(defvar egaf-org--pending-source-buffer nil
  "Source `.org' buffer passed into `egaf-org-view' on mount.")

(defvar egaf-org--cleanup-table (make-hash-table :test 'eq :weakness 'key)
  "Weak map from `egaf-app' instance to its combined watcher cleanup thunk.")

(defun egaf-org--load-stream-chunk (app anchor &optional scroll-top-p)
  "Load and render the ~24KB streaming chunk at ANCHOR in APP's source buffer."
  (let* ((buf (egaf-get app :source-buffer))
         (doc (egaf-get app :doc))
         (idx (and doc (plist-get doc :stream-index))))
    (when (and (buffer-live-p buf) idx)
      (let ((new-doc (egaf-org-parse-stream-chunk buf idx anchor)))
        (egaf-batch
          (egaf-set app :doc new-doc)
          (egaf-set app :window-start 0))
        (when scroll-top-p
          (egaf-scroll-to app 'egaf-org-doc-viewport 0.0 nil))
        new-doc))))

(defun egaf-org--refresh-from-source (app)
  "Re-parse APP's bound source `.org' buffer (or active chunk in stream mode)."
  (let ((buf (egaf-get app :source-buffer))
        (doc (egaf-get app :doc)))
    (when (buffer-live-p buf)
      (if (and doc (plist-get doc :stream-p) (plist-get doc :stream-index))
          (egaf-org--load-stream-chunk app (or (plist-get doc :chunk-beg) 1) nil)
        (egaf-set app :doc (egaf-org-parse-buffer buf))))))

(defun egaf-org--follow-source-point (app pt)
  "Highlight and smoothly scroll APP's preview to the Org block at PT."
  (when (and (egaf-get app :follow-cursor t) (integerp pt))
    (let* ((doc (egaf-get app :doc)))
      ;; In streaming mode, transparently load the chunk containing PT
      (when (and doc (plist-get doc :stream-p))
        (let ((cbeg (or (plist-get doc :chunk-beg) 1))
              (cend (or (plist-get doc :chunk-end) 1)))
          (when (or (< pt cbeg) (> pt cend))
            (setq doc (egaf-org--load-stream-chunk app pt t)))))
      (let ((blk (and doc (egaf-org-parser-block-at-pos (plist-get doc :blocks) pt))))
        (when blk
          (let* ((bid (plist-get blk :id))
                 (prev-id (egaf-get app :active-id)))
            (unless (eql bid prev-id)
              (let* ((vis (egaf-org-visible-blocks (plist-get doc :blocks)
                                                   (egaf-get app :collapsed)
                                                   (egaf-get app :query)))
                     (pos (cl-position-if (lambda (b) (= (plist-get b :id) bid)) vis))
                     (win-size (max 20 egaf-org-ui-window-size)))
                (egaf-batch
                  (egaf-set app :active-id bid)
                  (when pos
                    (let ((target-win (* (/ pos win-size) win-size)))
                      (unless (eql target-win (egaf-get app :window-start))
                        (egaf-set app :window-start target-win)))))
                (when (and pos (fboundp 'egaf-scroll-into-view))
                  (let ((node-id (intern (format "egaf-org-blk-%d" bid))))
                    (egaf-scroll-into-view app 'egaf-org-doc-viewport node-id 48.0 t)))))))))))

(defun egaf-org--fast-find-file (file)
  "Open FILE into a live buffer without triggering heavy `org-mode' init.
If FILE is already visited in a buffer, reuse that buffer directly."
  (or (find-buffer-visiting file)
      (let ((auto-mode-alist nil)
            (magic-mode-alist nil)
            (find-file-hook nil)
            (large-file-warning-threshold nil))
        (find-file-noselect file))))

(defun egaf-org--bind-source-buffer (app buf &optional already-parsed)
  "Bind APP to live Org buffer BUF with debounced text & cursor sync.
When ALREADY-PARSED is non-nil, only attaches watchers without re-parsing."
  (when-let* ((old-cleanup (gethash app egaf-org--cleanup-table)))
    (ignore-errors (funcall old-cleanup))
    (remhash app egaf-org--cleanup-table))
  (when (buffer-live-p buf)
    (unless already-parsed
      (egaf-batch
        (egaf-set app :source-buffer buf)
        (egaf-set app :doc (egaf-org-parse-buffer buf))
        (egaf-set app :collapsed nil)
        (egaf-set app :active-id nil)
        (egaf-set app :window-start 0)))
    (let ((clean-edit (egaf-org-sync-watch
                       buf
                       (lambda (_b)
                         (egaf-org--refresh-from-source app))))
          (clean-cursor (egaf-org-sync-watch-cursor
                         buf
                         (lambda (_b pt)
                           (egaf-org--follow-source-point app pt)))))
      (puthash app
               (lambda ()
                 (ignore-errors (funcall clean-edit))
                 (ignore-errors (funcall clean-cursor)))
               egaf-org--cleanup-table))))

(defun egaf-org--callbacks (app)
  "Build interactive callback plist for `egaf-org-ui-render' on APP."
  (list
   :on-fold
   (lambda (bid)
     (egaf-update app :collapsed
                  (lambda (lst)
                    (if (memq bid lst) (remq bid lst) (cons bid lst)))))
   :on-drawer
   (lambda (bid)
     (egaf-update app :expanded-drawers
                  (lambda (lst)
                    (if (memq bid lst) (remq bid lst) (cons bid lst)))))
   :on-toggle-src
   (lambda (bid)
     (egaf-update app :expanded-src
                  (lambda (lst)
                    (if (memq bid lst) (remq bid lst) (cons bid lst)))))
   :on-todo
   (lambda (block)
     (let ((buf (egaf-get app :source-buffer))
           (doc (egaf-get app :doc)))
       (when-let* ((updated (egaf-org-sync-cycle-todo buf doc block)))
         (egaf-set app :doc updated))))
   :on-checkbox
   (lambda (item)
     (let ((buf (egaf-get app :source-buffer)))
       (when-let* ((updated (egaf-org-sync-toggle-checkbox buf item)))
         (egaf-set app :doc updated))))
   :on-jump
   (lambda (block)
     (let ((buf (egaf-get app :source-buffer)))
       (when (and block (plist-get block :id))
         (egaf-set app :active-id (plist-get block :id)))
       (if (buffer-live-p buf)
           (egaf-org-sync-jump-source buf block)
         (egaf-notify app "No source .org buffer bound" :variant 'warning))))
   :on-run
   (lambda (block)
     (let* ((buf (egaf-get app :source-buffer))
            (res (egaf-org-sync-run-src-block buf block)))
       (if (eq res t)
           (progn
             (egaf-org--refresh-from-source app)
             (egaf-notify app "Babel block executed" :variant 'success))
         (egaf-notify app (format "Babel error: %s" (or res "failed"))
                      :variant 'warning))))
   :on-stream-prev
   (lambda ()
     (let* ((doc (egaf-get app :doc))
            (cbeg (or (plist-get doc :chunk-beg) 1)))
       (egaf-org--load-stream-chunk
        app (max 1 (- cbeg egaf-org-stream-chunk-chars)) t)))
   :on-stream-next
   (lambda ()
     (let* ((doc (egaf-get app :doc))
            (cend (or (plist-get doc :chunk-end) 1)))
       (egaf-org--load-stream-chunk app (1+ cend) t)))
   :on-toc-jump
   (lambda (heading)
     (let* ((hid (plist-get heading :id))
            (hbeg (plist-get heading :beg))
            (doc (egaf-get app :doc)))
       (if (and doc (plist-get doc :stream-p) hbeg)
           (progn
             (egaf-org--load-stream-chunk app hbeg t)
             (egaf-set app :active-id hid))
         (let* ((vis (egaf-org-visible-blocks (plist-get doc :blocks)
                                              (egaf-get app :collapsed)
                                              (egaf-get app :query)))
                (pos (cl-position-if (lambda (b) (= (plist-get b :id) hid)) vis))
                (win-size (max 20 egaf-org-ui-window-size)))
           (egaf-batch
             (egaf-set app :active-id hid)
             (when pos
               (egaf-set app :window-start (* (/ pos win-size) win-size))))
           (when pos
             (let ((node-id (intern (format "egaf-org-blk-%d" hid))))
               (if (fboundp 'egaf-scroll-into-view)
                   (egaf-scroll-into-view app 'egaf-org-doc-viewport node-id 24.0 t)
                 (let ((rel-idx (mod pos win-size)))
                   (egaf-scroll-to app 'egaf-org-doc-viewport
                                   (float (* rel-idx 72)) t)))))))))))

;;;; Keymap & Declarative EGAF Application

(defvar-keymap egaf-org-view-map
  :doc "User-customizable keymap for `egaf-org-view'."
  "," (lambda () (interactive) (egaf-app-call 'egaf-org-view :toggle-settings))
  "f" (lambda () (interactive) (egaf-app-call 'egaf-org-view :toggle-follow))
  "o" (lambda () (interactive) (egaf-app-call 'egaf-org-view :toggle-outline))
  "s" (lambda () (interactive) (egaf-app-call 'egaf-org-view :cycle-skin))
  "t" (lambda () (interactive) (egaf-app-call 'egaf-org-view :cycle-theme))
  "g" (lambda () (interactive) (egaf-app-call 'egaf-org-view :open-source)))

(defun egaf-org--initial-state ()
  "Return initial reactive state plist for `egaf-org-view'."
  (let* ((buf (or (and (buffer-live-p egaf-org--pending-source-buffer)
                       egaf-org--pending-source-buffer)
                  (and (derived-mode-p 'org-mode) (current-buffer))))
         (doc (when (buffer-live-p buf)
                (egaf-org-parse-buffer buf))))
    (list :theme egaf-org-default-theme
          :skin egaf-org-default-skin
          :toc-open egaf-org-show-outline
          :follow-cursor egaf-org-follow-cursor
          :settings-open nil
          :properties-mode 'compact
          :query ""
          :source-buffer buf
          :doc doc
          :collapsed nil
          :expanded-drawers nil
          :expanded-src nil
          :active-id nil
          :window-start 0
          :latex-rev 0)))

(defun egaf-org--render (app st vw vh)
  "Top-level EGAF render entry for `egaf-org-view'."
  (egaf-org-ui-render app st vw vh (egaf-org--callbacks app)))

(egaf-defapp egaf-org-view
  :doc "Open the Craft-style GPU Org-mode Live Preview."
  :buffer "*egaf-org*"
  :palette :theme
  :keymap egaf-org-view-map
  :state #'egaf-org--initial-state
  :render #'egaf-org--render
  :on-mount
  (lambda (app)
    (when-let* ((buf (or egaf-org--pending-source-buffer
                         (egaf-get app :source-buffer))))
      (setq egaf-org--pending-source-buffer nil)
      (egaf-org--bind-source-buffer app buf (and (egaf-get app :doc) t))))
  :on-unmount
  (lambda (app)
    (when-let* ((cleanup (gethash app egaf-org--cleanup-table)))
      (ignore-errors (funcall cleanup))
      (remhash app egaf-org--cleanup-table)))
  :on-escape
  (lambda (app)
    (when (egaf-get app :settings-open)
      (egaf-set app :settings-open nil)))
  :shortcuts
  (list
   (cons "," (lambda (a) (egaf-update a :settings-open #'not)))
   (cons "f" (lambda (a) (egaf-update a :follow-cursor #'not)))
   (cons "o" (lambda (a) (egaf-update a :toc-open #'not)))
   (cons "s" (lambda (a) (egaf-update a :skin #'egaf-org-skin-next)))
   (cons "t" #'egaf-cycle-palette)
   (cons "/" (lambda (a) (egaf-focus a 'egaf-org-search)))
   (cons "g" (lambda (a)
               (let ((buf (egaf-get a :source-buffer)))
                 (when (buffer-live-p buf)
                   (egaf-org-sync-jump-source buf nil)))))
   (cons "r" (lambda (a)
               (egaf-org--refresh-from-source a)
               (egaf-notify a "Refreshed from .org buffer" :variant 'info)))
   (cons "[" (lambda (a)
               (let* ((doc (egaf-get a :doc))
                      (cbeg (or (plist-get doc :chunk-beg) 1)))
                 (when (and doc (plist-get doc :stream-p) (> cbeg 1))
                   (egaf-org--load-stream-chunk
                    a (max 1 (- cbeg egaf-org-stream-chunk-chars)) t)))))
   (cons "]" (lambda (a)
               (let* ((doc (egaf-get a :doc))
                      (cend (or (plist-get doc :chunk-end) 1))
                      (bsz (or (plist-get doc :buf-size) 0)))
                 (when (and doc (plist-get doc :stream-p) (< cend bsz))
                   (egaf-org--load-stream-chunk a (1+ cend) t)))))
   (cons "TAB" (lambda (a)
                 (when-let* ((aid (egaf-get a :active-id)))
                   (egaf-update a :collapsed
                                (lambda (lst)
                                  (if (memq aid lst)
                                      (remq aid lst)
                                    (cons aid lst))))))))
  :actions
  (list
   (list :toggle-settings
         (lambda (a) (egaf-update a :settings-open #'not))
         :doc "Toggle Appearance & Settings slide-over panel" :keys ",")
   (list :toggle-follow
         (lambda (a) (egaf-update a :follow-cursor #'not))
         :doc "Toggle cursor-follow scroll synchronization" :keys "f")
   (list :toggle-outline
         (lambda (a) (egaf-update a :toc-open #'not))
         :doc "Toggle left TOC outline rail" :keys "o")
   (list :cycle-skin
         (lambda (a) (egaf-update a :skin #'egaf-org-skin-next))
         :doc "Cycle Org visual skin (Craft / Editorial / Minimal)" :keys "s")
   (list :cycle-theme
         (lambda (a) (egaf-cycle-palette a))
         :doc "Cycle color palette (Emacs / Dark / Light)" :keys "t")
   (list :open-source
         (lambda (a)
           (when-let* ((buf (egaf-get a :source-buffer)))
             (egaf-org-sync-jump-source buf nil)))
         :doc "Jump to underlying .org source buffer" :keys "g")
   (list :refresh
         (lambda (a) (egaf-org--refresh-from-source a))
         :doc "Re-parse source .org buffer" :keys "r"))
  :queries
  (list
   (list :stats (lambda (a) (plist-get (egaf-get a :doc) :stats))
         :doc "Return current Org document statistics plist")
   (list :skin (lambda (a) (egaf-get a :skin))
         :doc "Return active skin symbol")
   (list :follow-cursor (lambda (a) (egaf-get a :follow-cursor))
         :doc "Return non-nil when cursor-follow scroll sync is enabled")))

;;;; Public User Commands & Minor Mode

;;;###autoload
(defun egaf-org-open (&optional buffer-or-file)
  "Open BUFFER-OR-FILE (default: current buffer) in the `egaf-org' GPU view."
  (interactive)
  (let* ((src-buf
          (cond
           ((bufferp buffer-or-file) buffer-or-file)
           ((stringp buffer-or-file) (egaf-org--fast-find-file buffer-or-file))
           (t (current-buffer))))
         (existing (and (fboundp 'egaf-app-find)
                        (egaf-app-find 'egaf-org-view))))
    (setq egaf-org--pending-source-buffer src-buf)
    (let ((view-buf (egaf-org-view)))
      (when (and existing (not (eq (egaf-get existing :source-buffer) src-buf)))
        (egaf-org--bind-source-buffer existing src-buf nil))
      view-buf)))

;;;###autoload
(defun egaf-org-preview (&optional buffer-or-file)
  "Toggle side-by-side Craft Live Preview for BUFFER-OR-FILE (default: current).
Opens the GPU preview in a right-hand split while keeping focus in your `.org'
buffer so you can edit natively with live cursor-follow scroll sync."
  (interactive)
  (let* ((src-win (selected-window))
         (src-buf (cond
                   ((bufferp buffer-or-file) buffer-or-file)
                   ((stringp buffer-or-file) (find-file-noselect buffer-or-file))
                   (t (current-buffer))))
         (preview-buf (get-buffer "*egaf-org*"))
         (preview-win (and preview-buf (get-buffer-window preview-buf))))
    (if (and preview-win (not (eq preview-win src-win))
             (let ((app (and (fboundp 'egaf-app-find)
                             (egaf-app-find 'egaf-org-view))))
               (and app (eq (egaf-get app :source-buffer) src-buf))))
        ;; Already previewing this buffer side-by-side -> toggle off cleanly
        (progn
          (delete-window preview-win)
          (when (buffer-live-p preview-buf)
            (kill-buffer preview-buf)))
      ;; Open or focus right-hand split, then return focus to source buffer
      (let* ((target-win (or preview-win
                             (let ((w (split-window-right)))
                               w))))
        (select-window target-win)
        (egaf-org-open src-buf)
        (when (window-live-p src-win)
          (select-window src-win))
        (get-buffer "*egaf-org*")))))

;;;###autoload
(defun egaf-org-sample ()
  "Open the bundled `showcase.org' side-by-side with its Craft Live Preview."
  (interactive)
  (let* ((root (file-name-directory (or (locate-library "egaf-org")
                                        load-file-name
                                        default-directory)))
         (sample (expand-file-name "examples/showcase.org" root)))
    (unless (file-exists-p sample)
      (user-error "Sample file not found: %s" sample))
    (let ((src-buf (find-file-noselect sample)))
      (switch-to-buffer src-buf)
      (unless (derived-mode-p 'org-mode)
        (org-mode))
      (egaf-org-mode 1)
      (egaf-org-preview src-buf))))

(defvar-keymap egaf-org-mode-map
  :doc "Keymap for `egaf-org-mode' inside `.org' buffers."
  "C-c v" #'egaf-org-preview)

;;;###autoload
(define-minor-mode egaf-org-mode
  "Minor mode bridging native `org-mode' buffers to `egaf-org' Live Preview.
Press `C-c v' to toggle the side-by-side Craft GPU preview while editing."
  :lighter " EgafOrg"
  :keymap egaf-org-mode-map)

(provide 'egaf-org)
;;; egaf-org.el ends here
