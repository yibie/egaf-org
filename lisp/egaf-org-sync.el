;;; egaf-org-sync.el --- Live bidirectional sync with .org buffers -*- lexical-binding: t; -*-

;; Copyright (C) 2026
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Atomic buffer writeback, debounced live buffer observation, TODO cycling,
;; checkbox toggling, Babel execution, and async LaTeX preview caching for
;; `egaf-org'.  All mutations use `atomic-change-group' so native Emacs `C-/'
;; undo restores every GPU interaction cleanly.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'egaf-org-parser)

(declare-function org-babel-execute-src-block "ob-core")
(declare-function egaf-process-run "egaf")
(defvar org-confirm-babel-evaluate)

;;;; Atomic Buffer Mutations

(defun egaf-org-sync-replace-range (buf beg end new-text)
  "Atomically replace BEG..END in BUF with NEW-TEXT, preserving undo."
  (when (and (buffer-live-p buf)
             (integerp beg) (integerp end)
             (>= beg (with-current-buffer buf (point-min)))
             (<= end (with-current-buffer buf (point-max))))
    (with-current-buffer buf
      (let ((inhibit-read-only nil))
        (undo-boundary)
        (atomic-change-group
          (save-excursion
            (goto-char beg)
            (delete-region beg end)
            (insert new-text)))
        (undo-boundary)))
    t))

(defun egaf-org-sync-replace-block (buf block new-raw)
  "Replace BLOCK in BUF with NEW-RAW and return freshly parsed doc."
  (when (egaf-org-sync-replace-range
         buf
         (plist-get block :beg)
         (plist-get block :end)
         new-raw)
    (egaf-org-parse-buffer buf)))

(defun egaf-org-sync-toggle-checkbox (buf item)
  "Toggle checkbox state on list ITEM in BUF and return updated doc."
  (when (and (buffer-live-p buf) item)
    (let ((beg (plist-get item :beg))
          (end (plist-get item :end))
          (state (plist-get item :checkbox)))
      (when (and beg end state)
        (with-current-buffer buf
          (let* ((line (buffer-substring-no-properties beg end))
                 (next-box (if (eq state 'checked) "[ ]" "[X]"))
                 (updated (if (string-match "\\[[ Xx-]\\]" line)
                              (replace-match next-box t t line)
                            line)))
            (when (not (string= line updated))
              (egaf-org-sync-replace-range buf beg end updated)
              (egaf-org-parse-buffer buf))))))))

(defun egaf-org-sync-cycle-todo (buf doc heading-block)
  "Cycle TODO keyword on HEADING-BLOCK in BUF using DOC keyword sequence."
  (when (and (buffer-live-p buf) heading-block)
    (let* ((beg (plist-get heading-block :beg))
           (end (plist-get heading-block :end))
           (cur-todo (plist-get heading-block :todo))
           (seq (append (or (plist-get doc :todo-keywords)
                            egaf-org-parser-default-todo)
                        (or (plist-get doc :done-keywords)
                            egaf-org-parser-default-done)))
           ;; Cycle: nil -> first-todo -> ... -> first-done -> nil
           (next-todo
            (cond
             ((null cur-todo) (car seq))
             (t (let ((tail (member cur-todo seq)))
                  (if (and tail (cdr tail))
                      (cadr tail)
                    nil))))))
      (with-current-buffer buf
        (let* ((line (buffer-substring-no-properties beg end))
               (updated
                (cond
                 ((and cur-todo next-todo
                       (string-match
                        (format "\\`\\(\\*+[ \t]+\\)%s\\([ \t]+\\|\\'\\)"
                                (regexp-quote cur-todo))
                        line))
                  (replace-match (concat "\\1" next-todo "\\2") t nil line))
                 ((and cur-todo (null next-todo)
                       (string-match
                        (format "\\`\\(\\*+[ \t]+\\)%s[ \t]*"
                                (regexp-quote cur-todo))
                        line))
                  (replace-match "\\1" t nil line))
                 ((and (null cur-todo) next-todo
                       (string-match "\\`\\(\\*+[ \t]+\\)" line))
                  (replace-match (concat "\\1" next-todo " ") t nil line))
                 (t line))))
          (when (not (string= line updated))
            (egaf-org-sync-replace-range buf beg end updated)
            (egaf-org-parse-buffer buf)))))))

(defun egaf-org-sync-insert-after (buf block new-text)
  "Insert NEW-TEXT as a new Org block after BLOCK in BUF."
  (when (and (buffer-live-p buf) block)
    (let ((pos (plist-get block :end)))
      (with-current-buffer buf
        (undo-boundary)
        (atomic-change-group
          (save-excursion
            (goto-char (min pos (point-max)))
            (insert "\n\n" new-text)))
        (undo-boundary))
      (egaf-org-parse-buffer buf))))

(defun egaf-org-sync-jump-source (buf &optional block)
  "Show source BUF in its existing window (or side split) and jump to BLOCK."
  (when (buffer-live-p buf)
    (let ((win (or (get-buffer-window buf t)
                   (pop-to-buffer buf))))
      (when win
        (select-window win)
        (with-current-buffer buf
          (when (and buffer-file-name
                     (string-suffix-p ".org" buffer-file-name t)
                     (not (derived-mode-p 'org-mode)))
            (org-mode))
          (when (and block (plist-get block :beg))
            (goto-char (min (plist-get block :beg) (point-max)))
            (recenter)))))))

(defun egaf-org-sync-run-src-block (buf block)
  "Execute Org Babel src BLOCK inside BUF.
Returns non-nil on success, or signals/returns error string."
  (when (and (buffer-live-p buf) block (plist-get block :beg))
    (condition-case err
        (with-current-buffer buf
          (save-excursion
            (goto-char (plist-get block :beg))
            (forward-line 1)
            (require 'ob-core)
            (let ((org-confirm-babel-evaluate nil))
              (org-babel-execute-src-block))
            t))
      (error (error-message-string err)))))

;;;; Debounced Buffer Watcher

(defvar-local egaf-org-sync--watchers nil
  "Buffer-local alist of `(TOKEN . CALLBACK)' for active `egaf-org' views.")

(defvar-local egaf-org-sync--debounce-timer nil
  "Buffer-local debounce timer for `after-change-functions'.")

(defun egaf-org-sync--after-change (_beg _end _len)
  "Schedule debounced refresh for all attached `egaf-org' views."
  (when egaf-org-sync--watchers
    (when (timerp egaf-org-sync--debounce-timer)
      (cancel-timer egaf-org-sync--debounce-timer))
    (let ((buf (current-buffer)))
      (setq egaf-org-sync--debounce-timer
            (run-with-idle-timer
             0.08 nil
             (lambda ()
               (when (buffer-live-p buf)
                 (with-current-buffer buf
                   (setq egaf-org-sync--debounce-timer nil)
                   (dolist (entry (copy-sequence egaf-org-sync--watchers))
                     (ignore-errors (funcall (cdr entry) buf)))))))))))

(defun egaf-org-sync-watch (buf callback)
  "Watch BUF for edits and invoke CALLBACK with BUF (debounced).
Returns a zero-arg cleanup function."
  (when (buffer-live-p buf)
    (let ((tok (gensym "egaf-org-watch-")))
      (with-current-buffer buf
        (push (cons tok callback) egaf-org-sync--watchers)
        (add-hook 'after-change-functions #'egaf-org-sync--after-change nil t))
      (lambda ()
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (setq egaf-org-sync--watchers
                  (assq-delete-all tok egaf-org-sync--watchers))
            (unless egaf-org-sync--watchers
              (remove-hook 'after-change-functions #'egaf-org-sync--after-change t)
              (when (timerp egaf-org-sync--debounce-timer)
                (cancel-timer egaf-org-sync--debounce-timer)
                (setq egaf-org-sync--debounce-timer nil)))))))))

;;;; Debounced Cursor-Follow Watcher (Source Point -> Preview Scroll Sync)

(defvar-local egaf-org-sync--cursor-watchers nil
  "Buffer-local alist of `(TOKEN . CALLBACK)' notified on source point movement.")

(defvar-local egaf-org-sync--cursor-timer nil
  "Buffer-local debounce timer for `post-command-hook' cursor sync.")

(defvar-local egaf-org-sync--last-point nil
  "Last buffer point dispatched to cursor watchers.")

(defun egaf-org-sync--post-command ()
  "Schedule debounced cursor-follow sync when point moves in source buffer."
  (when (and egaf-org-sync--cursor-watchers
             (not (eql (point) egaf-org-sync--last-point)))
    (setq egaf-org-sync--last-point (point))
    (when (timerp egaf-org-sync--cursor-timer)
      (cancel-timer egaf-org-sync--cursor-timer))
    (let ((buf (current-buffer)))
      (setq egaf-org-sync--cursor-timer
            (run-with-idle-timer
             0.06 nil
             (lambda ()
               (when (buffer-live-p buf)
                 (with-current-buffer buf
                   (setq egaf-org-sync--cursor-timer nil)
                   (let ((pt (point)))
                     (dolist (entry (copy-sequence egaf-org-sync--cursor-watchers))
                       (ignore-errors (funcall (cdr entry) buf pt))))))))))))

(defun egaf-org-sync-watch-cursor (buf callback)
  "Watch cursor movement in BUF and call `(CALLBACK BUF POINT)' (debounced).
Returns a zero-arg cleanup function."
  (when (buffer-live-p buf)
    (let ((tok (gensym "egaf-org-cursor-")))
      (with-current-buffer buf
        (push (cons tok callback) egaf-org-sync--cursor-watchers)
        (add-hook 'post-command-hook #'egaf-org-sync--post-command nil t))
      (lambda ()
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (setq egaf-org-sync--cursor-watchers
                  (assq-delete-all tok egaf-org-sync--cursor-watchers))
            (unless egaf-org-sync--cursor-watchers
              (remove-hook 'post-command-hook #'egaf-org-sync--post-command t)
              (when (timerp egaf-org-sync--cursor-timer)
                (cancel-timer egaf-org-sync--cursor-timer)
                (setq egaf-org-sync--cursor-timer nil)))))))))

;;;; Async LaTeX Preview Renderer (non-blocking cache)

(defvar egaf-org-sync-latex-cache-dir
  (expand-file-name "egaf-org-latex" temporary-file-directory)
  "Directory storing cached PNG renders of Org LaTeX fragments.")

(defvar egaf-org-sync--latex-inflight (make-hash-table :test 'equal)
  "Hash table tracking in-flight LaTeX render jobs by cache key.")

(defun egaf-org-sync-latex-cached-path (formula &optional dark-p)
  "Return cached PNG path for FORMULA (with DARK-P theme variant), or nil."
  (let* ((key (sha1 (format "%s|%s" (if dark-p "dark" "light") formula)))
         (png (expand-file-name (concat key ".png") egaf-org-sync-latex-cache-dir)))
    (when (file-exists-p png) png)))

(defcustom egaf-org-sync-latex-delay 0.45
  "Idle delay in seconds before spawning background `latex'+`dvipng' renders.
Keeps initial document open completely free of TeX subprocess overhead."
  :type 'number
  :group 'egaf-org)

(defun egaf-org-sync-render-latex-async (formula dark-p callback)
  "Asynchronously render LaTeX FORMULA into a cached PNG and call CALLBACK.
Deferred on an idle timer so initial mount never stalls on TeX startup."
  (let* ((key (sha1 (format "%s|%s" (if dark-p "dark" "light") formula)))
         (dir egaf-org-sync-latex-cache-dir)
         (png (expand-file-name (concat key ".png") dir)))
    (cond
     ((file-exists-p png)
      (when callback (funcall callback png)))
     ((gethash key egaf-org-sync--latex-inflight) nil)
     ((and (executable-find "latex") (executable-find "dvipng"))
      (puthash key t egaf-org-sync--latex-inflight)
      (run-with-idle-timer
       (max 0.05 (float egaf-org-sync-latex-delay)) nil
       (lambda ()
         (make-directory dir t)
         (let* ((tex (expand-file-name (concat key ".tex") dir))
                (dvi (expand-file-name (concat key ".dvi") dir))
                (fg (if dark-p "rgb 0.92 0.92 0.94" "rgb 0.12 0.12 0.14"))
                (doc (concat
                      "\\documentclass[12pt]{article}\n"
                      "\\usepackage{amsmath,amssymb,amsfonts}\n"
                      "\\pagestyle{empty}\n"
                      "\\begin{document}\n"
                      "\\[\n" formula "\n\\]\n"
                      "\\end{document}\n"))
                (cmd (list "sh" "-c"
                           (format "cd %s && latex -interaction=nonstopmode -halt-on-error %s >/dev/null 2>&1 && dvipng -T tight -D 180 -bg Transparent -fg %s -o %s %s >/dev/null 2>&1"
                                   (shell-quote-argument dir)
                                   (shell-quote-argument tex)
                                   (shell-quote-argument fg)
                                   (shell-quote-argument png)
                                   (shell-quote-argument dvi)))))
           (with-temp-file tex (insert doc))
           (if (fboundp 'egaf-process-run)
               (egaf-process-run
                cmd
                :timeout 8.0
                :callback
                (lambda (_res)
                  (remhash key egaf-org-sync--latex-inflight)
                  (when (and (file-exists-p png) callback)
                    (funcall callback png))))
             (make-process
              :name (concat "egaf-org-latex-" (substring key 0 8))
              :command cmd
              :sentinel
              (lambda (_proc _ev)
                (remhash key egaf-org-sync--latex-inflight)
                (when (and (file-exists-p png) callback)
                  (funcall callback png))))))))))))

(provide 'egaf-org-sync)
;;; egaf-org-sync.el ends here
