;;; llm-fringe.el --- Mark LLM-written lines in the fringe -*- lexical-binding: t -*-

;; Author: Will Dey
;; Maintainer: Will Dey
;; Version: 1.0.0
;; Package-Requires: ((emacs "27.1"))
;; Keywords:

;; This file is not part of GNU Emacs

;; This file is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; For a full copy of the GNU General Public License
;; see <http://www.gnu.org/licenses/>.

;;; Commentary:
;; -*- start of LLM written code -*-

;;; Code:

(require 'font-lock)
(require 'fringe)
(require 'newcomment)
(require 'rx)
(require 'seq)
(require 'subr-x)

;; -*- end of LLM written code -*-
(defgroup llm-fringe nil
  "Mark LLM-written lines in the fringe."
  :group 'convenience)
;; -*- start of LLM written code -*-

;;;###autoload
(defcustom llm-fringe-start-marker "-*- start of LLM written code -*-"
  "Literal, nonempty, single-line string marking the start of an LLM block.
Recognized after a line's comment prefix, with case-sensitive matching.
Toggle `llm-fringe-mode' after changing this value."
  :type 'string
  :safe #'stringp
  :group 'llm-fringe)

;;;###autoload
(defcustom llm-fringe-end-marker "-*- end of LLM written code -*-"
  "Literal, nonempty, single-line string marking the end of an LLM block.
Recognized after a line's comment prefix, with case-sensitive matching.
Toggle `llm-fringe-mode' after changing this value."
  :type 'string
  :safe #'stringp
  :group 'llm-fringe)

(defface llm-fringe
  '((t :inherit font-lock-constant-face))
  "Face for LLM-written lines' fringe indicators."
  :group 'llm-fringe)
;; -*- end of LLM written code -*-

(define-fringe-bitmap 'llm
  [#b00000111] nil nil '(top :periodic))
;; -*- start of LLM written code -*-

(defconst llm-fringe--keywords
  `((llm-fringe--match
     (0 '(face nil font-lock-multiline t))
     (1 '(face nil invisible llm-fringe))
     (2 '(face nil line-prefix
               ,(propertize " " 'display
                            '((when (not (llm-fringe--diff-hl-p buffer-position))
                                ;; -*- end of LLM written code -*-
                                left-fringe llm llm-fringe)
                              ;; -*- start of LLM written code -*-
                              (space :width 0)))))
     (3 '(face nil invisible llm-fringe))))
  "Font Lock rules for complete marker pairs and their contents.")

(defun llm-fringe--diff-hl-p (pos)
  "Return non-nil when diff-hl has an indicator on the line at POS."
  (save-excursion
    (goto-char pos)
    (let ((beg (line-beginning-position))
          (end (line-beginning-position 2)))
      (seq-some (lambda (overlay)
                  (and (overlay-get overlay 'diff-hl)
                       (overlay-get overlay 'before-string)
                       (<= beg (overlay-start overlay))
                       (< (overlay-start overlay) end)))
                (overlays-in beg end)))))

(defvar-local llm-fringe--regexp-cache nil
  "Marker regexps cached under the current comment syntax and marker strings.")

(defun llm-fringe--search (markers limit &optional backward)
  "Find a comment line beginning with one of MARKERS, bounded by LIMIT.
Search backwards when BACKWARD is non-nil.  Match includes the comment prefix."
  (comment-normalize-vars t)
  (when comment-start
    (let ((key (list comment-start-skip llm-fringe-start-marker llm-fringe-end-marker))
          (case-fold-search nil))
      (unless (equal key (car llm-fringe--regexp-cache))
        (dolist (marker (cdr key))
          (when (or (equal marker "") (string-match-p (rx (any "\n\r")) marker))
            (user-error "Markers must be nonempty single-line strings")))
        (setq llm-fringe--regexp-cache (list key)))
      (let ((regexp (cdr (assoc markers (cdr llm-fringe--regexp-cache)))))
        (unless regexp
          (setq regexp
                (rx-to-string `(seq line-start (* (any " \t"))
                                    (regexp ,comment-start-skip) (or ,@markers))))
          (push (cons markers regexp) (cdr llm-fringe--regexp-cache)))
        (funcall (if backward #'re-search-backward #'re-search-forward)
                 regexp limit t)))))

(defun llm-fringe--match (limit &optional start-limit)
  "Match a complete block before LIMIT, capturing markers and contents.
When START-LIMIT is non-nil, require the opening marker before it."
  (when (llm-fringe--search (list llm-fringe-start-marker) (or start-limit limit))
    (let ((beg (line-beginning-position))
          (body (line-beginning-position 2)))
      (goto-char body)
      (when (llm-fringe--search (list llm-fringe-end-marker) limit)
        (let ((end (line-beginning-position))
              (after (line-beginning-position 2)))
          (goto-char after)
          (set-match-data (list beg after beg body body end end after))
          t)))))

(defun llm-fringe--extend-region ()
  "Extend Font Lock's region to encompass complete marker pairs."
  (let ((beg font-lock-beg)
        (end font-lock-end)
        (delimiters (list llm-fringe-start-marker llm-fringe-end-marker)))
    (save-excursion
      (goto-char beg)
      (when (and (llm-fringe--search delimiters nil t)
                 (string-suffix-p llm-fringe-start-marker (match-string-no-properties 0)))
        (setq font-lock-beg (line-beginning-position)))
      (goto-char end)
      (when (and (llm-fringe--search delimiters nil t)
                 (string-suffix-p llm-fringe-start-marker (match-string-no-properties 0)))
        (forward-line 1)
        (when (llm-fringe--search (list llm-fringe-end-marker) nil)
          (setq font-lock-end (max end (line-beginning-position 2))))))
    (or (/= beg font-lock-beg) (/= end font-lock-end))))

;; -*- end of LLM written code -*-
(defvar-local llm-fringe--modified-tick nil)
(defun llm-fringe--reset-tick ()
  (setq llm-fringe--modified-tick (buffer-chars-modified-tick)))

;; -*- start of LLM written code -*-
(defun llm-fringe--post-command ()
  "After a text change, unmark only the line where point ends up."
  (unless (eql llm-fringe--modified-tick (buffer-chars-modified-tick))
    (let ((modified (buffer-modified-p))
          (deactivate-mark deactivate-mark))
      (unwind-protect
          (unless (or buffer-read-only
                      (memq this-command '(undo undo-start undo-only undo-redo
                                                undo-tree-undo undo-tree-redo)))
            (save-match-data
              (save-restriction
                (widen)
                (let ((beg (line-beginning-position))
                      (end (line-beginning-position 2)))
                  (when (< beg end)
                    (llm-fringe-mark :unmark beg end))))))
        (restore-buffer-modified-p modified)
        (llm-fringe--reset-tick)))))
;; -*- end of LLM written code -*-

;; -*- start of LLM written code -*-
;;;###autoload
(define-minor-mode llm-fringe-mode
  "Hide LLM marker lines and indicate their contents in the left fringe.
After a text edit, unmark only the line where point ends up.
Point movement and text-property changes do not trigger unmarking."
  :lighter " LLM"
  (if llm-fringe-mode
      (progn
        (font-lock-add-keywords nil llm-fringe--keywords 'append)
        (dolist (prop '(invisible line-prefix))
          (unless (memq prop font-lock-extra-managed-props)
            (setq-local font-lock-extra-managed-props
                        (cons prop font-lock-extra-managed-props))))
        (remove-from-invisibility-spec 'llm-fringe)
        (add-to-invisibility-spec 'llm-fringe)
        (add-hook 'font-lock-extend-region-functions
                  #'llm-fringe--extend-region nil t)
        (llm-fringe--reset-tick)
        (add-hook 'after-revert-hook #'llm-fringe--reset-tick nil t)
        (add-hook 'post-command-hook #'llm-fringe--post-command nil t)
        (unless font-lock-mode (font-lock-mode 1)))
    (font-lock-remove-keywords nil llm-fringe--keywords)
    (remove-from-invisibility-spec 'llm-fringe)
    (remove-hook 'font-lock-extend-region-functions
                 #'llm-fringe--extend-region t)
    (remove-hook 'after-revert-hook #'llm-fringe--reset-tick t)
    (remove-hook 'post-command-hook #'llm-fringe--post-command t)
    (setq llm-fringe--modified-tick nil))
  (save-restriction
    (widen)
    (font-lock-flush)))

;; -*- end of LLM written code -*-
;;;###autoload
(defun llm-fringe-mark (unmark beg end)
  "Mark lines between BEG and END, inclusive, as LLM-generated.
With prefix arg UNMARK, unmarks the region as LLM-generated.
Interactively, use the active region or the current line."
  (interactive (if (use-region-p)
                   (list current-prefix-arg (region-beginning) (region-end))
                 (list current-prefix-arg (line-beginning-position)
                       (line-beginning-position 2))))
  (barf-if-buffer-read-only)
  ;; -*- start of LLM written code -*-
  (save-excursion
    (save-restriction
      (widen)
      (goto-char end)
      (setq end (if (bolp) (point) (line-beginning-position 2)))
      (goto-char beg)
      (setq beg (line-beginning-position))
      (let (blocks ranges deletions covered)
        (if (not unmark)
            (goto-char (point-min))
          ;; Only the enclosing block and blocks starting in the region matter.
          (goto-char beg)
          (when (llm-fringe--search (list llm-fringe-start-marker llm-fringe-end-marker)
                                   nil t)
            (beginning-of-line)))
        (while (and (or (not unmark) (< (point) end))
                    (llm-fringe--match (point-max) (and unmark end)))
          (push (list (match-beginning 1) (match-end 1)
                      (match-beginning 3) (match-end 3))
                blocks)
          (when (and (not unmark) (<= (match-beginning 0) beg)
                     (<= end (match-end 0)))
            (setq covered t)))
        (unless covered
          (when (not unmark)
            ;; Merge touching blocks in both directions, including chains.
            (dolist (pass (list (reverse blocks) blocks))
              (pcase-dolist (`(,open ,_ ,_ ,after) pass)
                (when (and (<= open end) (<= beg after))
                  (setq beg (min beg open) end (max end after)))))
            (push (cons (copy-marker beg) (copy-marker end)) ranges))
          (pcase-dolist (`(,open ,body ,close ,after) (reverse blocks))
            (when (and (< open end) (< beg after))
              (push (cons open body) deletions)
              (push (cons close after) deletions)
              (unless (not unmark)
                (when (< body beg)
                  (push (cons (copy-marker body) (copy-marker (min beg close))) ranges))
                (when (< end close)
                  (push (cons (copy-marker (max end body)) (copy-marker close)) ranges)))))
          (when ranges
            (unless (and comment-start (not (equal comment-start "")))
              (user-error "Current mode has no comment syntax"))
            (comment-normalize-vars t))
          (atomic-change-group
            ;; Markers keep retained spans aligned while delimiters are removed.
            (dolist (line deletions)
              (delete-region (car line) (cdr line)))
            (dolist (range (sort ranges (lambda (a b) (> (car a) (car b)))))
              (when (< (car range) (cdr range))
                (dolist (boundary (list (cons (cdr range) llm-fringe-end-marker)
                                        (cons (car range) llm-fringe-start-marker)))
                  (goto-char (car boundary))
                  (unless (bolp) (insert "\n"))
                  (let ((pos (point))
                        (comment-style 'plain))
                    (insert (cdr boundary) "\n")
                    (comment-region pos (1- (point))))))))))))
  ;; -*- end of LLM written code -*-
  (llm-fringe--reset-tick)
  (setq deactivate-mark nil))

(provide 'llm-fringe)

;;; llm-fringe.el ends here
