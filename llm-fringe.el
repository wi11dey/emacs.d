;;; llm-fringe.el --- Mark LLM-written lines in the fringe -*- lexical-binding: t -*-
;; -*- start of LLM written code -*-

;; -*- end of LLM written code -*-
;; Author: Will Dey
;; Maintainer: Will Dey
;; Version: 1.0.0
;; Package-Requires: ((emacs "27.1"))
;; Keywords:
;; -*- start of LLM written code -*-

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

;; Hide comment lines containing literal LLM markers and mark the
;; intervening lines in the left fringe, giving diff-hl precedence.
;; Markers must follow the current mode's comment prefix on their own lines.
;; Blocks must not be nested.
;; Incomplete pairs are left visible.  `llm-fringe-mark' merges marked
;; regions; `llm-fringe-unmark' clears a region, splitting blocks as needed.
;; Both commands require an active selection.
;; Editing a marked line automatically unmarks it after the command.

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

(defcustom llm-fringe-start-marker "-*- start of LLM written code -*-"
  "Literal, nonempty, single-line string marking the start of an LLM block.
Recognized after a line's comment prefix, with case-sensitive matching.
Toggle `llm-fringe-mode' after changing this value."
  :type 'string
  :group 'llm-fringe)

(defcustom llm-fringe-end-marker "-*- end of LLM written code -*-"
  "Literal, nonempty, single-line string marking the end of an LLM block.
Recognized after a line's comment prefix, with case-sensitive matching.
Toggle `llm-fringe-mode' after changing this value."
  :type 'string
  :group 'llm-fringe)

(defface llm-fringe
  '((t :inherit font-lock-constant-face))
  "Face for LLM-written lines' fringe indicators."
  :group 'llm-fringe)

(defvar llm-fringe--inhibit-unmark nil
  "Non-nil while llm-fringe is changing its own markers.")

(defvar-local llm-fringe--changed-lines nil
  "Pairs of markers bounding lines edited during the current command.")

(defconst llm-fringe--keywords
  `((llm-fringe--match
     (0 '(face nil font-lock-multiline t))
     (1 '(face nil invisible llm-fringe))
     (2 '(face nil line-prefix
               ,(propertize " " 'display
                            '((when (not (llm-fringe--diff-hl-p buffer-position))
                                left-fringe vertical-bar llm-fringe)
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

(defun llm-fringe--search (markers limit &optional backward)
  "Find a comment line beginning with one of MARKERS, bounded by LIMIT.
Search backwards when BACKWARD is non-nil.  Match includes the comment prefix."
  (dolist (marker (list llm-fringe-start-marker llm-fringe-end-marker))
    (when (or (equal marker "") (string-match-p (rx (any "\n\r")) marker))
      (user-error "Markers must be nonempty single-line strings")))
  (comment-normalize-vars t)
  (when comment-start
    (let ((case-fold-search nil))
      (funcall (if backward #'re-search-backward #'re-search-forward)
               (rx-to-string `(seq line-start (* (any " \t"))
                                   (regexp ,comment-start-skip) (or ,@markers)))
               limit t))))

(defun llm-fringe--match (limit)
  "Match a complete block before LIMIT, capturing markers and contents."
  (when (llm-fringe--search (list llm-fringe-start-marker) limit)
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

(defun llm-fringe--before-change (beg end)
  "Remember whole lines affected by the impending change at BEG..END."
  (unless (or llm-fringe--inhibit-unmark undo-in-progress
              revert-buffer-in-progress-p)
    (save-excursion
      (save-restriction
        (widen)
        (goto-char end)
        (setq end (if (and (< beg end) (bolp))
                      end
                    (line-beginning-position 2)))
        (goto-char beg)
        (setq beg (line-beginning-position))
        (unless (seq-some (lambda (range)
                            (and (<= (car range) beg) (<= end (cdr range))))
                          llm-fringe--changed-lines)
          ;; Include new text on either side of an inserted newline.
          (push (cons (copy-marker beg) (copy-marker end t))
                llm-fringe--changed-lines))))))

(defun llm-fringe--post-command ()
  "Unmark edited lines after the editing command has finished."
  (let ((ranges (sort llm-fringe--changed-lines
                      (lambda (a b) (> (car a) (car b))))))
    (setq llm-fringe--changed-lines nil)
    (unwind-protect
        (unless buffer-read-only
          (save-match-data
            (dolist (range ranges)
              (when (< (car range) (cdr range))
                (llm-fringe--set-region (car range) (cdr range) nil)))))
      (dolist (range ranges)
        (set-marker (car range) nil)
        (set-marker (cdr range) nil)))))

;;;###autoload
(define-minor-mode llm-fringe-mode
  "Hide LLM marker lines and indicate their contents in the left fringe.
Editing marked lines automatically unmarks them after the command."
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
        (add-hook 'before-change-functions #'llm-fringe--before-change nil t)
        (add-hook 'post-command-hook #'llm-fringe--post-command nil t)
        (unless font-lock-mode (font-lock-mode 1)))
    (font-lock-remove-keywords nil llm-fringe--keywords)
    (remove-from-invisibility-spec 'llm-fringe)
    (remove-hook 'font-lock-extend-region-functions
                 #'llm-fringe--extend-region t)
    (remove-hook 'before-change-functions #'llm-fringe--before-change t)
    (remove-hook 'post-command-hook #'llm-fringe--post-command t)
    (setq llm-fringe--changed-lines nil))
  (save-restriction
    (widen)
    (font-lock-flush)))

(defun llm-fringe--set-region (beg end marked)
  "Set whole lines intersecting BEG..END to MARKED, preserving other spans."
  (barf-if-buffer-read-only)
  (unless (< beg end) (user-error "Select a nonempty region"))
  (save-excursion
    (save-restriction
      (widen)
      (goto-char end)
      (setq end (if (bolp) (point) (line-beginning-position 2)))
      (goto-char beg)
      (setq beg (line-beginning-position))
      (let (blocks ranges deletions covered)
        (goto-char (point-min))
        (while (llm-fringe--match (point-max))
          (push (list (match-beginning 1) (match-end 1)
                      (match-beginning 3) (match-end 3))
                blocks)
          (when (and marked (<= (match-beginning 0) beg)
                     (<= end (match-end 0)))
            (setq covered t)))
        (unless covered
          (when marked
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
              (unless marked
                (when (< body beg)
                  (push (cons (copy-marker body) (copy-marker (min beg close))) ranges))
                (when (< end close)
                  (push (cons (copy-marker (max end body)) (copy-marker close)) ranges)))))
          (when ranges
            (unless (and comment-start (not (equal comment-start "")))
              (user-error "Current mode has no comment syntax"))
            (comment-normalize-vars t))
          (let ((llm-fringe--inhibit-unmark t))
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
                      (comment-region pos (1- (point))))))))))))))

;;;###autoload
(defun llm-fringe-mark (beg end)
  "Mark whole lines intersecting BEG..END, merging existing marked spans.
Require an active region; insert markers using the current comment syntax."
  (interactive (if (use-region-p)
                   (list (region-beginning) (region-end))
                 (user-error "Select a nonempty region")))
  (llm-fringe--set-region beg end t)
  (unless llm-fringe-mode (llm-fringe-mode 1))
  (setq deactivate-mark nil))

;;;###autoload
(defun llm-fringe-unmark (beg end)
  "Unmark whole lines intersecting BEG..END, splitting blocks as needed.
Require an active region and preserve all non-marker text."
  (interactive (if (use-region-p)
                   (list (region-beginning) (region-end))
                 (user-error "Select a nonempty region")))
  (llm-fringe--set-region beg end nil)
  (setq deactivate-mark nil))

(provide 'llm-fringe)

;; -*- end of LLM written code -*-
;;; llm-fringe.el ends here
