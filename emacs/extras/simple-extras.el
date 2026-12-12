;;; simple-extras.el --- Extra functionality for the simple feature -*- lexical-binding: t -*-

;; Copyright (C) 2026

;; Author: Pablo Stafforini
;; URL: https://github.com/benthamite/dotfiles/tree/master/emacs/extras/simle-extras.el
;; Version: 0.2
;; Package-Requires: ((no-littering "1.1") (paths "0.1"))

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Extra functionality for the `simple' feature.

;;; Code:

(require 'cl-lib)
(require 'no-littering)
(require 'paths)
(require 'subr-x)

;;;; User options

(defgroup simple-extras ()
  "Extensions for `simple'."
  :group 'simple)

(defcustom simple-extras-new-buffer-auto-save-dir
  (file-name-concat no-littering-var-directory "auto-save/new-buffers/")
  "Directory in which to store auto-save files for new, non-file-visiting buffers."
  :type 'directory
  :group 'simple-extras
  :set (lambda (symbol value)
         (set-default symbol value)
         (unless (file-directory-p value)
           (make-directory value t))))

(defcustom simple-extras-secret-regexp
  (concat "sk-ant-[A-Za-z0-9_-]\\{20,\\}"
          "\\|sk-proj-[A-Za-z0-9_-]\\{20,\\}"
          "\\|sk-admin-[A-Za-z0-9_-]\\{20,\\}"
          "\\|sk-svcacct-[A-Za-z0-9_-]\\{20,\\}"
          "\\|sk-[A-Za-z0-9]\\{20,\\}"
          "\\|gh[pousr]_[A-Za-z0-9]\\{36\\}"
          "\\|github_pat_[A-Za-z0-9_]\\{22,\\}"
          "\\|xox[bporca]-[A-Za-z0-9-]\\{10,\\}"
          "\\|AKIA[0-9A-Z]\\{16\\}"
          "\\|-----BEGIN [A-Z ]*PRIVATE KEY-----")
  "Regexp matching credentials that must never reach an auto-save file.
Buffers whose text matches this are excluded from auto-saving by
`simple-extras-inhibit-auto-save-of-secrets'."
  :type 'regexp
  :group 'simple-extras)

(defcustom simple-extras-reachability-timeout 5
  "Seconds a reachability probe may take before the host counts as down.
See `simple-extras-probe-url'."
  :type 'natnum
  :group 'simple-extras)

;;;; Functions

;;;;; Editing

(defmacro simple-extras-delete-instead-of-kill (&rest body)
  "Replace `kill-region' with `delete-region' in BODY."
  `(cl-letf (((symbol-function 'kill-region)
	      (lambda (beg end)
		(delete-region beg end))))
     ,@body))

(defmacro simple-extras-copy-instead-of-kill (&rest body)
  "Replace `kill-region' with `kill-ring-save' in BODY."
  `(cl-letf (((symbol-function 'kill-region)
	      (lambda (beg end)
		(kill-ring-save beg end)
		(setq this-command 'kill-region))))
     ,@body))

(defun simple-extras-kill-whole-thing (thing)
  "Kill the `thing-at-point' for the specified kind of THING."
  (when-let* ((bounds (bounds-of-thing-at-point thing)))
    (kill-region (car bounds) (cdr bounds))))

;;;;;; Words

(defun simple-extras-delete-word (&optional arg)
  "Like `kill-word', but deletes instead of killing.
With argument ARG, do this that many times."
  (interactive "p")
  (simple-extras-delete-instead-of-kill (kill-word arg)))

(defun simple-extras-backward-delete-word (&optional arg)
  "Like `backward-kill-word', but deletes instead of killing.
With argument ARG, do this that many times."
  (interactive "p")
  (simple-extras-delete-instead-of-kill (backward-kill-word arg)))

(defun simple-extras-copy-word (&optional arg)
  "Like `kill-word', but copies instead of killing.
With argument ARG, do this that many times."
  (interactive "p")
  (simple-extras-copy-instead-of-kill (kill-word arg)))

;; The macro wasn't working for `backward-kill-word', so using a custom function.
(defun simple-extras-backward-copy-word ()
  "Like `backward-kill-word', but copies instead of killing."
  (interactive)
  (copy-region-as-kill (point) (progn (backward-word) (point))))

(defun simple-extras-kill-whole-word ()
  "Kill the word at point."
  (interactive)
  (simple-extras-kill-whole-thing 'word))

(defun simple-extras-delete-whole-word ()
  "Like `kill-whole-word', but deletes instead of killing."
  (interactive)
  (simple-extras-delete-instead-of-kill (simple-extras-kill-whole-word)))

(defun simple-extras-copy-whole-word ()
  "Like `kill-whole-word', but copies instead of killing.
With argument ARG, do this that many times."
  (interactive)
  (simple-extras-copy-instead-of-kill (simple-extras-kill-whole-word)))

(defun simple-extras-transpose-words-backward ()
  "Interchange words around point, leaving point at beginning."
  (interactive)
  (transpose-words -1))

;;;;;;
(defun simple-extras-backward-zap-to-char (arg char &optional interactive)
  "Kill backward up to and including ARGth occurrence of CHAR.
When run interactively, the argument INTERACTIVE is non-nil.
Case is ignored if `case-fold-search' is non-nil in the current buffer.
Goes backward if ARG is negative; error if CHAR not found.
See also `zap-up-to-char'.
If called interactively, do a case sensitive search if CHAR
is an upper-case character."
  (interactive (list (prefix-numeric-value current-prefix-arg)
		     (read-char-from-minibuffer "Zap to char: "
						nil 'read-char-history)
		     t))
  (zap-to-char (* -1 arg) char interactive))

(defun simple-extras-zap-copy-to-char (arg char)
  "Copy up to and including ARGth occurrence of CHAR.
Case is ignored if `case-fold-search' is non-nil in the current buffer.
Goes backward if ARG is negative; error if CHAR not found.
See also `zap-up-to-char'."
  (interactive (list (prefix-numeric-value current-prefix-arg)
		     (read-char-from-minibuffer "Zap to char: "
						nil 'read-char-history)))
  ;; Avoid "obsolete" warnings for translation-table-for-input.
  (with-no-warnings
    (if (char-table-p translation-table-for-input)
	(setq char (or (aref translation-table-for-input char) char))))
  (copy-region-as-kill (point) (progn
				 (search-forward (char-to-string char) nil nil arg)
				 (point))))

(defun simple-extras-backward-zap-copy-to-char ()
  "Copy backward up to and including ARGth occurrence of CHAR.
Case is ignored if `case-fold-search' is non-nil in the current buffer.
Goes backward if ARG is negative; error if CHAR not found.
See also `zap-up-to-char'."
  (interactive)
  (simple-extras-zap-copy-to-char -1 (read-char-from-minibuffer "Zap to char: "
								nil 'read-char-history)))

(defun simple-extras-zap-delete-to-char (arg char)
  "Copy up to and including ARGth occurrence of CHAR.
Case is ignored if `case-fold-search' is non-nil in the current buffer.
Goes backward if ARG is negative; error if CHAR not found.
See also `zap-up-to-char'."
  (interactive (list (prefix-numeric-value current-prefix-arg)
		     (read-char-from-minibuffer "Zap to char: "
						nil 'read-char-history)))
  ;; Avoid "obsolete" warnings for translation-table-for-input.
  (with-no-warnings
    (if (char-table-p translation-table-for-input)
	(setq char (or (aref translation-table-for-input char) char))))
  (delete-region (point) (progn
			   (search-forward (char-to-string char) nil nil arg)
			   (point))))

(defun simple-extras-backward-zap-delete-to-char ()
  "Copy backward up to and including ARGth occurrence of CHAR.
Case is ignored if `case-fold-search' is non-nil in the current buffer.
Goes backward if ARG is negative; error if CHAR not found.
See also `zap-up-to-char'."
  (interactive)
  (simple-extras-zap-delete-to-char -1 (read-char-from-minibuffer "Zap to char: "
								  nil 'read-char-history)))

(defun simple-extras-transpose-chars-backward ()
  "Interchange characters around point, moving backward one character."
  (interactive)
  (transpose-chars -1))

;;;;;; Lines

(defun simple-extras-delete-line (&optional arg)
  "Like `kill-line', but deletes instead of killing.
With prefix argument ARG, kill that many lines from point."
  (interactive "p")
  (simple-extras-delete-instead-of-kill (kill-line arg)))

(defun simple-extras-backward-delete-line ()
  "Like `backward-kill-line', but deletes instead of killing."
  (interactive "p")
  (simple-extras-delete-instead-of-kill (kill-line 0)))

(defun simple-extras-copy-line (&optional arg)
  "Like `kill-line', but copies instead of killing.
With prefix argument ARG, copy that many lines from point."
  (interactive "P")
  (simple-extras-copy-instead-of-kill (kill-line arg)))

(defun simple-extras-backward-copy-line ()
  "Like `backward-kill-line', but copies instead of killing."
  (interactive "P")
  (simple-extras-copy-instead-of-kill (kill-line 0)))

(defun simple-extras-kill-whole-line ()
  "Kill the line at point."
  (interactive)
  (simple-extras-kill-whole-thing 'line))

(defun simple-extras-delete-whole-line ()
  "Like the command `kill-whole-line', but deletes instead of killing."
  (interactive)
  (simple-extras-delete-instead-of-kill (simple-extras-kill-whole-line)))

(defun simple-extras-copy-whole-line ()
  "Like the command `kill-whole-line', but copies instead of killing."
  (interactive)
  (simple-extras-copy-instead-of-kill (simple-extras-kill-whole-line)))

(defun simple-extras-transpose-lines-backward ()
  "Exchange current line and previous line, leaving point between the two."
  (interactive)
  (transpose-lines -1))

;;;;;; Sentences

(defun simple-extras-delete-sentence (&optional arg)
  "Like `kill-sentence', but deletes instead of killing.
With ARG, repeat; negative ARG -N means delete back to Nth start of
sentence."
  (interactive "p")
  (simple-extras-delete-instead-of-kill (kill-sentence arg)))

(defun simple-extras-backward-delete-sentence (&optional arg)
  "Like `backward-kill-sentence', but deletes instead of killing.
With ARG, repeat, or delete forward to Nth end of sentence if
negative ARG -N."
  (interactive "p")
  (simple-extras-delete-instead-of-kill (backward-kill-sentence arg)))

(defun simple-extras-copy-sentence (&optional arg)
  "Like `kill-sentence', but copies instead of killing.
With ARG, repeat; negative ARG -N means copy back to Nth start of
sentence."
  (interactive "P")
  (simple-extras-copy-instead-of-kill (kill-sentence arg)))

(defun simple-extras-backward-copy-sentence (&optional arg)
  "Like `backward-kill-sentence', but copies instead of killing.
With ARG, repeat, or copy forward to Nth end of sentence if
negative ARG -N."
  (interactive "P")
  (simple-extras-copy-instead-of-kill (backward-kill-sentence arg)))

(defun simple-extras-kill-whole-sentence ()
  "Kill the sentence at point."
  (interactive)
  (simple-extras-kill-whole-thing 'sentence))

(defun simple-extras-delete-whole-sentence ()
  "Like `kill-whole-sentence', but deletes instead of killing."
  (interactive)
  (simple-extras-delete-instead-of-kill (simple-extras-kill-whole-sentence)))

(defun simple-extras-copy-whole-sentence ()
  "Like `kill-whole-sentence', but copies instead of killing."
  (interactive)
  (simple-extras-copy-instead-of-kill (simple-extras-kill-whole-sentence)))

(defun simple-extras-transpose-sentences-backward ()
  "Interchange the current sentence with the previous one."
  (interactive)
  (transpose-sentences -1))

;;;;;; Paragraphs

;; the functions below are derivatives of functions in `paragraphs.el' so maybe
;; they should be moved to another extra package there
;;;###autoload
(defun simple-extras-delete-paragraph (&optional arg)
  "Like `kill-paragraph', but deletes instead of killing.
With ARG N, delete forward to Nth end of paragraph;
negative ARG -N means delete backward to Nth start of paragraph."
  (interactive "p")
  (simple-extras-delete-instead-of-kill (kill-paragraph arg)))

;;;###autoload
(defun simple-extras-backward-delete-paragraph (&optional arg)
  "Like `backward-kill-paragraph', but deletes instead of killing.
With ARG N, delete back to Nth start of paragraph;
negative ARG -N means delete forward to Nth end of paragraph."
  (interactive "p")
  (simple-extras-delete-instead-of-kill (backward-kill-paragraph arg)))

;;;###autoload
(defun simple-extras-copy-paragraph (&optional arg)
  "Like `kill-paragraph', but copies instead of killing.
With ARG N, copy forward to Nth end of paragraph;
negative ARG -N means copy backward to Nth start of paragraph."
  (interactive "P")
  (simple-extras-copy-instead-of-kill (kill-paragraph arg)))

;;;###autoload
(defun simple-extras-backward-copy-paragraph (&optional arg)
  "Like `backward-kill-paragraph', but copies instead of killing.
With ARG N, copy back to Nth start of paragraph;
negative ARG -N means copy forward to Nth end of paragraph."
  (interactive "P")
  (simple-extras-copy-instead-of-kill (backward-kill-paragraph arg)))

;;;###autoload
(defun simple-extras-kill-whole-paragraph ()
  "Kill the paragraph at point."
  (interactive)
  (simple-extras-kill-whole-thing 'paragraph))

;;;###autoload
(defun simple-extras-delete-whole-paragraph ()
  "Like `kill-whole-paragraph', but deletes instead of killing."
  (interactive)
  (simple-extras-delete-instead-of-kill (simple-extras-kill-whole-paragraph)))

;;;###autoload
(defun simple-extras-copy-whole-paragraph ()
  "Like `kill-whole-paragraph', but copies instead of killing."
  (interactive)
  (simple-extras-copy-instead-of-kill (simple-extras-kill-whole-paragraph)))

;;;###autoload
(defun simple-extras-transpose-paragraphs-backward ()
  "Interchange the current paragraph with the previous one."
  (interactive)
  (transpose-paragraphs -1))

;;;;;; Sexps

;; ;; the functions below are derivatives of functions in `lisp.el' so maybe
;; ;; they should be moved to another extra package there
(defun simple-extras-delete-sexp (&optional arg)
  "Like `kill-sexp', but deletes instead of killing.
With ARG, delete that many sexps after point.
Negative arg -N means delete N sexps before point."
  (interactive "p")
  (simple-extras-delete-instead-of-kill (kill-sexp arg)))

(defun simple-extras-backward-delete-sexp (&optional arg)
  "Like `backward-kill-sexp', but deletes instead of killing.
With ARG, delete that many sexps before point.
Negative arg -N means delete N sexps after point."
  (interactive "p")
  (simple-extras-delete-instead-of-kill (backward-kill-sexp arg)))

(defun simple-extras-copy-sexp (&optional arg)
  "Like `kill-sexp', but copies instead of killing.
With ARG, copy that many sexps after point.
Negative arg -N means copy N sexps before point."
  (interactive "P")
  (simple-extras-copy-instead-of-kill (kill-sexp arg)))

(defun simple-extras-backward-copy-sexp (&optional arg)
  "Like `backward-kill-sexp', but copies instead of killing.
With ARG, copy that many sexps before point.
Negative arg -N means copy N sexps after point."
  (interactive "P")
  (simple-extras-copy-instead-of-kill (backward-kill-sexp arg)))

(defun simple-extras-kill-whole-sexp ()
  "Kill the sexp at point."
  (interactive)
  (simple-extras-kill-whole-thing 'sexp))

(defun simple-extras-delete-whole-sexp ()
  "Like `kill-whole-sexp', but deletes instead of killing."
  (interactive)
  (simple-extras-delete-instead-of-kill (simple-extras-kill-whole-sexp)))

(defun simple-extras-copy-whole-sexp ()
  "Like `kill-whole-sexp', but copies instead of killing."
  (interactive)
  (simple-extras-copy-instead-of-kill (simple-extras-kill-whole-sexp)))

(defun simple-extras-transpose-sexps-backward ()
  "Like `transpose-sexps', but in reverse order."
  (interactive)
  (transpose-sexps -1))

;;;;;; Region

(defun simple-extras-smart-kill-region ()
  "Kill region if the mark is active, else kill line."
  (interactive)
  (if (simple-extras--mark-active-p)
      (call-interactively 'kill-region)
    (call-interactively 'kill-whole-line)))

(defun simple-extras-smart-delete-region ()
  "Delete region if the mark is active, else delete line."
  (interactive)
  (if (simple-extras--mark-active-p)
      (call-interactively 'delete-region)
    (call-interactively 'simple-extras-delete-whole-line)))

(defun simple-extras-smart-copy-region ()
  "Copy region if the mark is usable, else copy line."
  (interactive)
  (if (simple-extras--mark-usable-p)
      (call-interactively 'copy-region-as-kill)
    (call-interactively 'simple-extras-copy-whole-line)))

(defun simple-extras--mark-usable-p ()
  "Return non-nil if region commands can use the mark."
  (condition-case nil
      (progn (mark) t)
    (mark-inactive nil)
    (error nil)))

(defun simple-extras--mark-active-p ()
  "Return non-nil if the current buffer's mark is active."
  (and mark-active (mark t)))

;;;;;; Yank

(defun simple-extras-yank-and-pop ()
  "Yank, then pop the last kill off the ring."
  (interactive)
  (yank)
  (when kill-ring
    (setq kill-ring (cdr kill-ring)))
  (when kill-ring-yank-pointer
    (setq kill-ring-yank-pointer kill-ring))
  (message "Last kill popped off kill-ring."))

(defun simple-extras-paste-no-properties ()
  "Paste the last kill without properties."
  (interactive)
  (let ((begin (point)))
    (yank)
    (set-text-properties begin (point) nil)))

;;;;; Other

;; spwhitton.name/blog/entry/transient-mark-mode/
(defun simple-extras-exchange-point-and-mark (arg)
  "Exchange point and mark, but reactivate mark a bit less often.

Specifically, invert the meaning of ARG in the case where
Transient Mark mode is on but the region is inactive."
  (interactive "P")
  (exchange-point-and-mark
   (if (and transient-mark-mode (not mark-active))
       (not arg)
     arg)))

;;;###autoload
(defun simple-extras-visible-mode-enhanced (&optional arg)
  "Set `visible-mode' and associated modes.
Toggle the mode if ARG is `toggle' or called interactively.
Enable the mode if ARG is nil, omitted, or a positive number.
Disable the mode if ARG is a negative
number."
  (interactive "P")
  (let ((arg (if (or (eq arg 'toggle)
		     (and (null arg) (called-interactively-p 'any)))
		 (if visible-mode 1 -1)
	       (or arg 1))))
    (visible-mode (* arg -1))
    (simple-extras-visible-mode-enhanced-dired arg)
    (simple-extras-visible-mode-enhanced-org arg)))

(declare-function dired-hide-details-mode "dired")
(declare-function dired-omit-mode "dired-x")
(defun simple-extras-visible-mode-enhanced-dired (&optional arg)
  "Set associated `dired' modes based on ARG."
  (when (derived-mode-p 'dired-mode)
    (dired-hide-details-mode arg)
    (dired-omit-mode arg)))

(declare-function org-tidy-mode "org-tidy")
(declare-function org-modern-mode "org-modern")
(autoload 'org-extras-inline-images "org-extras")
(defvar org-mode-hook)
(defun simple-extras-visible-mode-enhanced-org (&optional arg)
  "Set associated `org' modes based on ARG."
  (when (derived-mode-p 'org-mode 'org-agenda-mode 'org-msg-mode)
    (when (member 'org-tidy-mode org-mode-hook)
      (org-tidy-mode arg))
    (org-extras-inline-images arg)
    (when (and (not (derived-mode-p 'org-agenda-mode))
	       (featurep 'org-modern))
      (org-modern-mode arg)))
  (visible-mode (* arg -1)))

(defun simple-extras-count-words-dwim ()
  "Count the number of words in region, if active, otherwise in clipboard.
Either way, save count to kill ring."
  (interactive)
  (if (region-active-p)
      (let ((count (how-many "\\w+" (region-beginning) (region-end))))
	(message "%s words in region" count)
	(kill-new (number-to-string count))
	(message "region has %s words" count))
    (let ((clipboard-text (current-kill 0)))
      (with-temp-buffer
	(insert clipboard-text)
	(let ((clipboard-count (kill-new (format "%d" (count-words-region (point-min) (point-max))))))
	  (message clipboard-count))))))

;;;###autoload
(defun simple-extras-visual-line-mode-enhanced ()
  "Toggle `visual-line-mode' handling `truncate-lines'."
  (interactive)
  (if visual-line-mode
      (progn
	(visual-line-mode -1)
	(setq truncate-lines t))
    (visual-line-mode)
    (setq truncate-lines nil)))

;; inspired by
;; web.archive.org/web/20220527155813/with-emacs.com/posts/tips/quit-current-context/
;; protesilaos.com/emacs/dotemacs#h:5f78e837-0d27-4390-bd9a-6d0bca57fa50
(defun simple-extras-keyboard-quit-dwim ()
  "Do-What-I-Mean behaviour for a general `keyboard-quit'.

The DWIM behaviour of this command is as follows:

- When the region is active, disable it.
- When the Completions buffer is selected, close it.
- When the minibuffer is active, close it.
- When defining a keyboard macro, do nothing.
- When a prefix argument is given, do nothing.
- Otherwise, call `keyboard-quit'."
  (interactive)
  (cond ((region-active-p)
         ;; Avoid adding the region to the window selection.
         (setq saved-region-selection nil)
         (let (select-active-regions)
           (deactivate-mark)))
	((derived-mode-p 'completion-list-mode)
	 (delete-completion-window))
        ((eq last-command 'mode-exited) nil)
        (current-prefix-arg
         nil)
        (defining-kbd-macro
         (message
          (substitute-command-keys
           "Quit is ignored during macro defintion, use \\[kmacro-end-macro] if you want to stop macro definition"))
         (cancel-kbd-macro-events))
        ((active-minibuffer-window)
         (when (get-buffer-window "*Completions*")
           ;; hide completions first so point stays in active window when
           ;; outside the minibuffer
           (minibuffer-hide-completions))
         (abort-recursive-edit))
        (t
         ;; if we got this far just use the default so we don't miss
         ;; any upstream changes
         (keyboard-quit))))

;;;;; Indent

(defvar org-src-tab-acts-natively)
(autoload 'org-in-src-block-p "org")
(autoload 'org-narrow-to-block "org")
;; Adapted from `spacemacs/indent-region-or-buffer'.
(defun simple-extras-indent-dwim ()
  "Indent in a smart way, depending on context.
If a region is selected, indent it.  Otherwise, if point is on code block indent
block only, else indent whole buffer."
  (interactive)
  (save-excursion
    (if (region-active-p)
	(progn
	  (indent-region (region-beginning) (region-end))
	  (message "Indented selected region."))
      (if (when (derived-mode-p 'org-mode)
	    (org-in-src-block-p))
	  (let ((org-src-tab-acts-natively t))
	    (org-narrow-to-block)
	    (indent-region (point-min) (point-max) nil)
	    (widen))
	(indent-region (point-min) (point-max) nil)
	(message "Indented buffer.")))
    (whitespace-cleanup)))

;;;;; Strip

;; github.com/typester/emacs/blob/master/lisp/url/url-util.el
(defvar url-nonrelative-link)
(defun simple-extras-get-url-at-point (&optional pt)
  "Get the URL closest to point, but don't change position.
Has a preference for looking backward when not directly on a symbol.

If PT is non-nil, start at that position instead of `point'."
  ;; Not at all perfect - point must be right in the name.
  (save-excursion
    (if pt (goto-char pt))
    (let (start url)
      (save-excursion
	;; first see if you're just past a filename
	(if (not (eobp))
	    (if (looking-at "[] \t\n[{}()]") ; whitespace or some parens
		(progn
		  (skip-chars-backward " \n\t\r({[]})")
		  (if (not (bobp))
		      (backward-char 1)))))
	(if (and (char-after (point))
		 (string-match (eval-when-compile
				 (concat "[" "-%.?@a-zA-Z0-9()_/:~=&" "]"))
			       (char-to-string (char-after (point)))))
	    (progn
	      (skip-chars-backward "-%.?@a-zA-Z0-9()_/:~=&")
	      (setq start (point))
	      (skip-chars-forward "-%.?@a-zA-Z0-9()_/:~=&"))
	  (setq start (point)))
	(setq url (buffer-substring-no-properties start (point))))
      (if (and url (string-match "^(.*)\\.?$" url))
	  (setq url (match-string 1 url)))
      (if (and url (string-match "^URL:" url))
	  (setq url (substring url 4 nil)))
      (if (and url (string-match "\\.$" url))
	  (setq url (substring url 0 -1)))
      (if (and url (string-match "^www\\." url))
	  (setq url (concat "http://" url)))
      (if (and url (not (string-match url-nonrelative-link url)))
	  (setq url nil))
      url)))

(defun simple-extras-remove-trailing-slash (string)
  "Remove trailing slashes from STRING if present."
  (if (string-suffix-p "/" string)
      (substring string 0 -1)
    string))

(defun simple-extras-simplify-url (url)
  "Strip down a URL by removing the \"https\", \"www\", and trailing slashes."
  (simple-extras-remove-trailing-slash
   (replace-regexp-in-string "\\`\\(https?://\\)?\\(www\\.\\)?" "" url)))

(defun simple-extras-strip-url ()
  "Strip URL of unnecessary elements."
  (interactive)
  (let* ((bounds (bounds-of-thing-at-point 'url))
	 (url-original (simple-extras-get-url-at-point))
	 (url-stripped (and url-original
			    (simple-extras-simplify-url url-original))))
    (unless (and bounds url-original)
      (user-error "No URL at point"))
    (delete-region (car bounds) (cdr bounds))
    (goto-char (car bounds))
    (insert url-stripped)))

(defun simple-extras-strip-thing-at-point ()
  "Strip thing at point."
  (interactive)
  (cond ((simple-extras-get-url-at-point)
	 (simple-extras-strip-url))
	((thing-at-point 'filename)
	 (simple-extras-strip-filename-at-point))
	((thing-at-point 'symbol)
	 (simple-extras-strip-symbol-at-point))
	(t
	 (user-error "No strippable thing at point")))
  (unless (or (bolp) (eolp))
    (just-one-space 0)))

(defun simple-extras-strip-filename-at-point ()
  "Replace the filename at point with its nondirectory component."
  (let ((bounds (bounds-of-thing-at-point 'filename))
	(filename (thing-at-point 'filename t)))
    (delete-region (car bounds) (cdr bounds))
    (goto-char (car bounds))
    (insert (file-name-nondirectory filename))))

(defun simple-extras-strip-symbol-at-point ()
  "Replace the symbol at point with a simplified, slug-like form."
  (let ((bounds (bounds-of-thing-at-point 'symbol))
	(symbol (thing-at-point 'symbol t)))
    (delete-region (car bounds) (cdr bounds))
    (goto-char (car bounds))
    (insert (downcase symbol))))

;; stackoverflow.com/a/24283996/4479455
(defmacro simple-extras-save-excursion (&rest forms)
  "Like `save-excursion', but actually restore point.
FORMS are evaluated with point restored to its original position."
  (let ((old-point (gensym "old-point"))
	(old-buff (gensym "old-buff")))
    `(let ((,old-point (point))
	   (,old-buff (current-buffer)))
       (prog1
	   (progn ,@forms)
	 (unless (eq (current-buffer) ,old-buff)
	   (switch-to-buffer ,old-buff))
	 (goto-char ,old-point)))))

;; endlessparentheses.com/fill-and-unfill-paragraphs-with-a-single-key.html
(defun simple-extras-fill-or-unfill-paragraph ()
  "Like `fill-paragraph', but unfill if used twice."
  (interactive)
  (let ((fill-column
	 (if (eq last-command 'simple-extras-fill-or-unfill-paragraph)
	     (progn (setq this-command nil)
		    (point-max))
	   fill-column)))
    (call-interactively #'fill-paragraph)))

(autoload 'eww-current-url "eww")
(declare-function ebib-extras-get-field "ebib-extras")
(declare-function bibtex-extras-get-field "bibtex-extras")
(defun simple-extras-get-url (&optional url)
  "Get URL from URL, current buffer, or prompt user for it."
  (or url
      (pcase major-mode
	('eww-mode (eww-current-url))
	((or 'ebib-entry-mode 'ebib-index-mode) (ebib-extras-get-field "url"))
	('bibtex-mode (bibtex-extras-get-field "url")))
      (read-string "URL: " (current-kill 0))))

;;;;; Url-parse

(declare-function url-host "url-parse")
(declare-function url-type "url-parse")
(defun simple-extras-string-is-url-p (str)
  "Check if STR is a valid URL."
  (let ((url (url-generic-parse-url str)))
    (and (url-type url) (url-host url))))

;;;;; Conversion

;;;###autoload
(defun simple-extras-pandoc-convert (target &optional source content)
  "Convert CONTENT from SOURCE to TARGET using Pandoc.
If SOURCE is nil, use HTML.  If CONTENT is nil, use the system clipboard.  Use
Pandoc name for both SOURCE (https://pandoc.org/MANUAL.html#option--from) and
TARGET (https://pandoc.org/MANUAL.html#option--to)."
  (if content
      (with-temp-buffer
        (insert content)
        (call-process-region (point-min) (point-max) "pandoc" t t nil
                             "--wrap=none"
                             "-f" source
                             "-t" target)
        (buffer-string))
    (let* ((command (format "%%s | pandoc --wrap=none -f %%s -t %s" target))
           (output (shell-command-to-string (format command "pbv public.html" "html"))))
      (when (string-match-p "Could not access pasteboard contents" output)
        (setq output (shell-command-to-string (format command "pbpaste" source))))
      output)))

;;;;; Asciify

;; Adapted from xahlee.info/emacs/emacs/emacs_zap_gremlins.html
(defun simple-extras-asciify-text (&optional begin end)
  "Remove accents in some letters.  e.g. café → cafe.
Change European language characters into equivalent ASCII ones.
When called interactively, work on current line or text selection.

Optionally, remove accents in region from BEGIN to END."
  (interactive)
  (let (($charMap
         [
          ["ß" "ss"]
          ["á\\|à\\|â\\|ä\\|ā\\|ǎ\\|ã\\|å\\|ą\\|ă\\|ạ\\|ả\\|ả\\|ấ\\|ầ\\|ẩ\\|ẫ\\|ậ\\|ắ\\|ằ\\|ẳ\\|ặ" "a"]
          ["æ" "ae"]
          ["ç\\|č\\|ć" "c"]
          ["é\\|è\\|ê\\|ë\\|ē\\|ě\\|ę\\|ẹ\\|ẻ\\|ẽ\\|ế\\|ề\\|ể\\|ễ\\|ệ" "e"]
          ["í\\|ì\\|î\\|ï\\|ī\\|ǐ\\|ỉ\\|ị" "i"]
          ["ñ\\|ň\\|ń" "n"]
          ["ó\\|ò\\|ô\\|ö\\|õ\\|ǒ\\|ø\\|ō\\|ồ\\|ơ\\|ọ\\|ỏ\\|ố\\|ổ\\|ỗ\\|ộ\\|ớ\\|ờ\\|ở\\|ợ" "o"]
          ["ú\\|ù\\|û\\|ü\\|ū\\|ũ\\|ư\\|ụ\\|ủ\\|ứ\\|ừ\\|ử\\|ữ\\|ự"     "u"]
          ["ý\\|ÿ\\|ỳ\\|ỷ\\|ỹ"     "y"]
          ["þ" "th"]
          ["ď\\|ð\\|đ" "d"]
          ["ĩ" "i"]
          ["ľ\\|ĺ\\|ł" "l"]
          ["ř\\|ŕ" "r"]
          ["š\\|ś" "s"]
          ["ť" "t"]
          ["ž\\|ź\\|ż" "z"]
	  ["­" ""]       ; soft hyphen
          [" " " "]       ; thin space
          ["–" "-"]       ; dash
          ["—\\|一" "--"] ; em dash etc
	  ["¿" ""]
	  ["¡" ""]
	  ["…" ""]
          ])
        ($p1 (if begin begin
               (if (region-active-p)
                   (region-beginning)
                 (line-beginning-position))))
        ($p2 (if end end
               (if (region-active-p)
                   (region-end)
                 (line-end-position)))))
    (let ((case-fold-search t))
      (save-restriction
        (narrow-to-region $p1 $p2)
        (mapc
         (lambda ($pair)
           (goto-char (point-min))
           (while (re-search-forward (elt $pair 0) (point-max) t)
             (replace-match (elt $pair 1))))
         $charMap)))))

(defun simple-extras-asciify-string (string)
  "Return a new STRING e.g. café → cafe."
  (with-temp-buffer
    (insert string)
    (simple-extras-asciify-text (point-min) (point-max))
    (buffer-string)))

;;;;; Slugify

;;;###autoload
(defun simple-extras-slugify (string)
  "Convert STRING into slug.
When called interactively, prompt for STRING, copy the slug to the
kill ring, and echo it in the minibuffer."
  (interactive "sString to slugify: ")
  (let ((slug
         (downcase
          (simple-extras-slug-hyphenate
           (simple-extras-asciify-string
            (simple-extras--strip-unicode-punctuation string))))))
    (when (called-interactively-p 'any)
      (kill-new slug)
      (message "%s" slug))
    slug))

(defun simple-extras--strip-unicode-punctuation (string)
  "Replace Unicode punctuation in STRING with spaces."
  (apply #'string
         (mapcar (lambda (ch)
                   (let ((cat (get-char-code-property ch 'general-category)))
                     (if (and (symbolp cat)
                              (string-prefix-p "P" (symbol-name cat)))
                         ?\s
                       ch)))
                 (string-to-list string))))

;;;###autoload
(defun simple-extras-slugify-clipboard ()
  "Convert the clipboard or first element in kill ring into a slug."
  (interactive)
  (kill-new (simple-extras-slugify (current-kill 0))))

(defun simple-extras-slug-hyphenate (str)
  "Replace spaces and underscores with hyphens in STR.
Also replace multiple hyphens with a single one and remove any
leading and trailing hyphen."
  (replace-regexp-in-string
   "^-\\|-$" ""
   (replace-regexp-in-string
    "-\\{2,\\}" "-"
    (replace-regexp-in-string "_\\|\\.\\|\s+" "-" str))))

;;;;; auto-save-mode

(defun simple-extras-is-new-buffer-p ()
  "Return t iff the current buffer is a new, non-file-visiting buffer."
  (and (not buffer-file-name)
       (string-match "^untitled" (buffer-name))))

(defun simple-extras-new-buffer-enable-auto-save ()
  "Enable auto-save for new, non-file-visiting buffers.
Does nothing when the buffer already has an auto-save file name.  This runs from
`buffer-list-update-hook', which fires on nearly every command, and each call to
`auto-save-mode' recomputes `buffer-auto-save-file-name' — a name that, for a
buffer visiting no file, contains a random component.  Calling it repeatedly
therefore renamed the auto-save target continuously, so every auto-save wrote a
new file and orphaned the previous one.
Buffers containing credentials are left alone, so that
`simple-extras-inhibit-auto-save-of-secrets' is not undone."
  (when (and (simple-extras-is-new-buffer-p)
             (not buffer-auto-save-file-name)
             (not (simple-extras-buffer-contains-secret-p)))
    (auto-save-mode 1)))

(add-hook 'buffer-list-update-hook #'simple-extras-new-buffer-enable-auto-save)

(defun simple-extras-new-buffer-auto-save-dir (orig-func &rest args)
  "Use a standard location for auto-save files for non-file-visiting buffers.
ORIG-FUNC is the original function being advised.  ARGS are the arguments passed
to it."
  (if (simple-extras-is-new-buffer-p)
      (let ((default-directory simple-extras-new-buffer-auto-save-dir))
	(apply orig-func args))
    (apply orig-func args)))

(advice-add 'auto-save-mode :around #'simple-extras-new-buffer-auto-save-dir)

(defvar-local simple-extras--secret-scan-tick nil
  "Value of `buffer-chars-modified-tick' when this buffer was last scanned.")

(defvar-local simple-extras--secret-scan-result nil
  "Cached result of the last `simple-extras-scan-buffer-for-secret' call.")

(defun simple-extras-inhibit-auto-save-of-secrets (&rest _)
  "Stop any buffer holding a credential from being auto-saved to disk.
Emacs auto-saves non-file-visiting buffers into a permanent directory and never
removes those files when the buffer is killed unsaved, so a credential pasted
into a scratch buffer would otherwise persist indefinitely."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and buffer-auto-save-file-name
                 (or (simple-extras-visiting-decrypted-file-p)
                     (simple-extras-buffer-contains-secret-p)))
        (simple-extras-disable-auto-save)))))

(defun simple-extras-disable-auto-save ()
  "Turn off auto-saving for the current buffer and delete its auto-save file.
The existing file is deleted because it may already contain the credential."
  (let ((file buffer-auto-save-file-name))
    (setq buffer-auto-save-file-name nil)
    (when (and file (file-exists-p file))
      (ignore-errors (delete-file file))))
  (message "Auto-save disabled for %s: buffer holds a secret" (buffer-name)))

(defun simple-extras-visiting-decrypted-file-p ()
  "Return non-nil iff the buffer visits a file in the temporary directory.
Password managers and encryption tools such as `gpg' and `op' decrypt an entry
to a file under `temporary-file-directory' and open an editor on it.  Every such
file is a decrypted secret, whatever its contents, so location is a surer test
than any pattern.  A pattern must recognise the credential format in advance,
and it never will for all of them -- a passphrase, a recovery code or a bank
detail looks like ordinary text."
  (and buffer-file-name
       (file-in-directory-p buffer-file-name temporary-file-directory)))

(defun simple-extras-buffer-contains-secret-p ()
  "Return non-nil iff the current buffer appears to contain a credential.
The result is cached until the buffer's text next changes, so that this stays
cheap when called from frequently-run hooks."
  (let ((tick (buffer-chars-modified-tick)))
    (unless (eq tick simple-extras--secret-scan-tick)
      (setq simple-extras--secret-scan-tick tick
            simple-extras--secret-scan-result
            (simple-extras-scan-buffer-for-secret)))
    simple-extras--secret-scan-result))

(defun simple-extras-scan-buffer-for-secret ()
  "Return non-nil iff the buffer's text matches `simple-extras-secret-regexp'."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (and (re-search-forward simple-extras-secret-regexp nil t) t))))

(advice-add 'do-auto-save :before #'simple-extras-inhibit-auto-save-of-secrets)

(defun simple-extras-backup-enable-predicate (name)
  "Return non-nil iff Emacs may write a backup of the file NAME.
Refuses every file in `temporary-file-directory'.  A backup there once leaked
38 password entries: a password manager decrypted each entry to a temporary
file, Emacs kept a permanent copy of it, and the manager's shredding on exit
then removed only its own file."
  (and (not (file-in-directory-p name temporary-file-directory))
       (normal-backup-enable-predicate name)))

(setq backup-enable-predicate #'simple-extras-backup-enable-predicate)

;;;;; sort

;; adapted from alphapapa’s unpackaged package
(defun simple-extras-sort-sexps (beg end)
  "Sort sexps in region between BEG and END."
  (interactive "r")
  (cl-flet ((skip-whitespace () (while (looking-at (rx (1+ (or space "\n"))))
                                  (goto-char (match-end 0))))
            (skip-both () (while (cond ((or (nth 4 (syntax-ppss))
                                            (ignore-errors
                                              (save-excursion
                                                (forward-char 1)
                                                (nth 4 (syntax-ppss)))))
                                        (forward-line 1))
                                       ((looking-at (rx (1+ (or space "\n"))))
                                        (goto-char (match-end 0)))))))
    (save-excursion
      (save-restriction
        (narrow-to-region beg end)
        (goto-char beg)
        (skip-both)
        (cl-destructuring-bind (sexps markers)
            (cl-loop do (skip-whitespace)
                     for start = (point-marker)
                     for sexp = (ignore-errors
                                  (read (current-buffer)))
                     for end = (point-marker)
                     while sexp
                     ;; Collect the real string, then one used for sorting.
                     collect (cons (buffer-substring (marker-position start) (marker-position end))
                                   (save-excursion
                                     (goto-char (marker-position start))
                                     (skip-both)
                                     (buffer-substring (point) (marker-position end))))
                     into sexps
                     collect (cons start end)
                     into markers
                     finally return (list sexps markers))
          (setq sexps (sort sexps (lambda (a b)
                                    (string< (cdr a) (cdr b)))))
          (cl-loop for (real . sort) in sexps
                   for (start . end) in markers
                   do (progn
                        (goto-char (marker-position start))
                        (insert-before-markers real)
                        (delete-region (point) (marker-position end)))))))))

;;;;; Misc

(defun simple-extras-init-disable-funs (seconds funs)
  "Disable functions in list FUNS after SECONDS."
  (dolist (fun funs)
    (run-with-timer seconds nil (lambda () (advice-add fun :override #'ignore)))))

;; emacs.stackexchange.com/a/24658/32089
(defun simple-extras-advice-remove-all (sym)
  "Remove all advices from symbol SYM."
  (interactive "aFunction symbol: ")
  (advice-mapc (lambda (advice _props) (advice-remove sym advice)) sym))

(declare-function org-extras-narrow-to-entry-and-children "org-extras")
(declare-function ledger-mode-extras-narrow-to-xact "ledger-mode-extras")
(autoload 'markdown-narrow-to-subtree "markdown-mode")
;; Modified from endlessparentheses.com/emacs-narrow-or-widen-dwim.html
(defun simple-extras-narrow-or-widen-dwim ()
  "Widen if buffer is narrowed, narrow-dwim otherwise.
Dwim means: region, org-src-block, org-subtree, ledger
transaction, or defun, whichever applies first.  Narrowing to
org-src-block actually calls `org-edit-src-code'.

With prefix P, don't widen, just narrow even if buffer
is already narrowed."
  (declare (interactive-only t))
  (interactive)
  (cond ((buffer-narrowed-p) (widen))
        ((region-active-p)
         (narrow-to-region (region-beginning)
                           (region-end)))
        ((derived-mode-p 'org-mode)
         ;; `org-edit-src-code' is not a real narrowing
         ;; command. Remove this first conditional if
         ;; you don't want it.
         (cond ((ignore-errors (org-narrow-to-block) t))
               (t (org-extras-narrow-to-entry-and-children))))
	((derived-mode-p 'markdown-mode)
	 (markdown-narrow-to-subtree))
        ((derived-mode-p 'ledger-mode)
         (ledger-mode-extras-narrow-to-xact))
        (t (narrow-to-defun))))

(defun simple-extras-get-next-element (element list)
  "Get the next element in LIST after ELEMENT.
If ELEMENT is the last element, return the first element."
  (let ((index (1+ (cl-position element list :test #'equal))))
    (if (eq index (length list))
	(car list)
      (nth index list))))

;;;###autoload
(defun simple-extras-call-verbosely (fun &optional format-string)
  "Call FUN and display a message with its name.
Optionally, use FORMAT-STRING as the message format string.  The string should
take a single argument, the name of the function being called."
  (let ((format-string (or format-string "Calling `%s'...")))
    (message format-string (symbol-name fun))
    (funcall fun)))

(defvar simple-extras-scheduled-job-current nil
  "The scheduled job whose run is in progress, or nil.
`simple-extras-run-scheduled-job' binds it around the job.  Code that
starts asynchronous work can save it, and report a failure that arrives
later in a callback or sentinel with `simple-extras-scheduled-job-failed'
under that job; nil means the work was not started by a scheduled job.")

(defvar simple-extras-scheduled-job-immediate nil
  "Non-nil while a job runs whose failures skip the grace period.
`simple-extras-call-verbosely-in-background' binds it to t around the
steps of `midnight-hook', which run once a day, so nothing reruns a
failed step within `simple-extras-scheduled-job-grace'.  Code that saves
`simple-extras-scheduled-job-current' to report a failure later saves this
too, and passes it to `simple-extras-scheduled-job-failed'.")

;;;###autoload
(defun simple-extras-call-verbosely-in-background (fun &optional format-string)
  "Call FUN verbosely from background maintenance.
FORMAT-STRING is passed to `simple-extras-call-verbosely'.  Bind
`debug-on-error' to nil around FUN, report errors with
`simple-extras-scheduled-job-failed', and return nil when FUN fails.  A
quit is reported the same way: it is how an abandoned background question
ends, and it must not take the rest of a hook such as `midnight-hook' with
it.  FUN runs once a day, so its failures are reported without the grace
period (`simple-extras-scheduled-job-immediate').  Also bind
`enable-local-variables' to `:safe', so files FUN visits apply only safe
file-local and directory-local variables and never stop to ask about the
rest: nobody is there to answer, and the question blocks Emacs."
  (let ((debug-on-error nil)
        (enable-local-variables :safe)
        (simple-extras-scheduled-job-current fun)
        (simple-extras-scheduled-job-immediate t))
    (condition-case err
        (simple-extras-call-verbosely fun format-string)
      ((error quit)
       (simple-extras-scheduled-job-failed fun err)
       nil))))

(defun simple-extras-get-emacs-distro ()
  "Return the Emacs distribution."
  (cond ((boundp 'mac-effective-appearance-change-hook) 'emacs-mac)
	((boundp 'ns-system-appearance-change-functions) 'emacs-plus)))

(defun simple-extras-string-at-point ()
  "Return the quote-delimited string at point."
  (save-excursion
    (let ((beg (progn (skip-syntax-backward "^\"" (line-beginning-position))
                      (point)))
          (end (progn (skip-syntax-forward "^\"" (line-end-position))
                      (point))))
      (buffer-substring-no-properties beg end))))

;;;###autoload
(defun simple-extras-local-set-key (key command)
  "Set KEY to COMMAND in the current buffer only."
  (let ((oldmap (current-local-map))
        (newmap (make-sparse-keymap)))
    (when oldmap
      (set-keymap-parent newmap oldmap))
    (define-key newmap key command)
    (use-local-map newmap)))

(defun simple-extras-set-python-virtual-environment ()
  "Set up a Python virtual environment in the current git repository."
  (interactive)
  (let ((git-root (locate-dominating-file default-directory ".git")))
    (unless git-root
      (user-error "Not in a git repository"))
    (let* ((default-directory git-root)
	   (repo-name (file-name-nondirectory (directory-file-name default-directory)))
	   (venv-dir (expand-file-name repo-name))
	   (venv-activate-script (expand-file-name "bin/activate" venv-dir)))
      (if (file-exists-p venv-activate-script)
	  (message "Virtual environment already exists at %s" venv-dir)
	(shell-command (format "python -m venv %s" venv-dir))
	(message "Virtual environment created at %s" venv-dir)))))

;;;###autoload
(defun simple-extras-reap-closed-server-clients ()
  "Delete `server-clients' entries whose connection has already closed.
`server-sentinel' normally removes a client when its connection ends, but it can
be missed: an `emacsclient' killed while the server is still evaluating its
request, as happens whenever such a call is wrapped in `timeout', leaves the
server trying to reply down a socket nobody holds.  The entry then sits in
`server-clients' with a status of `closed' for the rest of the session.  Return
the number of entries deleted.

Only entries owning no buffer, frame or tty are removed, so a live editing
session is never touched."
  (interactive)
  (let ((stale (seq-filter #'simple-extras-server-client-abandoned-p server-clients)))
    (dolist (client stale)
      (server-delete-client client t))
    (when (called-interactively-p 'any)
      (message "Reaped %d closed server client(s)" (length stale)))
    (length stale)))

(defun simple-extras-server-client-abandoned-p (client)
  "Return non-nil if CLIENT is a closed server connection owning nothing."
  (and (eq (process-status client) 'closed)
       (null (process-get client 'buffers))
       (not (process-get client 'frame))
       (not (process-get client 'tty))))

(defconst simple-extras-server-backlog 128
  "Length of the pending-connection queue of the Emacs server socket.
`server-start' leaves it at the `make-network-process' default of 5.  While
Emacs is busy it accepts no connections, so a few concurrent `emacsclient' calls
fill that queue, and on macOS every further call fails at once with \"Connection
refused\", as if the server were down.  With a longer queue those calls wait
until Emacs is free.  The kernel caps the value at `kern.ipc.somaxconn'.")

;;;###autoload
(defun simple-extras-server-raise-backlog (args)
  "Return ARGS with the Emacs server's connection queue lengthened.
ARGS are the arguments of a `make-network-process' call.  When they create the
server socket of `server-start', set its queue length to
`simple-extras-server-backlog'; return any other ARGS unchanged.  Intended as
`:filter-args' advice for `make-network-process'."
  (if (and (eq (plist-get args :server) t)
	   (boundp 'server-name)
	   (equal (plist-get args :name) server-name))
      (plist-put (copy-sequence args) :server simple-extras-server-backlog)
    args))

;;;###autoload
(defun simple-extras-server-send-unless-disconnected (send proc string)
  "Call SEND with PROC and STRING, dropping the reply if PROC has disconnected.
SEND is `server-send-string'.  Since Emacs 31 the server answers queued requests
one at a time, so an `emacsclient' that gives up while an earlier request is
being evaluated is gone when its turn comes, and replying to it signals \"not
running\".  With `debug-on-error' set, that opens the debugger although nothing
is wrong.  Log and drop such a reply; errors for a live PROC propagate.
Intended as `:around' advice for `server-send-string'."
  (condition-case err
      (funcall send proc string)
    (error
     (when (process-live-p proc)
       (signal (car err) (cdr err)))
     (server-log (format "Dropped reply to disconnected client: %S" string) proc)
     nil)))

(defvar simple-extras--in-server-eval nil
  "Non-nil while Emacs evaluates an expression sent by `emacsclient --eval'.")

;;;###autoload
(defun simple-extras-server-mark-eval (eval-and-print &rest args)
  "Call EVAL-AND-PRINT with ARGS, marking it as an `emacsclient' evaluation.
EVAL-AND-PRINT is `server-eval-and-print'.  While it runs,
`simple-extras--in-server-eval' is non-nil, so other advice can tell
expressions sent from outside Emacs, such as an agent's, from Pablo's own
commands.  Intended as `:around' advice for `server-eval-and-print'."
  (let ((simple-extras--in-server-eval t))
    (apply eval-and-print args)))

;;;###autoload
(defun simple-extras-refuse-server-revert-over-changes (revert &rest args)
  "Call REVERT with ARGS unless it would discard unsaved changes for a client.
REVERT is `revert-buffer'.  When an expression sent by `emacsclient --eval'
reverts a file buffer with unsaved changes, signal an error instead: reverting
replaces the buffer with the file on disk and throws the changes away.  An
agent did this to a draft Pablo was editing on 4 Dec 2026.  Pablo's own
commands are unaffected.  Intended as `:around' advice for `revert-buffer'."
  (when (and simple-extras--in-server-eval buffer-file-name (buffer-modified-p))
    (user-error "Refusing to revert %s from emacsclient: it has unsaved changes"
		(buffer-name)))
  (apply revert args))

;;;;; Server state file

(defconst simple-extras-server-state-file
  (expand-file-name "~/.cache/emacs-server-state.json")
  "File where `simple-extras-server-state-mode' records the server's state.
An external watchdog reads it when the server stops answering, so that
it can report why without a working server to ask.")

(defconst simple-extras-server-state-interval 5
  "Seconds between writes of `simple-extras-server-state-file'.")

(defvar simple-extras--server-state-timer nil
  "Timer of `simple-extras-server-state-mode'.")

(defvar simple-extras--server-state-heap nil
  "The latest object counts `garbage-collect' returned to Lisp, or nil.
A cons (TIME . COUNTS), TIME as `float-time' returns it.")

;;;###autoload
(define-minor-mode simple-extras-server-state-mode
  "Record the Emacs server's state in `simple-extras-server-state-file'.
Every `simple-extras-server-state-interval' seconds, write the time,
this Emacs's process ID, the recursion and minibuffer depths, any
active minibuffer prompt, the head of an active debugger backtrace and
the garbage-collection counters `gcs-done' and `gc-elapsed' with
`gc-cons-threshold', and the size of the heap: the live objects the
latest collection requested from Lisp counted, and the buffers,
processes and timers there are now.  Timers run inside the debugger's
and the minibuffer's recursive edits, which park server requests, so
the file names what holds the server.  A file that stops being updated
means Emacs is blocked in Lisp or a subprocess instead."
  :global t
  :group 'simple-extras
  (if simple-extras-server-state-mode
      (advice-add 'garbage-collect :filter-return
                  #'simple-extras--server-state-note-heap)
    (advice-remove 'garbage-collect #'simple-extras--server-state-note-heap))
  (when simple-extras--server-state-timer
    (cancel-timer simple-extras--server-state-timer)
    (setq simple-extras--server-state-timer nil))
  (when simple-extras-server-state-mode
    (simple-extras--server-state-tick)))

(defun simple-extras--server-state-tick ()
  "Write the server's state, scheduling the next write first.
Scheduling first keeps the recorder alive when the write exits
non-locally, as when the user quits a debugger entered during it.  A
repeating timer interrupted that way stays marked as triggered and never
fires again."
  (setq simple-extras--server-state-timer
        (run-with-timer simple-extras-server-state-interval nil
                        #'simple-extras--server-state-tick))
  (simple-extras-server-write-state))

(defun simple-extras-server-write-state ()
  "Write the server's state to `simple-extras-server-state-file'.
Errors are swallowed rather than signaled: with `debug-on-error' set, an
error in a timer enters the debugger, which would park the server this
state exists to explain."
  (condition-case nil
      (let ((temp (concat simple-extras-server-state-file ".tmp"))
            (coding-system-for-write 'binary))
        (make-directory (file-name-directory simple-extras-server-state-file) t)
        (write-region (json-serialize (simple-extras--server-state)) nil
                      temp nil 'silent)
        (rename-file temp simple-extras-server-state-file t))
    (error nil)))

(defun simple-extras--server-state ()
  "Return the server's current state as a plist for JSON serialization."
  (list :time (float-time)
        :pid (emacs-pid)
        :recursion_depth (recursion-depth)
        :minibuffer_depth (minibuffer-depth)
        :prompt (or (minibuffer-prompt) :null)
        :debugger (or (simple-extras--server-state-backtrace) :null)
        :gcs_done gcs-done
        :gc_elapsed gc-elapsed
        :gc_cons_threshold gc-cons-threshold
        :heap (simple-extras--server-state-heap)))

(defun simple-extras--server-state-note-heap (counts)
  "Remember COUNTS, the value `garbage-collect' returned, and return it.
Collections Emacs starts by itself return nothing to Lisp; the idle
collections of `gcmh-mode' do, so the counts stay recent at no cost."
  (when (consp counts)
    (setq simple-extras--server-state-heap (cons (float-time) counts)))
  counts)

(defun simple-extras--server-state-heap ()
  "Return the size of the heap as a plist for JSON serialization.
The object counts are those of `simple-extras--server-state-heap', with
their age in seconds as :counts_age; they are left out until a
collection has reported them.  The rest is counted now."
  (let ((sizes (mapcar (lambda (buffer) (cons (buffer-size buffer) buffer))
                       (buffer-list))))
    (append
     (simple-extras--server-state-heap-counts)
     (list :buffers (length sizes)
           :buffer_bytes (apply #'+ (mapcar #'car sizes))
           :largest_buffers (simple-extras--server-state-largest-buffers sizes)
           :processes (length (process-list))
           :timers (length timer-list)
           :idle_timers (length timer-idle-list)))))

(defun simple-extras--server-state-heap-counts ()
  "Return the remembered object counts as a plist, or nil if there are none."
  (when-let* ((heap simple-extras--server-state-heap))
    (let ((used (lambda (type) (or (nth 2 (assq type (cdr heap))) :null))))
      (list :counts_age (round (- (float-time) (car heap)))
            :conses (funcall used 'conses)
            :symbols (funcall used 'symbols)
            :strings (funcall used 'strings)
            :string_bytes (funcall used 'string-bytes)
            :vector_slots (funcall used 'vector-slots)
            :floats (funcall used 'floats)
            :intervals (funcall used 'intervals)))))

(defun simple-extras--server-state-largest-buffers (sizes)
  "Return the three largest buffers in SIZES as a vector of [NAME SIZE].
SIZES is a list of (SIZE . BUFFER)."
  (vconcat
   (mapcar (lambda (entry) (vector (buffer-name (cdr entry)) (car entry)))
           (take 3 (sort (copy-sequence sizes)
                         (lambda (a b) (> (car a) (car b))))))))

(defun simple-extras--server-state-backtrace ()
  "Return the head of an active debugger backtrace, or nil.
The head is its first 30 lines, each cut to 300 characters: the first
two name the error and the handler that caught it, and the frames below
name the timer or command that failed, which the watchdog keeps.  Text
matching `simple-extras-secret-regexp' is redacted, since the debugger
prints every argument."
  (when-let* (((> (recursion-depth) 0))
              (buffer (get-buffer "*Backtrace*"))
              ((> (buffer-size buffer) 0)))
    (with-current-buffer buffer
      (save-excursion
        (goto-char (point-min))
        (forward-line 30)
        (mapconcat (lambda (line)
                     (truncate-string-to-width
                      (replace-regexp-in-string simple-extras-secret-regexp
                                                "[redacted]" line t t)
                      300))
                   (split-string (string-trim (buffer-substring-no-properties
                                               (point-min) (point)))
                                 "\n")
                   "\n")))))

;;;;; Stranded timers

;; Workaround for an Emacs core defect (Emacs 31.1, `timer_check_2' in
;; src/keyboard.c): the C timer loop marks a timer as triggered and then
;; calls `timer-event-handler'.  When that call fails before the handler
;; runs, as it does when Lisp is already nested to `max-lisp-eval-depth',
;; the timer stays in `timer-list' marked as triggered, and the loop skips
;; triggered timers, so it never fires again.  On 2026-12-06 at 08:19
;; nested LanguageTool sentinels stranded 19 timers this way for 13 hours
;; (emacs/freeze-incidents.org, "2026-12-06 08:19").  Remove this section
;; once Emacs clears the mark when the call fails.

(defvar simple-extras-timer-stranded-after 60
  "Seconds past its due time after which a triggered timer counts as stranded.
A timer is marked as triggered only while its handler runs, and a running
handler is recognized by its stack frame, so this margin only keeps the
sweep away from a timer the C loop is about to hand to its handler.")

(defvar simple-extras-timer-restarters
  '((simple-extras--server-state-tick . simple-extras-server-state-mode))
  "Alist of one-shot timer functions and how to restart them when stranded.
Each element is (FUNCTION . RESTART).  A stranded one-shot timer that runs
FUNCTION is cancelled and RESTART is called with the timer's arguments.
Register each function that schedules its own next run, whose feature
stops when one run is lost, with the command that starts the feature
again; RESTART must cancel or replace the timer its feature tracks.  An
unregistered stranded one-shot timer is cancelled without being run.")

;;;###autoload
(defun simple-extras-timer-sweep ()
  "Restore every timer stranded as triggered in `timer-list'.
Reschedule a stranded repeating timer to run one interval from now.
Restart a stranded one-shot timer through `simple-extras-timer-restarters'
when its function is registered there, and otherwise cancel it.  Log each
action to *Messages* and return the list of their descriptions.

`emacs-server-watchdog' calls this through emacsclient every minute.  A
timer calling it would be exposed to the defect it repairs."
  (let ((actions (mapcar #'simple-extras--timer-restore-safely
                         (simple-extras--timers-stranded)))
        (inhibit-message t))
    (dolist (action actions)
      (message "Stranded timer: %s" action))
    actions))

(defun simple-extras--timers-stranded ()
  "Return the timers of `timer-list' stranded as triggered.
A stranded timer is marked as triggered, was due more than
`simple-extras-timer-stranded-after' seconds ago and is not being run by a
`timer-event-handler' frame on the current stack, as a repeating timer
whose handler waits in a recursive edit would be."
  (let ((running (simple-extras--timers-running))
        (cutoff (time-subtract nil simple-extras-timer-stranded-after)))
    (seq-filter (lambda (timer)
                  (and (timer--triggered timer)
                       (time-less-p (timer--time timer) cutoff)
                       (not (memq timer running))))
                timer-list)))

(defun simple-extras--timers-running ()
  "Return the timers whose handlers are on the current stack."
  (let ((timers nil))
    (mapbacktrace (lambda (_evald function args _flags)
                    (when (and (eq function 'timer-event-handler)
                               (timerp (car args)))
                      (push (car args) timers))))
    timers))

(defun simple-extras--timer-restore-safely (timer)
  "Restore the stranded TIMER and return a description of the action.
An error is described rather than signaled, so that one failed restart
does not keep the other timers stranded."
  (condition-case err
      (simple-extras--timer-restore timer)
    (error (format "could not restore %s: %S"
                   (simple-extras--timer-name timer) err))))

(defun simple-extras--timer-restore (timer)
  "Restore the stranded TIMER and return a description of the action."
  (let ((name (simple-extras--timer-name timer))
        (repeat (timer--repeat-delay timer))
        (restart (alist-get (timer--function timer)
                            simple-extras-timer-restarters)))
    (cancel-timer timer)
    (cond ((and (numberp repeat) (> repeat 0))
           (timer-set-time timer (time-add nil repeat) repeat)
           (timer-activate timer)
           (format "rescheduled %s to repeat every %s s" name repeat))
          (restart
           (apply restart (timer--args timer))
           (format "restarted %s" name))
          (t (format "cancelled one-shot %s" name)))))

(defun simple-extras--timer-name (timer)
  "Return a short name for TIMER's function and due time."
  (let ((function (timer--function timer)))
    (format "%s (due %s)"
            (if (symbolp function) function "a closure")
            (format-time-string "%F %T" (timer--time timer)))))

;;;;; Network reachability

;; Emacs on macOS resolves host names synchronously on the main thread, so a
;; Lisp connection on a slow or dead network freezes Emacs until the lookup
;; ends (emacs/freeze-incidents.org, 2026-10-25).  Probing the host from a
;; subprocess first keeps Emacs responsive and warms the system resolver's
;; cache for the connection that follows.  It narrows the window but cannot
;; close it: the network can still fail between the probe and the connection.

(defvar simple-extras--reachability-probes (make-hash-table :test #'equal)
  "Running reachability probes, keyed by KEY of `simple-extras-probe-url'.")

(defun simple-extras-probe-url (url key callback)
  "Check without blocking Emacs whether URL answers, then call CALLBACK.
Run curl in a subprocess limited to `simple-extras-reachability-timeout'
seconds, and call CALLBACK with t when it got any response from URL, nil
otherwise.  URL must carry no credentials, since it is visible to other
processes.  While a probe with the same KEY, compared with `equal', is still
running, start none and return nil; otherwise return the probe process."
  (unless (process-live-p (gethash key simple-extras--reachability-probes))
    (puthash key
             (make-process
              :name "reachability-probe"
              :command (list "curl" "--disable" "--silent" "--head"
                             "--output" "/dev/null" "--max-time"
                             (number-to-string simple-extras-reachability-timeout)
                             url)
              :connection-type 'pipe
              :noquery t
              :sentinel (lambda (process _event)
                          (simple-extras--probe-sentinel process key callback)))
             simple-extras--reachability-probes)))

(defun simple-extras--probe-sentinel (process key callback)
  "Call CALLBACK with whether PROCESS, the probe for KEY, succeeded.
Emacs runs a sentinel in whatever buffer is current, so a process that
CALLBACK starts would inherit that buffer's `default-directory'.  When that
directory has been deleted, call CALLBACK from the home directory instead,
as the timer that started the probe would have been."
  (unless (process-live-p process)
    (when (eq (gethash key simple-extras--reachability-probes) process)
      (remhash key simple-extras--reachability-probes))
    (let ((default-directory (if (file-directory-p default-directory)
                                 default-directory
                               (expand-file-name "~/"))))
      (funcall callback (and (eq (process-status process) 'exit)
                             (zerop (process-exit-status process)))))))

;;;###autoload
(defun simple-extras-call-when-reachable (url function &rest args)
  "Call FUNCTION with ARGS if URL answers, without blocking Emacs until then.
Use this for timers whose FUNCTION connects to URL's host from Lisp, and for
timers whose FUNCTION needs the network at all, so that they skip runs while
it is down: see `simple-extras-probe-url', which does the check.  When URL
does not answer, skip the call and log that in *Messages* only.  A call made
while the previous probe for the same URL, FUNCTION and ARGS still runs is
dropped."
  (simple-extras-probe-url
   url (list url function args)
   (lambda (reachable)
     (if reachable
         (apply function args)
       (let ((inhibit-message t))
         (message "Skipped `%s': %s did not answer"
                  (if args (cons function args) function) url))))))

;;;;; Scheduled jobs

;; Nothing Emacs runs unattended may fail silently (dotfiles
;; claude/context/repair.md, principle 4).  Until 7 Dec 2026 the steps of
;; `midnight-hook' and the timers that sync, fetch and export only wrote their
;; errors to *Messages*: the nightly push of bibliography failed unseen for
;; three months, and babel-refs' db.bib went unrefreshed for two.  A scheduled
;; job therefore runs through `simple-extras-run-scheduled-job' (or, in
;; `midnight-hook', `simple-extras-call-verbosely-in-background'), which
;; records its failures in `simple-extras-scheduled-job-failures-file'.  The
;; daily launchd audit reads that file and hands each failed job to the repair
;; responder, so Pablo hears only of what needs him (8 Dec 2026; until then
;; every failure was emailed to him).  The last step of `midnight-hook' sends
;; a daily heartbeat, withheld when a failure could not be recorded.
;;
;; A failure that the next run clears is not worth a report (7 Dec 2026: two
;; reported one-off TLS resets of org-linear's sync).  Jobs report only their
;; failures, not their successes, so persistence is judged from failure times
;; alone: each job keeps a failure streak, its failures each within
;; `simple-extras-scheduled-job-streak-gap' (2 h) of the previous one, and the
;; streak is reported once it spans `simple-extras-scheduled-job-grace' (1 h),
;; then once a day (`simple-extras-scheduled-job-reminder') while it lasts.
;; A failure not yet reported is still echoed.
;;
;; Known limit: a job that runs less often than every two hours, or reports a
;; lasting failure only once, never forms a streak, so it would never be
;; reported.  Such failures skip the grace period instead (Pablo, 7 Dec 2026):
;; - the steps of `midnight-hook', which run once a day
;;   (`simple-extras-scheduled-job-immediate', saved with the job by the
;;   steps that fail later in a sentinel or callback);
;; - the jobs in `simple-extras-scheduled-job-immediate-jobs': the Tlön and
;;   Epoch Forge pulls and Tlön's database refresh, which run on idle timers
;;   of one hour or more (the audit counts them only when they repeat:
;;   `emacs_jobs' in launchd's registry/jobs.json); and the failures
;;   org-linear, agent-auto and wikipedia report once per condition, under
;;   jobs of their own;
;; - every failure of Protean, which reports each failure once
;;   (`simple-extras-scheduled-job-failed-at-once'), and the one-off
;;   reports of ebib's PDF queue and elfeed's persistent feed failures.
;; The idle timers of the other jobs (Forge notifications every 30 s idle,
;; Elfeed 5 min, Org Roam 20 min) fire once per idle stretch, so while
;; Emacs sits idle a failure waits, unreported, for the next stretch of use.

(defcustom simple-extras-scheduled-job-failures-file
  "~/.local/state/emacs-scheduled-jobs/failures.jsonl"
  "File where scheduled-job failures are recorded, one JSON object a line.
Each has `at', the time in seconds since the epoch, `job' and `text'.  The
launchd audit reads it from the path in its registry's `emacs_jobs'."
  :type 'file
  :group 'simple-extras)

(defcustom simple-extras-scheduled-job-alert-program
  (file-name-concat paths-dir-personal-repos "launchd/bin/launchd-heartbeat.py")
  "Client of the shared alert service that sends the scheduled-jobs heartbeat.
It is called as PROGRAM send MONITOR."
  :type 'file
  :group 'simple-extras)

(defcustom simple-extras-scheduled-job-monitor "emacs-scheduled-jobs"
  "Monitor of the shared alert service that receives the heartbeat."
  :type 'string
  :group 'simple-extras)

(defcustom simple-extras-scheduled-job-grace (* 60 60)
  "Seconds a scheduled job must keep failing before it is reported.
A failure streak is reported once its latest failure comes at least this
long after its first (`simple-extras-scheduled-job-streak-gap')."
  :type 'natnum
  :group 'simple-extras)

(defcustom simple-extras-scheduled-job-streak-gap (* 2 60 60)
  "Longest time, in seconds, between two failures of one failure streak.
A scheduled job's failure that comes later than this after its previous
failure starts a new streak."
  :type 'natnum
  :group 'simple-extras)

(defcustom simple-extras-scheduled-job-reminder (* 24 60 60)
  "Seconds after reporting a failure streak before it is reported again."
  :type 'natnum
  :group 'simple-extras)

(defcustom simple-extras-scheduled-job-immediate-jobs nil
  "Scheduled jobs whose failures are reported without the grace period.
List a job that runs too seldom for a failure streak to form, or whose
failure is reported only once while its cause lasts."
  :type '(repeat symbol)
  :group 'simple-extras)

(defvar simple-extras--scheduled-job-streaks (make-hash-table :test #'equal)
  "The latest failure streak of each scheduled job, keyed by job.
Each value is a plist: :first and :last are the times of its first and
latest failure, as `float-time' returns them, :count the number of
failures, :text the latest error message, and :reported the time it was
last reported, or nil.")

(defconst simple-extras--scheduled-job-buffer " *scheduled-job-report*"
  "Buffer that keeps the output of the alert service's client.")

(defvar simple-extras--scheduled-job-unrecorded nil
  "Non-nil when a failure was not recorded since the last heartbeat was due.")

;;;###autoload
(defun simple-extras-run-scheduled-job (job &rest args)
  "Call JOB with ARGS unattended and report its failure.
Bind `debug-on-error' to nil and `enable-local-variables' to `:safe', as
`simple-extras-call-verbosely-in-background' does.  When JOB signals an
error or quits, pass it to `simple-extras-scheduled-job-failed' and return
nil; otherwise return JOB's value.  Bind `simple-extras-scheduled-job-current'
to JOB meanwhile.  Give a timer this function and JOB rather than JOB alone."
  (let ((debug-on-error nil)
        (enable-local-variables :safe)
        (simple-extras-scheduled-job-current job))
    (condition-case err
        (apply job args)
      ((error quit)
       (simple-extras-scheduled-job-failed job err)
       nil))))

;;;###autoload
(defun simple-extras-scheduled-job-failed (job err &optional immediate)
  "Echo that the scheduled JOB failed with ERR and report it if it persists.
To report it is to record it in `simple-extras-scheduled-job-failures-file'.
JOB names the job and ERR is the error, as `condition-case' binds it.  The
failure extends JOB's failure streak, which is reported once it spans
`simple-extras-scheduled-job-grace' and again every
`simple-extras-scheduled-job-reminder' seconds while it lasts.  When
IMMEDIATE or `simple-extras-scheduled-job-immediate' is non-nil, or JOB is
in `simple-extras-scheduled-job-immediate-jobs', report this failure at
once instead: the job will not run again within the grace
period, or the failure is reported only once while its cause lasts.  A
job that catches its own errors calls this from its handler."
  (let ((text (error-message-string err)))
    (message "%s failed: %s" job text)
    (if (or immediate simple-extras-scheduled-job-immediate
            (memq job simple-extras-scheduled-job-immediate-jobs))
        (simple-extras--scheduled-job-record job text)
      (when-let* ((streak (simple-extras--scheduled-job-streak-due
                           job text (float-time))))
        (simple-extras--scheduled-job-record
         job (simple-extras--scheduled-job-streak-text streak))))))

;;;###autoload
(defun simple-extras-scheduled-job-failed-at-once (job err)
  "Report that the scheduled JOB failed with ERR, without the grace period.
For a package's failure hook whose every failure is reported only once
while its cause lasts.  See `simple-extras-scheduled-job-failed'."
  (simple-extras-scheduled-job-failed job err t))

(defun simple-extras--scheduled-job-streak-due (job text now)
  "Record that JOB failed with TEXT at NOW; return its streak if now due.
NOW is a time as `float-time' returns it.  The failure extends JOB's
streak when it comes within `simple-extras-scheduled-job-streak-gap' of
the previous failure, and starts a new streak otherwise.  The streak is
due when it spans `simple-extras-scheduled-job-grace' and was not reported
in the last `simple-extras-scheduled-job-reminder' seconds; a due streak
is marked as reported now."
  (let ((streak (gethash job simple-extras--scheduled-job-streaks)))
    (if (and streak
             (<= (- now (plist-get streak :last))
                 simple-extras-scheduled-job-streak-gap))
        (progn
          (setf (plist-get streak :last) now
                (plist-get streak :text) text)
          (cl-incf (plist-get streak :count)))
      (setq streak (list :first now :last now :count 1 :text text :reported nil)))
    (puthash job streak simple-extras--scheduled-job-streaks)
    (let ((reported (plist-get streak :reported)))
      (when (and (>= (- now (plist-get streak :first))
                     simple-extras-scheduled-job-grace)
                 (or (null reported)
                     (>= (- now reported) simple-extras-scheduled-job-reminder)))
        (setf (plist-get streak :reported) now)
        streak))))

(defun simple-extras--scheduled-job-streak-text (streak)
  "Return the text that reports the failure STREAK."
  (format "failed %d times from %s to %s; last error: %s"
          (plist-get streak :count)
          (format-time-string "%F %R" (plist-get streak :first))
          (format-time-string "%F %R" (plist-get streak :last))
          (plist-get streak :text)))

(defun simple-extras--scheduled-job-record (job text)
  "Record that JOB failed with TEXT, for the launchd audit.
Append it to `simple-extras-scheduled-job-failures-file'.  A failure that
cannot be recorded is echoed, and it withholds the next heartbeat of
`simple-extras-scheduled-jobs-heartbeat'."
  (condition-case err
      (let ((file (expand-file-name simple-extras-scheduled-job-failures-file))
            (line (json-serialize
                   (list :at (float-time)
                         :job (format "%s" job)
                         :text (simple-extras--without-raw-bytes text))))
            (coding-system-for-write 'binary))
        (with-file-modes #o700
          (make-directory (file-name-directory file) t))
        (with-file-modes #o600
          (write-region (concat line "\n") nil file t 'silent)))
    (error
     (setq simple-extras--scheduled-job-unrecorded t)
     (message "Could not record the failure of %s: %s"
              job (error-message-string err)))))

(defun simple-extras--without-raw-bytes (text)
  "Return TEXT with each raw byte, which JSON cannot hold, replaced by \"?\"."
  (replace-regexp-in-string "[\x3fff80-\x3fffff]" "?" (string-to-multibyte text)
                            t t))

;;;###autoload
(defun simple-extras-scheduled-jobs-heartbeat (&optional callback)
  "Send the daily heartbeat of the jobs Emacs schedules.
Run as the last step of `midnight-hook'.  Withhold the heartbeat when a
failure since the last one was due could not be recorded, so that the
monitor goes stale.  Call CALLBACK, if non-nil, with whether the heartbeat
was sent."
  (if simple-extras--scheduled-job-unrecorded
      (progn
        (setq simple-extras--scheduled-job-unrecorded nil)
        (message "Withheld the scheduled-jobs heartbeat: a failure was not recorded")
        (when callback (funcall callback nil)))
    (simple-extras--scheduled-jobs-send-heartbeat
     (lambda (ok)
       (unless ok
         (message "Could not send the scheduled-jobs heartbeat; see buffer \"%s\""
                  simple-extras--scheduled-job-buffer))
       (when callback (funcall callback ok))))))

(defun simple-extras--scheduled-jobs-send-heartbeat (callback)
  "Run the alert client to send the monitor's heartbeat.
Call CALLBACK with whether the client exited successfully.  The client
reaches the network, so it runs as a subprocess and Emacs never waits."
  (let ((default-directory (expand-file-name "~/"))
        (inhibit-message t))
    (condition-case err
        (make-process
         :name "scheduled-jobs-heartbeat"
         :buffer (get-buffer-create simple-extras--scheduled-job-buffer)
         :command (list (expand-file-name simple-extras-scheduled-job-alert-program)
                        "send" simple-extras-scheduled-job-monitor)
         :connection-type 'pipe
         :noquery t
         :sentinel (lambda (process _event)
                     (unless (process-live-p process)
                       (funcall callback
                                (and (eq (process-status process) 'exit)
                                     (zerop (process-exit-status process)))))))
      (error
       (message "scheduled-jobs heartbeat: %s" (error-message-string err))
       (funcall callback nil)))))

;;;;; Stuck process-filter flag

;; Emacs sets the C flag `running_asynch_code' while a process filter or
;; sentinel runs, and clears it only when that function returns normally
;; (src/process.c, `read_and_dispose_of_process_output' and `exec_sentinel').
;; A filter left by a non-local exit leaves the flag set for the rest of the
;; session.  `server-goto-toplevel' does that itself: it calls `top-level'
;; inside the server's filter when an emacsclient request to visit a file
;; arrives while a minibuffer is open.  From then on, each time any filter or
;; sentinel runs, Emacs replaces the match data of whatever command is waiting
;; with a stale saved copy, and a command that keeps a match across a prompt
;; fails: `org-priority' signals "replace-match subexpression does not exist"
;; (2026-11-28).  The fix belongs in process.c.  Lisp can neither read nor
;; clear the flag, so until the running Emacs carries that fix a small dynamic
;; module does both, and `simple-extras-filter-flag-mode' clears the flag
;; whenever it finds it set at top level.  Delete this section, its tests, its
;; manual section and its call in config.org once Emacs has the fix.

(defconst simple-extras-filter-flag-module-source "\
/* Read and clear Emacs's `running_asynch_code' flag (src/process.c).  */
#include <stdbool.h>
#include <stddef.h>
#include <emacs-module.h>

int plugin_is_GPL_compatible;

extern bool running_asynch_code;
extern void restore_search_regs (void);

static emacs_value
flag_set_p (emacs_env *env, ptrdiff_t nargs, emacs_value *args, void *data)
{
  (void) nargs; (void) args; (void) data;
  return env->intern (env, running_asynch_code ? \"t\" : \"nil\");
}

/* Do what Emacs does when a filter returns: restore the match data it
   saved, clear the flag.  */
static emacs_value
flag_reset (emacs_env *env, ptrdiff_t nargs, emacs_value *args, void *data)
{
  (void) nargs; (void) args; (void) data;
  bool was_set = running_asynch_code;
  restore_search_regs ();
  running_asynch_code = false;
  return env->intern (env, was_set ? \"t\" : \"nil\");
}

static void
bind_function (emacs_env *env, const char *name,
               emacs_value (*function) (emacs_env *, ptrdiff_t, emacs_value *,
                                        void *),
               const char *doc)
{
  emacs_value args[] = { env->intern (env, name),
                         env->make_function (env, 0, 0, function, doc, NULL) };
  env->funcall (env, env->intern (env, \"defalias\"), 2, args);
}

int
emacs_module_init (struct emacs_runtime *runtime)
{
  if (runtime->size < (ptrdiff_t) sizeof *runtime)
    return 1;
  emacs_env *env = runtime->get_environment (runtime);
  if (env->size < (ptrdiff_t) sizeof *env)
    return 2;
  bind_function (env, \"simple-extras-filter-flag-set-p\", flag_set_p,
                 \"Return t if Emacs believes a process filter or sentinel is \"
                 \"running.\");
  bind_function (env, \"simple-extras-filter-flag-reset\", flag_reset,
                 \"Clear the process-filter flag and restore the match data \"
                 \"saved with it.\\nReturn t if the flag was set.  This is only \"
                 \"right at top level:\\nfrom Lisp call \"
                 \"`simple-extras-filter-flag-clear', which checks that.\");
  return 0;
}
"
  "C source of the module that reads and clears Emacs's process-filter flag.
It defines `simple-extras-filter-flag-set-p' and
`simple-extras-filter-flag-reset'.")

(defvar simple-extras-filter-flag-directory nil
  "Directory that holds the compiled process-filter flag module.
When nil, use the directory simple-extras/ in `no-littering-var-directory'.")

(defvar simple-extras-filter-flag-resets 0
  "Number of times the stuck process-filter flag was cleared in this session.")

(defconst simple-extras-filter-flag-interval 2
  "Seconds between the checks `simple-extras-filter-flag-mode' makes by timer.")

(defvar simple-extras--filter-flag-timer nil
  "Timer of `simple-extras-filter-flag-mode'.")

(declare-function simple-extras-filter-flag-set-p "ext:filter-flag-module")
(declare-function simple-extras-filter-flag-reset "ext:filter-flag-module")

;;;###autoload
(define-minor-mode simple-extras-filter-flag-mode
  "Clear Emacs's process-filter flag whenever it is stuck.
Emacs marks in C that a process filter or sentinel is running, and forgets
to remove the mark when one is left by a non-local exit.  While the mark
stays, every filter or sentinel that runs replaces the match data of the
command that is waiting, so a command that keeps a match across a prompt,
such as `org-priority', fails.  With this mode on,
`simple-extras-filter-flag-clear' runs before every command and every
`simple-extras-filter-flag-interval' seconds, and removes a mark it finds
at top level.  The timer is not an idle timer, which fires once per idle
period: a mark set while Emacs sits idle would then stay until the next
command.  The count of removals is `simple-extras-filter-flag-resets'.
The mode turns itself off when the module it needs cannot be built or
loaded."
  :global t
  :group 'simple-extras
  (remove-hook 'pre-command-hook #'simple-extras-filter-flag-clear)
  (when simple-extras--filter-flag-timer
    (cancel-timer simple-extras--filter-flag-timer)
    (setq simple-extras--filter-flag-timer nil))
  (when simple-extras-filter-flag-mode
    (if (not (simple-extras-filter-flag-load))
        (setq simple-extras-filter-flag-mode nil)
      (add-hook 'pre-command-hook #'simple-extras-filter-flag-clear)
      (setq simple-extras--filter-flag-timer
            (run-with-timer simple-extras-filter-flag-interval
                            simple-extras-filter-flag-interval
                            #'simple-extras-filter-flag-clear)))))

(defun simple-extras-filter-flag-clear ()
  "Clear the process-filter flag if it is stuck, and return non-nil if it was.
The flag is stuck when it is set although no filter or sentinel is running,
which `simple-extras--filter-flag-at-top-level-p' establishes.  Log each
removal in *Messages* only."
  (when (and (simple-extras-filter-flag-set-p)
             (simple-extras--filter-flag-at-top-level-p))
    (simple-extras-filter-flag-reset)
    (cl-incf simple-extras-filter-flag-resets)
    (let ((inhibit-message t))
      (message "Cleared Emacs's stuck process-filter flag (%d in this session)"
               simple-extras-filter-flag-resets))
    t))

(defun simple-extras--filter-flag-at-top-level-p ()
  "Return non-nil if no process filter or sentinel can be running now.
That is so when the outermost Lisp frame is `simple-extras-filter-flag-clear',
called as a hook of the top-level command loop, or `timer-event-handler',
called by that loop between commands.  A filter or sentinel, the command
that waits for one and a recursive edit each put a frame of their own outside
those."
  (memq (cadr (car (last (backtrace-frames))))
        '(simple-extras-filter-flag-clear timer-event-handler)))

(defun simple-extras-filter-flag-load ()
  "Load the module that reads and clears the process-filter flag.
Build it first if it is missing.  Return non-nil if its functions are defined
afterwards; otherwise show a warning that says why and return nil."
  (or (fboundp 'simple-extras-filter-flag-reset)
      (simple-extras--filter-flag-try-load)))

(defun simple-extras--filter-flag-try-load ()
  "Build the module if needed and load it, returning non-nil on success.
On failure show a warning that says why and return nil."
  (condition-case err
      (progn
        (module-load (simple-extras--filter-flag-module))
        t)
    (error
     (display-warning
      'simple-extras
      (format "The process-filter flag module is unavailable: %s"
              (error-message-string err)))
     nil)))

(defun simple-extras--filter-flag-module ()
  "Return the file of the compiled module, compiling it first if it is missing.
The file's name carries a hash of the source and of the Emacs it is built for.
A changed source or another Emacs therefore gets a file of its own, and a file
that a running Emacs has loaded is never rewritten."
  (let* ((directory (or simple-extras-filter-flag-directory
                        (file-name-concat no-littering-var-directory
                                          "simple-extras/")))
         (id (substring (secure-hash 'sha1
                                     (concat simple-extras-filter-flag-module-source
                                             emacs-version system-configuration))
                        0 12))
         (file (file-name-concat directory
                                 (format "filter-flag-%s%s" id module-file-suffix))))
    (unless (file-exists-p file)
      (make-directory directory t)
      (simple-extras--filter-flag-compile file))
    file))

(defun simple-extras--filter-flag-compile (file)
  "Compile `simple-extras-filter-flag-module-source' into FILE.
Compile to a temporary file beside FILE and rename it, so that FILE is never
seen half written.  Signal an error that quotes the compiler when it fails."
  (unless (eq system-type 'darwin)
    (error "The process-filter flag module is only built on macOS"))
  (let ((source (make-temp-file "filter-flag" nil ".c"
                                simple-extras-filter-flag-module-source))
        (output (make-temp-file (file-name-sans-extension file) nil
                                module-file-suffix)))
    (unwind-protect
        (with-temp-buffer
          (unless (eq 0 (call-process "cc" nil t nil "-shared" "-undefined"
                                      "dynamic_lookup" "-O1" "-I"
                                      (simple-extras--filter-flag-include-directory)
                                      "-o" output source))
            (error "Compiling the process-filter flag module failed: %s"
                   (string-trim (buffer-string))))
          (rename-file output file t))
      (delete-file source)
      (when (file-exists-p output)
        (delete-file output)))))

(defun simple-extras--filter-flag-include-directory ()
  "Return the directory that holds emacs-module.h for the running Emacs."
  (or (seq-find (lambda (directory)
                  (file-exists-p (file-name-concat directory "emacs-module.h")))
                (list (expand-file-name "../include" data-directory)
                      (expand-file-name "../../../../include" data-directory)))
      (error "Cannot find emacs-module.h for this Emacs")))

(provide 'simple-extras)
;;; simple-extras.el ends here
