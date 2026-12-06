;;; files-extras.el --- Extensions for files.el -*- lexical-binding: t -*-

;; Copyright (C) 2026

;; Author: Pablo Stafforini
;; URL: https://github.com/benthamite/dotfiles/tree/master/emacs/extras/files-extras.el
;; Version: 0.2
;; Package-Requires: ((paths "0.1"))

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

;; Extensions for `files.el'.

;;; Code:

(require 'files)
(require 'paths)
(require 'transient)

;;;; Variables

(defconst files-extras-screenshot-regexp
  "Screenshot [[:digit:]]\\{4\\}-[[:digit:]]\\{2\\}-[[:digit:]]\\{2\\} at [[:digit:]]\\{2\\}\\.[[:digit:]]\\{2\\}\\.[[:digit:]]\\{2\\}\\.[[:alpha:]]+"
  "Regexp matching macOS screenshot filenames.
Matches the pattern `Screenshot YYYY-MM-DD at HH.MM.SS.EXT'.")

(defconst files-extras-bypass-paywalls-chrome-zip-file
  "bypass-paywalls-chrome-clean-master.zip"
  "Name of the Bypass Paywalls Chrome Clean `zip' file.")

(defconst files-extras-bypass-paywalls-chrome-zip-url
  (format
   "https://gitflic.ru/project/magnolia1234/bpc_uploads/blob/raw?file=%s"
   files-extras-bypass-paywalls-chrome-zip-file)
  "URL for the Bypass Paywalls Chrome Clean `zip' file.")

(defconst files-extras-bypass-paywalls-firefox-xpi-file
  "bypass_paywalls_clean-latest.xpi"
  "Name of the Bypass Paywalls Firefox Clean `xpi' file.")

(defconst files-extras-bypass-paywalls-firefox-xpi-url
  (format "https://gitflic.ru/project/magnolia1234/bpc_uploads/blob/raw?file=%s"
	  files-extras-bypass-paywalls-firefox-xpi-file)
  "URL for the Bypass Paywalls Firefox Clean `xpi' file.")

;;;; User options

(defgroup files-extras ()
  "Extensions for `files'."
  :group 'files)

(defcustom files-extras-screenshot-directory paths-dir-downloads
  "Directory where macOS saves screenshots."
  :type 'directory
  :group 'files-extras)

(defcustom files-extras-new-empty-buffer-major-mode 'org-mode
  "Major mode to use for new empty buffers."
  :type 'symbol
  :group 'files-extras)

;;;; Functions

(defun files-extras-save-and-revert-buffer ()
  "Save buffer, then revert it."
  (interactive)
  (save-buffer)
  (revert-buffer nil t))

(defun files-extras-bury-scratch-buffer ()
  "When trying to kill `*scratch' buffer, bury it instead."
  (if (not (equal (buffer-name) "*scratch*"))
      t
    (bury-buffer)
    nil))

(add-hook 'kill-buffer-query-functions #'files-extras-bury-scratch-buffer)

;; Adapted from `spacemacs/new-empty-buffer'.
(autoload 'dired-get-filename "dired")
(defun files-extras-new-empty-buffer (&optional)
  "Create a new buffer called `untitled<n>'."
  (interactive)
  (let ((newbuf (generate-new-buffer "untitled")))
    ;; Prompt to save on `save-some-buffers' with positive PRED
    (with-current-buffer newbuf
      (setq-local buffer-offer-save t)
      (when files-extras-new-empty-buffer-major-mode
	(funcall files-extras-new-empty-buffer-major-mode)))
    (switch-to-buffer newbuf nil 'force-same-window)))

;;;###autoload
(defun files-extras-read-file (&optional file)
  "Read FILE, using various sources as initial input."
  (expand-file-name
   (read-file-name "File: " (or file
				(when (derived-mode-p 'dired-mode) (dired-get-filename))
				(buffer-file-name)))))

(defun files-extras-new-buffer-in-current-mode ()
  "Create a new buffer in the same major mode as the current buffer."
  (interactive)
  (let ((buffer-name (generate-new-buffer "untitled"))
	(buffer-major-mode major-mode))
    (cond ((derived-mode-p 'shell-mode)
	   (shell))
	  ((derived-mode-p 'eshell-mode)
	   (eshell))
	  (t
	   ;; Prompt to save on `save-some-buffers' with positive PRED
	   (with-current-buffer buffer-name
	     (setq-local buffer-offer-save t)
	     (funcall buffer-major-mode))
	   (switch-to-buffer buffer-name nil 'force-same-window)))))

(defun files-extras-save-all-buffers ()
  "Save all file-visiting buffers, skipping any whose save would ask a question.
Saving can stop to ask: for a coding system, when the buffer has
characters its coding system cannot encode; whether to create the
file's directory, when it no longer exists; whether to overwrite a
file that changed on disk; or whether to write a write-protected
file.  From unattended contexts such as the midnight hook, that
question blocks Emacs until answered.  Skip such buffers and report
them instead."
  (interactive)
  (save-some-buffers '(4) #'files-extras--save-would-not-prompt-p))

(defun files-extras--save-would-not-prompt-p ()
  "Return t if saving the current buffer cannot ask a question.
Return nil for buffers not visiting a file, preserving the
`save-some-buffers' default of considering only file-visiting buffers.
When saving would ask, message the buffer name and the reason and
return nil."
  (when buffer-file-name
    (let ((reason (files-extras--save-prompt-reason)))
      (if reason
	  (progn
	    (when (buffer-modified-p)
	      (message "files-extras: not saving `%s': %s" (buffer-name) reason))
	    nil)
	t))))

(defun files-extras--save-prompt-reason ()
  "Return why saving the current file-visiting buffer would ask a question.
Return nil when it would not.  The reasons mirror the questions in
`basic-save-buffer' and `basic-save-buffer-2'.  Remote files are not
checked for the file-system reasons, to avoid opening a connection."
  (or (files-extras--unencodable-char-reason)
      (unless (file-remote-p buffer-file-name)
	(files-extras--file-system-prompt-reason))))

(defun files-extras--unencodable-char-reason ()
  "Return a description of a character the buffer's coding system cannot encode.
Return nil when every character can be encoded."
  (let* ((coding (or buffer-file-coding-system
		     (default-value 'buffer-file-coding-system)))
	 (pos (when coding
		(unencodable-char-position (point-min) (point-max) coding))))
    (when pos
      (format "char at position %d cannot be encoded by `%s'" pos coding))))

(defun files-extras--file-system-prompt-reason ()
  "Return a description of the file's state on disk that makes a save ask.
Return nil when the state on disk raises no question."
  (let ((directory (file-name-directory buffer-file-name)))
    (cond ((not (or (file-exists-p buffer-file-name) (file-exists-p directory)))
	   (format "directory `%s' does not exist" directory))
	  ((not (file-exists-p buffer-file-name)) nil)
	  ((not (verify-visited-file-modtime (current-buffer)))
	   "the file changed on disk since it was visited")
	  ((not (file-writable-p buffer-file-name))
	   "the file is write-protected"))))

(defun files-extras-save-buffer-no-hooks ()
  "Save the current buffer without running any hooks."
  (interactive)
  (let ((before-save-hook nil)
	(after-save-hook nil))
    (save-buffer)))

(defun files-extras-eval-region-or-buffer ()
  "Evaluate a region if selected, otherwise the whole buffer."
  (interactive)
  (if (region-active-p)
      (eval-region (region-beginning) (region-end))
    (eval-buffer)))

(defun files-extras-get-alternate-buffer ()
  "Return name of last buffer active in the current window."
  (let ((current-buffer (window-buffer))
	(buffer-predicate
	 (frame-parameter (window-frame) 'buffer-predicate)))
    ;; switch to first buffer previously shown in this window that matches
    ;; frame-parameter `buffer-predicate'
    (or (cl-find-if (lambda (buffer)
		      (and (not (eq buffer current-buffer))
			   (or (null buffer-predicate)
			       (funcall buffer-predicate buffer))))
		    (mapcar #'car (window-prev-buffers)))
	;; `other-buffer' honors `buffer-predicate' so no need to filter
	(other-buffer current-buffer t))))

;;;###autoload
(defun files-extras-switch-to-alternate-buffer ()
  "Switch to the last buffer active in the current window."
  (interactive)
  (switch-to-buffer (files-extras-get-alternate-buffer)))

;; reddit.com/r/emacs/comments/64xb3q/killthisbuffer_sometimes_just_stops_working/
;;;###autoload
(defun files-extras-kill-this-buffer ()
  "Kill the current buffer."
  (interactive)
  (kill-buffer (current-buffer)))

(defun files-extras-kill-other-buffer ()
  "Kill the buffer in the other window."
  (interactive)
  (save-window-excursion
    (other-window 1)
    (files-extras-kill-this-buffer)))

(declare-function window-extras-switch-to-last-window "window-extras")
;;;###autoload
(defun files-extras-kill-this-buffer-switch-to-other-window ()
  "Kill the current buffer and switch to the other window."
  (interactive)
  (files-extras-kill-this-buffer)
  (window-extras-switch-to-last-window))

(defun files-extras-kill-all-file-visiting-buffers (&optional excluded-files)
  "Kill all open buffers visiting a file except those visiting EXCLUDED-FILES."
  (interactive)
  (dolist (buffer (buffer-list))
    (when (with-current-buffer buffer
	    (and (buffer-file-name)
		 (not (member (buffer-file-name) excluded-files))))
      (kill-buffer buffer))))

(defun files-extras-bury-buffer-switch-to-other-window ()
  "Bury the current buffer and switch to the other window."
  (interactive)
  (bury-buffer)
  (window-extras-switch-to-last-window))

;; Copied from emacs.stackexchange.com/a/24461/32089
(defun files-extras-revert-all-file-buffers ()
  "Refresh all open file buffers without confirmation.
Buffers in modified (not yet saved) state in Emacs will not be reverted.  They
will be reverted though if they were modified outside Emacs.  Buffers visiting
files which do not exist any more or are no longer readable will be killed."
  (interactive)
  (dolist (buf (buffer-list))
    (let ((filename (buffer-file-name buf)))
      ;; Revert only buffers containing files, which are not modified;
      ;; do not try to revert non-file buffers like *Messages*.
      (when (and filename
		 (not (buffer-modified-p buf)))
	(if (file-readable-p filename)
	    ;; If the file exists and is readable, revert the buffer.
	    (with-current-buffer buf
	      (revert-buffer :ignore-auto :noconfirm :preserve-modes))
	  ;; Otherwise, kill the buffer.
	  (let (kill-buffer-query-functions) ; No query done when killing buffer
	    (kill-buffer buf)
	    (message "Killed non-existing/unreadable file buffer: %s" filename))))))
  (message "Finished reverting buffers containing unmodified files."))

(defun files-extras-show-buffer-name ()
  "Show the full path to the current file in the minibuffer."
  (interactive)
  (let ((buffer-name (buffer-name)))
    (if buffer-name
	(progn
	  (message buffer-name)
	  (kill-new buffer-name))
      (error "Buffer not visiting a file"))))

;; On MacOS, `DS_Store' files can interfere with this command.
;;;###autoload
(defun files-extras-newest-file (path)
  "Get latest file in PATH, excluding `.DS_Store` and `.localized` files."
  (car
   (seq-find
    #'(lambda (x)
	(let ((file-name (file-name-nondirectory (car x))))
	  (and (not (nth 1 x)) ; non-directory
	       (not (string= file-name ".DS_Store"))
	       (not (string= file-name ".localized")))))
    (sort
     (directory-files-and-attributes path 'full nil t)
     #'(lambda (x y) (time-less-p (nth 5 y) (nth 5 x)))))))

;;;###autoload
(defun files-extras-copy-most-recent-screenshot ()
  "Copy the path of the most recent screenshot to the kill ring.
The screenshot directory is specified by `files-extras-screenshot-directory'."
  (interactive)
  (let* ((dir (file-name-as-directory files-extras-screenshot-directory))
         (files (directory-files dir t files-extras-screenshot-regexp)))
    (if files
        (let ((newest (car (last files))))
          (kill-new newest)
          (message "Copied: %s" newest))
      (user-error "No screenshots found in %s" dir))))

(defun files-extras-switch-to-most-recent-buffer-in-mode (mode)
  "Switch to the most recent buffer in major mode MODE."
  (let (found)
    (catch 'done
      (mapc (lambda (x)
	      (when (with-current-buffer x (derived-mode-p mode))
		(switch-to-buffer x)
		(setq found t)
		(throw 'done nil)))
	    (buffer-list))
      (unless found
	(print "not found")))))

;; stackoverflow.com/questions/21486934/file-specific-key-binding-in-emacs/21493693#21493693
;;;###autoload
(defun files-extras-buffer-local-set-key (key command)
  "Bind KEY to COMMAND in current buffer only."
  (interactive "KSet key buffer-locally: \nCSet key %s buffer-locally to command: ")
  (let ((oldmap (current-local-map))
	(newmap (make-sparse-keymap)))
    (when oldmap
      (set-keymap-parent newmap oldmap))
    (define-key newmap key command)
    (use-local-map newmap)))

(autoload 'ebib-extras-get-or-set-language "ebib-extras")
(declare-function ebib-extras-get-file "ebib-extras")
(declare-function tlon-select-language "tlon-core")
(declare-function tlon-lookup "tlon-core")
(defvar tlon-languages-properties)
(defun files-extras-ocr-pdf (force &optional filename parameters language)
  "OCR the FILENAME.
If FILENAME is nil, use the PDF file at point or the file visited
by the current buffer.  If FORCE is non-nil or called with a prefix
argument, force OCR even if it has already been performed on the
file.  Otherwise, preserve the original page images and add OCR only to
pages without text, without deskewing or image optimization.

Optionally, pass PARAMETERS to `ocrmypdf'.  If so, FORCE and
FILENAME have no effect.  LANGUAGE, when supplied, is the validated
language name to use instead of selecting it from the current buffer.
Without PARAMETERS, signal an error if LANGUAGE has no OCR code.
Return the OCR process so callers can observe its completion."
  (interactive "P")
  (unless (executable-find "ocrmypdf")
    (user-error "`ocrmypdf' not found.  Please install it (e.g. `brew install ocrmypdf'"))
  (let* ((filename (or filename
		       (pcase major-mode
			 ('dired-mode (dired-get-filename))
			 ('pdf-view-mode (buffer-file-name))
			 ((or 'ebib-entry-mode 'bibtex-mode) (ebib-extras-get-file "pdf"))
			 (_ (user-error "Could not determine file to OCR"))))))
    (unless (string= (file-name-extension filename) "pdf")
      (user-error "File is not a PDF"))
    (let* ((language (or language (pcase major-mode
		       ('ebib-entry-mode (ebib-extras-get-or-set-language))
		       (_ (tlon-select-language)))))
	   (lang (or (tlon-lookup tlon-languages-properties :iso-639-2 :name language)
                     (unless parameters
                       (user-error "No OCR language code configured for %s" language))))
	   (parameters
	    (or parameters
		(format (concat (if force "--force-ocr --deskew "
                          "--skip-text --output-type pdf --optimize 0 ")
                                "-l %s \"%2$s\" \"%2$s\"")
			lang filename)))
	   (process (start-process-shell-command
		     "ocrmypdf" "*ocr-pdf*"
		     (concat "ocrmypdf " parameters))))
      (message "OCR process started for %s" filename)
      (set-process-filter process 'files-extras-ocr-pdf-process-filter)
      process)))

(defvar-local files-extras-ocr-messages nil
  "Stores all OCR messages that have been displayed.")

(defun files-extras-ocr-pdf-process-filter (process string)
  "Process filter function to handle output from `ocrmypdf'.
This function gets STRING when PROCESS produces output."
  (when (buffer-live-p (process-buffer process))
    (with-current-buffer (process-buffer process)
      (let ((msg (cond
                  ((string-match-p "page already has text! - aborting" string)
                   "OCR already performed on this file; to perform OCR anyway, run with a prefix argument.")
                  ((string-match-p "TaggedPDFError" string)
                   "The PDF was generated from an office document and does not need OCR.")
                  ((or (string-match-p "page already has text" string)
                       (string-match-p "common.py:261" string))
                   "OCR already performed on this file; forcing new OCR.")
                  ((or (string-match-p "Scanning contents" string)
                       (string-match-p "Start processing" string)
                       (string-match-p "Recompressing JPEGs" string)
                       (string-match-p "Deflating JPEGs" string)
                       (string-match-p "empty page" string)
                       (string-match-p "lots of diacritics" string)
                       (string-match-p "image will be rendered at" string)
                       (string-match-p "weight average at" string)
                       (string-match-p "postprocessing..." string)
                       (string-match-p "image too small to scale" string))
                   nil)
                  (t string))))
        (when (and msg (not (member msg files-extras-ocr-messages)))
          (push msg files-extras-ocr-messages)
          (message "%s" msg))))))

(defun files-extras-get-stem-of-current-buffer ()
  "Return the stem of the current buffer."
  (when-let* ((file-name buffer-file-name))
    (file-name-base file-name)))

(defun files-extras-bollp ()
  "Return t if point is at the beginning of the last line."
  (let ((beginning-of-last-line
	 (save-excursion
	   (goto-char (point-max))
	   (beginning-of-line)
	   (point))))
    (>= (point) beginning-of-last-line)))

(defvar files-extras--recovering nil
  "Non-nil while `files-extras-recover-all-files' is recovering files.")

(defun files-extras-recover-all-files ()
  "Recover every file whose auto-save data is newer than the file itself.
The candidates are the files visited by open buffers and the files recorded in
the session lists under `auto-save-list-file-prefix'.  They cannot be found
from the names in the auto-save directory, because those names are hashes of
the visited file names (see `files-extras-make-hashed-auto-save-file-name-a').

Each recovered buffer is left modified, so that the recovered text can be
reviewed before it is saved."
  (interactive)
  (let* ((pairs (files-extras--files-with-auto-save-data))
	 (names (mapconcat (lambda (pair) (file-name-nondirectory (car pair)))
			   pairs ", ")))
    (cond ((null pairs)
	   (message "No file has auto-save data newer than itself"))
	  ((y-or-n-p (format "Recover %d file(s) from auto-save data (%s)? "
			     (length pairs) names))
	   (let ((files-extras--recovering t))
	     (dolist (pair pairs)
	       (files-extras--recover-file (car pair) (cdr pair))))
	   (message "Recovered %d file(s), left unsaved for review: %s"
		    (length pairs) names)))))

(defun files-extras--files-with-auto-save-data ()
  "Return an alist of (FILE . AUTO-SAVE) for the files that can be recovered.
A file can be recovered when it exists, is local, its newest auto-save file is
newer than it and not empty, and no buffer visiting it has unsaved changes.
FILE is a true name, so that a file recorded under two names is listed once."
  (let ((newest (make-hash-table :test #'equal)))
    (dolist (pair (append (files-extras--buffer-auto-save-pairs)
			  (files-extras--session-auto-save-pairs)))
      (let ((auto-save (cdr pair)))
	(when (and (not (file-remote-p (car pair)))
		   (file-exists-p (car pair))
		   (file-newer-than-file-p auto-save (car pair))
		   (files-extras--file-non-empty-p auto-save))
	  (let ((file (file-truename (car pair))))
	    (when (file-newer-than-file-p auto-save (gethash file newest file))
	      (puthash file auto-save newest))))))
    (let (pairs)
      (maphash (lambda (file auto-save)
		 (let ((buffer (find-buffer-visiting file)))
		   (unless (and buffer (buffer-modified-p buffer))
		     (push (cons file auto-save) pairs))))
	       newest)
      (sort pairs (lambda (a b) (string< (car a) (car b)))))))

(defun files-extras--file-non-empty-p (file)
  "Return non-nil if FILE has contents."
  (> (or (file-attribute-size (file-attributes file)) 0) 0))

(defun files-extras--buffer-auto-save-pairs ()
  "Return an alist of (FILE . AUTO-SAVE) for the open file-visiting buffers."
  (let (pairs)
    (dolist (buffer (buffer-list) pairs)
      (with-current-buffer buffer
	(when (and buffer-file-name buffer-auto-save-file-name)
	  (push (cons buffer-file-name buffer-auto-save-file-name) pairs))))))

(defun files-extras--session-auto-save-pairs ()
  "Return an alist of (FILE . AUTO-SAVE) read from the auto-save session lists.
A session list holds two lines per buffer: the visited file, which is empty for
a buffer that visits none, and its auto-save file."
  (let ((directory (and auto-save-list-file-prefix
			(file-name-directory auto-save-list-file-prefix)))
	pairs)
    (when (and directory (file-directory-p directory))
      (dolist (list-file (directory-files directory t
					  directory-files-no-dot-files-regexp))
	(when (file-regular-p list-file)
	  (let ((lines (with-temp-buffer
			 (insert-file-contents list-file)
			 (split-string (buffer-string) "\n"))))
	    (while (cdr lines)
	      (unless (string-empty-p (car lines))
		(push (cons (car lines) (cadr lines)) pairs))
	      (setq lines (cddr lines)))))))
    pairs))

(defun files-extras--recover-file (file auto-save)
  "Replace the text of the buffer visiting FILE with the contents of AUTO-SAVE.
This is what `recover-file' does once the user confirms."
  (with-current-buffer (find-file-noselect file t)
    (let ((inhibit-read-only t)
	  (coding-system buffer-file-coding-system)
	  (coding-system-for-read 'auto-save-coding))
      (erase-buffer)
      (insert-file-contents auto-save nil)
      (set-buffer-file-coding-system coding-system)
      (set-buffer-auto-saved))
    (after-find-file nil nil t)))

(declare-function alert "alert")
(defun files-extras-auto-save-alert ()
  "Alert user when auto save data is detected.
`recover-this-file' notifications are easy to miss.  This function triggers a
more intrusive alert."
  (when (and (not files-extras--recovering)
	     (not buffer-read-only)
	     (file-newer-than-file-p (or buffer-auto-save-file-name
					 (make-auto-save-file-name))
				     buffer-file-name))
    (alert (format "%s has auto save data"
		   (file-name-nondirectory buffer-file-name))
	   :title "Auto save detected"
	   :severity 'high)))

;; https://emacs.stackexchange.com/a/3778/32089
(defun files-extras-diff-buffer-with-file ()
  "Compare the current modified buffer with the saved version."
  (interactive)
  (let ((diff-switches "-u")) ;; unified diff
    (diff-buffer-with-file (current-buffer))))

(advice-add 'recover-this-file :after #'files-extras-diff-buffer-with-file)

(defun files-extras-copy-current-path (&optional arg)
  "Copy the path of the current buffer to the kill ring.
With prefix ARG, copy the buffer name instead."
  (interactive "P")
  (let ((path (if arg
		  (buffer-name)
		(or (buffer-file-name) default-directory))))
    (kill-new path)
    (message "Copied `%s'" path)))

;;;###autoload
(defun files-extras-copy-contents (&optional file)
  "Copy the contents of FILE to the kill ring.
If FILE is nil, use the file at point if in Dired mode, the file visited by the
current buffer, or prompt the user for a file, in that order."
  (interactive)
  (let* ((file (or file
		   (when (derived-mode-p 'dired-mode) (dired-get-filename))
		   (buffer-file-name)
		   (read-file-name "File: ")))
	 (contents (with-temp-buffer
		     (insert-file-contents file)
		     (buffer-string))))
    (kill-new contents)
    (message "Copied contents of \"%s\" to the kill ring." file)))

(add-hook 'find-file-hook #'files-extras-auto-save-alert)

;; reddit.com/r/emacs/comments/t07e7e/comment/hy88bum/?utm_source=reddit&utm_medium=web2x&context=3
(defun files-extras-make-hashed-auto-save-file-name-a (fn)
  "Compress the `auto-save' file name so paths don't get too long.
FN is an argument in the adviced function."

  (let ((buffer-file-name
	 (if (or (null buffer-file-name)
		 (find-file-name-handler buffer-file-name 'make-auto-save-file-name))
	     buffer-file-name
	   (sha1 buffer-file-name))))
    (funcall fn)))

(advice-add #'make-auto-save-file-name :around #'files-extras-make-hashed-auto-save-file-name-a)

(defun files-extras-make-hashed-backup-file-name-a (fn file)
  "A few places use the backup file name so paths don't get too long.
FN and FILE are arguments in the adviced function."
  (let ((alist backup-directory-alist)
	backup-directory)
    (while alist
      (let ((elt (car alist)))
	(if (string-match (car elt) file)
	    (setq backup-directory (cdr elt) alist nil)
	  (setq alist (cdr alist)))))
    (let ((file (funcall fn file)))
      (if (or (null backup-directory)
	      (not (file-name-absolute-p backup-directory)))
	  file
	(expand-file-name (sha1 (file-name-nondirectory file))
			  (file-name-directory file))))))

(advice-add #'make-backup-file-name-1 :around #'files-extras-make-hashed-backup-file-name-a)

;;;###autoload
(defun files-extras-open-buffer-files ()
  "Return the list of files currently open in Emacs."
  (delq nil
	(mapcar (lambda (x)
		  (if (and (buffer-file-name x)
			   (string-match "\\.org$"
					 (buffer-file-name x)))
		      (buffer-file-name x)))
		(buffer-list))))

;; https://emacs.stackexchange.com/a/5531/32089
(defvar files-extras-walk-dir-locals-upward nil
  "If non-nil, chain `.dir-locals.el' files.")

(defun files-extras-walk-dir-locals-file (old-fun &rest args)
  "Chain `.dir-locals.el' files.
Evaluate `dir-locals.el' files starting in the current directory and going up.
Otherwise they will be evaluated from the top down to the current directory.
OLD-FUN and ARGS are arguments passed to the original function."
  (let* ((dir-locals-list (list dir-locals-file))
	 (walk-dir-locals-file (car dir-locals-list)))
    (while (file-readable-p (concat "../" walk-dir-locals-file))
      (progn
	(setq walk-dir-locals-file (concat "../" walk-dir-locals-file))
	(add-to-list 'dir-locals-list walk-dir-locals-file
		     files-extras-walk-dir-locals-upward)))
    (dolist (file dir-locals-list)
      (let ((dir-locals-file (expand-file-name file)))
	(apply old-fun args)))))

;; (advice-add 'hack-dir-local-variables :around #'files-extras-walk-dir-locals-file)

;; consider binding this to something
(defun files-extras-convert-image-to-pdf ()
  "Convert image at point to PDF."
  (interactive)
  (let ((file (buffer-file-name)))
    (shell-command (format "convert %s %s"
			   (shell-quote-argument file)
			   (shell-quote-argument (concat (file-name-sans-extension file) ".pdf"))))
    (message "Converted image to PDF.")))

(defvar elpaca-repos-directory)
(defun files-extras-open-elpaca-package (package)
  "Open the package named PACKAGE in the `repos' elpaca directory."
  (let ((file (file-name-concat elpaca-repos-directory
				package
				(file-name-with-extension package "el"))))
    (find-file file)))

(defun files-extras-open-extras-package ()
  "Prompt the user to select an `extras' package and open it."
  (let* ((dir (file-name-concat paths-dir-dotemacs "extras/"))
	 (files (directory-files dir t directory-files-no-dot-files-regexp))
	 (file-names (mapcar #'file-name-nondirectory files))
	 (selection (completing-read "Package: " file-names nil t))
	 (file (file-name-concat dir selection)))
    (find-file file)))

(declare-function dired-get-filename "dired")
;;;###autoload
(defun files-extras-copy-as-kill-dwim ()
  "Copy the relevant string in the current buffer, depending on its mode.
- In a `helpful-mode' buffer, get the name of the symbol whose docstring the
current helpful buffer displays, then kill the buffer.
- In a `dired-mode' buffer, copy the file at point.
- In a file-visiting buffer, copy the buffer's file name."
  (interactive)
  (pcase major-mode
    ('helpful-mode (kill-new (replace-regexp-in-string "\\(\\*helpful .*: \\)\\(.*\\)\\(\\*\\)" "\\2" (buffer-name)))
		   (files-extras-kill-this-buffer-switch-to-other-window))
    ('dired-mode (kill-new (dired-get-filename)))
    (_ (if-let* ((file (buffer-file-name)))
	   (kill-new file)
	 (user-error "No context-specific text to copy")))))

(defun files-extras-grammarly-open-in-external-editor ()
  "Open Grammarly's external editor."
  (interactive)
  (browse-url "https://app.grammarly.com/ddocs/1929393566"))

(defun files-extras-remove-extra-blank-lines ()
  "Remove extra blank lines from the current buffer."
  (interactive)
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward "\\(^\\s-*$\\)\n\\(\\(^\\s-*$\\)\n\\)+" nil t)
      (replace-match "\n"))))

;;;###autoload
(defun files-extras-buffer-file-name ()
  "Return name of file BUFFER is visiting, handling `git-dirs' path."
  (when-let* ((file (buffer-file-name))
	     (filename (file-name-nondirectory file))
	     (dir (catch 'found
		    (dolist (dir (list paths-dir-tlon-repos paths-dir-dropbox))
		      (let* ((file-adjusted (replace-regexp-in-string "git-dirs/"
								      (file-relative-name dir "~/")
								      file))
			     (dir-adjusted (file-name-directory file-adjusted)))
			(when (file-directory-p dir-adjusted)
			  (throw 'found dir-adjusted)))))))
    (replace-regexp-in-string ".git/" "" (file-name-concat dir filename))))

(defun files-extras-get-nth-directory (path &optional n)
  "Get the Nth directory in the PATH.
If N is nil, default to 0 (the first directory)."
  (let* ((path-components (split-string (directory-file-name path) "/")))
    (file-name-as-directory (nth (or n 0) path-components))))

;;;;; Bypass paywalls

(declare-function dired-compress-file "dired-aux")
(defvar macos-keyboard-maestro-open-chrome-extensions)
(defvar macos-keyboard-maestro-open-firefox-extensions)
(autoload 'macos-open-in-finder "macos")
(autoload 'macos-run-keyboard-maestro-script "macos")
(autoload 'url-file-exists-p "url-handlers")
(defun files-extras-download-bypass-paywalls-chrome ()
  "Download and install Bypass Paywalls Chrome Clean.
After running the command, both the extensions page and the local folder will
open.  To install the extension, drag the latter onto the former."
  (interactive)
  (let* ((url files-extras-bypass-paywalls-chrome-zip-url)
	 (file (file-name-concat paths-dir-downloads files-extras-bypass-paywalls-chrome-zip-file))
	 (base (file-name-base files-extras-bypass-paywalls-chrome-zip-file))
	 (dir (file-name-concat paths-dir-downloads base))
	 (dir-in-dir (file-name-concat dir (file-name-as-directory base))))
    (unless (url-file-exists-p url)
      (user-error "URL `%s' does not exist" url))
    (url-copy-file url file)
    (dired-compress-file file)
    (delete-file file)
    (macos-run-keyboard-maestro-script "89243CDA-4876-45C8-9AF2-3666664A0EAA" "Open Chrome extensions")
    (macos-open-in-finder dir-in-dir)))

(defun files-extras-download-bypass-paywalls-firefox ()
  "Download and install Bypass Paywalls Firefox Clean.
After running the command, both the Firefox extensions page and
the `bypass-paywalls-firefox-clean-master' folder will open.
To install the extension, drag the latter onto the former."
  (interactive)
  (unless (url-file-exists-p files-extras-bypass-paywalls-firefox-xpi-url)
    (user-error "URL `%s' does not exist" files-extras-bypass-paywalls-firefox-xpi-url))
  (let ((default-directory paths-dir-downloads))
    (url-copy-file files-extras-bypass-paywalls-firefox-xpi-url
		   files-extras-bypass-paywalls-firefox-xpi-file)
    (macos-run-keyboard-maestro-script "67A6BCE5-AB24-4696-AFCF-C135193158D7" "Open Firefox extensions")
    (macos-open-in-finder files-extras-bypass-paywalls-firefox-xpi-file)))

;;;;; List <> lines

;;;###autoload
(defun files-extras-lines-to-list (file)
  "Return a list of lines of FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (split-string (buffer-string) "\n" t)))

(defun files-extras-list-to-lines (list file)
  "Write LIST to FILE, one element per line."
  (with-temp-buffer
    (dolist (element list)
      (insert (format "%s\n" element)))
    (write-file file)))

;;;;; help files

;;;###autoload
(defun files-extras-get-help-file (file)
  "Return the help file for FILE, if it exists."
  (let* ((base (file-name-base file))
	 (dir (file-name-directory file))
	 (help-files (list (file-name-with-extension base "org")
			   (file-name-with-extension base "md")))
	 (help-dirs (list (file-name-concat dir "doc/")
			  (file-name-concat dir "docs/"))))
    (cl-loop named outer-loop for help-dir in help-dirs
             if (file-directory-p help-dir)
             do (cl-loop for help-file in help-files
                         for full-path = (file-name-concat help-dir help-file)
                         if (file-exists-p full-path)
                         do (cl-return-from outer-loop full-path)))))

;;;;; Misc

(defun files-extras-get-current-dir-lowercased ()
  "Return the current directory, sans directories, lowercased."
  (let* ((cur-dir default-directory)
	 (prev-dir (file-name-directory (directory-file-name cur-dir)))
	 (cur-dir-sans-dir (file-relative-name cur-dir prev-dir)))
    (replace-regexp-in-string "-" "_" (directory-file-name cur-dir-sans-dir))))

;;;;; Dispatcher

;;;###autoload (autoload 'files-extras-dispatch "files-extras" nil t)
(transient-define-prefix files-extras-dispatch ()
  "Dispatcher for files."
  ["Files"
   ("," "inbox-mobile"      (lambda () (interactive) (find-file paths-file-inbox-mobile)))
   ("." "inbox-desktop"     (lambda () (interactive) (find-file paths-file-inbox-desktop)))
   ("a" "agenda"            org-extras-agenda-switch-to-agenda-current-day)
   ("c" "config"            (lambda () (interactive) (find-file paths-file-config)))
   ("E" "epoch-inbox"       (lambda () (interactive) (find-file paths-file-epoch-inbox)))
   ("e" "extras"            (lambda () (interactive) (files-extras-open-extras-package)))
   ("f" "feeds"             (lambda () (interactive) (find-file paths-file-feeds-pablo)))
   ("h" "tlon-ledger"       (lambda () (interactive) (find-file paths-file-tlon-ledger)))
   ("i" "anki"              (lambda () (interactive) (find-file paths-file-anki)))
   ("j" "ledger"            (lambda () (interactive) (find-file paths-file-ledger)))
   ("k" "karabiner"         (lambda () (interactive) (find-file paths-file-karabiner)))
   ("o" "notes"             (lambda () (interactive) (switch-to-buffer "*notes*")))
   ("p" "packages"          files-extras-packages-dispatch)
   ("q" "quotes"            (lambda () (interactive) (find-file paths-file-quotes)))
   ("r" "calendar"          (lambda () (interactive) (find-file paths-file-calendar)))
   ("s" "scratch"           (lambda () (interactive) (switch-to-buffer "*scratch*")))
   ("w" "work"              (lambda () (interactive) (find-file paths-file-work)))])

;;;###autoload (autoload 'files-extras-packages-dispatch "files-extras" nil t)
(transient-define-prefix files-extras-packages-dispatch ()
  "Dispatcher for personal package files."
  [["Tlön"
    ("t" "tlon"             (lambda () (interactive) (files-extras-open-elpaca-package "tlon")))
    ("i" "tlon-init"        (lambda () (interactive) (files-extras-open-elpaca-package "init")))]
   ["Personal"
    ("a" "annas-archive"    (lambda () (interactive )(files-extras-open-elpaca-package "annas-archive")))
    ("b" "bib"              (lambda () (interactive )(files-extras-open-elpaca-package "bib")))
    ("d" "gdrive"           (lambda () (interactive )(files-extras-open-elpaca-package "gdrive")))
    ("f" "pdf-tools-pages"  (lambda () (interactive )(files-extras-open-elpaca-package "pdf-tools-pages")))
    ("o" "macos"            (lambda () (interactive )(files-extras-open-elpaca-package "macos")))
    ("m" "mullvad"          (lambda () (interactive )(files-extras-open-elpaca-package "mullvad")))
    ("p" "pomodoro-centile" (lambda () (interactive ) (files-extras-open-elpaca-package "pomodoro-centile")))
    ("s" "scihub"           (lambda () (interactive )(files-extras-open-elpaca-package "scihub")))]])

(provide 'files-extras)
;;; files-extras.el ends here
