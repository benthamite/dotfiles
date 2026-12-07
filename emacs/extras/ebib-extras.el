;;; ebib-extras.el --- Extensions for ebib -*- lexical-binding: t -*-

;; Author: Pablo Stafforini
;; Maintainer: Pablo Stafforini
;; Version: 0.2
;; Package-Requires: ((annas-archive "0.1") (el-patch "1.1") (ebib "2.0") (paths "0.1") (shut-up "0.3.1"))

;; This file is not part of GNU Emacs

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.


;;; Commentary:

;; Extensions for `ebib'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'el-patch)
(require 'ebib)
(require 'paths)
(require 'shut-up)
(require 'annas-archive)

(define-key ebib-entry-mode-map (kbd "RET") #'ebib-edit-current-field)
(define-key ebib-index-mode-map (kbd "RET") #'ebib-edit-entry)

;;;; User options

(defgroup ebib-extras ()
  "Provide extensions for `ebib', the Emacs BibTeX database manager."
  :group 'ebib)

(defcustom ebib-extras-attach-existing-file-action 'prompt
  "Control what to do when attaching a file that already exists.
If nil, abort.  If `overwrite', attach without prompting.  If `prompt' (the
default) or any other non-nil value, prompt before overwriting."
  :type '(choice (const :tag "Abort when the file exists" nil)
                 (const :tag "Overwrite without prompting" overwrite)
                 (const :tag "Prompt before overwriting" prompt))
  :group 'ebib-extras)

;;;;; Staged PDF queue

(defcustom ebib-extras-pdf-queue-directory
  (expand-file-name "~/.local/state/download-missing-pdfs/")
  "Directory of the unattended book-PDF queue.
The scheduled batch in stafforini.com stages reviewed PDFs here, one attempt
directory per book, and records them in its `state.json' ledger.
`ebib-extras-pdf-queue-drain' attaches them."
  :type 'directory
  :group 'ebib-extras)

(defcustom ebib-extras-pdf-queue-lock-program
  (file-name-concat paths-dir-dotfiles "bin/pdf-queue-lock")
  "Program that changes one queue ledger record under the ledger's lock.
The scheduled batch takes the same lock, so neither overwrites the other."
  :type 'file
  :group 'ebib-extras)

(defcustom ebib-extras-pdf-metadata-program
  (file-name-concat paths-dir-dotfiles "bin/pdf-metadata-sync")
  "Program that writes an entry's title, author and date into its PDF.
The nightly job com.stafforini.pdf-metadata-sync runs the same program over
the whole library."
  :type 'file
  :group 'ebib-extras)

(defcustom ebib-extras-pdf-queue-idle-seconds 600
  "Idle seconds after which `ebib-extras-pdf-queue-mode' drains the queue."
  :type 'natnum
  :group 'ebib-extras)

(defcustom ebib-extras-pdf-queue-poll-seconds 5
  "Seconds between checks of a running attachment operation."
  :type 'natnum
  :group 'ebib-extras)

(defcustom ebib-extras-pdf-queue-operation-timeout 7200
  "Seconds an attachment operation, including OCR, may stay pending.
After that the attempt is recorded as `attach-error' for review."
  :type 'natnum
  :group 'ebib-extras)

;;;; Variables

(defconst ebib-extras-sort-states
  '(Timestamp Author Title)
  "List of states for sorting the Ebib index buffer.
These states correspond to the criteria by which the Ebib index can be sorted.")

(defvar ebib-extras-sort-state
  (car ebib-extras-sort-states)
  "Current state for sorting the Ebib index buffer.
This variable holds the active sorting criterion, taken from
`ebib-extras-sort-states'.")

(defvar ebib-extras-last-reload-times (make-hash-table :test 'equal)
  "A hash table mapping database file paths to their last reload time.")

(defconst ebib-extras-valid-key-regexp
  "^[_[:alnum:]-]\\{2,\\}[[:digit:]]\\{4\\}[_[:alnum:]]\\{2,\\}$"
  "Regular expression defining the structure of valid BibTeX keys.")

(defconst ebib-extras-valid-file-extensions
  '("pdf" "html" "webm" "flac" "mp3" "md" "srt" "vtt")
  "List of valid file extensions used by `ebib-extras-open-file-dwim'.
This list defines the preference order when opening files.")

(defconst ebib-extras-valid-text-file-extensions
  '("html" "pdf" "srt" "vtt")
  "List of valid file extensions considered as text files.
Used by `ebib-extras-get-text-file'.")

;;;; Functions

(defvar window-extras-frame-split-width-threshold)
(declare-function window-extras-split-if-unsplit "window-extras")
(declare-function winum-select-window-2 "winum")
(declare-function winum-select-window-3 "winum")
;;;###autoload
(defun ebib-extras-open-or-switch ()
  "Open Ebib in an appropriate window or switch to it if already open.
This function splits the current window if necessary and selects a target window
\\=(typically the second or third) before invoking `ebib'."
  (interactive)
  (window-extras-split-if-unsplit)
  (if (> (frame-width) window-extras-frame-split-width-threshold)
      (winum-select-window-3)
    (winum-select-window-2))
  (ebib))

;;;###autoload
(defun ebib-extras-reload-database-no-confirm (db)
  "Reload the Ebib database DB from disk without asking for confirmation.
If the database is modified, it will still prompt unless `yes-or-no-p' returns
true.  It preserves the current entry key and updates buffers."
  (when-let* ((filename (ebib-db-get-filename db)))
    (ebib--execute-when
      (entries
       (unless (and (ebib-db-modified-p db)
		    (not (yes-or-no-p "Database modified.  Really reload from file? ")))
	 (ebib-db-set-current-entry-key (ebib--get-key-at-point) db)
	 (ebib--reload-database db)
	 (ebib--set-modified nil db)
	 ;; (ebib--update-buffers)
	 ))
      (default
       (beep)))))

(defconst ebib-extras-isbn-p
  "\\(ISBN-*\\(1[03]\\)* *\\(: \\)?\\)*\\(\\([0-9Xx][ -]*\\)\\{13\\}\\|\\([0-9Xx][ -]*\\)\\{10\\}\\)"
  "Regular expression to identify ISBN numbers (10 or 13 digits).")

(defun ebib-extras-isbn-p (string)
  "Return t if STRING matches the ISBN pattern `ebib-extras-isbn-p'."
  (string-match ebib-extras-isbn-p string))

(declare-function bibtex-extras-get-field "bibtex-extras")
(autoload 's-replace "s")
(defun ebib-extras-get-isbn (&optional key)
  "Return the ISBN for the entry with KEY, or the current entry if KEY is nil.
The ISBN is retrieved from the \"isbn\" field, hyphens are removed, and only the
first part (if multiple ISBNs are listed) is returned."
  (let ((target-key (or key (ebib--get-key-at-point))))
    ;; Use ebib-extras-get-field directly as it now handles the key
    (when-let* ((isbn (ebib-extras-get-field "isbn" target-key)))
      (car (split-string
            (s-replace "-"
                       ""
                       (substring-no-properties
                        isbn))
            " ")))))

(defun ebib-extras--update-file-field-contents (key file-name &optional db)
  "Add FILE-NAME to KEY's attachment field in explicit DB.
DB defaults to the current database; never search other databases by key."
  (let* ((db (or db ebib--cur-db))
         (raw (ebib-db-get-field-value "file" key db 'noerror))
         (value (and raw (ebib-unbrace raw)))
         (files (and value (ebib--split-files value))))
    (unless (seq-some (lambda (file)
                        (equal (expand-file-name (string-trim file))
                               (expand-file-name file-name))) files)
      (ebib-set-field-value "file" file-name key db ";")
      (ebib-db-set-modified t db)
      (setq ebib--needs-update t)
      (ebib-extras--save-database db))))

(defconst ebib-extras-book-like-entry-types
  (let ((lowercase '("book" "collection" "mvbook" "inbook" "incollection"
                     "bookinbook" "suppbook")))
    (append lowercase (mapcar (lambda (entry)
				(concat (upcase (substring entry 0 1))
					(substring entry 1)))
			      lowercase)))
  "List of BibTeX entry types considered as books or book-like entities.
Includes both lowercase and capitalized versions of types like \"book\",
\"collection\", etc.")

(defconst ebib-extras-article-like-entry-types
  (let ((lowercase '("article")))
    (append lowercase (mapcar (lambda (entry)
				(concat (upcase (substring entry 0 1))
					(substring entry 1)))
			      lowercase)))
  "List of BibTeX entry types considered as articles or article-like entities.
Includes both lowercase and capitalized versions of types like \"article\".")

(defconst ebib-extras-video-websites
  '("youtube\\.com" "youtu\\.be")
  "List of regular expressions matching hostnames of video websites.
Used to identify video URLs, e.g., for subtitle download logic.")

(defconst ebib-extras-film-like-entry-types
  (let ((lowercase '("movie" "video" "tvepisode")))
    (append lowercase (mapcar (lambda (entry)
				(concat (upcase (substring entry 0 1))
					(substring entry 1)))
			      lowercase)))
  "List of BibTeX entry types considered as films or film-like entities.
Includes both lowercase and capitalized versions of types like \"movie\",
\"video\", etc.")

(defconst ebib-extras-crossref-child-entry-types
  (let ((lowercase '("incollection" "inbook" "bookinbook"
		     "inproceedings" "inreference" "suppbook" "suppcollection")))
    (append lowercase (mapcar (lambda (entry)
				(concat (upcase (substring entry 0 1))
					(substring entry 1)))
			      lowercase)))
  "List of BibTeX entry types that should use `crossref' to inherit parent fields.
Includes both lowercase and capitalized versions.")

(defconst ebib-extras-crossref-inherited-fields
  '("booktitle" "editor" "publisher" "location" "date" "isbn")
  "Fields inherited via `crossref'.
These should not be hardcoded in child entries.")

(defun ebib-extras-check-crossref (&optional key)
  "Check that KEY use `crossref' if it is a child entry type.
If KEY is nil, use the current entry.  Signal a `user-error' if
the entry is a child type (e.g. `incollection') that hardcodes
parent-level fields instead of using `crossref'."
  (let* ((key (or key (ebib--get-key-at-point)))
	 (type (ebib-extras-get-field "=type=" key)))
    (when (member type ebib-extras-crossref-child-entry-types)
      (if (ebib-extras-get-field "crossref" key)
	  ;; Has crossref: warn about any leftover inherited fields.
	  (let ((leftover (cl-remove-if-not
			   (lambda (field)
			     (ebib-db-get-field-value field key ebib--cur-db 'noerror))
			   ebib-extras-crossref-inherited-fields)))
	    (when leftover
	      (user-error "Entry `%s' has `crossref' but still contains inherited fields: %s"
			  key (string-join leftover ", "))))
	;; No crossref: warn about hardcoded parent fields.
	(let ((hardcoded (cl-remove-if-not
			  (lambda (field)
			    (ebib-db-get-field-value field key ebib--cur-db 'noerror))
			  ebib-extras-crossref-inherited-fields)))
	  (when hardcoded
	    (user-error "Entry `%s' is of type `%s' and should use `crossref' \
instead of hardcoding %s"
			key type (string-join hardcoded ", "))))))))

(defun ebib-extras-copy-current-field-contents ()
  "Copy the contents of the current field at point to the kill ring.
If the field contains a value from a cross-referenced entry, that resolved value
is copied.  This is a wrapper around `ebib-copy-field-contents'."
  (interactive)
  (ebib-copy-field-contents (ebib--current-field)))

;;;###autoload
(defun ebib-extras-get-file (extension)
  "Return the path of the file with EXTENSION in the entry at point.
The function determines the correct way to get field values based on the current
major mode (`ebib-entry-mode' or `bibtex-mode').  A file path is returned if a
file with the given EXTENSION is uniquely found in the \"file\" field of the
entry.  Returns nil otherwise."
  (let ((get-field (pcase major-mode
		     ('ebib-entry-mode #'ebib-extras-get-field)
		     ('bibtex-mode #'bibtex-extras-get-field))))
    (when-let* ((files (funcall get-field "file")))
      (ebib-extras-get-file-in-string files extension))))

(defun ebib-extras-get-file-in-string (files extension)
  "Return the path of the file with EXTENSION in FILES."
  (when files
    (catch 'tag
      (mapc
       (lambda (file)
         (when (equal (file-name-extension file) extension)
	   (throw 'tag (expand-file-name file))))
       (ebib--split-files files))
      nil)))

(defun ebib-extras-get-text-file ()
  "Return the path of the first text file found for the entry at point.
It iterates through `ebib-extras-valid-text-file-extensions' and returns the
first file matching an extension found via `ebib-extras-get-file'."
  (catch 'tag
    (dolist (extension ebib-extras-valid-text-file-extensions)
      (when-let* ((file (ebib-extras-get-file extension)))
	(throw 'tag file)))))

(defun ebib-extras-open-file (extension)
  "Open the file with EXTENSION associated with the entry at point.
A file will be opened using `find-file' if it uniquely exists (found via
`ebib-extras-get-file').  Otherwise, a user error is signaled.
EXTENSION is a string representing the file extension."
  (interactive "sFile extension: ")
  (if-let* ((file-name (ebib-extras-get-file extension)))
      (find-file file-name)
    (user-error (format "No (unique) `%s' file found" extension))))

(defun ebib-extras-open-file-externally (extension)
  "Open the file with EXTENSION for the entry at point externally.
The file is opened via `shell-command' with \"open\" if it uniquely exists
\\=(found via `ebib-extras-get-file').  Otherwise, a user error is signaled.
EXTENSION is a string representing the file extension."
  (interactive "sFile extension: ")
  (if-let* ((file-name (expand-file-name (ebib-extras-get-file extension))))
      (shell-command (format "open '%s'" file-name))
    (user-error (format "No (unique) `%s' file found" extension))))

(defun ebib-extras-open-pdf-file ()
  "Open the PDF file associated with the entry at point, if it uniquely exists."
  (interactive)
  (ebib-extras-open-file "pdf"))

(defun ebib-extras-open-md-file ()
  "Open the Markdown (md) file for the entry at point, if it uniquely exists."
  (interactive)
  (ebib-extras-open-file "md"))

(defun ebib-extras-open-srt-file ()
  "Open the SRT subtitle file for the entry at point, if it uniquely exists."
  (interactive)
  (ebib-extras-open-file "srt"))

(defun ebib-extras-open-vtt-file ()
  "Open the VTT subtitle file for the entry at point, if it uniquely exists."
  (interactive)
  (ebib-extras-open-file "vtt"))

(defun ebib-extras-open-pdf-file-externally ()
  "Open the PDF file for the entry at point externally, if it uniquely exists."
  (interactive)
  (ebib-extras-open-file-externally "pdf"))

(defun ebib-extras-open-webm-file ()
  "Open WebM video file for the entry at point externally, if it uniquely exists."
  (interactive)
  (ebib-extras-open-file-externally "webm"))

(defun ebib-extras-open-mp3-file ()
  "Open MP3 audio file for the entry at point externally, if it uniquely exists."
  (interactive)
  (ebib-extras-open-file-externally "mp3"))

(defvar browse-url-handlers) ; Should be declared if it's a special variable
(defun ebib-extras-open-html-file ()
  "Open the HTML file for the entry at point in EWW, if it uniquely exists.
The original HTML buffer is killed after rendering in EWW."
  (interactive)
  (ebib-extras-open-file "html")
  (let ((html-buffer (buffer-name))
	(browse-url-handlers nil)
	(browse-url-browser-function #'eww-browse-url))
    (browse-url-of-buffer)
    (kill-buffer html-buffer)))

(defun ebib-extras-open-html-file-externally ()
  "Open the HTML file for the entry at point externally, if it uniquely exists."
  (interactive)
  (ebib-extras-open-file-externally "html"))

(defun ebib-extras-open-file-dwim ()
  "Open an associated file for the entry at point \\(Do What I Mean).
If the entry has multiple files, it uses the preference ordering defined in
`ebib-extras-valid-file-extensions' and calls the corresponding
`ebib-extras-open-EXT-file' function for the first one found."
  (interactive)
  (if-let* ((extension
	    (catch 'tag
	      (dolist (extension ebib-extras-valid-file-extensions)
		(when (ebib-extras-get-file extension)
		  (throw 'tag extension))))))
      (call-interactively
       (intern
	(concat "ebib-extras-open-" extension "-file")))
    (user-error "No file found")))

(defun ebib-extras-rename-files ()
  "Rename attached files for the entry at point to match its BibTeX key.
Files listed in the \"file\" field are renamed to `KEY.extension' and moved to
the appropriate directory based on `ebib-extras--extension-directories'.
The \"file\" field is updated with the new paths. The entry's key must be valid."
  (interactive)
  (ebib--execute-when
    (entries
     (let* ((field "file")
	    (key (ebib--get-key-at-point))
	    (file-list (split-string (ebib-extras-get-field field) ";")))
       (ebib-extras-check-valid-key key)
       (when file-list
	 (ebib-delete-field-contents field t)
	 (dolist (filename file-list)
	   (let ((extension (file-name-extension filename)))
	     (let ((new-filename
		    (ebib-extras--rename-and-abbreviate-file
		     (ebib-extras--extension-directories extension)
		     key extension)))
	       (cond ((file-exists-p filename)
		      (rename-file filename new-filename 'ok-if-already-exists))
		     ((file-exists-p new-filename))
		     (t (user-error "File `%s' does not exist" filename)))
	       (setq filename new-filename))
	     (ebib-set-field-value field filename key ebib--cur-db ";")))
	 (ebib--redisplay-field field)
	 (ebib--redisplay-index-item field))))
    (default
     (beep))))

(defun ebib-extras-dedup-file-field ()
  "Remove duplicate paths from the \"file\" field of the current entry.
Duplicates are determined by comparing expanded (absolute) paths.
The original order of first occurrences is preserved."
  (interactive)
  (ebib--execute-when
    (entries
     (let* ((field "file")
            (files (ebib-extras-get-field field)))
       (unless (or (null files) (string-empty-p files))
         (let* ((parts (mapcar #'string-trim (ebib--split-files files)))
                (unique (cl-delete-duplicates (copy-sequence parts)
                          :test (lambda (a b)
                                  (string= (expand-file-name a)
                                           (expand-file-name b))))))
	   (unless (= (length parts) (length unique))
	     (let ((key (ebib--get-key-at-point)))
	       (ebib-delete-field-contents field t)
	       (dolist (f unique)
                 (ebib-set-field-value field f key ebib--cur-db ";"))
	       (ebib--redisplay-field field)
	       (ebib--redisplay-index-item field)
	       (message "Removed %d duplicate%s"
                        (- (length parts) (length unique))
                        (if (> (- (length parts) (length unique)) 1) "s" ""))))))))
    (default
     (beep))))

(defun ebib-extras--rename-and-abbreviate-file (directory key &optional extension)
  "Construct a new file path in DIRECTORY, named after KEY, with EXTENSION.
The DIRECTORY path is abbreviated using `abbreviate-file-name'.  If EXTENSION is
non-nil, it's appended to KEY.  This function primarily constructs the target
path for renaming/moving files."
  (file-name-concat
   (abbreviate-file-name
    directory)
   (if extension
       (file-name-with-extension key extension)
     key)))

(defun ebib-extras-key-is-valid-p (&optional key)
  "Return t if KEY (or current entry's key) is a valid BibTeX key.
Validity is checked against `ebib-extras-valid-key-regexp'."
  (let ((key (or key (ebib--get-key-at-point))))
    (string-match ebib-extras-valid-key-regexp key)))

(defun ebib-extras-check-valid-key (&optional key)
  "Check that KEY (or current entry's key) is a valid BibTeX entry key.
If the key is not valid according to `ebib-extras-key-is-valid-p', signal a
user error prompting to regenerate it."
  (let ((key (or key (ebib--get-key-at-point))))
    (unless (ebib-extras-key-is-valid-p key)
      (user-error "Ebib entry has an invalid key; please regenerate it"))))

(defun ebib-extras--extension-directories (extension)
  "Return the library directory associated with file EXTENSION.
Known extensions are \"pdf\", \"html\", and others listed in
`ebib-extras-valid-file-extensions' (which map to `paths-dir-media-library').
Signals an error for unknown extensions."
  (cond ((string= extension "pdf")
	 paths-dir-pdf-library)
	((string= extension "html")
	 paths-dir-html-library)
	((member extension ebib-extras-valid-file-extensions)
	 paths-dir-media-library)
	(t
	 (user-error "Invalid file extension"))))

;;;;; process invalid files
;; These functions are meant to be run sporadically, to clean up the library.
;; First call `ebib-extras-list-invalid-files', wait for a few minutes for the
;; processing to finish, then call `ebib-extras-rename-next-invalid-file' to
;; rename the next invalid file in line. You may have to do some manual
;; processing. Repeat until all files are renamed.

(defvar ebib-extras-invalid-files nil
  "List of invalidly named files found by `ebib-extras-list-invalid-files'.
An invalid file is one whose base name does not correspond to a known BibTeX
key.")

(autoload 'tlon-bibliography-lookup "tlon-bib")
(defun ebib-extras-file-is-valid-p (file)
  "Check if FILE has a valid base name (slug) corresponding to a BibTeX key.
Validity is determined by looking up the file's base name as a key using
`tlon-bibliography-lookup'."
  (let ((slug (file-name-base file)))
    (stringp (tlon-bibliography-lookup "=key=" slug))))

(defun ebib-extras-list-invalid-files (&optional dirs)
  "Populate `ebib-extras-invalid-files' with files from DIRS with invalid names.
Invalid names are those whose base name isn't a known BibTeX key.  If DIRS is
nil, searches `paths-dir-pdf-library' and potentially others commented out in
the original code.  This can be slow.  DIRS should be a list of directory paths."
  (interactive "P") ; Allow prefix for optional DIRS, or prompt.
  (let* ((dirs (or (if (listp dirs) dirs nil) ; Handle prefix arg for DIRS
                   (list
                    paths-dir-html-library
                    paths-dir-pdf-library
                    paths-dir-media-library)))
	 (invalid-files (seq-filter
			 (lambda (file)
			   (message "Processing %s" file)
			   (null (ebib-extras-file-is-valid-p file)))
			 (apply #'append
				(mapcar
				 (lambda (dir)
				   (directory-files dir t directory-files-no-dot-files-regexp))
				 dirs)))))
    (setq ebib-extras-invalid-files invalid-files)))

(defun ebib-extras-rename-invalid-file (file)
  "Rename an invalid FILE to match its corresponding BibTeX key.
Removes FILE from `ebib-extras-invalid-files'.  Looks up the BibTeX key
associated with FILE, opens the entry in Ebib, and calls
`ebib-extras-rename-files' if the entry is not cross-referenced."
  (setq ebib-extras-invalid-files (delete file ebib-extras-invalid-files))
  (when-let* ((key (tlon-bibliography-lookup "file" (file-name-nondirectory file) "=key=" t))
	      (bibfile (ebib-extras-get-file-of-key key)))
    (ebib bibfile key)
    (ebib-edit-entry)
    (unless (ebib-extras-get-field "crossref")
      (ebib-extras-rename-files))))

(defun ebib-extras-rename-next-invalid-file ()
  "Rename the next file from `ebib-extras-invalid-files'.
This function processes the *first* file in `ebib-extras-invalid-files' by
calling `ebib-extras-rename-invalid-file'.  The processed file is removed from
the list.  Call this repeatedly to process all invalid files one by one."
  (interactive)
  (when ebib-extras-invalid-files
    (ebib-extras-rename-invalid-file (car ebib-extras-invalid-files))))

;;;;; process entries

(cl-defstruct (ebib-extras-operation
               (:constructor ebib-extras--make-operation))
  "An owned attachment operation.
ABSTRACT-STARTED is nil, `waiting-for-ocr', or t after an abstract request."
  id key db entry noninteractive-p abstract-started (pending 0) (status 'complete) errors)

(defvar ebib-extras--operations (make-hash-table :test #'equal)
  "Explicit bibliography operations indexed by their opaque IDs.")

(defun ebib-extras-make-operation (key db &optional noninteractive-p)
  "Capture entry KEY in DB for a bibliography operation.
NONINTERACTIVE-P prohibits prompts and ambiguous destructive decisions."
  (let* ((id (symbol-name (gensym "bib-operation-")))
         (operation (ebib-extras--make-operation
                     :id id :key key :db db :entry (ebib-db-get-entry key db)
                     :noninteractive-p noninteractive-p)))
    (puthash id operation ebib-extras--operations)
    operation))

(defun ebib-extras-operation-status-for-id (id)
  "Return compact current status for bibliography operation ID."
  (let ((operation (or (gethash id ebib-extras--operations)
                       (user-error "Unknown bibliography operation: %s" id))))
    (list :operation-id id :key (ebib-extras-operation-key operation)
          :bibfile (ebib-db-get-filename (ebib-extras-operation-db operation))
          :status (ebib-extras-operation-status operation)
          :pending (ebib-extras-operation-pending operation)
          :errors (reverse (ebib-extras-operation-errors operation)))))

(defun ebib-extras--operation-check (operation &optional owned-write)
  "Validate OPERATION target and conflicts before mutation.
OWNED-WRITE permits the known operation write awaiting its immediate save."
  (unless (memq (ebib-extras-operation-db operation) ebib--databases)
    (user-error "Bibliography target database was closed"))
  (unless (eq (ebib-extras-operation-entry operation)
              (ebib-db-get-entry (ebib-extras-operation-key operation)
                                 (ebib-extras-operation-db operation) 'noerror))
    (user-error "Bibliography target was renamed, deleted or replaced"))
  (when (ebib-extras-operation-noninteractive-p operation)
    (let* ((db (ebib-extras-operation-db operation))
           (file (ebib-db-get-filename db))
           (buffer (and file (find-buffer-visiting file))))
      (when (and (not owned-write) (ebib-db-modified-p db))
        (user-error "Bibliography database has unsaved edits"))
      (when (and buffer (buffer-modified-p buffer))
        (user-error "Bibliography buffer has unsaved edits"))
      (when (and file (file-exists-p file) (ebib-db-get-modtime db)
                 (not (equal (ebib-db-get-modtime db) (ebib--get-file-modtime file))))
        (user-error "Bibliography file changed externally; reconcile before saving")))))

(defun ebib-extras--operation-start (operation)
  "Register one pending task in OPERATION."
  (ebib-extras--operation-check operation)
  (cl-incf (ebib-extras-operation-pending operation))
  (unless (eq (ebib-extras-operation-status operation) 'blocked)
    (setf (ebib-extras-operation-status operation) 'pending)))

(defun ebib-extras--operation-finish (operation status &optional error)
  "Complete one OPERATION task with STATUS and optional ERROR.
A blocked operation remains blocked even if its other tasks finish."
  (cl-decf (ebib-extras-operation-pending operation))
  (when (memq status '(failed blocked external))
    (let ((error (or error "Bibliography operation needs review")))
      (setf (ebib-extras-operation-status operation) 'blocked)
      (push error (ebib-extras-operation-errors operation))
      (ebib-extras--operation-report operation error)))
  (when (and (zerop (ebib-extras-operation-pending operation))
             (not (eq (ebib-extras-operation-status operation) 'blocked)))
    (setf (ebib-extras-operation-status operation) 'complete)))

(defun ebib-extras--operation-report (operation error)
  "Show ERROR of an interactive OPERATION in the echo area.
A noninteractive operation is queried for its errors instead."
  (unless (ebib-extras-operation-noninteractive-p operation)
    (message "%s: %s" (ebib-extras-operation-key operation) error)))

(defun ebib-extras-operation-block (operation error)
  "Record ERROR as a blocked OPERATION without changing its task count."
  (setf (ebib-extras-operation-status operation) 'blocked)
  (push error (ebib-extras-operation-errors operation)))

(declare-function tlon-deepl-translate-abstract "tlon-deepl")
(defun ebib-extras-process-entry (&optional key db operation)
  "Process entry KEY in DB and return its final key.
KEY and DB default to the entry at point and current database.  Validate or
regenerate the key, set the language, attach files, and check crossrefs.
Stop if selection changes before another processing phase.  The entry's
other metadata is assumed correct.  OPERATION retains explicit target and policy."
  (interactive)
  (let* ((key (or key (ebib--get-key-at-point)))
         (db (or db ebib--cur-db))
         (entry (ebib-db-get-entry key db)))
    (ebib-extras--check-operation-entry key db operation)
    (when (and operation (ebib-extras-operation-noninteractive-p operation)
               (not (ebib-extras-key-is-valid-p key)))
      (user-error "Invalid bibliography key %s; correct the key before processing" key))
    (when (or (not (ebib-extras-key-is-valid-p key))
              (and (not (and operation (ebib-extras-operation-noninteractive-p operation)))
                   (y-or-n-p "Regenerate key? ")))
      (ebib-extras--check-operation-entry key db operation)
      (ebib-extras--check-processing-entry key db)
      (ebib-generate-autokey)
      (let ((new-key (ebib--get-key-at-point)))
        (unless (and (eq ebib--cur-db db)
                     (eq entry (ebib-db-get-entry new-key db 'noerror)))
          (user-error "Ebib selection changed while generating the entry key"))
        (setq key new-key)
        (when operation
          (setf (ebib-extras-operation-key operation) key
                (ebib-extras-operation-entry operation) entry)
          (ebib-extras--operation-check operation t)
          (ebib-extras--save-database db))))
    (ebib-extras--check-operation-entry key db operation)
    (ebib-extras-get-or-set-language key db operation)
    (ebib-extras--check-operation-entry key db operation)
    (ebib-extras-attach-files key db operation)
    (ebib-extras--check-operation-entry key db operation)
    (let ((ebib--cur-db db)) (ebib-extras-check-crossref key))
    (ebib-extras--check-operation-entry key db operation)
    key))

(defun ebib-extras--check-operation-entry (key db operation)
  "Check KEY and DB against OPERATION, or require the interactive selection."
  (if operation
      (progn
        (unless (and (equal key (ebib-extras-operation-key operation))
                     (eq db (ebib-extras-operation-db operation)))
          (user-error "Bibliography operation target does not match"))
        (ebib-extras--operation-check operation))
    (ebib-extras--check-processing-entry key db)))

(defun ebib-extras--check-processing-entry (key db)
  "Require that KEY in DB is still the selected entry before processing."
  (unless (and db (eq ebib--cur-db db)
               (equal key (ebib--get-key-at-point))
               (ebib-db-get-entry key db 'noerror))
    (user-error "Ebib selection changed; resume processing entry %s explicitly" key)))

(defun ebib-extras-set-abstract (&optional key db operation source-file)
  "Set an empty abstract for KEY in DB, retaining OPERATION's target.
Without OPERATION, preserve the existing interactive entry workflow.
SOURCE-FILE is the already verified attachment to summarize."
  (interactive)
  (let* ((db (or db ebib--cur-db))
         (key (or key (ebib--get-key-at-point)))
         (abstract (ebib-unbrace
                    (ebib-db-get-field-value "abstract" key db 'noerror))))
    (unless (or (and operation (ebib-extras-operation-abstract-started operation))
                (and (stringp abstract) (not (string-empty-p (string-trim abstract)))))
      (if operation
          (let* ((ebib--cur-db db)
                 (file (or source-file (ebib-extras-get-file-in-string
                        (ebib-extras-get-field "file" key) "pdf")))
                 (language (ebib-extras-get-or-set-language key db operation))
                 (finished nil))
            (setf (ebib-extras-operation-abstract-started operation) t)
            (ebib-extras--operation-start operation)
            (let ((callback
                   (lambda (status &optional error)
                     (unless finished
                       (setq finished t)
                       (let (cancelled)
                        (condition-case err
                           (progn
                             (when (eq status 'complete)
                               (ebib-extras--operation-check operation t)
                               (ebib-extras--save-database db)))
                          ((error quit)
                           (setq status 'failed error (error-message-string err)
                                 cancelled (and (eq (car err) 'quit) err))))
                        (ebib-extras--operation-finish operation status error)
                        (when cancelled (signal (car cancelled) (cdr cancelled))))))))
              (condition-case err
                  (tlon-get-abstract-with-or-without-ai
                   nil t (list :key key :db db
                               :entry (ebib-extras-operation-entry operation)
                               :file file :language language :callback callback))
                ((error quit)
                 (funcall callback 'failed (error-message-string err))
                 (when (eq (car err) 'quit) (signal (car err) (cdr err)))))))
        (unless (eq db ebib--cur-db)
          (user-error "Abstract target database is no longer selected"))
        (ebib-extras-open-key key)
        (tlon-get-abstract-with-or-without-ai nil t)))))

;;;;; attach downloads

(declare-function files-extras-newest-file "files-extras")
(declare-function bibtex-extras-get-key "bibex-extras")
(declare-function tlon-get-abstract-with-or-without-ai "tlon-ai")
;;;###autoload
(defun ebib-extras-attach-file (&optional file key postprocess db operation)
  "Attach FILE to BibTeX entry KEY and update the \"file\" field.
When called interactively POSTPROCESS is non-nil so that, if the
attached file is a PDF, metadata is written, OCR is attempted and
the PDF is opened.  Programmatic callers can control this
behaviour by the value of POSTPROCESS.

FILE can be:

  • a pathname string to attach
  • the symbol `most-recent' to attach the newest file in
    `paths-dir-downloads'
  • nil, in which case the user is prompted for the file.

KEY defaults to the entry at point.  The file is renamed to
KEY.EXT, moved to the appropriate library directory and the
\"file\" field is updated.  DB and OPERATION retain the original target
and noninteractive policy across callbacks."
  (interactive (list (if current-prefix-arg 'most-recent nil)
                     nil
                     t))
  (let* ((db (or db ebib--cur-db))
         (key (or key (ebib--get-key-at-point)))
         (operation (or operation (ebib-extras-make-operation key db)))
         (ebib--cur-db db)
         started)
    (condition-case err
        (progn
          (ebib-extras--operation-start operation)
          (setq started t)
          (ebib-extras-check-valid-key key)
          (when (ebib-extras-operation-noninteractive-p operation)
            (unless (stringp file)
              (user-error "An explicit attachment path is required"))
            (ebib-extras-get-or-set-language key db operation))
          (let* ((src (ebib-extras--af-resolve-file file key))
                 (_checked (ebib-extras--operation-check operation))
                 (dest (ebib-extras--af-install-file src key operation))
                 (ocr-required (and postprocess (equal (file-name-extension dest) "pdf")))
                 (owns-abstract (and ocr-required
                                     (not (ebib-extras-operation-abstract-started operation)))))
            (ebib-extras--operation-check operation)
            (when owns-abstract
              (setf (ebib-extras-operation-abstract-started operation) 'waiting-for-ocr))
            (ebib-extras--update-file-field-contents key dest db)
            (if ocr-required
                (ebib-extras--af-postprocess-pdf
                 key db operation
                 (lambda ()
                   (when owns-abstract
                     (setf (ebib-extras-operation-abstract-started operation) nil)
                     (ebib-extras-set-abstract key db operation dest))))
              (ebib-extras-set-abstract key db operation dest))
            (ebib-extras--operation-finish operation 'complete)
            dest))
      ((error quit)
       (if started
           (ebib-extras--operation-finish operation 'failed (error-message-string err))
         (setf (ebib-extras-operation-status operation) 'blocked)
         (push (error-message-string err) (ebib-extras-operation-errors operation)))
       (signal (car err) (cdr err))))))

;;;; helper functions for `ebib-extras-attach-file'

(defun ebib-extras--af-resolve-key (key)
  "Return a valid KEY, defaulting to the entry at point."
  (let ((resolved (or key (ebib--get-key-at-point))))
    (ebib-extras-check-valid-key resolved)
    resolved))

(defun ebib-extras--af-resolve-file (file key)
  "Return the absolute path of FILE to attach for KEY."
  (cond
   ((and file (stringp file)) file)
   ((and file (symbolp file)) (files-extras-newest-file paths-dir-downloads))
   (t (ebib-extras--af-prompt-for-file key))))

(defun ebib-extras--af-prompt-for-file (key)
  "Prompt the user for a file, defaulting to one named after KEY."
  (let* ((folders (list paths-dir-downloads
                        paths-dir-pdf-library
                        paths-dir-html-library
                        paths-dir-media-library))
         (initial (completing-read "Select folder: " folders nil t))
         (default (file-name-concat initial key)))
    (read-file-name "File to attach: " initial default)))

(defun ebib-extras--af-install-file (src key &optional operation)
  "Install SRC for KEY, honoring OPERATION's collision policy."
  (let* ((ext  (file-name-extension src))
         (dest-dir (ebib-extras--extension-directories ext))
         (dest (ebib-extras--rename-and-abbreviate-file dest-dir key ext)))
    (when (and operation (ebib-extras-operation-noninteractive-p operation)
               (file-regular-p dest)
               (not (file-equal-p src dest)))
      (user-error "Attachment destination already exists: %s" dest))
    (if (and (file-exists-p src) (file-exists-p dest) (file-equal-p src dest))
        dest
      (if (file-regular-p dest)
	(pcase ebib-extras-attach-existing-file-action
	  ('nil
	   (user-error "File %s exists; aborting" (file-name-nondirectory dest)))
	  ('overwrite
	   (rename-file src dest t)
	   dest)
	  (_
	   (when (y-or-n-p (format "File %s exists.  Overwrite? "
				   (file-name-nondirectory dest)))
             (rename-file src dest t))
	   dest))
      (rename-file src dest t)
      dest))))

(defvar pdf-view-mode-hook)
(defun ebib-extras--af-postprocess-pdf (key &optional db operation after-ocr)
  "Write metadata and OCR the PDF attached to KEY.
Capture the database, PDF and language before metadata processing can yield.
DB defaults to the selected Ebib database; OPERATION retains prompt policy.
Only manual operations open the PDF for display.  AFTER-OCR, when non-nil,
runs after successful OCR in the retained OPERATION."
  (when operation (ebib-extras--operation-check operation))
  (let* ((db (or db ebib--cur-db))
         (ebib--cur-db db)
         (files (seq-filter
                 (lambda (path) (equal (file-name-extension path) "pdf"))
                 (ebib--split-files (or (ebib-extras-get-field "file" key) ""))))
         (file (if (= (length files) 1)
                   (expand-file-name (car files))
                 (user-error "No unique PDF attached to %s" key)))
         (language (ebib-extras-get-or-set-language key db operation)))
    (ebib-extras-set-pdf-metadata key db)
    (when operation (ebib-extras--operation-check operation))
    (let ((process (files-extras-ocr-pdf nil file nil language)))
      (cond ((and operation (processp process))
             (ebib-extras--track-ocr-process process operation after-ocr))
            (after-ocr (error "OCR did not start a process"))))
    (unless (and operation (ebib-extras-operation-noninteractive-p operation))
      ;; A replacement PDF can have fewer pages than its saved view position.
      (let ((pdf-view-mode-hook (remq 'pdf-view-restore-mode-conditionally pdf-view-mode-hook)))
        (find-file file)))))

(defun ebib-extras--track-ocr-process (process operation &optional after-ocr)
  "Track PROCESS completion as one task in OPERATION.
Run AFTER-OCR on success before finishing the task, retaining pending work
started by that continuation."
  (ebib-extras--operation-start operation)
  (let ((original (process-sentinel process))
        (finished nil)
        sentinel-error)
    (let ((sentinel
           (lambda (proc event &optional already-observed)
             (unless finished
               (when (and original (not already-observed))
                 (condition-case err (funcall original proc event)
                   ((error quit) (setq sentinel-error err))))
               (when (memq (process-status proc) '(exit signal))
                 (setq finished t)
                 (ebib-extras--finish-ocr-operation
                  proc operation after-ocr sentinel-error))))))
      (set-process-sentinel process sentinel)
      (when (memq (process-status process) '(exit signal))
        (funcall sentinel process "finished" t)))))

(defun ebib-extras--finish-ocr-operation (process operation after-ocr sentinel-error)
  "Finish PROCESS's task in OPERATION and run AFTER-OCR only on success.
SENTINEL-ERROR is an earlier error from the original process sentinel."
  (let (failure)
    (condition-case err
        (progn
          (when sentinel-error (signal (car sentinel-error) (cdr sentinel-error)))
          (unless (and (eq (process-status process) 'exit)
                       (memq (process-exit-status process) '(0 6)))
            (error "OCR exited with status %s" (process-exit-status process)))
          (when after-ocr
            (ebib-extras--operation-check operation)
            (funcall after-ocr)))
      ((error quit) (setq failure err)))
    (ebib-extras--operation-finish
     operation (if failure 'failed 'complete) (and failure (error-message-string failure)))
    (when (eq (car-safe failure) 'quit) (signal (car failure) (cdr failure)))))

(defun ebib-extras-attach-most-recent-file ()
  "Attach the most recent download to the current entry and post-process it."
  (interactive)
  (ebib-extras-attach-file 'most-recent nil t))

;;;;; File attachment

(declare-function eww-extras-url-to-file "eww-extras")
(defun ebib-extras-url-to-file-attach (type &optional key db operation)
  "Generate a file of TYPE (e.g., \"pdf\", \"html\") from the URL of entry KEY.
The generated file is then attached to the entry.  If KEY is nil, uses the entry
at point.  Uses `eww-extras-url-to-file' for generation and
`ebib-extras-attach-file-to-entry' as a callback for attachment.
TYPE is a string.  KEY is an optional BibTeX key string."
  (let* ((db (or db ebib--cur-db))
         (target-key (or key (ebib--get-key-at-point)))
         (operation (or operation (ebib-extras-make-operation target-key db)))
         (ebib--cur-db db))
    (when-let ((url (ebib-extras-get-field "url" target-key)))
      (let* ((stage (make-temp-file
                    (expand-file-name (concat target-key "-attachment-") paths-dir-downloads)
                    nil (concat "." type)))
             (callback (ebib-extras--attachment-callback operation))
             (fail (lambda (error)
                     (ebib-extras--discard-attachment-stage stage)
                     (funcall callback 'failed nil error))))
        (condition-case err
            (eww-extras-url-to-file
             type url (lambda (file &optional status)
                        (if file
                            (funcall callback 'complete file)
                          (funcall fail (format "URL conversion failed: %s" status))))
             target-key fail stage)
          (error (funcall fail (error-message-string err))))))))

(defun ebib-extras--discard-attachment-stage (stage)
  "Delete the staging file STAGE that a failed download left empty."
  (when (and (file-regular-p stage)
             (zerop (file-attribute-size (file-attributes stage))))
    (delete-file stage)))

(defun ebib-extras-url-to-pdf-attach (&optional key db operation)
  "Generate a PDF from the URL of entry KEY and attach it.
If KEY is nil, uses the entry at point.  This is a wrapper around
`ebib-extras-url-to-file-attach' with TYPE \"pdf\".
KEY is an optional BibTeX key string, passed interactively as nil."
  (interactive (list nil))
  (ebib-extras-url-to-file-attach "pdf" key db operation))

(defun ebib-extras-url-to-html-attach (&optional key db operation)
  "Generate an HTML file from the URL of entry KEY and attach it.
If KEY is nil, uses the entry at point.  This is a wrapper around
`ebib-extras-url-to-file-attach' with TYPE \"html\".
KEY is an optional BibTeX key string, passed interactively as nil."
  (interactive (list nil))
  (ebib-extras-url-to-file-attach "html" key db operation))

(defvar eww-extras-download-subtitles) ; Should be declared if special
(defun ebib-extras-url-to-srt-attach (&optional key)
  "Download SRT subtitles for the URL of the entry with KEY.
If KEY is nil, use the entry at point.  Download to
`paths-dir-downloads' using a shell command formatted by
`eww-extras-download-subtitles'.  Attachment of the downloaded
SRT file must be done manually."
  (interactive (list nil))
  (let ((target-key (or key (ebib--get-key-at-point))))
    (when-let* ((url (ebib-extras-get-field "url" target-key))
		(default-directory paths-dir-downloads))
      (message "Downloading subtitles for entry %s (URL: %s).... Attach manually when ready." target-key url)
      ;; Assuming eww-extras-download-subtitles is a format string taking the URL
      (shell-command (format eww-extras-download-subtitles url)))))

(defun ebib-extras-book-attach (&optional key db operation)
  "Attempt to download and attach a PDF for the book-type entry with KEY.
KEY and DB default to the selected entry and database.  Manual calls prompt
for a search string pre-filled with the ISBN or title, then search and download
via `annas-archive-download'.  A noninteractive OPERATION is blocked: books
require a reviewed local PDF attached explicitly before processing."
  (interactive (list nil))
  (if (and operation (ebib-extras-operation-noninteractive-p operation))
      (ebib-extras-operation-block
       operation "Book attachment requires a reviewed local PDF")
    (let* ((db (or db ebib--cur-db))
           (ebib--cur-db db)
           (key (or key (ebib--get-key-at-point)))
           (default (or (ebib-extras-get-isbn key)
                        (ebib-extras-get-field "title" key)))
           (id (read-string "Search string: " default)))
      (ebib-extras--annas-archive-download id key db operation))))

(defun ebib-extras-doi-attach (&optional key db operation)
  "Download the DOI for KEY in DB, retaining OPERATION's policy."
  (interactive)
  (let* ((db (or db ebib--cur-db))
         (ebib--cur-db db)
         (key (or key (ebib--get-key-at-point)))
         (doi (ebib-extras-get-field "doi" key)))
    (when doi
      (ebib-extras--annas-archive-download
       (if (and operation (ebib-extras-operation-noninteractive-p operation))
           doi
         (read-string "Search string: " doi))
       key db operation))))

(defvar ebib-extras--annas-archive-pending-key nil
  "Legacy pending-key display; attachment ownership uses explicit operations.")

(defun ebib-extras--annas-archive-download (id key &optional db operation)
  "Download ID for KEY in DB with OPERATION's explicit callback and policy."
  (let* ((db (or db ebib--cur-db))
         (operation (or operation (ebib-extras-make-operation key db)))
         (callback (ebib-extras--attachment-callback operation)))
    (condition-case err
        (annas-archive-download
         id callback (ebib-extras-operation-noninteractive-p operation))
      (error (funcall callback 'failed nil (error-message-string err))))))

(defun ebib-extras--attachment-callback (operation)
  "Return a once-only attachment completion callback for OPERATION."
  (ebib-extras--operation-start operation)
  (let ((finished nil))
    (lambda (status &optional file error)
      (unless finished
        (setq finished t)
        (let (cancelled)
          (when (eq status 'complete)
            (condition-case err
              (progn
                (ebib-extras--operation-check operation)
                (unless (and (stringp file) (file-regular-p file))
                  (user-error "Download did not produce an attachment file"))
                (ebib-extras-attach-file
                 file (ebib-extras-operation-key operation) t
                 (ebib-extras-operation-db operation) operation))
              ((error quit)
               (setq status 'failed error (error-message-string err)
                     cancelled (and (eq (car err) 'quit) err)))))
          (ebib-extras--operation-finish operation status error)
          (when cancelled (signal (car cancelled) (cdr cancelled))))))))

(defun ebib-extras-attach-file-to-entry (&optional file key db operation)
  "Attach FILE to KEY in explicit DB, retaining OPERATION's policy."
  (ebib-extras-attach-file file key nil db operation))

(defun ebib-extras-attach-files (&optional key db operation)
  "Attach files appropriate for the entry with KEY (DWIM).
If KEY is nil, use the entry at point.  If a file is already
attached (i.e., the \"file\" field is non-empty), it attempts to
set the abstract.  Otherwise, it tries to attach files based on
available identifiers and entry type:
- DOI: Uses `ebib-extras-doi-attach'.
- ISBN or book-like type: Uses `ebib-extras-book-attach'.
- Video URL: Uses `ebib-extras-url-to-srt-attach' (for subtitles).
- Online or article type with URL: Uses `ebib-extras-url-to-pdf-attach' and
  `ebib-extras-url-to-html-attach'.
DB defaults to the selected database.  A noninteractive OPERATION requires
books and ISBN entries to have a reviewed local attachment before processing."
  (interactive (list nil))
  (let* ((db (or db ebib--cur-db))
         (ebib--cur-db db)
         (target-key (or key (ebib--get-key-at-point))))
    (cl-destructuring-bind (doi url isbn type file)
        (mapcar (lambda (field) (ebib-extras-get-field field target-key))
                '("doi" "url" "isbn" "=type=" "file"))
      (if file
          (ebib-extras-set-abstract target-key db operation)
        (cond ((and operation (ebib-extras-operation-noninteractive-p operation)
                    (or isbn (member type ebib-extras-book-like-entry-types)))
               (ebib-extras-book-attach target-key db operation))
              (doi (ebib-extras-doi-attach target-key db operation))
              ((or isbn (member type ebib-extras-book-like-entry-types))
               (ebib-extras-book-attach target-key db operation))
              ((and url (cl-some (lambda (regexp) (string-match regexp url))
                                 ebib-extras-video-websites))
               (if (and operation (ebib-extras-operation-noninteractive-p operation))
                   (user-error "Subtitle attachment requires a verified local file")
                 (ebib-extras-url-to-srt-attach target-key)))
              ((and url (member (downcase (or type "")) '("online" "article")))
               (ebib-extras-url-to-pdf-attach target-key db operation)
               (ebib-extras-url-to-html-attach target-key db operation)))))))

;;;;; ?

(autoload 'files-extras-ocr-pdf "files-extras")
(defvar tlon-languages-properties) ; Should be declared if special
(defun ebib-extras-ocr-pdf (&optional force)
  "Perform OCR on the PDF file associated with the current Ebib entry.
This function calls `files-extras-ocr-pdf'.  If FORCE is non-nil (e.g., when
called with a prefix argument), OCR is forced even if text is already present."
  (interactive "P")
  (files-extras-ocr-pdf force))

(declare-function tlon-lookup "tlon-core")
(declare-function tlon-lookup-all "tlon-core")
(declare-function bibtex-set-field "bibtex-extras")
(defun ebib-extras-get-or-set-language (&optional key db operation)
  "Return or set the language of entry KEY in DB.
KEY and DB default to the selected Ebib entry and database.  Explicit
arguments select Ebib regardless of the current buffer.  With neither
argument in `bibtex-mode', use the entry at point instead.  Check the Ebib
entry again after prompting, before writing its language.  OPERATION supplies
the noninteractive policy; missing language then requires explicit review."
  (unless (or key db (derived-mode-p 'ebib-entry-mode 'bibtex-mode))
    (user-error "Select an Ebib or BibTeX entry to set its language"))
  (let* ((ebib-mode (or key db (derived-mode-p 'ebib-entry-mode)))
         (key (and ebib-mode (or key (ebib--get-key-at-point))))
         (db (and ebib-mode (or db ebib--cur-db)))
         (lang (if ebib-mode
                   (let ((ebib--cur-db db)) (ebib-extras-get-field "langid" key))
                 (bibtex-extras-get-field "langid")))
         (valid-lang (tlon-lookup tlon-languages-properties :standard :name lang)))
    (or valid-lang
        (when (and operation (ebib-extras-operation-noninteractive-p operation))
          (user-error "Entry %s needs a verified language before processing" key))
        (let ((language (completing-read
                         "Select language: "
                         (tlon-lookup-all tlon-languages-properties :standard)
                         nil t "english")))
          (if ebib-mode
              (progn
                (ebib-extras--check-processing-entry key db)
                (ebib-extras-set-field "langid" language))
            (bibtex-set-field "langid" language))
          language))))

(defconst ebib-extras-library-genesis
  '("Library Genesis"
    "https://libgen.li/index.php?req=%s" "&columns%5B%5D=t&columns%5B%5D=a&columns%5B%5D=s&columns%5B%5D=y&columns%5B%5D=p&columns%5B%5D=i&objects%5B%5D=f&objects%5B%5D=e&objects%5B%5D=s&objects%5B%5D=a&objects%5B%5D=p&objects%5B%5D=w&topics%5B%5D=l&res=25&filesuns=all"))

(defconst ebib-extras-amazon
  '("Amazon"
    "https://smile.amazon.com/s?k="
    "&i=stripbooks"))

(defconst ebib-extras-internet-archive
  '("Internet Archive"
    "https://archive.org/search.php?query="
    ""))

(defconst ebib-extras-university-of-toronto
  '("University of Toronto"
    "https://librarysearch.library.utoronto.ca/discovery/search?query=any,contains,"
    "&tab=Everything&search_scope=UTL_AND_CI&vid=01UTORONTO_INST:UTORONTO&offset=0"))

(defconst ebib-extras-university-of-california-berkeley
  '("University of California, Berkeley"
    "https://search.library.berkeley.edu/discovery/search?query=any,contains,"
    "&tab=Default_UCLibrarySearch&search_scope=DN_and_CI&vid=01UCS_BER:UCB&offset=0"))

(defconst ebib-extras-hathitrust
  '("HathiTrust"
    "https://babel.hathitrust.org/cgi/ls?q1="
    "&field1=ocr;a=srchls;lmt=ft;sz=100"))

(defconst ebib-extras-connected-papers
  '("Connected Papers"
    "https://www.connectedpapers.com/search?q="
    ""))

(defconst ebib-extras-google-scholar
  '("Google Scholar"
    "https://scholar.google.com/scholar?q="
    ""))

(defconst ebib-extras-goodreads
  '("Goodreads"
    "https://www.goodreads.com/search?q="
    ""))

(defconst ebib-extras-audible
  '("Audible"
    "https://www.audible.com/search?keywords="
    ""))

(defconst ebib-extras-audiobookbay
  '("Audiobook Bay"
    "https://theaudiobookbay.se/?s="
    "&tt=1"))

(defconst ebib-extras-imdb
  '("IMDB"
    "https://www.imdb.com/find/?q="
    ""))

(defconst ebib-extras-letterboxd
  '("Letterboxd"
    "https://letterboxd.com/search/films/"
    ""))

(defconst ebib-extras-metacritic
  '("Metacritic"
    "https://www.metacritic.com/search/all/"
    "/results"))

(defconst ebib-extras-search-book-functions
  '(ebib-extras-search-goodreads
    ebib-extras-search-hathitrust
    ebib-extras-search-university-of-california-berkeley
    ebib-extras-search-internet-archive
    ebib-extras-search-library-genesis
    ebib-extras-search-amazon)
  "List of functions that search for books.")

(defconst ebib-extras-download-book-functions
  '(ebib-extras-search-goodreads
    ebib-extras-search-hathitrust
    ebib-extras-search-university-of-california-berkeley
    ebib-extras-search-internet-archive
    ebib-extras-search-library-genesis
    ;; ebib-extras-search-amazon
    ebib-extras-search-audible
    ebib-extras-search-audiobookbay
    )
  "List of functions that download books.")

(defconst ebib-extras-search-article-functions
  '(ebib-extras-search-connected-papers
    ebib-extras-search-google-scholar)
  "List of functions that search for articles.")

(defconst ebib-extras-download-article-functions
  '(ebib-extras-search-connected-papers
    ebib-extras-search-google-scholar)
  "List of functions that download articles.")

(defconst ebib-extras-search-film-functions
  '(ebib-extras-search-imdb
    ebib-extras-search-letterboxd
    ebib-extras-search-metacritic)
  "List of functions that search for films.")

(defconst ebib-extras-download-film-functions
  ebib-extras-search-film-functions
  "List of functions that search for films.")

(defconst ebib-extras-search-engines '()
  "List of search engine symbols.
Used by the `ebib-extras-generate-search-commands' macro.")

(dolist (engine (delete-dups (append ebib-extras-search-book-functions
				     ebib-extras-search-article-functions
				     ebib-extras-search-film-functions
				     ebib-extras-download-book-functions)))
  (let* ((engine-name (symbol-name engine))
	 (engine-symbol (intern (replace-regexp-in-string "ebib-extras-search-" "" engine-name))))

    (add-to-list 'ebib-extras-search-engines engine-symbol)))

;;;;; Search functions

(defun ebib-extras-generate-search-commands ()
  "Generate search commands for search engines in `ebib-extras-search-engines'."
  (mapc
   (lambda (engine)
     (let* ((name (capitalize (replace-regexp-in-string "-" " " (symbol-name engine))))
	    (function-name (intern (concat "ebib-extras-search-" (symbol-name engine))))
	    (docstring (format "Run a search on %s." name))
	    (query-prompt `(,(format "sSearch %s: " name)))
	    (search-engine (intern (concat "ebib-extras-" (symbol-name engine)))))
       (fset function-name
	     `(lambda (&optional query)
		,docstring
		(interactive ,query-prompt)
		(ebib-extras-search ,search-engine query)))))
   ebib-extras-search-engines))

(ebib-extras-generate-search-commands)

(defun ebib-extras-search (search-engine query)
  "Search for QUERY with SEARCH-ENGINE."
  (let* ((prefix (nth 1 search-engine))
	 (suffix (nth 2 search-engine))
	 (query (url-hexify-string query)))
    (browse-url (concat prefix query suffix))))

(defvar zotra-backend)
(defun ebib-extras--search-multi (query functions)
  "Search for QUERY with each function in FUNCTIONS."
  (let (zotra-backend)
    (dolist (fun functions)
      ;; (when (string-match "-download-" (symbol-name fun))
      ;; (setq zotra-backend 'citoid))
      (funcall fun query))))

(defun ebib-extras-search-dwim ()
  "Run a search on the current entry based on the field at point.
If field at point is `title', run a search with its value, else
use identifier.

The list of websites for the search query is defined by the
variable `ebib-extras-search-book'."
  (interactive)
  (ebib-extras--search-or-download 'search))

(defun ebib-extras-get-supertype ()
  "Return the supertype of the current entry."
  (let* ((type (ebib-extras-get-field "=type="))
	 (supertype (cond
		     ((member type ebib-extras-book-like-entry-types)
		      "book")
		     ((member type ebib-extras-article-like-entry-types)
		      "article")
		     ((member type ebib-extras-film-like-entry-types)
		      "film"))))
    supertype))

(defun ebib-extras-get-query-field ()
  "Return the field based on whose value the search query will be run."
  (let ((query (if (string= (ebib--current-field) "title")
		   "title"
		 "identifier")))
    query))

(defun ebib-extras--search-or-download (action)
  "Perform ACTION on the current entry based on the field at point.
If point is on field `title', perform ACTION based on its value.
Else perform ACTION based on the value of its identifier (`doi'
or `isbn').

Action can be `search' or `download'."
  (let* ((supertype (ebib-extras-get-supertype))
	 (query (ebib-extras-get-query-field))
	 (fun (intern (format "ebib-extras-%s-%s-by-%s" action supertype query))))
    (funcall fun)))

(defun ebib-extras-search-book (query)
  "Search for QUERY with the relevant book search functions.
The list of book search functions is specified by
`ebib-extras-search-book-functions'."
  (ebib-extras--search-multi query ebib-extras-search-book-functions))

;; getting the value of the book title field is slightly more involved
;; because two different fields may contain this value. so we create a
;; special function
(defun ebib-extras--get-title-at-point ()
  "Get the title of the entry at point."
  (let ((title (catch 'found
		 (dolist (field '("title" "booktitle"))
		   (when-let* ((title
			       (ebib-extras-get-field field)))
		     (throw 'found title))))))
    title))

(defun ebib-extras-search-book-by-title ()
  "Search for the book's title with the relevant book search functions.
The list of book search functions is specified by
`ebib-extras-search-book-functions'."
  (interactive)
  (ebib--execute-when
    (entries
     (if-let* ((title (ebib-extras--get-title-at-point)))
	 (ebib-extras-search-book title)
       (user-error "Title field is empty")))
    (default
     (beep))))

(defun ebib-extras-search-article (query)
  "Search for QUERY with the relevant article search functions.
The list of article search functions is specified by
`ebib-extras-search-article-functions'."
  (ebib-extras--search-multi query ebib-extras-search-article-functions))

(defun ebib-extras-search-article-by-title ()
  "Search for the article's title with the relevant article search functions.
The list of article search functions is specified by
`ebib-extras-search-article-functions'."
  (interactive)
  (ebib--execute-when
    (entries
     (if-let* ((title (ebib-extras-get-field "title")))
	 (ebib-extras-search-article title)
       (user-error "Title field is empty")))
    (default
     (beep))))

(defun ebib-extras-search-film (query)
  "Search for QUERY with the relevant film search functions.
The list of film search functions is specified by
`ebib-extras-search-film-functions'."
  (ebib-extras--search-multi query ebib-extras-search-film-functions))

(defun ebib-extras-search-film-by-title ()
  "Search for the film's title with the relevant film search functions.
The list of film search functions is specified by
`ebib-extras-search-film-functions'."
  (interactive)
  (ebib--execute-when
    (entries
     (if-let* ((title (ebib-extras-get-field "title")))
	 (ebib-extras-search-film title)
       (user-error "Title field is empty")))
    (default
     (beep))))

(defun ebib-extras-search-by-identifier ()
  "Search for a book or article by the ISBN, DOI, or arXiv ID at point."
  (interactive)
  (let ((id (or (ebib-extras-get-isbn)
		(ebib-extras-get-field "doi")
		(ebib-extras-get-arxiv-id)
		(read-string "Enter ISBN, DOI, or arXiv ID: "))))
    (cond ((ebib-extras-isbn-p id)
	   (ebib-extras-search-book id))
	  ((annas-archive--doi-p id)
	   (ebib-extras-search-article id))
	  ((ebib-extras-arxiv-id-p id)
	   (ebib-extras-search-article id))
	  (t
	   (user-error "Identifier does not appear to be an ISBN, DOI, or arXiv ID")))))

(defun ebib-extras-get-arxiv-id ()
  "Return the arXiv identifier for the current entry, if present."
  (or (ebib-extras-get-arxiv-id-from-eprint)
      (ebib-extras-get-arxiv-id-from-url)))

(defun ebib-extras-get-arxiv-id-from-eprint ()
  "Return the arXiv identifier from the eprint fields, if present."
  (when-let* ((eprint (ebib-extras-get-field "eprint"))
	      (type (or (ebib-extras-get-field "eprinttype")
			(ebib-extras-get-field "archiveprefix"))))
    (when (string-match-p "\\`arxiv\\'" (downcase type))
      eprint)))

(defun ebib-extras-get-arxiv-id-from-url ()
  "Return the arXiv identifier from the URL field, if present."
  (when-let* ((url (ebib-extras-get-field "url"))
	      ((string-match
		"arxiv\\.org/\\(?:abs\\|pdf\\)/\\([^?#]+?\\)\\(?:\\.pdf\\)?\\(?:[?#].*\\)?\\'"
		url)))
    (match-string 1 url)))

(defun ebib-extras-arxiv-id-p (id)
  "Return non-nil if ID looks like an arXiv identifier."
  (string-match-p
   "\\`\\(?:arXiv:\\)?\\(?:[0-9]\\{4\\}\\.[0-9]\\{4,5\\}\\(?:v[0-9]+\\)?\\|[a-z-]+\\(?:\\.[A-Z][A-Z]\\)?/[0-9]\\{7\\}\\(?:v[0-9]+\\)?\\)\\'"
   id))

(defalias 'ebib-extras-search-book-by-identifier 'ebib-extras-search-by-identifier)
(defalias 'ebib-extras-search-article-by-identifier 'ebib-extras-search-by-identifier)
;; no film identifier; we just search for it
(defalias 'ebib-extras-search-film-by-identifier 'ebib-extras-search-film-by-title)

(defun ebib-extras-download-book (query)
  "Search for QUERY with the relevant book download functions.
The list of book download functions is specified by
`ebib-extras-download-book-functions'."
  (ebib-extras--search-multi query ebib-extras-download-book-functions))

(defun ebib-extras-download-book-by-title ()
  "Search for the book's title with the relevant book download functions.
The list of book download functions is specified by
`ebib-extras-download-book-functions'."
  (interactive)
  (ebib--execute-when
    (entries
     (if-let* ((title (ebib-extras--get-title-at-point)))
	 (ebib-extras-download-book title)
       (user-error "Title field is empty")))
    (default
     (beep))))

(defun ebib-extras-download-article (query)
  "Search for QUERY with the relevant article download functions.
The list of article download functions is specified by
`ebib-extras-download-article-functions'."
  (ebib-extras--search-multi query ebib-extras-download-article-functions))

(defun ebib-extras-download-article-by-title ()
  "Search for the article's title with the relevant article download functions.
The list of article download functions is specified by
`ebib-extras-download-article-functions'."
  (interactive)
  (ebib--execute-when
    (entries
     (if-let* ((title (ebib-extras-get-field "title")))
	 (ebib-extras-download-article title)
       (user-error "Title field is empty")))
    (default
     (beep))))

;; all we want is to search for a film, and there is no film
;; identifier, so we map all functions to
;; `ebib-extras-search-film-by-title'
(defalias 'ebib-extras-download-film-by-title 'ebib-extras-search-film-by-title)
(defalias 'ebib-extras-download-film-by-identifier 'ebib-extras-search-film-by-title)

(declare-function bibtex-extras-get-entry-as-string "bibtex-extras")
(defun ebib-extras-get-or-open-entry (&optional interactive-p)
  "Get or open the BibTeX entry at point.
If INTERACTIVE-P is non-nil, open the entry.  Otherwise, return it as a string."
  (interactive "p")
  (when-let* ((file (ebib-db-get-filename ebib--cur-db))
	      (key (ebib--get-key-at-point))
	      (fun (if interactive-p #'find-file #'find-file-noselect)))
    (with-current-buffer (funcall fun file)
      (widen)
      (bibtex-search-entry key)
      (unless interactive-p (bibtex-extras-get-entry-as-string)))))

;;;###autoload
(defun ebib-extras-get-file-of-key (key)
  "Return the bibliographic file in which the entry with KEY is found."
  (unless ebib--databases
    (user-error "Please launch Ebib first"))
  (let ((result (catch 'found
		  ;; taken from `ebib--find-and-set-key'
		  (mapc (lambda (file)
			  (let ((db (ebib--get-db-from-filename file)))
			    (if (and db (member key (ebib-db-list-keys db)))
				(throw 'found db))))
			paths-files-bibliography-all)
		  nil)))
    (alist-get 'filename result)))

;;;###autoload
(defun ebib-extras-open-key (key)
  "Open the entry for KEY in Ebib."
  (when-let* ((file (ebib-extras-get-file-of-key key)))
    (ebib file key)
    (sleep-for 0.01)
    (ebib-edit-entry)))

(autoload 'simple-extras-get-next-element "simple-extras")
;;;###autoload
(defun ebib-extras-sort (&optional state)
  "Sort Ebib index buffer by STATE.
If STATE is nil, toggle between the relevant states."
  (interactive)
  (ebib--execute-when
    (entries
     (let* ((order 'ascend)
	    (state (or state ebib-extras-sort-state))
	    (next (simple-extras-get-next-element state ebib-extras-sort-states)))
       (when (string= state "Timestamp")
	 (setq order 'descend))
       (ebib--index-sort (symbol-name state) order)
       (goto-char (point-min))
       (message (format "Sorting by %s" state))
       (setq ebib-extras-sort-state next)))
    (default
     (beep))))

(defun ebib-extras-end-of-index-buffer ()
  "Move to the end of the index buffer."
  (interactive)
  (when (derived-mode-p 'ebib-index-mode)
    (goto-char (point-max))
    (forward-line -1)))

(declare-function zotra-extras-set-bibfile "zotra-extras")
(defun ebib-extras-duplicate-entry ()
  "Duplicate the current entry."
  (interactive)
  (ebib--execute-when
    (entries
     (let* ((key (ebib--get-key-at-point))
	    (new-key (if ebib-uniquify-keys
			 (ebib-db-uniquify-key (ebib--get-key-at-point) ebib--cur-db)
		       key))
	    (file (progn
		    (zotra-extras-set-bibfile)))
	    entry)
       (with-temp-buffer
	 (ebib--format-entry key ebib--cur-db)
	 (goto-char (point-min))
	 (while (re-search-forward (concat "\\(^@[[:alpha:]]*?{\\)" (regexp-quote key) ",") nil t)
	   (replace-match (concat "\\1" new-key ",")))
	 (setq entry (buffer-substring-no-properties (point-min) (point-max))))
       (with-current-buffer (find-file-noselect file)
	 (widen)
	 (goto-char (point-max))
	 (insert entry)
	 (bibtex-set-field "timestamp" (format-time-string ebib-timestamp-format nil "GMT"))
	 (save-buffer)
	 (ebib-extras-reload-database-no-confirm ebib--cur-db)
	 (ebib file new-key)
	 (ebib--index-sort "Timestamp" 'descend)
	 (goto-char (point-min))
	 (ebib-extras-open-key new-key))))
    (default
     (beep))))

(declare-function citar-open-notes "citar")
(defun ebib-extras-citar-open-notes ()
  "Open note for the entry at point using `citar-open-notes'.
This command replaces the native `ebib-popup-note'.  The
replacement ensures that, when a note doesn't already exist, it
is created following the same schema as notes created with
`citar'."
  (interactive)
  (ebib--execute-when
    (entries
     (when-let* ((citekey (ebib-db-set-current-entry-key (ebib--get-key-at-point) ebib--cur-db)))
       (citar-open-notes (list citekey))))
    (default
     (beep))))

;;;;; Saving and reloading databases

;; `ebib-extras-auto-save-databases' saves a database to its file when it
;; detects that the db has been modified. `ebib-extras-auto-reload-databases'
;; reloads a database from its file detects that the file has been modified.

;;;;;; saving databases

(defun ebib-extras-auto-save-databases ()
  "Check if any Ebib database has been modified and save it to its file if so."
  (dolist (db ebib--databases)
    (when (ebib-db-modified-p db)
      (ebib-extras--save-database db)))
  (run-with-timer 1 nil #'ebib-extras-auto-save-databases))

(defun ebib-extras--save-database (db)
  "Save DB and refresh its saved timestamp, preserving conflict checks.
Without a live Ebib index buffer, save headlessly: Ebib's own save redisplays
the index mode line when DB is current, which fails before Ebib's buffers
exist."
  (if (buffer-live-p (ebib--buffer 'index))
      (let ((ebib--cur-db db))
        (ebib-save-current-database nil))
    (ebib-extras--save-database-headless db)))

(defun ebib-extras--save-database-headless (db)
  "Save DB when Ebib's buffers do not exist and refresh its saved timestamp.
A temporary buffer stands in for the index buffer so that Ebib's mode-line
refresh has somewhere harmless to run; every other save step, including the
on-disk conflict check, runs unchanged."
  (with-temp-buffer
    (let ((ebib--cur-db db)
          (ebib--buffer-alist (cons (cons 'index (current-buffer)) ebib--buffer-alist)))
      (ebib-save-current-database nil))))

(ebib-extras-auto-save-databases)

;;;;;; reloading databases

(defvar ebib-extras-file-notify-descriptors nil
  "List of file-notify descriptors for auto-reloading databases.
Elements in this list are used to remove file-notify watches.")

(autoload 'file-notify-add-watch "filenotify")
;;;###autoload
(defun ebib-extras-auto-reload-database (nth)
  "Monitor the NTH db file for modifications and reload its Ebib db when so."
  (let* ((db (nth nth ebib--databases))
	 (db-file (ebib-db-get-filename db)))
    (add-to-list 'ebib-extras-file-notify-descriptors
		 (file-notify-add-watch
		  db-file
		  '(change)
		  (lambda (event)
		    (ebib-extras--auto-reload-callback event nth db db-file))))))

(defun ebib-extras--auto-reload-callback (_event _nth db db-file)
  "Reload DB after an external change to its watched DB-FILE.
Ignore notifications for Ebib's own saves and preserve unsaved database or
file-buffer edits.  Successful reloads have a 10-second cooldown.  _EVENT
is the file notification event; _NTH is the database index."
  (let ((now (current-time))
        (last-reload (gethash db-file ebib-extras-last-reload-times))
        (disk-modtime (ebib--get-file-modtime db-file))
        (file-buffer (find-buffer-visiting db-file)))
    (when (and (memq db ebib--databases)
               (equal (ebib-db-get-filename db) db-file)
               (buffer-live-p (ebib-db-get-buffer db))
               disk-modtime
               (not (equal (ebib-db-get-modtime db) disk-modtime))
               (not (ebib-db-modified-p db))
               (not (and file-buffer (buffer-modified-p file-buffer)))
               (or (not last-reload)
                   (> (time-to-seconds (time-subtract now last-reload)) 10)))
      (when file-buffer
        (with-current-buffer file-buffer
          (unless (verify-visited-file-modtime file-buffer)
            (revert-buffer :ignore-auto :noconfirm :preserve-modes))))
      (let ((ebib--cur-db db))
        (ebib-extras-reload-database-no-confirm db))
      (when (equal (ebib-db-get-modtime db) disk-modtime)
        (puthash db-file now ebib-extras-last-reload-times)))))

(declare-function file-notify-rm-watch "filenotify")
(defun ebib-extras-remove-file-notify-watchers ()
  "Remove all file-notify watchers for Ebib databases."
  (when ebib-extras-file-notify-descriptors
    (dolist (descriptor ebib-extras-file-notify-descriptors)
      (file-notify-rm-watch descriptor))
    (setq ebib-extras-file-notify-descriptors nil)))

;;;###autoload
(defun ebib-extras-auto-reload-databases ()
  "Monitor each db file for modifications and reload its Ebib db when so."
  (ebib-extras-remove-file-notify-watchers)
  (dotimes (n (length ebib--databases))
    (ebib-extras-auto-reload-database n)))

;;;;; <new section>

(defvar tlon-file-fluid nil)
(defvar tlon-file-stable nil)
(defvar tlon-file-db nil)
(defconst ebib-extras-db-numbers
  `((,paths-file-personal-bibliography-new . 1)
    (,paths-file-personal-bibliography-old . 2)
    (,paths-file-personal-bibliography-migration . 3)
    (,tlon-file-fluid . 4)
    (,tlon-file-stable . 5)
    (,tlon-file-db . 6))
  "Association list of database files and their numbers.")

;;;###autoload
(defun ebib-extras-get-db-number (file)
  "Get database number for FILE."
  (cdr (assoc file ebib-extras-db-numbers)))

(declare-function ebib-extras-search-goodreads "ebib-extras")
(declare-function ebib-extras-search-imdb "ebib-extras")
(declare-function ebib-extras-search-letterboxd "ebib-extras")
(defvar bib-letterboxd-url)
(defun ebib-extras-set-rating ()
  "Set rating of current entry.
If applicable, open external website to set rating there as well."
  (interactive)
  (let ((rating (ebib-extras-choose-rating))
	(supertype (ebib-extras-get-supertype))
	(title (ebib-extras-get-field "title"))
	(db ebib--cur-db))
    (when rating
      (ebib-set-field-value "rating" rating (ebib--get-key-at-point)
			    ebib--cur-db 'overwrite))
    (ebib-extras-update-entry-buffer db)
    (pcase supertype
      ("book" (ebib-extras-search-goodreads title))
      ("film"
       ;; IMDb – open stored URL when available, otherwise search
       (let ((url (ebib-extras-get-field "url")))
         (if (and url (string-match "imdb\\.com" url))
             (browse-url url)
           (ebib-extras-search-imdb title)))
       ;; Letterboxd – open stored slug or fetch it, store, then open
       (let ((lbx-slug (ebib-extras-get-field "letterboxd")))
         (if (and lbx-slug (not (string-empty-p lbx-slug)))
             (browse-url (format bib-letterboxd-url lbx-slug))
           (ebib-extras-search-letterboxd title)))))))

(defun ebib-extras-update-entry-buffer (db)
  "Update the entry buffer with the current entry in DB."
  (save-excursion
    (ebib--update-entry-buffer)
    (set-buffer-modified-p nil)
    (ebib--set-modified t db t nil)))

(defun ebib-extras-choose-rating ()
  "Prompt for a rating from 1 to 10 and return it, or nil if skipped.
The user can press RET with no input to leave the rating unchanged."
  (let ((prompt "Rating (1–10, RET to skip): "))
    (catch 'done
      (while t
        (let ((ch (read-char prompt)))
          (cond
           ;; digits 1–9 or 0 (=10)
           ((member ch '(?1 ?2 ?3 ?4 ?5 ?6 ?7 ?8 ?9 ?0))
            (let ((rating (if (= ch ?0) "10" (char-to-string ch))))
              (throw 'done rating)))
           ;; RET / newline – skip
           ((member ch '(?\r ?\n))
            (throw 'done nil))
           ;; anything else – warn and reprompt
           (t (message "Invalid rating. Press 1–10 or RET to skip."))))))))

(defun ebib-extras-no-translation-found ()
  "Log a note indicating that no translation for this work was found."
  (interactive)
  (let ((key (ebib--get-key-at-point))
	(db ebib--cur-db))
    (when (ebib-extras-get-field "note")
      (user-error "Note field is not empty"))
    (ebib-set-field-value "note"
			  (format "No translation found on %s." (format-time-string "%Y-%m-%d"))
			  key db)
    (ebib-extras-update-entry-buffer db)))

;;;###autoload
(defun ebib-extras-get-field (field &optional key)
  "Get the value of FIELD for the entry with KEY, or entry at point if KEY is nil.
Convenience function that calls `ebib-get-field-value' with
sensible defaults and remove line breaks and empty spaces."
  (let ((target-key (or key (ebib--get-key-at-point))))
    (when-let* ((value (ebib-get-field-value field target-key ebib--cur-db t t t)))
      (replace-regexp-in-string "[\n\t ]+" " " value))))

(defun ebib-extras-get-id-or-url ()
  "Get the ID or URL of the entry at point."
  (let ((get-field (pcase major-mode
		     ('ebib-entry-mode #'ebib-extras-get-field)
		     ('bibtex-mode #'bibtex-extras-get-field))))
    (when-let* ((id-or-url (catch 'found
			    (dolist (field '("doi" "isbn" "url"))
			      (when-let* ((value (funcall get-field field)))
				(throw 'found value))))))
      id-or-url)))

(declare-function bib-search-isbn "bib")
(declare-function bib-search-crossref "bib")
(declare-function bib-search-imdb "bib")
(declare-function bib-translate-title-to-english "bib")
(defun ebib-extras-fetch-id-or-url ()
  "Fetch the ID or URL of the entry at point.
Fetching is done using `bib'."
  (let* ((get-field (pcase major-mode
		      ('ebib-entry-mode #'ebib-extras-get-field)
		      ('bibtex-mode #'bibtex-extras-get-field)))
	 (title (funcall get-field "title"))
	 (author (funcall get-field "author")))
    (pcase (ebib-extras-get-supertype)
      ("book" (bib-search-isbn (format "%s %s" title author)))
      ("article" (bib-search-crossref title author))
      ("film" (bib-search-imdb
	       (bib-translate-title-to-english title)))
      (_ (funcall get-field "url")))))

(defun ebib-extras-browse-url-or-doi ()
  "Browse the entry’s URL and, if available, also open its Letterboxd page.
The `url' field is always opened when present.  When a
`letterboxd' slug exists, its full URL (built with
`bib-letterboxd-url') is opened in *addition* to the generic URL.
If no `url' exists, fall back to the `doi' field."
  (interactive)
  (let* ((lbx-slug (ebib-extras-get-field "letterboxd"))
         (url      (ebib-extras-get-field "url"))
         (doi      (ebib-extras-get-field "doi")))
    ;; Open Letterboxd first, if we have a slug
    (when (and lbx-slug (not (string-empty-p lbx-slug)))
      (require 'bib nil t)
      (browse-url (format bib-letterboxd-url lbx-slug)))
    ;; Always try to open the URL; fall back to DOI when missing
    (cond
     (url (ebib-browse-url))
     (doi (ebib-browse-doi))
     (t  (user-error "No URL, DOI, or Letterboxd slug found")))))

(defun ebib-extras-set-id (&optional id)
  "Add an ID to the current entry, if missing."
  (interactive)
  (let ((key (ebib--get-key-at-point))
	(db ebib--cur-db)
	(field (pcase (ebib-extras-get-supertype)
		 ("book" "isbn")
		 ("article" "doi")
		 ("film" "url")))
	(id (or id (ebib-extras-fetch-id-or-url))))
    (when (ebib-extras-get-field field)
      (user-error "ID field is not empty"))
    (ebib-set-field-value field id key db)
    (ebib-extras-update-entry-buffer db)))

(defun ebib-extras-move-entry (direction)
  "Move to the previous or next entry in the current database.
DIRECTION can be `prev' or `next'."
  (let ((fun (pcase direction
	       ('prev #'ebib-prev-entry)
	       ('next #'ebib-next-entry))))
    (pcase major-mode
      ('ebib-index-mode (funcall fun))
      ('ebib-entry-mode
       (ebib-extras-open-or-switch)
       (funcall fun)
       (ebib-edit-entry)
       ;; hack: we do this twice to ensure the index buffer is updated
       (ebib-extras-open-or-switch)
       (ebib-edit-entry)))))

(defun ebib-extras-next-entry ()
  "Move to the next entry in the current database."
  (interactive)
  (ebib-extras-move-entry 'next))

(defun ebib-extras-prev-entry ()
  "Move to the next entry in the current database."
  (interactive)
  (ebib-extras-move-entry 'prev))

(defun ebib-extras-set-field (field value)
  "Set the value of FIELD to VALUE for the entry at point."
  (let* ((key (ebib--get-key-at-point))
	 (init-contents (ebib-get-field-value field key ebib--cur-db 'noerror)))
    (ebib-set-field-value field value (ebib--get-key-at-point) ebib--cur-db 'overwrite (ebib-unbraced-p init-contents))
    (ebib-extras-update-entry-buffer ebib--cur-db)))

(declare-function ebib-extras-fetch-field-value "ebib-extras")
(defun ebib-extras-fetch-keywords ()
  "Fetch keywords for the entry at point and put them in the associated org file."
  (interactive)
  (ebib-extras-fetch-field-value "keywords"))

;;;;; Staged PDF queue

;; The scheduled batch (stafforini.com scripts/download-missing-pdfs-batch.py)
;; acquires and reviews book PDFs without Emacs and leaves each one `staged'.
;; This drain pulls that work: it claims a staged attempt with an exclusive
;; claim file, rechecks the entry, attaches the reviewed copy through the
;; noninteractive Ebib operation, verifies the result and records `attached'
;; or `attach-error'.  Ledger changes go through
;; `ebib-extras-pdf-queue-lock-program', which shares the batch's lock.

(defvar ebib-extras--pdf-queue-current nil
  "Plist describing the attempt being attached, or nil.
Keys: :key, :attempt, :db, :operation, :dest, :staged-sha256, :deadline.")

(defvar ebib-extras--pdf-queue-tried nil
  "Keys the current drain pass has already tried.")

(defvar ebib-extras--pdf-queue-idle-timer nil
  "Idle timer started by `ebib-extras-pdf-queue-mode'.")

(defconst ebib-extras--pdf-queue-identity-fields
  '(key type title edition date isbn language)
  "Identity fields the batch saves and the drain compares before attaching.")

(declare-function gptel-extras--bib-import-preflight "gptel-extras")
(declare-function gptel-extras--open-bib-entry-for-processing "gptel-extras")
(declare-function gptel-extras--process-bib-entry-headless "gptel-extras")
(declare-function bibtex-search-entry "bibtex")
(declare-function bibtex-text-in-field "bibtex")
(defvar tlon-languages-properties)

;;;###autoload
(define-minor-mode ebib-extras-pdf-queue-mode
  "Attach staged book PDFs whenever Emacs has been idle for a while.
The idle period is `ebib-extras-pdf-queue-idle-seconds'."
  :global t
  :group 'ebib-extras
  (when ebib-extras--pdf-queue-idle-timer
    (cancel-timer ebib-extras--pdf-queue-idle-timer)
    (setq ebib-extras--pdf-queue-idle-timer nil))
  (when ebib-extras-pdf-queue-mode
    (setq ebib-extras--pdf-queue-idle-timer
          (run-with-idle-timer ebib-extras-pdf-queue-idle-seconds t
                               #'ebib-extras--pdf-queue-idle-drain))))

(declare-function simple-extras-scheduled-job-failed "simple-extras")

(defun ebib-extras--pdf-queue-idle-drain ()
  "Drain the queue from the idle timer, reporting failures as warnings.
A failure is also reported with `simple-extras-scheduled-job-failed'."
  (unless ebib-extras--pdf-queue-current
    (condition-case err
        (when (ebib-extras--pdf-queue-records '("staged" "attaching"))
          (ebib-extras-pdf-queue-drain))
      (error (display-warning 'ebib-extras-pdf-queue
                              (format "Drain failed: %s" (error-message-string err))
                              :error)
             (simple-extras-scheduled-job-failed 'ebib-extras-pdf-queue-drain err)))))

;;;###autoload
(defun ebib-extras-pdf-queue-drain ()
  "Attach every staged book PDF, one at a time, without prompting.
First reconcile attempts whose claim outlived its drain.  Attachment runs
asynchronously; each finished attempt starts the next."
  (interactive)
  (if ebib-extras--pdf-queue-current
      (message "Already attaching %s" (plist-get ebib-extras--pdf-queue-current :key))
    (setq ebib-extras--pdf-queue-tried nil)
    (ebib-extras--pdf-queue-reconcile)
    (unless (or ebib-extras--pdf-queue-current (ebib-extras--pdf-queue-next))
      (when (called-interactively-p 'any)
        (message "No staged PDF was started")))))

(defun ebib-extras--pdf-queue-next ()
  "Start attaching the oldest staged attempt not yet tried in this pass.
Return non-nil if an attachment started.  Stop when the bibliography is not
ready, since every attempt would fail the same way."
  (catch 'done
    (dolist (entry (ebib-extras--pdf-queue-records '("staged")))
      (unless (member (car entry) ebib-extras--pdf-queue-tried)
        (push (car entry) ebib-extras--pdf-queue-tried)
        (pcase (ebib-extras--pdf-queue-start (car entry) (cdr entry))
          ('started (throw 'done t))
          ('released (throw 'done nil)))))
    nil))

(defun ebib-extras--pdf-queue-records (statuses)
  "Return (KEY . RECORD) ledger entries whose status is in STATUSES.
Sort them by their last attempt, oldest first."
  (let* ((file (expand-file-name "state.json" ebib-extras-pdf-queue-directory))
         (books (and (file-exists-p file)
                     (alist-get 'books (ebib-extras--pdf-queue-read-json file)))))
    (sort (seq-filter (lambda (entry)
                        (member (alist-get 'status (cdr entry)) statuses))
                      (mapcar (lambda (entry) (cons (symbol-name (car entry)) (cdr entry)))
                              books))
          (lambda (a b) (< (alist-get 'last_attempt (cdr a))
                           (alist-get 'last_attempt (cdr b)))))))

(defun ebib-extras--pdf-queue-read-json (file)
  "Return the JSON object in FILE as an alist with symbol keys."
  (with-temp-buffer
    (insert-file-contents file)
    (json-parse-buffer :object-type 'alist :array-type 'list
                       :null-object nil :false-object nil)))

(defun ebib-extras--pdf-queue-write-json (file object &optional exclusive)
  "Write OBJECT as JSON to FILE.
With EXCLUSIVE, signal `file-already-exists' if FILE exists.

`json-serialize' returns UTF-8 bytes, which are written as they are:
inserted into a buffer they would become raw bytes that no coding system
can write, and Emacs would ask for one."
  (let ((coding-system-for-write 'binary))
    (write-region (concat (json-serialize object) "\n") nil file nil 'silent nil
                  (and exclusive 'excl))))

(defun ebib-extras--pdf-queue-ledger (command key &optional fields expect)
  "Run ledger COMMAND (\"merge\" or \"delete\") for KEY under the shared lock.
FIELDS is an alist merged into the record.  EXPECT, when non-nil, is the
status the record must have.  Return non-nil on success and nil when the
record's status differs from EXPECT; signal an error otherwise."
  (with-temp-buffer
    (let* ((args (append (list "--state-dir" (expand-file-name ebib-extras-pdf-queue-directory)
                               command key)
                         (when fields (list (json-serialize fields)))
                         (when expect (list "--expect-status" expect))))
           (status (apply #'call-process ebib-extras-pdf-queue-lock-program nil t nil args)))
      (pcase status
        (0 t)
        (3 nil)
        (_ (error "Queue ledger update failed for %s: %s" key (string-trim (buffer-string))))))))

;;;;;; Claims

(defun ebib-extras--pdf-queue-owner ()
  "Return an alist identifying this Emacs as a claim owner."
  `((owner . "emacs-drain")
    (pid . ,(emacs-pid))
    (emacs_start . ,(ebib-extras--pdf-queue-process-start (emacs-pid)))
    (time . ,(format-time-string "%FT%T%z"))))

(defun ebib-extras--pdf-queue-process-start (pid)
  "Return the start time of process PID in whole seconds, or nil."
  (when-let* ((start (alist-get 'start (process-attributes pid))))
    (truncate (float-time start))))

(defun ebib-extras--pdf-queue-claim-state (claim)
  "Classify CLAIM, an alist read from `claim.json'.
Return `mine' for this Emacs, `live' for another running Emacs and `gone'
when its owner no longer runs."
  (let ((pid (alist-get 'pid claim))
        (start (alist-get 'emacs_start claim)))
    (cond ((and (eql pid (emacs-pid))
                (eql start (ebib-extras--pdf-queue-process-start (emacs-pid))))
           'mine)
          ((and (integerp pid) start
                (eql start (ebib-extras--pdf-queue-process-start pid)))
           'live)
          (t 'gone))))

(defun ebib-extras--pdf-queue-claim (attempt)
  "Create ATTEMPT's claim file exclusively; return nil if it already exists."
  (condition-case nil
      (progn
        (ebib-extras--pdf-queue-write-json
         (expand-file-name "claim.json" attempt) (ebib-extras--pdf-queue-owner) t)
        t)
    (file-already-exists nil)))

(defun ebib-extras--pdf-queue-release (key attempt)
  "Return KEY's claimed ATTEMPT to the staged queue; no operation began."
  (delete-file (expand-file-name "claim.json" attempt))
  (ebib-extras--pdf-queue-ledger "merge" key '((status . "staged")) "attaching"))

;;;;;; Reconciliation

(defun ebib-extras--pdf-queue-reconcile ()
  "Settle claims whose drain was interrupted, before any new attempt.
A claim without `operation.json' started no Ebib operation and is released.
A claim with one is settled from that operation's status; an operation this
Emacs does not know (its owner exited) becomes `attach-error'."
  (dolist (entry (ebib-extras--pdf-queue-records '("staged" "attaching")))
    (let* ((key (car entry))
           (record (cdr entry))
           (attempt (alist-get 'attempt record))
           (claim-file (expand-file-name "claim.json" attempt))
           (claim (and (file-exists-p claim-file)
                       (ebib-extras--pdf-queue-read-json claim-file)))
           (state (and claim (ebib-extras--pdf-queue-claim-state claim))))
      (cond ((or ebib-extras--pdf-queue-current (eq state 'live)))
            ((equal (alist-get 'status record) "staged")
             ;; A claim made just before a crash, before the ledger said so.
             (when claim (delete-file claim-file)))
            ((null claim)
             (ebib-extras--pdf-queue-finish
              key attempt "attach-error" "Attaching record has no claim file; review the attempt"))
            (t (ebib-extras--pdf-queue-reconcile-claim key attempt))))))

(defun ebib-extras--pdf-queue-reconcile-claim (key attempt)
  "Settle KEY's interrupted claim on ATTEMPT."
  (let* ((file (expand-file-name "operation.json" attempt))
         (saved (and (file-exists-p file) (ebib-extras--pdf-queue-read-json file)))
         (operation (and saved (gethash (alist-get 'operation_id saved)
                                        ebib-extras--operations))))
    (cond ((null saved) (ebib-extras--pdf-queue-release key attempt))
          ((null operation)
           (ebib-extras--pdf-queue-finish
            key attempt "attach-error"
            (format "Operation %s belonged to an Emacs session that ended; inspect the entry and %s"
                    (alist-get 'operation_id saved) attempt)))
          ((null (alist-get 'dest saved))
           (ebib-extras--pdf-queue-finish
            key attempt "attach-error"
            (format "Operation %s was interrupted before its installed file was recorded"
                    (alist-get 'operation_id saved))))
          (t (setq ebib-extras--pdf-queue-current
                   (list :key key :attempt attempt
                         :db (ebib-extras-operation-db operation) :operation operation
                         :dest (alist-get 'dest saved)
                         :staged-sha256 (alist-get 'staged_sha256 saved)
                         :deadline (+ (float-time) ebib-extras-pdf-queue-operation-timeout)))
             (ebib-extras--pdf-queue-poll)))))

;;;;;; Attachment

(defun ebib-extras--pdf-queue-start (key record)
  "Claim and start attaching KEY's staged attempt described by RECORD.
Return `started', `released' (the bibliography is not ready), `failed' or
`skipped' (another drain owns it)."
  (let ((attempt (alist-get 'attempt record)))
    (cond ((not (ebib-extras--pdf-queue-claim attempt)) 'skipped)
          ((not (ebib-extras--pdf-queue-ledger
                 "merge" key `((status . "attaching") (claim . ,(ebib-extras--pdf-queue-owner)))
                 "staged"))
           (delete-file (expand-file-name "claim.json" attempt))
           'skipped)
          (t (condition-case err
                 (ebib-extras--pdf-queue-attach key attempt)
               (error
                (ebib-extras--pdf-queue-finish key attempt "attach-error"
                                               (error-message-string err))
                'failed))))))

(defun ebib-extras--pdf-queue-attach (key attempt)
  "Attach the staged copy in ATTEMPT to KEY and start polling its operation.
Return `started', or `released' after returning the claim when the
bibliography is not ready for a noninteractive write."
  (let* ((input (ebib-extras--pdf-queue-read-json (expand-file-name "input.json" attempt)))
         (result (ebib-extras--pdf-queue-read-json (expand-file-name "result.json" attempt)))
         (selection (ebib-extras--pdf-queue-read-json (expand-file-name "selection.json" attempt)))
         (bibfile (alist-get 'bibliography input))
         (staged (alist-get 'file result))
         (staged-sha256 (alist-get 'sha256 result))
         (db (ebib-extras--pdf-queue-open bibfile key)))
    (if (null db)
        (progn (ebib-extras--pdf-queue-release key attempt) 'released)
      (ebib-extras--pdf-queue-check-staged staged staged-sha256)
      (ebib-extras--pdf-queue-check-identity key db (alist-get 'identity selection))
      ;; Processing ends with this check; failing it after installation would
      ;; leave an attached PDF recorded as an error.
      (let ((ebib--cur-db db)) (ebib-extras-check-crossref key))
      (ebib-extras--pdf-queue-check-no-pdf key db)
      (ebib-extras--pdf-queue-ensure-language key db (alist-get 'language selection))
      (ebib-extras--pdf-queue-run-operation key attempt db staged staged-sha256)
      'started)))

(defun ebib-extras--pdf-queue-open (bibfile key)
  "Return the validated Ebib database holding KEY in BIBFILE.
Return nil when BIBFILE has unsaved or conflicting changes."
  (unless (fboundp 'gptel-extras--open-bib-entry-for-processing)
    (require 'gptel-extras))
  (condition-case err
      (progn
        (gptel-extras--bib-import-preflight bibfile)
        (gptel-extras--open-bib-entry-for-processing bibfile key))
    (user-error
     (if (string-match-p "unsaved changes" (error-message-string err))
         (progn (message "Deferring %s: %s" key (error-message-string err)) nil)
       (signal (car err) (cdr err))))))

(defun ebib-extras--pdf-queue-check-staged (file sha256)
  "Signal an error unless FILE is a PDF whose SHA-256 digest is SHA256."
  (unless (and (stringp file) (file-regular-p file))
    (error "Staged PDF is missing: %s" file))
  (unless (equal (ebib-extras--pdf-queue-sha256 file) sha256)
    (error "Staged PDF changed since review: %s" file)))

(defun ebib-extras--pdf-queue-sha256 (file)
  "Return the SHA-256 digest of FILE's bytes."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (secure-hash 'sha256 (current-buffer))))

(defun ebib-extras--pdf-queue-check-identity (key db saved)
  "Signal an error unless KEY in DB still matches SAVED, the reviewed identity."
  (let ((current (ebib-extras--pdf-queue-identity key db)))
    (dolist (field ebib-extras--pdf-queue-identity-fields)
      (unless (equal (alist-get field current) (alist-get field saved))
        (error "Entry %s changed since review: %s is %S, reviewed as %S"
               key field (alist-get field current) (alist-get field saved))))))

(defun ebib-extras--pdf-queue-identity (key db)
  "Return KEY's identity fields in DB, normalized as the batch saves them."
  (let ((value (lambda (field)
                 (string-join (split-string (or (ebib-unbrace (ebib-db-get-field-value
                                                               field key db 'noerror))
                                                ""))
                              " "))))
    `((key . ,key)
      (type . ,(downcase (funcall value "=type=")))
      (title . ,(funcall value "title"))
      (edition . ,(funcall value "edition"))
      (date . ,(let ((date (funcall value "date")))
                 (if (string-empty-p date) (funcall value "year") date)))
      (isbn . ,(funcall value "isbn"))
      (language . ,(funcall value "langid")))))

(defun ebib-extras--pdf-queue-check-no-pdf (key db)
  "Signal an error if KEY in DB already has an existing PDF attached."
  (when-let* ((raw (ebib-db-get-field-value "file" key db 'noerror))
              (pdf (seq-find (lambda (file)
                               (and (string-suffix-p ".pdf" (downcase (string-trim file)))
                                    (file-exists-p (expand-file-name (string-trim file)))))
                             (ebib--split-files (ebib-unbrace raw)))))
    (error "Entry %s already has a PDF: %s" key pdf)))

(defun ebib-extras--pdf-queue-ensure-language (key db language)
  "Make KEY's language in DB the reviewed LANGUAGE, saving DB if it changes.
An entry without a valid language gets LANGUAGE; a different valid one is an
error."
  (require 'tlon-core)
  (let ((current (ebib-unbrace (ebib-db-get-field-value "langid" key db 'noerror)))
        (valid (lambda (name)
                 (and name (tlon-lookup tlon-languages-properties :standard :name name)))))
    (unless (funcall valid language)
      (error "Reviewed language %S is not a valid langid" language))
    (cond ((not (funcall valid current))
           (ebib-set-field-value "langid" language key db 'overwrite)
           (ebib-db-set-modified t db)
           (ebib-extras--save-database db))
          ((not (equal (downcase current) (downcase language)))
           (error "Entry %s has language %s; the PDF was reviewed as %s"
                  key current language)))))

(defun ebib-extras--pdf-queue-run-operation (key attempt db staged staged-sha256)
  "Attach STAGED to KEY in DB and start polling, recording progress in ATTEMPT.
STAGED-SHA256 is the reviewed digest of STAGED."
  (let* ((operation (ebib-extras-make-operation key db t))
         (id (ebib-extras-operation-id operation))
         (file (expand-file-name "operation.json" attempt))
         (saved `((operation_id . ,id) (key . ,key)
                  (bibfile . ,(ebib-db-get-filename db))
                  (staged_sha256 . ,staged-sha256)
                  (started . ,(format-time-string "%FT%T%z"))))
         dest)
    (ebib-extras--pdf-queue-write-json file saved)
    (ebib-extras--pdf-queue-ledger "merge" key `((operation_id . ,id)) "attaching")
    (setq ebib-extras--pdf-queue-current
          (list :key key :attempt attempt :db db :operation operation
                :staged-sha256 staged-sha256
                :deadline (+ (float-time) ebib-extras-pdf-queue-operation-timeout)))
    ;; The skill's sequence: errors are recorded in the operation itself.
    (condition-case nil
        (progn
          (setq dest (ebib-extras-attach-file staged key t db operation))
          (ebib-extras--pdf-queue-write-json file (append saved `((dest . ,dest))))
          (setq ebib-extras--pdf-queue-current
                (plist-put ebib-extras--pdf-queue-current :dest dest))
          (gptel-extras--process-bib-entry-headless 0 key db operation))
      ((error quit) nil))
    (ebib-extras--pdf-queue-poll)))

(defun ebib-extras--pdf-queue-poll ()
  "Finish the current attempt once its operation has no pending tasks.
Then start the next staged attempt.  A failure to record the outcome stops
the drain with a warning; the claim is reconciled on the next drain."
  (condition-case err
      (let* ((current ebib-extras--pdf-queue-current)
             (operation (plist-get current :operation)))
        (cond ((and (> (ebib-extras-operation-pending operation) 0)
                    (<= (float-time) (plist-get current :deadline)))
               (run-with-timer ebib-extras-pdf-queue-poll-seconds nil
                               #'ebib-extras--pdf-queue-poll))
              (t (ebib-extras--pdf-queue-conclude current)
                 (ebib-extras--pdf-queue-next))))
    (error
     (setq ebib-extras--pdf-queue-current nil)
     (display-warning 'ebib-extras-pdf-queue
                      (format "Drain stopped: %s" (error-message-string err)) :error))))

(defun ebib-extras--pdf-queue-conclude (current)
  "Verify the finished attempt described by CURRENT and record its outcome."
  (let ((key (plist-get current :key))
        (attempt (plist-get current :attempt)))
    (condition-case err
        (let ((verified (ebib-extras--pdf-queue-verify current)))
          (ebib-extras--pdf-queue-finish
           key attempt "attached"
           (concat (format "Attached %s through %s; read back from Ebib and disk"
                           (alist-get 'file verified) (alist-get 'operation_id verified))
                   (when-let* ((failure (alist-get 'abstract_error verified)))
                     (format "; no abstract was set (%s)" failure)))
           verified))
      (error (ebib-extras--pdf-queue-finish
              key attempt "attach-error" (error-message-string err))))))

(defun ebib-extras--pdf-queue-verify (current)
  "Return the verified installation of CURRENT's attempt as an alist.
Require a complete operation for the exact entry and bibliography, a saved
database, and a nonempty PDF that both Ebib and the file on disk attach.
An operation whose only errors are abstract failures still counts: the
result then carries `abstract_error'."
  (let* ((key (plist-get current :key))
         (db (plist-get current :db))
         (operation (plist-get current :operation))
         (id (ebib-extras-operation-id operation))
         (status (ebib-extras-operation-status-for-id id))
         (dest (plist-get current :dest))
         (bibfile (ebib-db-get-filename db))
         ;; A failed abstract lookup (often a network failure) says nothing
         ;; about the PDF: the checks below still decide whether it is attached.
         (abstract-only (and (plist-get status :errors)
                             (seq-every-p (lambda (message)
                                            (string-prefix-p "Abstract " message))
                                          (plist-get status :errors)))))
    (when (> (plist-get status :pending) 0)
      (error "Operation %s still pending after %d seconds"
             id ebib-extras-pdf-queue-operation-timeout))
    (unless (and (equal (plist-get status :key) key)
                 (equal (file-truename (plist-get status :bibfile)) (file-truename bibfile))
                 (zerop (plist-get status :pending))
                 (or abstract-only
                     (and (eq (plist-get status :status) 'complete)
                          (null (plist-get status :errors)))))
      (error "Operation %s did not complete cleanly: %S" id status))
    (unless dest
      (error "Operation %s installed no file" id))
    (when (ebib-db-modified-p db)
      (error "Bibliography database has unsaved changes after %s" id))
    (unless (member (expand-file-name dest)
                    (ebib-extras--pdf-queue-files
                     (ebib-db-get-field-value "file" key db 'noerror)))
      (error "Ebib entry %s does not attach %s" key dest))
    (unless (member (expand-file-name dest) (ebib-extras--pdf-queue-disk-files bibfile key))
      (error "Saved bibliography entry %s does not attach %s" key dest))
    (unless (ebib-extras--pdf-queue-pdf-p dest)
      (error "Installed file is not a nonempty PDF: %s" dest))
    (let ((sha256 (ebib-extras--pdf-queue-sha256 dest)))
      `((status . "attached") (key . ,key) (operation_id . ,id)
        (file . ,(expand-file-name dest)) (sha256 . ,sha256)
        (staged_sha256 . ,(plist-get current :staged-sha256))
        (bytes_changed_by_processing
         . ,(if (equal sha256 (plist-get current :staged-sha256)) "no" "yes"))
        (bibliography . ,bibfile)
        ,@(when abstract-only
            `((abstract_error . ,(string-join (plist-get status :errors) "; "))))))))

(defun ebib-extras--pdf-queue-files (raw)
  "Return the expanded file names in RAW, a file field value."
  (and raw (mapcar (lambda (file) (expand-file-name (string-trim file)))
                   (ebib--split-files (ebib-unbrace raw)))))

(defun ebib-extras--pdf-queue-disk-files (bibfile key)
  "Return the expanded files that KEY's entry in BIBFILE attaches on disk."
  (require 'bibtex)
  (with-temp-buffer
    (insert-file-contents bibfile)
    (delay-mode-hooks (bibtex-mode))
    (when (bibtex-search-entry key)
      (ebib-extras--pdf-queue-files (bibtex-text-in-field "file")))))

(defun ebib-extras--pdf-queue-pdf-p (file)
  "Return non-nil if FILE is a nonempty file starting with a PDF header."
  (and (file-regular-p file)
       (> (file-attribute-size (file-attributes file)) 0)
       (with-temp-buffer
         (set-buffer-multibyte nil)
         (insert-file-contents-literally file nil 0 5)
         (equal (buffer-string) "%PDF-"))))

(defun ebib-extras--pdf-queue-finish (key attempt status reason &optional details)
  "Record STATUS and REASON for KEY's ATTEMPT and end the current attempt.
DETAILS is an alist of verified facts saved with the outcome.  An
`attach-error' is echoed and reported with
`simple-extras-scheduled-job-failed', without its grace period: the book
waits for review, and is reported only once."
  (let ((operation-id (alist-get 'operation_id details
                                 (when-let* ((operation (plist-get ebib-extras--pdf-queue-current
                                                                   :operation)))
                                   (ebib-extras-operation-id operation)))))
    (setq ebib-extras--pdf-queue-current nil)
    (ebib-extras--pdf-queue-write-json
     (expand-file-name "attach-result.json" attempt)
     (append `((status . ,status) (key . ,key) (reason . ,reason)
               (time . ,(format-time-string "%FT%T%z")))
             (assq-delete-all 'status (assq-delete-all 'key (copy-alist details)))))
    (ebib-extras--pdf-queue-ledger
     "merge" key (append `((status . ,status) (reason . ,reason))
                         (when operation-id `((operation_id . ,operation-id)))
                         (when-let* ((file (alist-get 'file details))) `((file . ,file))))
     "attaching")
    ;; One book's failure is recorded in the ledger and listed by
    ;; `ebib-extras-pdf-queue-status'.  It is not a warning: the drain runs
    ;; unattended, and a `*Warnings*' window per failed book interrupts Pablo.
    ;; It is reported through the shared alert service instead, with every
    ;; other failure of a scheduled job.
    (if (equal status "attach-error")
        (simple-extras-scheduled-job-failed
         'ebib-extras-pdf-queue-drain
         (list 'error (format "could not attach the staged PDF for %s: %s (see `ebib-extras-pdf-queue-status')"
                              key reason))
         t)
      (message "Attached staged PDF for %s" key))))

;;;;;; Review

;;;###autoload
(defun ebib-extras-pdf-queue-status ()
  "Report how many queued books are staged, attaching or need review."
  (interactive)
  (let ((counts (mapcar (lambda (status)
                          (cons status (ebib-extras--pdf-queue-records (list status))))
                        '("staged" "attaching" "attach-error"))))
    (message "PDF queue: %d staged, %d attaching, %d attach-error%s"
             (length (alist-get "staged" counts nil nil #'equal))
             (length (alist-get "attaching" counts nil nil #'equal))
             (length (alist-get "attach-error" counts nil nil #'equal))
             (if-let* ((errors (alist-get "attach-error" counts nil nil #'equal)))
                 (concat " (" (mapconcat #'car errors ", ") ")")
               ""))))

;;;###autoload
(defun ebib-extras-pdf-queue-clear (key)
  "Clear KEY's `attach-error' record so the batch may acquire it again.
Review the attempt directory and the entry first."
  (interactive
   (list (completing-read "Clear attach-error for: "
                          (mapcar #'car (ebib-extras--pdf-queue-records '("attach-error")))
                          nil t)))
  (if (ebib-extras--pdf-queue-ledger "delete" key nil "attach-error")
      (message "Cleared %s; the next batch may acquire it again" key)
    (user-error "%s is not in attach-error" key)))

;;;;; pdf metadata

(defun ebib-extras-set-pdf-metadata (&optional key db)
  "Set the title, author and date metadata of the PDF associated with KEY.
If KEY is nil, use the entry at point.  Explicit DB selects the Ebib
database independently of the current buffer, with KEY identifying its entry.

The raw field values go to `ebib-extras-pdf-metadata-program', which also
brings the whole library in line nightly, so both paths format alike."
  (interactive)
  (unless (or db (derived-mode-p 'ebib-entry-mode 'bibtex-mode))
    (user-error "Not in `ebib-entry-mode' or `bibtex-mode'"))
  (when-let* ((get-field (if db
                             (lambda (field)
                               (let ((ebib--cur-db db))
                                 (ebib-extras-get-field field key)))
                           (pcase major-mode
                             ('ebib-entry-mode #'ebib-extras-get-field)
                             ('bibtex-mode   #'bibtex-extras-get-field))))
              (file (if db
                        (ebib-extras-get-file-in-string (funcall get-field "file") "pdf")
                      (if key
                          (when-let* ((files (pcase major-mode
                                               ('ebib-entry-mode (ebib-extras-get-field "file" key))
                                               ('bibtex-mode (bibtex-extras-get-entry-as-string key "file")))))
                            (ebib-extras-get-file-in-string files "pdf"))
                        (ebib-extras-get-file "pdf")))))
    (ebib-extras--write-pdf-metadata (expand-file-name file) get-field)))

(defun ebib-extras--write-pdf-metadata (file get-field)
  "Write the metadata of an entry to the PDF FILE.
GET-FIELD takes a field name and returns the entry's raw value for it."
  (let ((diagnostics (generate-new-buffer " *ebib-pdf-metadata*")))
    (unwind-protect
        (let ((exit-code (apply #'process-file ebib-extras-pdf-metadata-program
                                nil (list diagnostics t) nil "write" file
                                (ebib-extras--pdf-metadata-arguments get-field))))
          (unless (eql exit-code 0)
            (error "PDF metadata update failed (%s): %s" exit-code
                   (with-current-buffer diagnostics
                     (string-trim (buffer-substring-no-properties
                                   (point-min) (min (point-max) (+ (point-min) 500)))))))
          (message "Updated PDF metadata"))
      (kill-buffer diagnostics))))

(defun ebib-extras--pdf-metadata-arguments (get-field)
  "Return the metadata program's field options from GET-FIELD's values."
  (mapcan (lambda (field)
            (when-let* ((value (funcall get-field field)))
              (list (concat "--" field) value)))
          '("title" "author" "editor" "date" "year")))

(defun ebib-extras-get-authors-list (authors)
  "Split AUTHORS into a list of authors, reversing the first and last names.
Authors enclosed in braces are left untouched, but the braces are removed."
  (let* ((authors-split (split-string authors " and "))
	 (authors-formatted
	  (mapcar (lambda (author)
		    (cond ((string-match "{\\(.*\\)}" author)
			   (match-string 1 author))
			  ((string-match "\\(.*\\), \\(.*\\)" author)
			   (format "%s %s"
				   (match-string 2 author)
				   (match-string 1 author)))
			  (t author)))
		  authors-split)))
    authors-formatted))

(defun ebib-extras-format-authors (authors &optional separator max)
  "Format AUTHORS as a string.
The authors are separated by SEPARATOR, which defaults to \" & \".  A maximum of
MAX authors are included in the string, which defaults to three.  When MAX is
exceeded, only the first author will be listed, followed by \" et al\"."
  (let ((separator (or separator " & "))
	(max (or max 3)))
    (if (> (length authors) max)
	(format "%s et al" (car authors))
      (mapconcat 'identity authors separator))))

(defun ebib-extras-unbrace (string)
  "Remove braces from STRING.
Unlike `ebib-unbrace', this function removes all braces, not just the outermost."
  (replace-regexp-in-string "[{}]" "" string))

;;;;; Patched functions

(defvar index-window)
;; prevent unnecessary vertical window splits
(el-patch-defun ebib--setup-windows ()
  "Create Ebib's window configuration.
If the index buffer is already visible in some frame, select its
window and make the frame active,"
  (let ((index-window (get-buffer-window (ebib--buffer 'index) t))
	(old-frame (selected-frame)))
    (if index-window
	(progn (select-window index-window t)
	       (unless (eq (window-frame) old-frame)
		 (select-frame-set-input-focus (window-frame))
		 (setq ebib--frame-before old-frame)))
      (setq ebib--saved-window-config (current-window-configuration))
      (setq ebib--frame-before nil)
      (cond
       ((eq ebib-layout 'full)
	(delete-other-windows))
       ((eq ebib-layout 'custom)
	(setq ebib--window-before (selected-window))
	(delete-other-windows)
	(let ((width (cond
		      ((integerp ebib-width)
		       (- (window-total-width) ebib-width))
		      ((floatp ebib-width)
		       (- (window-total-width) (truncate (* (window-total-width) ebib-width)))))))
	  (select-window (split-window (selected-window) width t)))))
      (let* ((index-window (selected-window))
	     (entry-window (el-patch-swap
			     (split-window index-window ebib-index-window-size
					   ebib-window-vertical-split)
			     (selected-window))))
	(switch-to-buffer (ebib--buffer 'index))
	(unless (eq ebib-layout 'index-only)
	  (set-window-buffer entry-window (ebib--buffer 'entry)))
	(el-patch-remove
	  (set-window-dedicated-p index-window t))
	(if (eq ebib-layout 'custom)
	    (set-window-dedicated-p entry-window t)))))
  (if (buffer-local-value 'ebib--dirty-index-buffer (ebib--buffer 'index))
      (setq ebib--needs-update t)))

;; pass custom arguments to `format-time-string'
(el-patch-defun ebib--store-entry (entry-key fields db &optional timestamp if-exists)
  "Store the entry defined by ENTRY-KEY and FIELDS into DB.
Optional argument TIMESTAMP indicates whether a timestamp is to
be added to the entry.  Note that for a timestamp to be added,
`ebib-use-timestamp' must also be set to T. IF-EXISTS is as for
`ebib-db-set-entry'.

If storing the entry was successful, return the key under which
the entry is actually stored (which, if IF-EXISTS is `uniquify',
may differ from ENTRY-KEY); otherwise return nil.  Depending on
the value of IF-EXISTS, storing an entry may also result in an
error."
  (let ((actual-key (ebib-db-set-entry entry-key fields db if-exists)))
    (when (and actual-key timestamp ebib-use-timestamp)
      (ebib-set-field-value "timestamp" (format-time-string ebib-timestamp-format (el-patch-add nil "GMT")) actual-key db 'overwrite))
    actual-key))

(el-patch-defun ebib-reload-current-database ()
  "Reload the current database from disk."
  (interactive)
  (ebib--execute-when
    (entries
     (when (or (and (ebib-db-modified-p ebib--cur-db)
		    (yes-or-no-p "Database modified.  Really reload from file? "))
	       (y-or-n-p "Reload current database from file? "))
       (ebib-db-set-current-entry-key (ebib--get-key-at-point) ebib--cur-db)
       (ebib--reload-database ebib--cur-db)
       (ebib--set-modified nil ebib--cur-db)
       ;; make point not disappear
       (el-patch-swap (ebib--update-buffers)
		      (save-window-excursion (ebib--update-buffers)))
       (message "Database reloaded")))
    (default
     (beep))))

;; [hack] hitting `RET' in 'ebib-index-mode' always edits the entry at point
(el-patch-defun ebib-edit-entry ()
  "Edit the current BibTeX entry."
  (interactive)
  (ebib--execute-when
    (entries
     (el-patch-add
       (if (string= (what-line) "Line 1")
	   (progn
	     (ebib-next-entry)
	     (ebib-prev-entry))
	 (ebib-prev-entry)
	 (ebib-next-entry)))
     (ebib--edit-entry-internal))
    (default
     (beep))))

(declare-function f-file-p "f")
;; when field contains a file, copy absolute file path
(el-patch-defun ebib-copy-field-contents (field)
  "Copy the contents of FIELD to the kill ring.
If the field contains a value from a cross-referenced entry, that
value is copied to the kill ring."
  (unless (or (not field)
	      (string= field "=type="))
    (el-patch-swap (let ((contents (ebib-get-field-value field (ebib--get-key-at-point) ebib--cur-db 'noerror 'unbraced 'xref)))
		     (if (stringp contents)
			 (progn (kill-new contents)
				(message "Field contents copied."))
		       (error "Cannot copy an empty field")))
		   (let* ((raw-contents (ebib-extras-get-field field))
			  (contents (if (f-file-p raw-contents)
					(file-truename raw-contents)
				      raw-contents)))
		     (if (stringp contents)
			 (progn (kill-new contents)
				(message "Field contents copied."))
		       (user-error "Cannot copy an empty field"))))))

(provide 'ebib-extras)
;;; ebib-extras.el ends here
