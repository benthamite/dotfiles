;;; org-extras.el --- Extensions for org-mode -*- lexical-binding: t -*-

;; Copyright (C) 2026 Pablo Stafforini

;; Author: Pablo Stafforini
;; Maintainer: Pablo Stafforini
;; Version: 0.0.1
;; Package-Requires: ((el-patch "1.1") (paths "0.1"))

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Extensions for `org-mode'.

;;; Code:

(require 'cl-lib)
(require 'el-patch)
(require 'org)
(require 'org-agenda)
(require 'org-id)
(require 'paths)
(require 'subr-x)
(require 'transient)

;;;; Workarounds

;; Emacs 30.2 build bug: `org-element-at-point-no-context' was
;; byte-compiled (via autoload generation) without `org-macs' loaded, so
;; the `org-element-with-disabled-cache' macro wasn't expanded and is
;; called as a function at runtime, triggering `invalid-function'.
;; Redefine with the macro manually expanded.  Remove once Emacs is
;; rebuilt with a fix.
(defun org-element-at-point-no-context (&optional pom)
  "Quickly find element at point or POM.
It is a faster version of `org-element-at-point' that is not
guaranteed to return cached element.  `:parent' element may be
deferred and slow to retrieve."
  (or (org-element-at-point pom 'cached-only)
      (cl-letf (((symbol-function #'org-element--cache-active-p)
                 (lambda (&rest _) nil)))
        (org-element-at-point pom))))

;;;; User options

(defgroup org-extras ()
  "Extensions for `org'."
  :group 'org)

(defcustom org-extras-agenda-files-excluded nil
  "Files to exclude from `org-agenda'.
I have to exclude these files because otherwise extraneous information shows up
in my agenda, such as TODOs and time logs.  These files lack the `property' tag
but the may still otherwise be included if they have been modified recently (see
the function `vulpea-agenda-files-update')."
  :type '(repeat file)
  :group 'org-extras)

(defcustom org-extras-id-auto-add-excluded-directories nil
  "Directories to exclude from `org-extras-id-auto-add-ids-to-headings-in-file'."
  :type '(repeat file)
  :group 'org-extras)

(defcustom org-extras-id-auto-add-excluded-regexps nil
  "Path patterns to exclude from `org-extras-id-auto-add-ids-to-headings-in-file'.
Each entry is matched against a file's absolute name.  Use this for a rule that
picks out files by shape rather than by location, which neither
`org-extras-id-auto-add-excluded-directories' nor
`org-extras-id-auto-add-excluded-files' can express: every README in a tree, say,
where naming each one would go stale as directories are added."
  :type '(repeat regexp)
  :group 'org-extras)

(defcustom org-extras-id-auto-add-excluded-files
  (list paths-file-orb-noter-template)
  "Files to exclude from `org-extras-id-auto-add-ids-to-headings-in-file'.
If non-nil and non-list, e.g., t, treat as “exclude all files” to disable the
automatic addition of IDs globally."
  :type '(choice (const :tag "Exclude all files (disable globally)" t)
                 (repeat file))
  :group 'org-extras)

(defcustom org-extras-id-auto-add-excluded-headings
  '("Local variables"
    "COMMENT Local variables"
    "TODO Local variables")
  "Headings to exclude from `org-extras-id-auto-add-ids-to-headings-in-file'."
  :type '(repeat string)
  :group 'org-extras)

(defcustom org-extras-id-auto-add-level-1-dirs
  (list (file-name-concat paths-dir-notes "gptel/")
	(file-name-concat paths-dir-notes "chatgpt/"))
  "IDs should be added to level-1 headings in files in these directories."
  :type '(repeat directory)
  :group 'org-extras)

(defcustom org-extras-id-update-excluded-patterns
  '("/\\.Trash/"
    "/\\.worktrees/"
    "/tests?/fixtures/"
    "conflicted copy"
    " (conflict [0-9-]+)\\.org\\'"
    "/Library/CloudStorage/Dropbox/"
    "\r")
  "Regexps matching file paths to skip in `org-extras-id-update-id-locations'.
Stale entries already present in `org-id-files' or `org-id-locations' whose
paths match any pattern are also purged, so they do not re-appear as
duplicates on subsequent scans.

Defaults exclude macOS Trash, git worktree checkouts (which duplicate every
ID from the main branch), test fixture trees (which reconstruct notes verbatim,
IDs included, so that a test cannot drift from the note it reproduces),
sync-conflict copies (\"NAME conflicted copy\" and \"NAME (conflict
YYYY-MM-DD-HH-MM-SS).org\"), legacy Dropbox copies of files now canonical under
`org-directory', and files with carriage returns in their names."
  :type '(repeat regexp)
  :group 'org-extras)

(defcustom org-extras-bbdb-anniversaries-heading
  "2CE5A4E6-842C-4350-ADD0-13D5FC101A20"
  "Heading in `calendar.org' that contains the BBDB anniversaries.
Set to nil to disable display of BBDB anniversaries in agenda."
  :type 'string
  :group 'org-extras)

(defcustom org-extras-clock-report-parameters
  "#+BEGIN: clocktable :scope %s :maxlevel 9 :narrow 500! :fileskip0 t %s \n#+END:"
  "Parameters for `org-extras-clock-report-insert'.
The first %s is the scope of the report, and the second %s is the range."
  :type 'string
  :group 'org-extras)

(defcustom org-extras-clock-in-add-participants-exclude nil
  "Exclude headings matching this regexp from prompting for participants."
  :type 'regexp
  :group 'org-extras)

(defcustom org-extras-confirm-babel-evaluate-languages '("emacs-lisp" "python")
  "Languages that do not require confirmation when their code blocks are evaluated.
Each element should be a string, as used by Org Babel (e.g., \"python\")."
  :type '(repeat string)
  :group 'org-extras)

(defcustom org-extras-citation-preview-style nil
  "CSL style used by `org-extras-export-citation-preview'.
When nil, use Org's built-in CSL fallback style."
  :type '(choice (const :tag "Use Org default CSL style" nil)
                 string)
  :group 'org-extras)

(defcustom org-extras-epoch-meetings-directory
  (file-name-concat paths-dir-epoch "meetings/")
  "Directory holding my private Epoch meeting notes.
`org-extras-epoch-open-meeting-for-doc' searches the Org files under it."
  :type 'directory
  :group 'org-extras)

(defcustom org-extras-epoch-doc-id-properties
  '("GEMINI_DOC_ID" "GOOGLE_DOC_ID" "GDOCS_DOCUMENT_ID")
  "Org properties that record the Google Doc a meeting note came from."
  :type '(repeat string)
  :group 'org-extras)

;;;; Variables

(defvar-local org-extras-id-auto-add-exclude-file nil
  "Do not add IDs to headings in the current buffer.
Set as a file-local variable in files that must keep their headings without IDs.")
;; Declared safe so the opt-out is honoured wherever the file is opened, rather
;; than only where `enable-local-variables' is permissive.  A batch Emacs applies
;; safe local variables and no others, so without this the five files that set
;; the flag would have been given IDs by a bulk run.
(put 'org-extras-id-auto-add-exclude-file 'safe-local-variable #'booleanp)

;;;; Functions

;;;;; org

(defun org-extras-set-todo-properties ()
  "Set priority and effort."
  (interactive)
  (org-priority)
  (org-set-effort))

(defun org-extras-url-dwim ()
  "When point is on a URL, copy it to the kill ring."
  (interactive)
  (cond
   ((thing-at-point-url-at-point)
    (kill-new (thing-at-point-url-at-point)))
   ((org-extras-link-get-url-at-point)
    (kill-new (org-extras-link-get-thing-at-point 1)))))

(defun org-extras-export-citation-preview (&optional output-file)
  "Export current Org buffer to HTML with citations as reference entries.
OUTPUT-FILE is the HTML file to write.  Interactively, default to a
\"-citation-preview.html\" file next to the current buffer file.

The command ignores directory-local citation processors, builds a temporary
BibLaTeX file containing only cited keys, and uses the CSL bibentry citation
style so each citation appears as an expanded reference."
  (interactive (list (org-extras--citation-preview-read-output-file)))
  (unless (derived-mode-p 'org-mode)
    (user-error "Current buffer is not in org-mode"))
  (let* ((source (buffer-substring-no-properties (point-min) (point-max)))
         (keys (org-extras--citation-preview-keys source))
         (bib-file (make-temp-file "org-cite-preview-" nil ".bib"))
         (output (org-extras--citation-preview-normalize-output-file
                  (or output-file
                      (org-extras--citation-preview-default-output-file)))))
    (unless keys
      (user-error "No org-cite citations found"))
    (org-extras--citation-preview-check-output-file output)
    (unwind-protect
        (progn
          (org-extras--citation-preview-write-bibliography keys bib-file)
          (org-extras--citation-preview-export source bib-file output)
          (org-extras--citation-preview-assert-output output)
          (browse-url-of-file output)
          output)
      (when (file-exists-p bib-file)
        (delete-file bib-file)))))

(defun org-extras--citation-preview-read-output-file ()
  "Read an output file for `org-extras-export-citation-preview'."
  (let ((default (org-extras--citation-preview-default-output-file)))
    (read-file-name "Export citation preview to: "
                    (file-name-directory default)
                    (file-name-nondirectory default))))

(defun org-extras--citation-preview-default-output-file ()
  "Return the default citation preview HTML output path."
  (if-let* ((file (buffer-file-name)))
      (concat (file-name-sans-extension file) "-citation-preview.html")
    (expand-file-name "org-citation-preview.html" temporary-file-directory)))

(defun org-extras--citation-preview-normalize-output-file (file)
  "Return FILE as an expanded HTML output path."
  (let ((expanded (expand-file-name file)))
    (if (member (file-name-extension expanded) '("html" "htm"))
        expanded
      (concat (file-name-sans-extension expanded) ".html"))))

(defun org-extras--citation-preview-check-output-file (output)
  "Signal if OUTPUT would overwrite the current source file."
  (when-let* ((source (buffer-file-name)))
    (when (file-equal-p source output)
      (user-error "Refusing to overwrite source Org file"))))

(defun org-extras--citation-preview-keys (source)
  "Return unique citation keys in Org SOURCE."
  (require 'oc)
  (with-temp-buffer
    (insert source)
    (org-mode)
    (let (keys)
      (org-element-map (org-element-parse-buffer) 'citation-reference
        (lambda (reference)
          (cl-pushnew (org-element-property :key reference) keys
                      :test #'string=)))
      (nreverse keys))))

(defun org-extras--citation-preview-write-bibliography (keys bib-file)
  "Write BibLaTeX entries for KEYS to BIB-FILE."
  (let ((entries (mapcar #'org-extras--citation-preview-find-entry keys)))
    (with-temp-file bib-file
      (insert (mapconcat #'org-extras--citation-preview-sanitize-entry
                         entries
                         "\n\n")))))

(defun org-extras--citation-preview-find-entry (key)
  "Return the BibLaTeX entry for KEY."
  (or (cl-some (lambda (file)
                 (org-extras--citation-preview-find-entry-in-file key file))
               (org-extras--citation-preview-bibliography-files))
      (user-error "No BibLaTeX entry found for %s" key)))

(defun org-extras--citation-preview-bibliography-files ()
  "Return bibliography files used by citation preview export."
  (cond
   (org-cite-global-bibliography org-cite-global-bibliography)
   ((boundp 'paths-files-bibliography-all) paths-files-bibliography-all)
   (t (user-error "No bibliography files configured"))))

(defun org-extras--citation-preview-find-entry-in-file (key file)
  "Return the BibLaTeX entry for KEY in FILE, or nil."
  (when (file-readable-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (when (re-search-forward
             (format "@[[:alpha:]]+[[:space:]\n\r]*{[[:space:]\n\r]*%s[[:space:]\n\r]*,"
                     (regexp-quote key))
             nil t)
        (goto-char (match-beginning 0))
        (buffer-substring-no-properties
         (point)
         (org-extras--citation-preview-entry-end))))))

(defun org-extras--citation-preview-entry-end ()
  "Return point after the current BibLaTeX entry."
  (let ((depth 0)
        (started nil))
    (while (and (not (and started (zerop depth))) (not (eobp)))
      (pcase (char-after)
        (?{ (setq depth (1+ depth)
                  started t))
        (?} (setq depth (1- depth))))
      (forward-char))
    (point)))

(defun org-extras--citation-preview-sanitize-entry (entry)
  "Return ENTRY with CSL-hostile date fields made parseable."
  (replace-regexp-in-string
   "\\(^[[:space:]]*\\)date\\([[:space:]]*=[[:space:]]*{\\([^}]+\\)},?\\)"
   (lambda (field)
     (if (org-extras--citation-preview-valid-date-p (match-string 3 field))
         field
       (concat (match-string 1 field) "pubstate" (match-string 2 field))))
   entry))

(defun org-extras--citation-preview-valid-date-p (date)
  "Return non-nil when DATE is parseable as a CSL date."
  (string-match-p
   "\\`[0-9][0-9][0-9][0-9]\\(?:-[0-9][0-9]\\(?:-[0-9][0-9]\\)?\\)?\\'"
   date))

(defun org-extras--citation-preview-export (source bib-file output)
  "Export Org SOURCE using BIB-FILE to HTML OUTPUT."
  (require 'ox-html)
  (with-temp-buffer
    (insert source)
    (goto-char (point-min))
    (insert (format "#+bibliography: %s\n"
                    (org-extras--citation-preview-quote-file bib-file)))
    (org-extras--citation-preview-use-bibentry-style)
    (org-mode)
    (let ((org-cite-global-bibliography (list bib-file))
          (org-cite-export-processors
           (org-extras--citation-preview-export-processors))
          (org-export-use-babel nil))
      (org-export-to-file 'html output nil nil nil nil nil))))

(defun org-extras--citation-preview-export-processors ()
  "Return CSL export processors for citation preview export."
  (if (and (org-extras--citation-preview-effective-style)
           (org-extras--citation-preview-style-available-p
            (org-extras--citation-preview-effective-style)))
      `((t . (csl ,(org-extras--citation-preview-effective-style))))
    '((t . (csl)))))

(defun org-extras--citation-preview-effective-style ()
  "Return the effective CSL style for citation preview export."
  (unless (equal org-extras-citation-preview-style "en/long.csl")
    org-extras-citation-preview-style))

(defun org-extras--citation-preview-style-available-p (style)
  "Return non-nil when CSL STYLE is available."
  (or (file-exists-p style)
      (and (bound-and-true-p org-cite-csl-styles-dir)
           (file-exists-p
            (expand-file-name style org-cite-csl-styles-dir)))))

(defun org-extras--citation-preview-quote-file (file)
  "Return FILE quoted for an Org bibliography keyword."
  (shell-quote-argument (expand-file-name file)))

(defun org-extras--citation-preview-use-bibentry-style ()
  "Make all citations in the current buffer use CSL bibentry style."
  (goto-char (point-min))
  (while (re-search-forward "\\[cite\\(?:/[^][: \t\n]+\\)?:"
                            nil t)
    (replace-match "[cite/bibentry:" nil t)))

(defun org-extras--citation-preview-assert-output (output)
  "Signal an error if OUTPUT still contains unresolved citation markup."
  (with-temp-buffer
    (insert-file-contents output)
    (when (re-search-forward
           (regexp-opt '("NO_ITEM_DATA" "{{< cite" "[cite:"))
           nil t)
      (user-error "Citation preview export still contains unresolved citations"))
    (goto-char (point-min))
    (when (re-search-forward "\\[[^]\n]+\\](<a href=" nil t)
      (user-error "Citation preview export still contains Markdown links"))))

;; Adapted from lists.gnu.org/archive/html/emacs-orgmode/2011-06/msg00716.html
(defun org-extras-link-get-thing-at-point (arg)
  "When point is on org link, extract object, as defined by ARG."
  (when (org-in-regexp org-link-bracket-re 1)
    (kill-new (org-link-unescape (match-string-no-properties arg)))))

(defun org-extras-link-get-link-at-point ()
  "When point is on org link, extract link.
The extracted link includes both the URL and the description."
  (interactive)
  (org-extras-link-get-thing-at-point 0))

(defun org-extras-link-get-url-at-point ()
  "When point is on org link, extract URL."
  (interactive)
  (org-extras-link-get-thing-at-point 1))

(defun org-extras-link-get-description-at-point ()
  "When point is on org link, extract description."
  (interactive)
  (org-extras-link-get-thing-at-point 2))

;; emacs.stackexchange.com/a/10714/32089
(defun org-extras-remove-link ()
  "Replace an org link by its description or, if empty, its address."
  (interactive)
  (if (org-in-regexp org-link-bracket-re 1)
      (save-excursion
	(let ((remove (list (match-beginning 0) (match-end 0)))
	      (description
	       (if (match-end 2)
		   (match-string-no-properties 2)
		 (match-string-no-properties 1))))
	  (apply 'delete-region remove)
	  (insert description)))))

(defun org-extras-insert-todo-subheading-after-body ()
  "Insert an org subheading at the end of the current subtree."
  (interactive)
  (save-restriction
    (org-narrow-to-subtree)
    (outline-hide-subtree)
    (outline-show-entry)
    (goto-char (point-max))
    (org-beginning-of-line)
    (org-insert-todo-heading nil t)
    (org-do-demote)))

(defun org-extras-insert-subheading ()
  "Insert an org subheading at the end of the current subtree.
If the subtree contains other subheadings, insert it above them."
  (interactive)
  (save-restriction
    (org-narrow-to-subtree)
    (outline-next-visible-heading 1)
    (left-char)
    (newline)
    (org-insert-heading)
    (org-do-demote)))

;; Adapted from hungyi.net/posts/org-mode-subtree-contents
(defun org-extras-get-heading-contents ()
  "Get the content text of the heading at point and add it to the `kill-ring'.
Excludes the heading itself and any child subtrees."
  (if (org-before-first-heading-p)
      (message "Not in or on an org heading")
    (save-excursion
      ;; If inside heading contents, move the point back to the heading
      ;; otherwise `org-agenda-get-some-entry-text' won't work.
      (unless (org-at-heading-p) (org-previous-visible-heading 1))
      (let ((contents (substring-no-properties
		       (org-agenda-get-some-entry-text
			(point-marker)
			most-positive-fixnum))))
	contents))))

(defun org-extras-copy-heading-contents ()
  "Copy the content text of the heading at point to the `kill-ring'."
  (interactive)
  (let ((contents (org-extras-get-heading-contents)))
    (if (string= contents "")
	(message "Heading is empty.")
      (message "Copied heading")
      (kill-new contents))))

(defun org-extras-copy-heading-name ()
  "Copy the name of the heading at point to the `kill-ring'."
  (interactive)
  (kill-new (org-entry-get nil "ITEM")))

;; reddit.com/r/emacs/comments/e4jnlj/how_to_create_a_word_counter_that_counts_words_in/f9e3796
;; consider replacing with https://emacs.stackexchange.com/questions/69924/count-words-under-subtree-ignoring-the-properties-drawer-and-the-subheading
(defun org-extras-count-words ()
  "Count words in region if active; otherwise count words in current subtree."
  (interactive)
  (if (use-region-p)
      (funcall-interactively #'count-words-region (region-beginning) (region-end))
    (org-with-wide-buffer
     (cl-loop for (lines words characters)
	      in (org-map-entries
		  (lambda ()
		    (org-end-of-meta-data 'full)
		    (let ((end (org-entry-end-position)))
		      (list (count-lines (point) end)
			    (count-words (point) end)
			    (- end (point)))))
		  nil 'tree)
	      sum lines into total-lines
	      sum words into total-words
	      sum characters into total-characters
	      finally return (let ((message (format "Subtree \"%s\" has %s lines, %s words, and %s characters."
						    (org-get-heading t t) total-lines total-words total-characters)))
			       (kill-new (number-to-string total-words))
			       (message message)
			       message)))))

(defun org-extras-jump-to-first-heading ()
  "Move point to the beginning of the first org heading in the current buffer."
  (interactive)
  (widen)
  (goto-char (point-min))
  (org-next-visible-heading 1))

(defvar browse-url-handlers)
(defun org-extras-super-return ()
  "Call a special form of RET.
When `org-return-follows-link' is non-nil and point is on a link, call
`org-open-at-point' and set `browse-url-browser-function' to
`eww-browse-url'.  Otherwise call `org-return'."
  (interactive)
  (if (and org-return-follows-link
	   (org-in-regexp org-link-any-re nil t))
      (let ((browse-url-browser-function 'eww-browse-url)
	    (browse-url-handlers nil))
	(org-open-at-point))
    (org-return)))

(autoload 'simple-extras-pandoc-convert "simple-extras")
(defun org-extras-paste-with-conversion ()
  "Convert the contents of the system clipboard to Org Mode using Pandoc.
This command will convert from HTML if the clipboard contains HTML, and from
Markdown otherwise.

See also `markdown-mode-extras-paste-with-conversion'.  For the reverse process,
use `ox-clip-formatted-copy'."
  (interactive)
  (let ((output (simple-extras-pandoc-convert "org" "markdown")))
    (insert
     (with-temp-buffer
       (insert output)
       (dolist (regexp '(("^\\\\\\\\" . "")
			 ("\\\\\\\\$" . "")
			 (" " . " ")))
	 (goto-char (point-min))
	 (while (re-search-forward (car regexp) nil t)
	   (replace-match (cdr regexp) nil nil)))
       (buffer-string)))))

(defun org-extras-paste-image ()
  "Take the contents of the system clipboard and paste it as an image."
  (interactive)
  (if (executable-find "pngpaste")
      (let* ((counter 1))
	(while (file-exists-p (org-extras-make-image-filename counter))
	  (setq counter (1+ counter)))
	(let ((filename (org-extras-make-image-filename counter)))
	  (call-process-shell-command (format "pngpaste %s" (shell-quote-argument filename)))
	  (let ((caption (read-string "Caption: ")))
	    (unless (string-empty-p caption)
	      (insert (format "#+CAPTION: %s \n" caption))))
	  (insert (format "[[file:%s]]" filename))
	  (org-display-inline-images)))
    (user-error "`pngpaste' not found; please install it (e.g. `brew install pngpaste')")))

(defun org-extras-make-image-filename (count)
  "Make a unique filename for an image based on COUNT."
  (concat paths-dir-org-images
	  (org-id-get nil 'create)
	  (format "-%03d.png" count)))

(defun org-extras-inline-images (&optional arg)
  "Enable or disable the display of inline images.
If called interactively, toggle the display of inline images.  If the prefix
argument is negative, disable the display of inline images; otherwise, enable
it.

If called from Lisp, toggle the display of inline images if ARG is `toggle'.
Enable the display of inline images if ARG is nil, omitted, or is a positive
number.  Disable the mode if ARG is a negative number."
  (interactive "P")
  (when (or (and (called-interactively-p 'interactive) (not arg))
	    (eq arg 'toggle))
    (setq arg
	  (if (org--inline-image-overlays) -1 1)))
  (if (and arg (< arg 0))
      (org-remove-inline-images)
    (org-display-inline-images)))

;; The following functions produce a count of the TODOs added
;; or removed from all agenda files in the last day:
;; https://200ok.ch/posts/2022-12-06_how_much_did_you_get_done_today.html
(defun org-extras-count-lines-with-expression (s exp)
  "Count the number of lines in the string S that contain the regexp EXP."
  (let ((count 0))
    (mapc (lambda (line)
	    (when (string-match-p exp line)
	      (setq count (+ 1 count))))
	  (split-string s "\n"))
    count))

(defun org-extras-productivity-of-the-day ()
  "Compute productivity of the day."
  (seq-reduce
   (lambda (acc it)
     (let* ((folder (file-name-directory it))
	    (file (file-name-nondirectory it))
	    (base-cmd (concat "cd "
			      (shell-quote-argument folder)
			      "; git log --since=midnight -p "
			      (shell-quote-argument file)
			      "| grep TODO"))
	    (changed (shell-command-to-string base-cmd))
	    (added (org-extras-count-lines-with-expression changed "^\\+"))
	    (removed (org-extras-count-lines-with-expression changed "^\\-")))
       (cons (+ (car acc) added)
	     (- (cdr acc) removed))))
   org-agenda-files
   '(0 . 0)))

;;;;; org-agenda

(defvar org-extras-agenda-switch-to-agenda-current-day-timer nil
  "Timer to switch to agenda of current day.")

(declare-function window-extras-split-if-unsplit "window-extras")
(declare-function winum-select-window-1 "winum")

(defun org-extras-reset-org-element-caches ()
  "Reset Org element caches for live Org file buffers."
  (dolist (buf (org-buffer-list 'files))
    (with-current-buffer buf
      (org-element-cache-reset))))

;;;###autoload
(defun org-extras-agenda-switch-to-agenda-current-day ()
  "Open agenda in left window, creating it if necessary."
  (interactive)
  (window-extras-split-if-unsplit)
  (winum-select-window-1)
  (let ((agenda "*Org Agenda(a)*"))
    (if (get-buffer agenda)
	(switch-to-buffer agenda)
      (org-extras-agenda-toggle-anniversaries t)
      ;; Reset element caches to prevent "Invalid search bound" errors
      ;; from stale caches (e.g. after external file modifications by
      ;; Dropbox sync).
      (org-extras-reset-org-element-caches)
      (org-extras-with-suppressed-agenda-file-opening-hooks
       (lambda ()
         (org-agenda nil "a"))))))

;;;###autoload
(defun org-extras-agenda-maintain-current-day ()
  "Maintain today's agenda state without creating or displaying an agenda.
Enable anniversary display without an interactive ID lookup.  Refresh the
daily agenda only when its buffer already exists and is in `org-agenda-mode'."
  (org-extras-with-suppressed-agenda-file-opening-hooks
   (lambda ()
     (when org-extras-bbdb-anniversaries-heading
       (org-extras--agenda-update-anniversaries t t))
     (when-let ((agenda (get-buffer "*Org Agenda(a)*")))
       (with-current-buffer agenda
         (when (derived-mode-p 'org-agenda-mode)
           (org-agenda-redo)))))))

(defvar buffer-face-mode-hook)

(defconst org-extras--agenda-file-opening-functions
  '(cape-enable-completions
    copilot-extras-enable-conditionally
    jinx-mode
    org-appear-mode
    org-indent-mode
    org-indent-pixel--maybe-activate
    org-indent-pixel-mode
    org-modern-indent-mode
    org-table-wrap-mode
    org-tidy-mode
    simple-extras-visual-line-mode-enhanced
    variable-pitch-mode)
  "Interactive setup functions to suppress during agenda file scans.")

(defvar org-extras--agenda-opening-files nil
  "Non-nil while agenda file setup is suppressed.")

(defvar-local org-extras--agenda-setup-pending nil
  "Non-nil when an agenda-opened buffer needs normal file setup.")

(defun org-extras-with-suppressed-agenda-file-opening-hooks (fn)
  "Call FN with interactive file setup deferred until first display.
Agenda scans retain cheap setup; displayed files receive normal mode hooks,
local variables and file hooks without rereading their contents."
  (unwind-protect
      (let ((org-extras--agenda-opening-files t)
            (change-major-mode-after-body-hook
             (org-extras--agenda-filter-file-opening-hook
              change-major-mode-after-body-hook))
            (find-file-hook '(org-extras--agenda-defer-buffer-setup))
            (org-mode-hook
             (org-extras--agenda-filter-file-opening-hook org-mode-hook))
            (org-startup-indented nil)
            (enable-local-variables nil)
            (outline-mode-hook
             (org-extras--agenda-filter-file-opening-hook outline-mode-hook))
            (text-mode-hook
             (org-extras--agenda-filter-file-opening-hook text-mode-hook))
            (buffer-face-mode-hook
             (and (boundp 'buffer-face-mode-hook)
                  (org-extras--agenda-filter-file-opening-hook
                   buffer-face-mode-hook))))
        (org-extras--with-ignored-agenda-file-opening-functions fn))
    (unless org-extras--agenda-opening-files
      (walk-windows #'org-extras--agenda-finish-buffer-setup 'nomini 'visible))))

(defun org-extras--agenda-defer-buffer-setup ()
  "Arrange normal file setup when this agenda-opened Org buffer is displayed."
  (when (derived-mode-p 'org-mode)
    (setq org-extras--agenda-setup-pending t)
    (add-hook 'window-buffer-change-functions
              #'org-extras--agenda-finish-buffer-setup nil t)))

(defun org-extras--agenda-finish-buffer-setup (window)
  "Complete deferred file setup for the Org buffer displayed in WINDOW."
  (when (window-live-p window)
    (org-extras--agenda-finish-setup-in (window-buffer window))))

(defun org-extras--agenda-finish-setup-in (buffer)
  "Complete the deferred file setup of BUFFER, if it still awaits it.
A clone made by `make-indirect-buffer' inherits the pending setup but
visits no file: `normal-mode' would put it in Fundamental mode, so the
setup stays owed to its base buffer."
  (with-current-buffer buffer
    (when (and org-extras--agenda-setup-pending
               (not org-extras--agenda-opening-files))
      (setq org-extras--agenda-setup-pending nil)
      (remove-hook 'window-buffer-change-functions
                   #'org-extras--agenda-finish-buffer-setup t)
      (unless (buffer-base-buffer)
        (save-excursion
          (save-restriction
            (widen)
            (normal-mode t)
            (run-hooks 'find-file-hook)))))))

(defun org-extras--agenda-finish-setup-before-clone (base-buffer &rest _)
  "Complete the deferred setup of BASE-BUFFER before it is cloned.
A clone made by `make-indirect-buffer' copies the state of its base,
and is shown in place of it, as in a preview: without this, it would
show the base without its fonts, wrapping and indentation, and the
base would never be displayed to receive them."
  (when-let* ((buffer (get-buffer base-buffer)))
    (org-extras--agenda-finish-setup-in buffer)))

(advice-add 'make-indirect-buffer :before
            #'org-extras--agenda-finish-setup-before-clone)

(defun org-extras--agenda-filter-file-opening-hook (hook)
  "Return HOOK without agenda file-opening setup functions."
  (cl-remove-if #'org-extras--agenda-file-opening-function-p hook))

(defun org-extras--agenda-file-opening-function-p (function)
  "Return non-nil when FUNCTION should be skipped in agenda scans."
  (memq function org-extras--agenda-file-opening-functions))

(defun org-extras--with-ignored-agenda-file-opening-functions (fn)
  "Call FN with agenda file-opening setup functions ignored."
  (org-extras--with-ignored-functions
   fn
   (cl-remove-if-not #'fboundp org-extras--agenda-file-opening-functions)))

(defun org-extras--with-ignored-functions (fn functions)
  "Call FN with FUNCTIONS temporarily rebound to `ignore'."
  (if functions
      (let ((function (car functions)))
        (cl-letf (((symbol-function function) #'ignore))
          (org-extras--with-ignored-functions fn (cdr functions))))
    (funcall fn)))

(defun org-extras-agenda-goto-and-start-clock ()
  "Go to the Org entry for the item at point and start the clock there.
This must be called from an Org agenda buffer.  It first checks if the point is
on a valid agenda item.  If so, it navigates to the source Org file location
using the item's marker, then starts the clock on that item using
`org-clock-in'.  If the point is not on a valid item, it signals a user error."
  (interactive)
  (unless (derived-mode-p 'org-agenda-mode)
    (user-error "Not in an Org agenda buffer"))
  (let ((marker (org-get-at-bol 'org-marker)))
    (unless marker
      (user-error "Point is not on a line with an Org agenda item marker"))
    (let ((origin-buffer (current-buffer))
          (target-buffer (marker-buffer marker))
          (target-pos (marker-position marker)))
      (unless (and target-buffer (buffer-live-p target-buffer) target-pos)
        (if (y-or-n-p "Agenda item marker is invalid (stale agenda?).  Refresh agenda? ")
            (progn
              (org-agenda-redo)
              (user-error "Agenda refreshed.  Please try the command again"))
          (user-error "Agenda item marker is invalid or points to a dead buffer/position")))
      (condition-case err
          (call-interactively #'org-agenda-goto)
        (error (message "Error during org-agenda-goto: %s" err)
               (signal (car err) (cdr err))))
      (unless (eq origin-buffer (current-buffer))
        (when (org-at-heading-p)
          (org-clock-in))))))

(defun org-extras-agenda-done-and-next ()
  "Temporary command to address bug when setting status via `org-agenda-todo'."
  (interactive)
  (org-agenda-todo "DONE")
  (org-agenda-next-line))

(defun org-extras-agenda-postpone-and-next ()
  "Postpone task at point by one day and move to next task."
  (interactive)
  (org-agenda-date-later 1)
  (org-agenda-next-line))

(defun org-extras-unhighlight ()
  "Interactive version of `org-unhighlight'."
  (interactive)
  (org-unhighlight))

(defun org-extras-agenda-switch-to-dwim ()
  "Open the file at point or go to timer, based on `org-agenda' log state.
When point is on an agenda log line, go to that line and position in the
corresponding file.  Else, open the file."
  (interactive)
  (if org-agenda-show-log
      (ignore-errors (call-interactively 'org-clock-convenience-goto-ts))
    (org-agenda-switch-to)))

;; this comments out the line "%%(org-bbdb-anniversaries-future 1)"
;; in `calendar.org', which is the only way I found to hide
;; anniversaries temporarily from the agenda
;; for context, see https://orgmode.org/manual/Weekly_002fdaily-agenda.html
(declare-function org-roam-extras-id-goto "org-roam-extras")
(defun org-extras-agenda-toggle-anniversaries (&optional just-enable)
  "Toggle display of BBDB birthdays in the agenda.
If JUST-ENABLE is non-nil, always enable the display of birthdays."
  (interactive)
  (when org-extras-bbdb-anniversaries-heading
    (org-extras--agenda-update-anniversaries just-enable)
    (unless just-enable
      (org-agenda-redo))))

(defun org-extras--agenda-update-anniversaries
    (just-enable &optional no-interactive-fallback)
  "Update the BBDB anniversary line.
If JUST-ENABLE is non-nil, only insert the anniversary line when it is absent.
When NO-INTERACTIVE-FALLBACK is non-nil, signal an error if the heading is not
in the Org ID database instead of navigating to it interactively."
  (if-let* ((location (org-id-find org-extras-bbdb-anniversaries-heading))
            (file (car location))
            (pos (cdr location)))
      (org-extras--agenda-with-anniversary-buffer
       file pos
       (lambda ()
         (org-extras--agenda-update-anniversaries-in-current-buffer just-enable)))
    (if no-interactive-fallback
        (error "Anniversary heading is missing from the Org ID database: %s"
               org-extras-bbdb-anniversaries-heading)
      (save-window-excursion
        (org-roam-extras-id-goto org-extras-bbdb-anniversaries-heading)
        (org-extras--agenda-update-anniversaries-in-current-buffer
         just-enable)))))

(defun org-extras--agenda-with-anniversary-buffer (file pos fn)
  "Visit FILE at POS for anniversary maintenance and call FN.
When FILE is not already visiting, open it with presentation hooks suppressed,
save any changes, then kill the temporary visiting buffer."
  (let* ((visiting (find-buffer-visiting file))
         (buffer (or visiting
                     (org-extras-with-suppressed-agenda-file-opening-hooks
                      (lambda ()
                        (find-file-noselect file))))))
    (unwind-protect
        (with-current-buffer buffer
          (save-restriction
            (widen)
            (goto-char pos)
            (funcall fn))
          (unless visiting
            (save-buffer)))
      (unless visiting
        (kill-buffer buffer)))))

(defun org-extras--agenda-update-anniversaries-in-current-buffer (just-enable)
  "Update anniversary line in the current buffer.
If JUST-ENABLE is non-nil, only insert the anniversary line when it is absent."
  (org-narrow-to-subtree)
  (goto-char (point-min))
  (org-end-of-meta-data t)
  (if (looking-at "%%")
      (unless just-enable
	(delete-line))
    (insert "%%(org-bbdb-anniversaries-future 1)\n")))

(defun org-extras-agenda-toggle-log-mode ()
  "Toggle `org-agenda-log-mode' and `org-agenda-log-mode-items'."
  (interactive)
  (org-agenda-log-mode 'clockcheck))

;;;;; track-changes workaround (Emacs 30+)

;; In Emacs 30+, `org-fold' manipulates text properties in ways that leave
;; `track-changes' internal state inconsistent, triggering assertion failures
;; during normal editing in org buffers.  Rather than inhibiting modification
;; hooks (which makes things worse by causing track-changes to miss changes),
;; we catch the assertion errors at their source.
(defun org-extras--suppress-track-changes-assertion (orig-fun &rest args)
  "Call ORIG-FUN with ARGS, suppressing `track-changes' assertion errors.
In Emacs 30+, `org-fold' can leave `track-changes' in an inconsistent state,
causing assertion failures during normal editing.  Suppress these to prevent
them from interrupting the user.  We bind `debug-on-error' to nil so the
debugger does not intercept the error before `condition-case' can handle it."
  (let ((debug-on-error nil))
    (condition-case nil
        (apply orig-fun args)
      (cl-assertion-failed nil))))

(advice-add 'track-changes--before :around #'org-extras--suppress-track-changes-assertion)
(advice-add 'track-changes--after :around #'org-extras--suppress-track-changes-assertion)

;;;;; org-capture

(defvar org-capture-plist)
(declare-function org-web-tools-insert-link-for-url "org-web-tools")
(declare-function org-extras-web-tools--org-title-for-url "org-web-tools")
(declare-function youtube-dl "youtube-dl")
(declare-function org-roam-tag-remove "org-roam")
(declare-function org-roam-tag-add "org-roam")
(declare-function files-extras-show-buffer-name "file-extras")
(declare-function files-extras-switch-to-alternate-buffer "files-extras")
(declare-function simple-extras-slugify "simple-extras")
(defun org-extras-capture-before-finalize-hook-function ()
  "Define behavior of `org-capture-before-finalize-hook'."
  (pcase (plist-get org-capture-plist :key)
    ("l"
     (org-align-tags)
     (ispell-change-dictionary "english"))
    ("la"
     (save-window-excursion
       (files-extras-switch-to-alternate-buffer)
       (org-extras-jump-to-first-heading)
       (widen)
       (org-narrow-to-subtree)
       (let ((org-use-tag-inheritance))
	 (org-roam-tag-remove '("unprocessed" "empty" "leo" "unpublished"))
	 (org-roam-tag-add '("leo")))
       (files-extras-show-buffer-name))
     (goto-char 0)
     (search-forward "Procesar ")
     (insert (format "~%s~" (current-kill 0))))
    ("le"
     (save-window-excursion
       (files-extras-switch-to-alternate-buffer)
       (files-extras-show-buffer-name))
     (goto-char 0)
     (search-forward "Renombrar ")
     (insert (concat "~" (current-kill 0) "~ ")))
    ;; Add link to open Slack message externally.
    ("s"
     (org-narrow-to-subtree)
     (let ((url (replace-regexp-in-string
		 "emacs-slack:[_[:digit:][:alnum:]]\\{11\\}&\\([_[:digit:][:alnum:]]\\{11\\}\\)&ts:\\([[:digit:]]\\{10\\}\\)\\.\\([[:digit:]]\\{6\\}\\)"
		 "https://samotsvety.slack.com/archives/\\1/p\\2\\3"
		 (plist-get org-store-link-plist :link))))
       (goto-char (point-max))
       (insert (format "[[%s][external link]]" url))))
    ("tmt"
     (org-web-tools-insert-link-for-url (current-kill 0)))
    ("v"
     (org-do-demote))
    ("y"
     (youtube-dl (current-kill 0)
		 :directory paths-dir-downloads
		 :destination (simple-extras-slugify
			       (org-extras-web-tools--org-title-for-url))))))

;;;;; org-clock

(declare-function crux-smart-open-line-above "crux")
(defun org-extras-new-clock-entry-today (begin end)
  "Insert a new clock entry with today's date, prompting for BEGIN and END times."
  (interactive "sTime begins: \nsTime ends: ")
  (org-extras-jump-to-latest-clock-entry)
  (crux-smart-open-line-above)
  (let ((today (format-time-string "%Y-%m-%d %a" (current-time))))
    (insert (format "CLOCK: [%s %s]--[%s %s]" today begin today end)))
  (org-evaluate-time-range))

(defun org-extras-time-stamp-active-current-time ()
  "Insert an active timestamp with the current date and time."
  (interactive)
  (org-time-stamp '(16)))

(defun org-extras-time-stamp-inactive-current-time ()
  "Insert an inactive timestamp with the current date and time."
  (interactive)
  (org-time-stamp '(16) t))

(defun org-extras-time-stamp-active-current-date ()
  "Insert an active timestamp with the current date."
  (interactive)
  (org-insert-time-stamp (current-time) nil))

(defun org-extras-time-stamp-inactive-current-date ()
  "Insert an inactive timestamp with the current date."
  (interactive)
  (org-insert-time-stamp (current-time) nil t))

(defun org-extras-jump-to-latest-clock-entry ()
  "Jump to most recent clock entry for org heading at point."
  (interactive)
  (visible-mode)
  (org-extras-show-logbook)
  (org-back-to-heading)
  (re-search-forward "CLOCK: \\[\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\) \\([A-Za-z]\\{3\\}\\) \\([0-9]\\{2\\}:\\)" nil t))

(defun org-extras-clock-report-insert (start-date end-date scope)
  "Insert an org clock report for the period between START-DATE and END-DATE.
SCOPE is the scope of the report, and can be `agenda', `file', or `subtree'."
  (interactive
   (list (org-read-date nil nil nil "Start date: ")
	 (org-read-date nil nil nil "End date: ")
	 (org-completing-read "Scope: " '("agenda" "file" "subtree"))))
  (let ((range (if (string= start-date end-date)
		   (format ":block \"%s\"" start-date)
		 (format ":tstart \"%s\" :tend \"%s\"" start-date end-date))))
    (insert (format org-extras-clock-report-parameters scope range))
    (org-clock-report)))

(defun org-extras-delete-headings-without-logbook ()
  "Delete all headings in the current buffer that do not have a logbook."
  (interactive)
  (when (y-or-n-p "Delete all headings without logbook in the current buffer? ")
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^\\*+ .*$" nil t)
	(unless (save-excursion
		  (re-search-forward ":LOGBOOK:" (save-excursion (outline-next-heading) (point)) t))
	  (let ((end (save-excursion (or (outline-next-heading) (point-max)))))
	    (delete-region (line-beginning-position) end)))))))

(defvar simple-extras-slugify)
(defvar org-clock-clocktable-formatter)
(defun org-extras-clocktable-sorter (ipos tables params)
  "Sort clocktable tables by time.
IPOS, TABLES and PARAMS are required by the formatter function."
  (setq tables (cl-sort tables (lambda (table1 table2) (> (nth 1 table1) (nth 1 table2)))))
  (funcall (or org-clock-clocktable-formatter 'org-clocktable-write-default) ipos tables params))

;;;;;; add meeting participants

(defconst org-extras-particiants-introducer "Participants: "
  "String that introduces a list of participants in an org heading.")

(defun org-extras-clock-in-add-participants (&optional _ _)
  "When clocking in, prompt for participants and add them to the current heading."
  (when (and (org-entry-get (point) "calendar-id")
	     (or (null org-extras-clock-in-add-participants-exclude)
		 (not (string-match
		       org-extras-clock-in-add-participants-exclude
		       (org-get-heading t t t t)))))
    (unless (org-extras-heading-has-participans-p)
      (org-extras-add-participants))))

(declare-function org-roam-extras-get-people "org-roam-extras")
(defun org-extras-add-participants ()
  "Prompt for participants and add them to the current heading."
  (interactive)
  (let* ((nodes (org-roam-extras-get-people))
         (options (mapcar (lambda (node)
                            "Create alist of (title . id) for completion."
                            (cons (car node) (cadr node)))
                          nodes))
         (titles (completing-read-multiple org-extras-particiants-introducer
					   (mapcar #'car options) nil t))
         (links (mapcar (lambda (title)
                          "Create links for each selected participant."
                          (let ((id (cdr (assoc title options))))
                            (org-link-make-string (concat "id:" id) title)))
                        titles))
         (formatted-links (string-join links ", ")))
    (when links
      (org-back-to-heading 'invisible-ok)
      (org-end-of-meta-data 'full)
      (insert (concat org-extras-particiants-introducer formatted-links))
      (newline))))

(defun org-extras-heading-has-participans-p ()
  "Return t iff the current heading has a list of participants."
  (org-back-to-heading 'invisible-ok)
  (save-excursion
    (org-end-of-meta-data 'full)
    (looking-at org-extras-particiants-introducer)))

(advice-add 'org-clock-in :after #'org-extras-clock-in-add-participants)

;;;;; font-lock

(defun org-extras-fontify-nested-src-blocks (limit)
  "Fontify source blocks nested inside other Org blocks.
`org-fontify-meta-lines-and-blocks-1' skips inner blocks when
processing an outer block such as #+begin_details, because it
marks the entire outer block body with `font-lock-fontified'.
This function finds #+begin_src lines that lack the
`org-block-begin-line' face and fontifies them.  Search up to LIMIT."
  (let ((case-fold-search t))
    (while (re-search-forward "^[ \t]*\\(#\\+begin_src\\)\\(?: \\(\\S-+\\)\\)?" limit t)
      (unless (eq (get-text-property (match-beginning 1) 'face) 'org-block-begin-line)
        (let* ((lang (or (match-string-no-properties 2) ""))
               (beg (match-beginning 0))
               (bol-after (line-beginning-position 2))
               (end-of-beginline (match-end 0)))
          (when (re-search-forward
                 (concat "^[ \t]*#\\+end_src\\b")
                 nil t)
            (let* ((beg-of-endline (match-beginning 0))
                   (end-of-endline (match-end 0))
                   (block-end beg-of-endline))
              (with-silent-modifications
                (add-text-properties
                 beg end-of-endline
                 '(font-lock-fontified t font-lock-multiline t))
                (when org-src-fontify-natively
                  (save-match-data
                    (org-src-font-lock-fontify-block lang bol-after block-end))
                  (add-text-properties bol-after block-end '(src-block t)))
                (add-text-properties
                 beg (if org-fontify-whole-block-delimiter-line bol-after end-of-beginline)
                 '(face org-block-begin-line))
                (add-text-properties
                 beg-of-endline
                 (if org-fontify-whole-block-delimiter-line
                     (min (point-max) (1+ end-of-endline))
                   (min (point-max) end-of-endline))
                 '(face org-block-end-line)))))))))
  nil)

(defun org-extras-enable-nested-src-block-fontification ()
  "Enable fontification of source blocks nested inside other blocks.
Adds `org-extras-fontify-nested-src-blocks' to the buffer-local
`font-lock-keywords' and triggers refontification."
  (font-lock-add-keywords nil '((org-extras-fontify-nested-src-blocks)) 'append)
  (when font-lock-mode
    (font-lock-flush)))

;;;;; org-cycle

(defun org-extras-cycle-global (&optional arg)
  "Cycle the global visibility, hiding archived subtrees.
With `C-u' prefix ARG, switch to startup visibility.  With a
numeric prefix, show all headlines up to that level."
  (interactive)
  (org-cycle-global arg)
  (org-cycle-hide-archived-subtrees 'all))

;;;;; org-fold

;;;###autoload
(defun org-extras-fold-show-all-headings ()
  "Show contents of all headings in buffer, except archives."
  (org-fold-show-all '(headings))
  (org-cycle-hide-archived-subtrees 'all))

(defun org-extras-show-properties ()
  "Show all `org-mode' property drawers hidden by org-hide-properties."
  (interactive)
  (remove-overlays (point-min) (point-max) 'hidden-prop-drawer t)
  (put 'org-toggle-properties-hide-state 'state 'shown))

(defun org-extras-show-logbook ()
  "Show all `org-mode' logbook drawers hidden by org-hide-properties."
  (interactive)
  (remove-overlays (point-min) (point-max) 'hidden-logbook-drawer t)
  (put 'org-toggle-logbook-hide-state 'state 'shown))

;;;;; org-id

(defvar gptel-extras-dir)
(defun org-extras-id-auto-add-ids-to-headings-in-file ()
  "Add IDs to all headings in the current file missing them.
To exclude directories, files or headings, customize
`org-extras-id-auto-add-excluded-directories',
`org-extras-id-auto-add-excluded-files',
`org-extras-id-auto-add-excluded-headings'.  You can also exclude individual
files by setting the value of the file-local variable
`org-extras-id-auto-add-exclude-file' to t, and can make the function add IDs to
only level-1 headings in files in specified directories by customizing
`org-extras-id-auto-add-level-1-dirs'."
  (when (org-extras-id-auto-add-eligible-buffer-p)
    (org-map-entries #'org-extras-id-auto-add-id-to-entry
		     (when (org-extras-id-file-under-any-p
			    (buffer-file-name) org-extras-id-auto-add-level-1-dirs)
		       "LEVEL=1"))))

(defun org-extras-id-auto-add-eligible-buffer-p ()
  "Return non-nil if the current buffer may receive automatic heading IDs."
  (when-let* ((file (buffer-file-name)))
    (and (derived-mode-p 'org-mode)
	 (org-extras-id-file-under-any-p file (org-extras-org-directories))
	 (not buffer-read-only)
	 (not org-extras-id-auto-add-exclude-file)
	 (not (org-extras-buffer-edit-unsafe-p))
	 (not (org-extras-id-file-under-any-p
	       file org-extras-id-auto-add-excluded-directories))
	 (not (org-extras-id-file-matches-excluded-regexp-p file))
	 (not (or (eq org-extras-id-auto-add-excluded-files t)
		  (and (listp org-extras-id-auto-add-excluded-files)
		       (member file org-extras-id-auto-add-excluded-files)))))))

(defun org-extras-id-file-under-any-p (file directories)
  "Return non-nil if FILE sits inside any of DIRECTORIES, at any depth.
FILE's own directory used to be compared against DIRECTORIES with `member',
which matched a listed directory's own files but none of its subdirectories.
That left 710 files under \"anki/elisp\" eligible for IDs while \"anki\" itself
was listed as excluded, and it is why the list had grown entries such as
\"tlon/fede/archive\" that a recursive test makes redundant."
  (seq-some (lambda (directory) (file-in-directory-p file directory)) directories))

(defun org-extras-org-directories ()
  "Return `org-directory' followed by `paths-dirs-org-additional'."
  (cons org-directory paths-dirs-org-additional))

(defun org-extras-org-files ()
  "Return the Org files under every directory in `org-extras-org-directories'.
Directories that do not exist are skipped."
  (mapcan (lambda (directory)
            (when (file-directory-p directory)
              (directory-files-recursively directory "\\.org\\'")))
          (org-extras-org-directories)))

;; Mark these `ox' options special at compile time.  `ox' is not required until
;; the export actually runs, so without these declarations the byte-compiler does
;; not know the symbols are dynamic and quietly compiles the `let' below into
;; lexical bindings, which the exporter never reads.  The manuals were still
;; generated with the wrong options and nothing reported a problem.
(defvar org-export-preserve-breaks)
(defvar org-export-with-title)

;;;###autoload
(defun org-extras-export-manual-to-texinfo ()
  "Export the current buffer to Texinfo with the options a manual needs.
The export options are bound here rather than inherited from the global ones,
because two of the global values are wrong for a manual and were silently
corrupting the generated output.  `org-export-preserve-breaks' is t, and these
manuals write each paragraph as a single long line, so the newline ending every
paragraph became a forced `@*' line break; `org-export-with-title' is nil, which
drops `@title' from the title page.  Any save of any manual reproduced both,
whether or not its Org source had changed at all."
  (require 'ox-texinfo)
  (let ((inhibit-message t)
        (org-export-preserve-breaks nil)
        (org-export-with-title t))
    (org-texinfo-export-to-texinfo)))

;;;###autoload
(defun org-extras-buffer-edit-unsafe-p ()
  "Return non-nil if a change hook should not edit the current buffer yet.
`track-changes-inconsistent-state-p' compares the buffer size a tracker recorded
against the current one.  When no track-changes client has registered in the
buffer the recorded size is nil, so it reports an inconsistency unconditionally
— which is the state of nearly every buffer.  Consulting it directly therefore
suppressed far more than intended: a file visited and saved with no tracker
active never had heading IDs added at all, and so was never indexed by Org Roam.
Postpone only when a tracker really has fallen out of step, or when modification
hooks are inhibited."
  (or inhibit-modification-hooks
      (and (bound-and-true-p track-changes--buffer-size)
           (fboundp 'track-changes-inconsistent-state-p)
           (track-changes-inconsistent-state-p))))

(defun org-extras-id-auto-add-id-to-entry ()
  "Create an ID for the entry at point unless its heading is excluded.
The exclusion is tested per entry.  It used to be tested once per file against
whatever heading point happened to sit on, which meant
`org-extras-id-auto-add-excluded-headings' almost never took effect and headings
it names were given IDs anyway."
  (unless (member (org-get-heading) org-extras-id-auto-add-excluded-headings)
    (org-id-get-create)))

;;;###autoload
(defun org-extras-id-add-missing-ids (&optional files)
  "Add missing heading IDs to FILES and save the ones that changed.
FILES defaults to every Org file in `org-extras-org-directories' that
`org-extras-id-update-excluded-patterns' does not exclude.  Each file is visited
and passed through `org-extras-id-auto-add-ids-to-headings-in-file', so the same
exclusions apply as when saving that file by hand.

`org-extras-id-auto-add-ids-to-headings-in-file' runs from `before-save-hook',
which reaches a file only when it is saved from a buffer.  A file written by
anything else -- an external tool, a script, a pull -- keeps its headings
without IDs, so Org Roam records the file but indexes no node in it, and every
roam-derived view is blind to its contents.  This command reconciles those
files.  Return a plist reporting how many files were scanned, changed and
skipped."
  (interactive)
  (let ((targets (or files (org-extras-id-missing-id-candidates)))
        (changed 0)
        (unchanged 0)
        (errors '()))
    (dolist (file targets)
      (condition-case error
          (if (org-extras-id-add-missing-ids-in-file file)
              (setq changed (1+ changed))
            (setq unchanged (1+ unchanged)))
        (error (push (cons file (error-message-string error)) errors))))
    (when (called-interactively-p 'any)
      (message "Added IDs in %d of %d files, %d failed"
               changed (length targets) (length errors)))
    (list :scanned (length targets) :changed changed :unchanged unchanged
          :errors (nreverse errors))))

(defun org-extras-id-missing-id-candidates ()
  "Return the Org files in `org-extras-org-directories' that may lack IDs.
Files that `org-extras-id-update-excluded-patterns' or
`org-extras-id-auto-add-excluded-directories' rule out are dropped before the
per-file scan, so a directory excluded from automatic IDs is not opened only to
be refused."
  (cl-remove-if-not
   #'org-extras-id-file-may-lack-ids-p
   (cl-remove-if #'org-extras-id-auto-add-excluded-file-p
                 (org-extras-org-files))))

(defun org-extras-id-auto-add-excluded-file-p (file)
  "Return non-nil if FILE is ruled out of automatic ID addition by its path."
  (or (org-extras-id--update-excluded-p file)
      (org-extras-id-file-under-any-p
       file org-extras-id-auto-add-excluded-directories)
      (org-extras-id-file-matches-excluded-regexp-p file)))

(defun org-extras-id-file-matches-excluded-regexp-p (file)
  "Return non-nil if FILE matches `org-extras-id-auto-add-excluded-regexps'."
  (seq-some (lambda (pattern) (string-match-p pattern file))
            org-extras-id-auto-add-excluded-regexps))

(defun org-extras-id-file-may-lack-ids-p (file)
  "Return non-nil if a heading in FILE that should carry an ID does not.
A cheap textual pre-filter, so that `org-extras-id-add-missing-ids' does not
visit thousands of already-complete files.  Only the heading levels FILE is
eligible for are examined, so a file in `org-extras-id-auto-add-level-1-dirs'
is not selected merely because its subheadings have no IDs."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((heading (org-extras-id--eligible-heading-regexp file))
          (incomplete nil))
      (goto-char (point-min))
      (while (and (not incomplete) (re-search-forward heading nil t))
        (unless (org-extras-id--entry-carries-id-p)
          (setq incomplete t)))
      incomplete)))

(defun org-extras-id--eligible-heading-regexp (file)
  "Return the regexp matching the headings of FILE that may receive an ID."
  (if (org-extras-id-file-under-any-p file org-extras-id-auto-add-level-1-dirs)
      "^\\*[ \t]"
    "^\\*+[ \t]"))

(defun org-extras-id--entry-carries-id-p ()
  "Return non-nil if the heading around point declares an ID property.
Only the text up to the next heading of any level is examined, so a drawer
belonging to a child heading is never mistaken for the current heading's."
  (let ((limit (save-excursion
                 (if (re-search-forward "^\\*+[ \t]" nil t)
                     (match-beginning 0)
                   (point-max)))))
    (save-excursion (re-search-forward "^[ \t]*:ID:[ \t]" limit t))))

(defun org-extras-id-add-missing-ids-in-file (file)
  "Add missing heading IDs to FILE, saving it only when something changed.
Return non-nil if FILE was modified.  A file already open in a modified buffer
is left alone, so that unsaved work is never written out as a side effect.
Saving runs `before-save-hook' as usual, so a file that becomes a project by
gaining indexable headings also gains its \"project\" tag."
  (let ((existing (find-buffer-visiting file)))
    (unless (and existing (buffer-modified-p existing))
      (let ((buffer (or existing (find-file-noselect file t))))
        (unwind-protect
            (with-current-buffer buffer
              (org-extras-id-auto-add-ids-to-headings-in-file)
              (when (buffer-modified-p)
                (save-buffer)
                t))
          (unless existing (kill-buffer buffer)))))))

(defun org-extras--id-update-warning-handler (level message &rest args)
  "Run `org-extras-id-find-duplicate-ids' when duplicate IDs are found.
This function is intended to be used as an advice for `display-warning' when
running `org-id-update-id-locations'.  It checks if the warning LEVEL is `emacs'
and if the MESSAGE contains \"duplicate IDs found\". ARGS are additional
arguments passed to the format function."
  (when (and (eq level 'emacs)
             (string-match-p "duplicate IDs found" (apply #'format message args)))
    (org-extras-id-find-duplicate-ids)))

(defun org-extras--inhibit-modification-hooks (orig-fun &rest args)
  "Call ORIG-FUN with ARGS while inhibiting modification hooks.
This prevents `org-modern-indent' and `org-indent' from triggering
`org-element-at-point' when `org-id-update-id-locations' reads org files,
which otherwise causes a cascading O(n*m) freeze."
  (let ((inhibit-modification-hooks t))
    (apply orig-fun args)))

(advice-add 'org-id-update-id-locations :around #'org-extras--inhibit-modification-hooks)

(defun org-extras--memoize-file-truename (orig-fun &rest args)
  "Call ORIG-FUN with ARGS while memoizing `file-truename'.
`org-id-update-id-locations' calls `file-truename' on every file,
and each call recursively resolves symlink components through
`tramp-completion-file-name-handler'.  In Google Drive trees with
many symlinked paths sharing common prefixes, caching the results
eliminates redundant filesystem and regex overhead."
  (let ((cache (make-hash-table :test #'equal))
        (real-file-truename (symbol-function 'file-truename)))
    (cl-letf (((symbol-function 'file-truename)
               (lambda (filename &optional counter prev-dirs)
                 (or (gethash filename cache)
                     (puthash filename
                              (funcall real-file-truename filename counter prev-dirs)
                              cache)))))
      (apply orig-fun args))))

(advice-add 'org-id-update-id-locations :around #'org-extras--memoize-file-truename)

(defun org-extras--id-update-one-name-per-file (orig-fun &rest args)
  "Call ORIG-FUN with ARGS while giving each existing file a single name.
`org-id-update-id-locations' gathers files from several sources and
deduplicates them by `file-truename', which keeps letter case.  On a
case-insensitive volume two spellings of one path, such as an old one
left behind by a folder rename, both survive, so the file is scanned
twice and every ID in it is reported as a duplicate.  While ORIG-FUN
runs, `file-truename' gives each existing file that Org gathers the
first name it returned for that file's device and inode, so the first
source to name a file decides the name recorded."
  (let ((names (make-hash-table :test #'equal))
        (real-file-truename (symbol-function 'file-truename)))
    (cl-letf (((symbol-function 'file-truename)
               (lambda (filename &optional counter prev-dirs)
                 (let ((truename (funcall real-file-truename
                                          filename counter prev-dirs)))
                   (if counter
                       truename
                     (org-extras-id--first-name truename names))))))
      (apply orig-fun args))))

(advice-add 'org-id-update-id-locations :around #'org-extras--id-update-one-name-per-file)

(defun org-extras--id-update-skip-excluded (orig-fun &optional files silent)
  "Call ORIG-FUN with FILES and SILENT, skipping excluded files in every source.
Files matching `org-extras-id-update-excluded-patterns' are dropped from FILES,
from `org-id-extra-files', from the agenda files and from the open Org buffers
that `org-id-update-id-locations' also scans, and saved entries for them are
pruned first.  Applying this to `org-id-update-id-locations' itself, rather
than only inside `org-extras-id-update-id-locations', means a scan started by
Org, by Org Roam or by hand skips them too.  Otherwise test fixtures collected
into `org-id-extra-files', or a legacy Dropbox copy open in a buffer, are
scanned next to the notes they copy and every ID they share is reported as a
duplicate."
  (org-extras-id--prune-locations)
  (let ((org-id-extra-files
         (if (symbolp org-id-extra-files)
             org-id-extra-files
           (cl-remove-if #'org-extras-id--update-excluded-p
                         org-id-extra-files))))
    (advice-add 'org-agenda-files :around #'org-extras--id-update-filter-files)
    (advice-add 'org-buffer-list :around #'org-extras--id-update-filter-org-buffers)
    (unwind-protect
        (funcall orig-fun
                 (cl-remove-if #'org-extras-id--update-excluded-p files)
                 silent)
      (advice-remove 'org-buffer-list #'org-extras--id-update-filter-org-buffers)
      (advice-remove 'org-agenda-files #'org-extras--id-update-filter-files))))

(advice-add 'org-id-update-id-locations :around #'org-extras--id-update-skip-excluded)

(defun org-extras-id--first-name (file names)
  "Return the name NAMES first recorded for FILE's device and inode.
Record FILE as that name when NAMES has none yet.  Return FILE unchanged
when it does not exist."
  (if-let* ((identity (org-extras-id--file-identity file)))
      (or (gethash identity names) (puthash identity file names))
    file))

(defun org-extras-id-update-id-locations ()
  "Scan relevant files for IDs and process duplicates.
Store the relation between files and corresponding IDs.  This will
scan all agenda files, all associated archives, all open Org
files, recursively all files in `org-extras-org-directories', and all
files in `org-id-extra-files'.  Paths matching `org-extras-id-update-excluded-patterns'
are skipped, from every one of those sources, and pre-existing stale entries with matching paths are pruned
from `org-id-files' and `org-id-locations'.  Saved entries that reach one of
the scanned files under another spelling are dropped as well, so a stale saved
spelling does not win over the one the directory walk finds.

If `org-id-update-id-locations' reports duplicate IDs, this
command will automatically call `org-extras-id-find-duplicate-ids'
to display them in a dedicated buffer.  A failure of the scan is echoed."
  (interactive)
  (org-extras-id--update-id-locations nil))

(defun org-extras-id--update-id-locations (signal-errors)
  "Do the work of `org-extras-id-update-id-locations'.
When SIGNAL-ERRORS is nil, echo a failure of the scan; otherwise signal it."
  (org-extras-id--clear-duplicate-buffer)
  (org-extras-id--prune-locations)
  (let ((filtered-files
         (cl-remove-if #'org-extras-id--update-excluded-p
                       (org-extras-org-files))))
    (org-extras-id--drop-saved-aliases filtered-files)
    (advice-add 'display-warning :after #'org-extras--id-update-warning-handler)
    (unwind-protect
        (condition-case err
            (org-id-update-id-locations filtered-files)
          (error
           (if signal-errors
               (signal (car err) (cdr err))
             (message "org-extras-id-update-id-locations: %s"
                      (error-message-string err)))))
      (advice-remove 'display-warning #'org-extras--id-update-warning-handler))))

(defun org-extras-id-update-id-locations-background ()
  "Run `org-extras-id-update-id-locations' from background hooks.
Keep interactive debugging enabled elsewhere, but avoid opening the
debugger from idle maintenance such as `midnight-hook'.  A failure of the
scan is signaled, so that the scheduled job running this reports it."
  (let ((debug-on-error nil))
    (org-extras-id--update-id-locations t)))

(defun org-extras--id-update-filter-files (orig-fun &rest args)
  "Call ORIG-FUN with ARGS, excluding ignored files."
  (cl-remove-if #'org-extras-id--update-excluded-p (apply orig-fun args)))

(defun org-extras--id-update-filter-org-buffers (orig-fun &rest args)
  "Call ORIG-FUN with ARGS, excluding ignored buffers.
Open Org buffers whose file names match
`org-extras-id-update-excluded-patterns' are ignored while updating
Org ID locations."
  (cl-remove-if (lambda (buffer)
                  (when-let ((file (buffer-file-name buffer)))
                    (org-extras-id--update-excluded-p file)))
                (apply orig-fun args)))

(defun org-extras-id--update-excluded-p (file)
  "Return non-nil when FILE matches any `org-extras-id-update-excluded-patterns'."
  (and file
       (seq-some (lambda (pattern) (string-match-p pattern file))
                 org-extras-id-update-excluded-patterns)))

(defun org-extras-id--prune-locations ()
  "Drop excluded entries from `org-id-files' and `org-id-locations'.
Entries whose path matches `org-extras-id-update-excluded-patterns' are
removed so they are not rescanned by `org-id-update-id-locations',
preventing them from reappearing as duplicates of canonical files."
  (setq org-id--locations-checksum nil)
  (when (consp org-id-files)
    (setq org-id-files
          (cl-remove-if #'org-extras-id--update-excluded-p org-id-files)))
  (when (hash-table-p org-id-locations)
    (let (stale-ids)
      (maphash (lambda (id file)
                 (when (org-extras-id--update-excluded-p file)
                   (push id stale-ids)))
               org-id-locations)
      (dolist (id stale-ids)
        (remhash id org-id-locations)))))

(defun org-extras-id--drop-saved-aliases (scanned-files)
  "Drop `org-id-files' entries that name one of SCANNED-FILES differently.
On a case-insensitive volume a path saved before a folder was renamed only in
letter case still reaches the moved file.  `org-id-update-id-locations' reads
saved entries before SCANNED-FILES, so without this the old name would be the
one `org-extras--id-update-one-name-per-file' keeps and the index would go on
recording it.  A saved entry counts as an alias when its spelling is not among
SCANNED-FILES but its device and inode are those of one of them."
  (when (consp org-id-files)
    (let ((scanned-names (make-hash-table :test #'equal))
          (scanned-identities (make-hash-table :test #'equal)))
      (dolist (file scanned-files)
        (puthash (expand-file-name file) t scanned-names)
        (when-let* ((identity (org-extras-id--file-identity file)))
          (puthash identity t scanned-identities)))
      (setq org-id-files
            (cl-remove-if
             (lambda (file)
               (and (not (gethash (expand-file-name file) scanned-names))
                    (gethash (org-extras-id--file-identity file)
                             scanned-identities)))
             org-id-files)))))

(defun org-extras-id--file-identity (file)
  "Return the device and inode of FILE, or nil when FILE does not exist."
  (when-let* ((attributes (file-attributes file 'integer)))
    (cons (file-attribute-device-number attributes)
          (file-attribute-inode-number attributes))))

;;;;;; process duplicate ids

(defun org-extras-id-find-duplicate-ids ()
  "Display duplicate IDs from the latest scan recorded in *Messages*.
Assume that a \"Duplicate ID\" line is associated with the file from the most
recent preceding \"Finding ID locations\" line."
  (interactive)
  (let ((messages-buf (get-buffer "*Messages*")))
    (if (not messages-buf)
        (user-error "Buffer *Messages* does not exist")
      (let ((results (org-extras-id--collect-duplicates messages-buf)))
        (if results
            (with-current-buffer (get-buffer-create "*Duplicate Org IDs*")
              (let ((inhibit-read-only t))
                (erase-buffer)
                (insert (string-join results "\n"))
                (goto-char (point-min))
                (simple-extras-local-set-key (kbd "SPC") #'org-extras-id-process-next-duplicate)
                (setq buffer-read-only t))
              (display-buffer (current-buffer)))
          (org-extras-id--clear-duplicate-buffer)
          (message "No duplicate IDs found in the latest ID scan"))))))

(defun org-extras-id--collect-duplicates (buffer)
  "Return duplicate ID entries from the latest scan in BUFFER."
  (with-current-buffer buffer
    (let ((results '())
          (current-file nil))
      (goto-char (point-max))
      (if (re-search-backward "^Finding ID locations (1/[0-9]+ files): " nil t)
          (beginning-of-line)
        (goto-char (point-min)))
      (while (not (eobp))
        (cond
         ((looking-at "Finding ID locations .*?: \\(.*\\)$")
          (setq current-file (match-string 1)))
         ((looking-at "^Duplicate ID \"\\([^\"]+\\)\"")
          (when current-file
            (push (format "%s: %s" current-file (match-string 1)) results))))
        (forward-line 1))
      (reverse results))))

(defun org-extras-id--clear-duplicate-buffer ()
  "Kill the stale duplicate-ID results buffer when it exists."
  (when-let ((buffer (get-buffer "*Duplicate Org IDs*")))
    (kill-buffer buffer)))

(declare-function simple-extras-local-set-key "simple-extras")
(declare-function simple-extras-visible-mode-enhanced "simple-extras")
(defun org-extras-id-process-next-duplicate ()
  "Process the next duplicate ID from the *Duplicate Org IDs* buffer.
This command opens the file associated with the first duplicate ID entry,
widens the buffer, calls `simple-extras-visible-mode-enhanced', copies the ID to
the kill ring, and removes the entry from the buffer.  If the buffer becomes
empty, it is killed."
  (interactive)
  (if-let ((buf (get-buffer "*Duplicate Org IDs*")))
      (with-current-buffer buf
        (let ((inhibit-read-only t))
          (goto-char (point-min))
          (if (eobp)
              (progn
                (kill-buffer (current-buffer))
                (message "No more duplicate IDs to process."))
            (let ((line (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
              (if (string-match "^\\(.*\\): \\(\\S-+\\)$" line)
                  (let ((file (match-string 1 line))
                        (id (match-string 2 line)))
                    (find-file file)
                    (widen)
                    (simple-extras-visible-mode-enhanced)
                    (kill-new id)
                    (with-current-buffer buf
                      (delete-region (line-beginning-position) (1+ (line-end-position)))
                      (if (eobp)
                          (kill-buffer (current-buffer)))))
                (user-error "Cannot parse line: %s" line))))))
    (user-error "Buffer *Duplicate Org IDs* does not exist")))

;;;;; org-list

(defun org-extras-mark-checkbox-complete-and-move-to-next-item ()
  "Mark checkbox as completed and move to the next item."
  (interactive)
  (org-ctrl-c-ctrl-c nil)
  (let ((debug-on-error nil))
    (org-next-item)))

;; I should instead advice the original org function
(defun org-extras-reset-checkbox-state-subtree ()
  "Reset all checkboxes in an entry subtree, without showing heading properties."
  (interactive)
  (org-reset-checkbox-state-subtree)
  (org-cycle)
  (org-cycle))

;;;;; org-refile

(defun org-extras-refile-at-position (position)
  "Refile current subtree at POSITION."
  (org-refile nil nil (list nil (buffer-file-name) nil position)))

(defun org-extras-refile-goto-latest ()
  "Jump to the most recently refiled item."
  (interactive)
  (widen)
  (org-refile '(16)))

(defun org-extras-refile-and-archive ()
  "Refile and archive the current subtree."
  (interactive)
  (org-refile)
  (save-window-excursion
    (save-excursion
      (org-refile '(16))
      (org-archive-to-archive-sibling))))

;; Inspired by emacs.stackexchange.com/q/8045/32089
(defun org-extras-refile-to (file heading)
  "Refile HEADING to FILE."
  (let ((pos (save-excursion
	       (find-file file)
	       (org-find-exact-headline-in-buffer heading))))
    (org-refile nil nil (list heading file nil pos))))

(autoload 'org-refile-cache-clear "org-refile")
(declare-function org-refile-get-targets "org-refile")

(defvar org-extras-refile-regenerate-cache--running nil
  "Non-nil while the Org refile cache is being regenerated.")

(defvar org-extras-refile-regenerate-cache-timer nil
  "Timer used to refresh the Org refile cache.")

;;;###autoload
(defun org-extras-refile-regenerate-cache ()
  "Regenerate the `org-refile' cache."
  (interactive)
  (if org-extras-refile-regenerate-cache--running
      (message "Refile cache regeneration already running; skipping.")
    (let ((org-extras-refile-regenerate-cache--running t))
      (condition-case err
          (org-extras-with-suppressed-agenda-file-opening-hooks
           (lambda ()
             (org-refile-cache-clear)
             (org-extras-reset-org-element-caches)
             (with-temp-buffer
               (org-mode)
               (message "Regenerating cache...")
               (require 'files-extras nil t)
               (org-refile-get-targets)
               (message "Cache regenerated."))))
        (error (message "Refile cache regeneration failed: %S" (cdr err)))))))

;;;###autoload
(defun org-extras-refile-regenerate-cache-start-timer (&optional interval)
  "Start the timer for refreshing the Org refile cache.
Use INTERVAL seconds between refreshes, or 30 minutes when INTERVAL
is nil.  If an earlier owned timer exists, cancel it first."
  (let ((interval (or interval (* 60 30))))
    (when (timerp org-extras-refile-regenerate-cache-timer)
      (cancel-timer org-extras-refile-regenerate-cache-timer))
    (setq org-extras-refile-regenerate-cache-timer
          (run-with-idle-timer
           interval t #'org-extras-refile-regenerate-cache))))

;;;;; ol

(declare-function s-replace "s")
(defun org-extras-sort-links (separator)
  "Sort list of links in current subtree separated by SEPARATOR."
  (interactive "sEnter separator: ")
  (save-excursion
    (let* ((bounds (bounds-of-thing-at-point 'paragraph))
	   (raw-text (buffer-substring-no-properties (car bounds) (cdr bounds)))
	   (elements (split-string raw-text separator t))
	   sorted-elements)
      (with-temp-buffer
	(org-mode)
	(dolist (el (reverse elements))
	  (insert "- " el "\n"))
	;; Since `org-sort-list` sorts from point to the end of the list,
	;; go to the beginning of the temp buffer
	(goto-char (point-min))
	(org-sort-list nil ?a nil #'downcase)
	;; Then gather the sorted elements back
	(setq sorted-elements (s-replace "- " "" (buffer-string))))
      ;; Update the original paragraph
      (delete-region (car bounds) (cdr bounds))
      (insert (string-join (split-string sorted-elements "\n" t) separator)))))

(defun org-extras-sort-keywords ()
  "Sort bullet-separated keywords in current subtree."
  (interactive)
  (org-extras-sort-links " • "))

(declare-function org-roam-node-list "org-roam")
(declare-function org-roam-node-title "org-roam")
(declare-function org-roam-node-id "org-roam")
(defun org-extras-linkify-elements (strings &optional separator)
  "For all STRINGS, return its link if node is found, else the string itself.
The elements are returned as a string separated by SEPARATOR.  If
SEPARATOR is nil, use ' • '."
  (let ((nodes (org-roam-node-list)))
    (string-join
     (mapcar (lambda (x)
	       (let* ((node (seq-find (lambda (n)
					(string-equal (downcase (org-roam-node-title n)) (downcase x)))
				      nodes))
		      (nodetitle (if node (org-roam-node-title node))))
		 (if node
		     (format "[[id:%s][%s]]" (org-roam-node-id node) nodetitle)
		   x)))
	     strings)
     (or separator " • "))))

;;;;; Epoch meetings

(defun org-extras-epoch-open-meeting-for-doc (doc)
  "Visit the private Epoch meeting note recording the Google Doc DOC.
DOC is a Google Docs URL or a bare document ID.  Interactively, offer
the link, URL or ID at point as the default.  The notes searched are
the Org files under `org-extras-epoch-meetings-directory', matched on
any of `org-extras-epoch-doc-id-properties'."
  (interactive (list (org-extras-epoch--read-doc)))
  (let* ((id (or (org-extras-epoch-doc-id doc)
                 (user-error "Not a Google Doc ID or URL: %s" doc)))
         (match (or (org-extras-epoch-find-meeting id)
                    (user-error "No meeting note records Google Doc %s" id))))
    (find-file (car match))
    (goto-char (cdr match))
    (org-reveal)))

(defun org-extras-epoch--read-doc ()
  "Read a Google Doc ID or URL, defaulting to the one at point."
  (let ((default (org-extras-epoch--doc-at-point)))
    (read-string (format-prompt "Google Doc ID or URL" default) nil nil default)))

(defun org-extras-epoch--doc-at-point ()
  "Return the region, Org link, URL or symbol at point that names a Google Doc."
  (let ((candidate
         (cond ((use-region-p)
                (buffer-substring-no-properties (region-beginning) (region-end)))
               ((and (derived-mode-p 'org-mode)
                     (eq (org-element-type (org-element-context)) 'link))
                (org-element-property :raw-link (org-element-context)))
               (t (or (thing-at-point 'url t) (thing-at-point 'symbol t))))))
    (when (and candidate (org-extras-epoch-doc-id candidate))
      candidate)))

(defun org-extras-epoch-doc-id (string)
  "Return the Google Doc ID in STRING, or nil if it names none.
STRING is a Google Docs URL or a bare document ID."
  (cond ((string-match
          "docs\\.google\\.com/document/\\(?:u/[0-9]+/\\)?d/\\([-_A-Za-z0-9]+\\)"
          string)
         (match-string 1 string))
        ((string-match "\\`[[:space:]]*\\([-_A-Za-z0-9]\\{25,\\}\\)[[:space:]]*\\'" string)
         (match-string 1 string))))

(defun org-extras-epoch-find-meeting (id)
  "Return (FILE . POSITION) of the meeting note recording Google Doc ID.
Return nil when no Org file under `org-extras-epoch-meetings-directory'
records ID, or when that directory does not exist."
  (when (file-directory-p org-extras-epoch-meetings-directory)
    (let ((regexp (concat "^[ \t]*:"
                          (regexp-opt org-extras-epoch-doc-id-properties)
                          ":[ \t]+" (regexp-quote id) "[ \t]*$")))
      (seq-some (lambda (file) (org-extras-epoch--file-match file regexp))
                (directory-files-recursively
                 org-extras-epoch-meetings-directory "\\.org\\'")))))

(defun org-extras-epoch--file-match (file regexp)
  "Return (FILE . POSITION) of the first line in FILE matching REGEXP, or nil."
  (with-temp-buffer
    (insert-file-contents file)
    (when (re-search-forward regexp nil t)
      (cons file (line-beginning-position)))))

;;;;; ol-eww

;; like `org-eww-copy-for-org-mode', but also handle italics, boldface, bullets,
;; and headings
(defvar shr-bullet)
(defun org-extras-eww-copy-for-org-mode ()
  "Copy current buffer content or active region with `org-mode' style links.
This will encode `link-title' and `link-location' with
`org-link-make-string' and insert the transformed text into the
kill ring, so that it can be yanked into an Org mode buffer with
links working correctly.

Further lines starting with a star get quoted with a comma to
keep the structure of the Org file."
  (interactive)
  (let ((regionp (use-region-p))
	(transform-start (point-min))
	(transform-end (point-max))
	(return-content ""))
    (when regionp
      (setq transform-start (region-beginning))
      (setq transform-end (region-end)))
    (deactivate-mark)  ; Deactivate region highlighting if it's active.
    (save-excursion
      (goto-char transform-start)
      (while (< (point) transform-end)
	(let* ((text-face (if (listp (get-text-property (point) 'face))
			      (get-text-property (point) 'face)
			    (list (get-text-property (point) 'face))))
	       (link (get-text-property (point) 'shr-url))
	       (text (buffer-substring-no-properties (point)
						     (or (next-single-property-change (point) 'face nil transform-end)
							 (next-single-property-change (point) 'shr-url nil transform-end)
							 transform-end)))
	       (formatted-text (replace-regexp-in-string shr-bullet "- " text)))
	  (if-let* ((level (org-extras-shr-heading-level text-face)))
	      (setq formatted-text
		    (concat (make-string level ?*) " "
			    (string-trim formatted-text)))
	    (when (memq 'italic text-face)
	      (setq formatted-text (concat "/" formatted-text "/")))
	    (when (memq 'bold text-face)
	      (setq formatted-text (concat "*" formatted-text "*"))))
	  ;; Format links according to Org mode syntax.
	  (when link
	    (setq formatted-text (concat "[[" link "][" text "]]")))
	  ;; Append the formatted text to the return content.
	  (setq return-content (concat return-content formatted-text))
	  ;; Advance the point.
	  (goto-char (or (next-single-property-change (point) 'face nil transform-end)
			 (next-single-property-change (point) 'shr-url nil transform-end)
			 transform-end)))))
    ;; Copy the whole formatted content to the kill ring.
    (kill-new return-content)))

(defun org-extras-shr-heading-level (faces)
  "Return the Org heading level represented by FACES, if any."
  (cl-loop for face in faces
	   when (and (symbolp face)
		     (string-match "\\`shr-h\\([1-6]\\)\\'" (symbol-name face)))
	   return (string-to-number (match-string 1 (symbol-name face)))))

;;;;; ob

(defun org-extras-confirm-babel-evaluate (lang _)
  "Return non-nil if evaluating a LANG code block requires confirmation.
Org prompts when the function in `org-confirm-babel-evaluate' returns
non-nil, so only the languages in
`org-extras-confirm-babel-evaluate-languages' are evaluated unprompted."
  (not (member lang org-extras-confirm-babel-evaluate-languages)))

(defun org-extras-babel-tangle ()
  "Widen buffer, save its contents, and tangle file."
  (interactive)
  (widen)
  (save-buffer)
  (org-babel-tangle))

;;;;; org-crypt

(declare-function org-element-type "org-element-ast")
(defun org-extras-crypt-dwim ()
  "Decrypt entry unless in clock, then evaluate time range."
  (interactive)
  (if (derived-mode-p 'org-mode)
      (pcase (org-element-type (org-element-context))
	('clock (org-evaluate-time-range))
	(_ (org-decrypt-entry)))
    (user-error "Not in org-mode")))

;;;;; to sort

(defun org-extras-show-subtree-hide-drawers ()
  "Show org subtree and hide drawers."
  (outline-hide-subtree)
  (org-fold-show-entry)
  (org-fold-show-children))

;;;###autoload
(defun org-extras-narrow-to-entry-and-children ()
  "Narrow org buffer to entry and all its children."
  (interactive)
  (org-narrow-to-subtree)
  (org-extras-show-subtree-hide-drawers))

(defun org-extras-narrow-to-entry-no-children ()
  "Narrow org buffer to entry excluding all children."
  (interactive)
  (org-narrow-to-subtree)
  (save-excursion
    (org-next-visible-heading 1)
    (narrow-to-region (point-min) (point))))

(defun org-extras-goto-beginning-of-heading-text ()
  "Jump to the beginning of the headline text.
That is, move point after the stars, and the TODO and priority if present."
  (when (org-at-heading-p)
    (let ((org-special-ctrl-a/e t))
      (org-end-of-line)
      (org-beginning-of-line))
    ;; handle special case when heading consists of a TODO status followed by a single space
    (when (looking-at "^\\*+ [A-Z]+ $")
      (goto-char (match-end 0)))))

;; Moved here temporarily, but should probably be intergrated into a proper `gdrive' package.
(defun org-extras-import-from-google-drive ()
  "Import Google Doc file with DOC-ID and convert it to `org-mode'.
To see a list of Google Docs and their respective IDs, run
`gdrive list' in the terminal."
  (interactive)
  (let* ((default-directory paths-dir-downloads)
	 (doc-id (read-from-minibuffer "Doc ID: "))
	 (doc-info (shell-command-to-string
		    (format "gdrive info '%s'" doc-id)))
	 (doc-name (when (string-match "^Name: \\(.*\\)$" doc-info)
		     (match-string 1 doc-info)))
	 (input (concat doc-name ".docx"))
	 (output (concat doc-name ".org")))
    ;; download Google Doc as docx
    (shell-command
     (format "gdrive export --mime application/vnd.openxmlformats-officedocument.wordprocessingml.document %s" (shell-quote-argument doc-id)))
    ;; export docx to org-mode
    (shell-command
     (format "pandoc -s %s -o %s" (shell-quote-argument input) (shell-quote-argument output)))))

(defun org-extras-remove-trailing-heading ()
  "Remove empty heading at the end of current buffer.
This function is called automatically via a directory-local variable in the
directory that stores the `gptel' notes.  It is used to avoid the creation of
empty headings, which trigger an `org-roam' warning."
  (interactive)
  (save-excursion
    (goto-char (point-max))
    (org-previous-visible-heading 1)
    (when (string-empty-p (org-get-heading))
      (delete-region (point) (point-max)))))

;;;;; Menus

(transient-define-prefix org-extras-personal-menu ()
  "Menu for personal projects."
  [[("e" "email"             (lambda () (interactive) (org-roam-extras-id-goto "96BBA849-B4CF-41C0-ABA3-A5D901BCDB18")))
    ("f" "finance"           (lambda () (interactive) (org-roam-extras-id-goto "EB812B59-BBFB-4E06-865A-ACF5A4DE5A5C")))
    ("i" "Anki"              (lambda () (interactive) (org-roam-extras-id-goto "50BAC203-6A4D-459B-A6F6-461E6908EDB1")))
    ("y" "YouTube"           (lambda () (interactive) (org-roam-extras-id-goto "14915C82-8FF3-460D-83B3-148BB2CA7B7E")))
    ("k h" "Hitler bio"      (lambda () (interactive) (org-roam-extras-id-goto "7DA83AB7-BCF4-4218-ADCF-91C8C5B991F1")))
    ("k g" "Pimsleur German"      (lambda () (interactive) (org-roam-extras-id-goto "A8CA289D-AE1B-48A8-A93B-824DF2A13F4C")))
    ("k f" "Pimsleur French"      (lambda () (interactive) (org-roam-extras-id-goto "68167050-004A-4A58-9637-F2B1AB1518CB")))]])

(transient-define-prefix org-extras-tlon-menu ()
  "Menu for Tlön files."
  [["Languages"
    ("SPC b s" "bs"            (lambda () (interactive) (org-roam-extras-id-goto "895B24BF-EDC0-4506-9D41-2B6D0A5A437D")))
    ("SPC c n" "cn"            (lambda () (interactive) (org-roam-extras-id-goto "1EBB6807-3578-4F67-B640-9703D1B5C432")))
    ("SPC c s" "cs"            (lambda () (interactive) (org-roam-extras-id-goto "1BA08F2A-5898-4622-AF41-B45CCAE342F0")))
    ("SPC d a" "da"            (lambda () (interactive) (org-roam-extras-id-goto "3ABB8AF0-7F72-43D1-BAE9-1F2FE2E95C9C")))
    ("SPC d e" "de"            (lambda () (interactive) (org-roam-extras-id-goto "3F0A20BF-729F-4426-B853-C143D6B19876")))
    ("SPC e s" "es"            (lambda () (interactive) (org-roam-extras-id-goto "B79A2066-17B6-4543-A6BF-4F60F643A1AC")))
    ("SPC f a" "fa"            (lambda () (interactive) (org-roam-extras-id-goto "AD71E2B0-FAF9-49B9-9289-73887A7BF36D")))
    ("SPC f r" "fr"            (lambda () (interactive) (org-roam-extras-id-goto "8FDA9155-C270-4FB0-AA2A-DA87BED19BE0")))
    ("SPC h e" "he"            (lambda () (interactive) (org-roam-extras-id-goto "E5BC7714-6E29-4CC5-BEEB-0603C984E1DD")))
    ("SPC h i" "hi"            (lambda () (interactive) (org-roam-extras-id-goto "496610E8-6497-4C55-A0EF-D0E3D113DC51")))
    ("SPC h r" "hr"            (lambda () (interactive) (org-roam-extras-id-goto "FF49DDD0-8D85-4DED-871D-8A276E175946")))
    ("SPC i t" "it"            (lambda () (interactive) (org-roam-extras-id-goto "124B8358-88C8-49CC-9C4D-6B6919BF64BE")))
    ("SPC j a" "ja"            (lambda () (interactive) (org-roam-extras-id-goto "3645B3CB-D259-471F-A197-883E04377C81")))
    ("SPC k o" "ko"            (lambda () (interactive) (org-roam-extras-id-goto "8A37E0EE-8A47-4E88-961E-0286FA2F20B9")))
    ("SPC n o" "no"            (lambda () (interactive) (org-roam-extras-id-goto "0CE1516A-67BC-4162-933F-7C2DDBE2FB53")))
    ("SPC p l" "pl"            (lambda () (interactive) (org-roam-extras-id-goto "9AF20CBE-3CFC-4DE4-A4B4-1C697276C425")))
    ("SPC p t" "pt"            (lambda () (interactive) (org-roam-extras-id-goto "FC8462F9-B209-489C-AF86-FE8F45180B10")))
    ("SPC r u" "ru"            (lambda () (interactive) (org-roam-extras-id-goto "76B10E36-EF44-45BE-A782-CDB8512E0202")))
    ("SPC s r" "sr"            (lambda () (interactive) (org-roam-extras-id-goto "7240D520-389F-40C8-88CA-9FA583122655")))
    ("SPC s v" "sv"            (lambda () (interactive) (org-roam-extras-id-goto "29B39D8D-F74B-4674-A278-24F6F920AB5E")))
    ("SPC t r" "tr"            (lambda () (interactive) (org-roam-extras-id-goto "355F1918-CE57-412C-B0A0-A24D62265F0E")))
    ("SPC v i" "vi"            (lambda () (interactive) (org-roam-extras-id-goto "46CF9050-B03E-411A-A862-CA29B939DB74")))
    ("SPC z h" "zh"            (lambda () (interactive) (org-roam-extras-id-goto "0CB49A7D-A753-4FD4-95A4-EEFDA1F704D4")))]
   ["Projects"
    ("7" "ai-2027"             (lambda () (interactive) (org-roam-extras-id-goto "11138461-DFB5-47BC-8EC1-C433318823E3")))
    ("8 p" "80k-podcast"       (lambda () (interactive) (org-roam-extras-id-goto "8E02D103-3CE9-4560-80D1-2F13BD60E6A9")))
    ("8 w" "80k-website"       (lambda () (interactive) (org-roam-extras-id-goto "3827DBF0-9627-476D-A7A7-C467F426C9BC")))
    ("a" "aea"                 (lambda () (interactive) (org-roam-extras-id-goto "DF0A99D4-75E4-43D4-A05E-76831A35B313")))
    ("o" "altruismoeficaz.org" (lambda () (interactive) (org-roam-extras-id-goto "4E6A0948-5BD4-46DE-B4B0-347410E9A815")))
    ("s" "bisagra"             (lambda () (interactive) (org-roam-extras-id-goto "CE8A5497-1BF9-4340-9853-5ADA4605ECB5")))
    ("b" "boletin"             (lambda () (interactive) (org-roam-extras-id-goto "989E6696-2672-47FE-855B-00DA806B7A56")))
    ("i" "ea.inernational"     (lambda () (interactive) (org-roam-extras-id-goto "AF3FEF60-7624-4C3C-9A48-1FB531D1D635")))
    ("n" "ea.news"             (lambda () (interactive) (org-roam-extras-id-goto "A2710AA8-BEEB-412D-9FE0-8AF856E4464C")))
    ("g" "giving-what-we-can"  (lambda () (interactive) (org-roam-extras-id-goto "BA0985E0-13A4-4C01-9924-03559E100CF0")))
    ("L" "largoplacismo"       (lambda () (interactive) (org-roam-extras-id-goto "2514AA39-CFBF-4E5A-B18E-147497E31C8F")))
    ("l" "tlon.el"             (lambda () (interactive) (org-roam-extras-id-goto "E38478D6-1540-4496-83F3-43C964567A15")))
    ("r" "rational-animations" (lambda () (interactive) (org-roam-extras-id-goto "9D87ED72-2A2C-416B-9BE4-EF7C2A8F2326")))
    ("t" "tlon.team"           (lambda () (interactive) (org-roam-extras-id-goto "25713E6F-934C-44E2-AFCD-9E9956AF1C56")))
    ("u" "utilitarianism"      (lambda () (interactive) (org-roam-extras-id-goto "F80849CB-F04A-4EDF-B71B-F98277D3F462")))]
   ["Other"
    ("RET" "tlon-inbox"            (lambda () (interactive) (org-roam-extras-id-goto "E9C77367-DED8-4D59-B08C-E6E1CCDDEC3A")))
    ("H-s" "sandbox"             (lambda () (interactive) (org-roam-extras-id-goto "CA41DDE5-BA03-419E-A3C9-ED46F14F4C8D")))
    ;; ("" "translation-impact"  (lambda () (interactive) (org-roam-extras-id-goto "F3F1EBCB-C0BA-47DF-9592-5E61B8ED9371")))
    ;; ("" "master-plan"         (lambda () (interactive) (org-roam-extras-id-goto "fa135b36-4fae-4651-9f7c-0e5591850545")))
    ;; ("" "misc"                (lambda () (interactive) (org-roam-extras-id-goto "B158443B-3F42-4A21-8E37-003E5B3DB912")))
    ;; ("" "open-phil-report"    (lambda () (interactive) (org-roam-extras-id-goto "2ECB4A4A-44AC-4126-8194-27F52A13AFB1")))
    ;; ("" "report"              (lambda () (interactive) (org-roam-extras-id-goto "87C458F3-2A4A-4EBA-8094-BF685B1FE237")))
    ;; ("" "sandbox"             (lambda () (interactive) (org-roam-extras-id-goto "CA41DDE5-BA03-419E-A3C9-ED46F14F4C8D")))
    ;; ("" "seo"                 (lambda () (interactive) (org-roam-extras-id-goto "C282BC69-179F-401F-828C-E910B564CC69")))
    ;; ("" "seo-principles"      (lambda () (interactive) (org-roam-extras-id-goto "EF19D3B5-933F-4131-BB87-97A572E3531B")))
    ;; ("" "strategy"            (lambda () (interactive) (org-roam-extras-id-goto "FB346A98-5DFB-404E-B0BA-6CB228C01213")))
    ;; ("" "tlon"            (lambda () (interactive) (org-roam-extras-id-goto "843EE71C-4D50-4C2F-82E6-0C0AA928C72A")))
    ;; ("" "tlon-generic"            (lambda () (interactive) (org-roam-extras-id-goto "A3A5B7DF-34D4-4EB4-AA0F-EFBB88F30FF2")))
    ;; ("" "tlon-roadmap"            (lambda () (interactive) (org-roam-extras-id-goto "0DFC8456-E336-4C6A-869C-8F0DA2B36ADF")))
    ""
    ("q q" "uqbar"            (lambda () (interactive) (org-roam-extras-id-goto "91B333EE-DC83-4589-8EC1-4E08B7E6DD9F")))
    ("q c" "uqbar-common"            (lambda () (interactive) (org-roam-extras-id-goto "5BB257FF-5E68-49D1-813B-9D08C5D0ACF5")))
    ;; ("" "uqbar-en"            (lambda () (interactive) (org-roam-extras-id-goto "C623C1E8-423D-42E2-ADC0-D6295F2C65F5")))
    ;; ("" "uqbar-es"            (lambda () (interactive) (org-roam-extras-id-goto "EF190A03-0037-430A-B8A1-414738AEAEA4")))
    ;; ("" "uqbar-fr"            (lambda () (interactive) (org-roam-extras-id-goto "5686C9A6-3057-4912-A6DC-9BA7582FCEFF")))
    ;; ("" "uqbar-tr"            (lambda () (interactive) (org-roam-extras-id-goto "6A50CEBB-22D1-4CB9-A9BB-F677E6944AF9")))
    ]])

;;;###autoload (autoload 'org-extras-config-dispatch "org-extras" nil t)
(transient-define-prefix org-extras-config-dispatch ()
  "Jump to a section in `config.org'."
  [["Org headings: config.org"
    ("c" "Calc" (lambda () (interactive) (org-roam-extras-id-goto "50FAD2F3-E501-408E-A9A2-8358FAA87C1C")))
    ("d" "Dired" (lambda () (interactive) (org-roam-extras-id-goto "617F5323-6518-4751-948B-3E8032D93130")))
    ("e" "Elfeed" (lambda () (interactive) (org-roam-extras-id-goto "FF5DDBC3-ABB6-48A9-9B47-BC9A18F532D5")))
    ("f" "Files & buffers" (lambda () (interactive) (org-roam-extras-id-goto "B29F4586-2B8D-41FE-82DE-FEDCD863C74B")))
    ("g" "Graveyard" (lambda () (interactive) (org-roam-extras-id-goto "AACAE0F4-0B25-475B-831B-3F1E91E6349D")))
    ("i" "Introduction" (lambda () (interactive) (org-roam-extras-id-goto "A7940400-DD17-4B0B-A9B2-565A207D680C")))
    ("k" "Wiki" (lambda () (interactive) (org-roam-extras-id-goto "4373E661-B19D-4E6C-B7DE-C2A26619A515")))
    ("l" "Display" (lambda () (interactive) (org-roam-extras-id-goto "DE6D2307-9EBD-4E0F-B873-003C9813CA27")))
    ("m" "Completion " (lambda () (interactive) (org-roam-extras-id-goto "E83EC00B-0C94-44CD-9EC0-355992C99234")))
    ("n" "Text manipulation" (lambda () (interactive) (org-roam-extras-id-goto "179BB021-8B2A-4BF0-B3AA-43AF5A212D4B")))
    ("p" "Help" (lambda () (interactive) (org-roam-extras-id-goto "7F0CBD06-FDB3-4889-91CE-D8A25D4F2613")))
    ("s" "Search" (lambda () (interactive) (org-roam-extras-id-goto "9FDBBF3E-724F-4402-9DDB-F9349F65AB0E")))
    ("t" "Text movement" (lambda () (interactive) (org-roam-extras-id-goto "1E8F4417-5D5F-4406-BB70-AA272F714EF2")))
    ("u" "user-init" (lambda () (interactive) (org-roam-extras-id-goto "AA460F4A-4035-4C96-A3A1-078A43F7892D")))
    ("v" "Variables" (lambda () (interactive) (org-roam-extras-id-goto "10E891D3-9DF5-472A-8E3C-1DE30EE8C81F")))
    ("y" "Yasnippets" (lambda () (interactive) (org-roam-extras-id-goto "6405B8E7-6612-4D71-8C2C-A51F8808F4C6")))
    ("w" "Windows & frames" (lambda () (interactive) (org-roam-extras-id-goto "7E9A81E0-CAEB-4029-AD2C-B2416439FCDA")))]
   ["Org headings: config.org > org"
    ("o a" "org-agenda" (lambda () (interactive) (org-roam-extras-id-goto "E03F4142-C90D-4550-8990-15391E27AD77")))
    ("o b" "org key bindings" (lambda () (interactive) (org-roam-extras-id-goto "52C959E4-54F4-4499-AE3A-5251F6337FA0")))
    ("o c" "org-capture" (lambda () (interactive) (org-roam-extras-id-goto "14F93A83-0BE7-42E3-891E-F6806192296B")))
    ("o m" "org-roam" (lambda () (interactive) (org-roam-extras-id-goto "2F2E4C1E-4D9B-4A28-B08F-B381E83CFE17")))
    ("o n" "org-noter" (lambda () (interactive) (org-roam-extras-id-goto "A1BA5ED1-BF56-4C33-81F8-19D2AFC7F6D7")))
    ("o o" "org-mode" (lambda () (interactive) (org-roam-extras-id-goto "268B60E4-708C-4372-A59D-5DD876E493CA")))
    ("o f" "org-ref" (lambda () (interactive) (org-roam-extras-id-goto "35FB5BB5-6552-48C6-983A-F90011CCA908")))
    ("o r" "org-refile" (lambda () (interactive) (org-roam-extras-id-goto "3FAE7C0D-FB22-4175-A0A4-FFA392539743")))
    ("o t" "org-cite" (lambda () (interactive) (org-roam-extras-id-goto "8AF25840-AC38-4FF7-A45F-F01B96C5DF5A")))
    ("o x" "org-roam-bibtex" (lambda () (interactive) (org-roam-extras-id-goto "EC73B84D-530E-4179-BB67-F19110A543DF")))]])

;; make it part of the above dispatcher, using prefix key
(transient-define-prefix org-extras-config-org-dispatch ()
  "Jump to an `org-mode' subsection in `config.org'."
  )

;;;;; Patched functions

;; replace `org-files-list' with `org-agenda-files' so that
;; extraneous files are excluded from the dangling clocks check.
(defvar org-clock-resolving-clocks)
(declare-function org-find-open-clocks "org-clock")
(declare-function org-clock-resolve "org-clock")
(el-patch-defun org-resolve-clocks (&optional only-dangling-p prompt-fn last-valid)
  "Resolve all currently open Org clocks.
If `only-dangling-p' is non-nil, only ask to resolve dangling
\(i.e., not currently open and valid) clocks."
  (interactive "P")
  (unless org-clock-resolving-clocks
    (let ((org-clock-resolving-clocks t))
      (dolist (file (el-patch-swap
		      (org-files-list)
		      (org-agenda-files)))
	(let ((clocks (org-find-open-clocks file)))
	  (dolist (clock clocks)
	    (let ((dangling (or (not (org-clock-is-active))
				(/= (car clock) org-clock-marker))))
	      (if (or (not only-dangling-p) dangling)
		  (org-clock-resolve
		   clock
		   (or prompt-fn
		       (lambda (clock)
			 (format
			  "Dangling clock started %d mins ago"
			  (floor (org-time-convert-to-integer
				  (time-since (cdr clock)))
				 60))))
		   (or last-valid
		       (cdr clock)))))))))))

;; Replace native function with variant that doesn't ask the user
;; multiple times to remove non-existent agenda file
(el-patch-defun org-check-agenda-file (file)
  "Make sure FILE exists.  If not, ask user what to do."
  (el-patch-swap
    (unless (file-exists-p file)
      (message "Non-existent agenda file %s.  [R]emove from list or [A]bort?"
	       (abbreviate-file-name file))
      (let ((r (downcase (read-char-exclusive))))
	(cond
	 ((equal r ?r)
	  (org-remove-file file)
	  (throw 'nextfile t))
	 (t (user-error "Abort")))))
    (unless (file-exists-p file)
      (org-remove-file file)
      (throw 'nextfile t))))

;; Comment out `org-cite--allowed-p' condition to allow invocation
;; in any mode. Even if inserting a citation is not allowed, one may
;; want to invoke the command to trigger contextual actions via
;; `embark'.
(declare-function org-element-type-p "org-element-ast")
(with-eval-after-load 'oc
  (el-patch-defun org-cite-insert (arg)
    "Insert a citation at point.
Insertion is done according to the processor set in `org-cite-insert-processor'.
ARG is the prefix argument received when calling interactively the function."
    (interactive "P")
    (unless org-cite-insert-processor
      (user-error "No processor set to insert citations"))
    (org-cite-try-load-processor org-cite-insert-processor)
    (let ((name org-cite-insert-processor))
      (cond
       ((not (org-cite-get-processor name))
	(user-error "Unknown processor %S" name))
       ((not (org-cite-processor-has-capability-p name 'insert))
	(user-error "Processor %S cannot insert citations" name))
       (t
	(let ((context (org-element-context))
	      (insert (org-cite-processor-insert (org-cite-get-processor name))))
	  (cond
	   ((org-element-type-p context '(citation citation-reference))
	    (funcall insert context arg))
	   (el-patch-remove
	     ((org-cite--allowed-p context)
	      (funcall insert nil arg)))
	   (t
	    (el-patch-swap (user-error "Cannot insert a citation here")
			   (funcall insert nil arg))))))))))

;;;; Footer

(provide 'org-extras)

;;; org-extras.el ends here
