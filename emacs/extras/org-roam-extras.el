;;; org-roam-extras.el --- Extensions for org-roam -*- lexical-binding: t -*-

;; Copyright (C) 2026

;; Author: Pablo Stafforini
;; URL: https://github.com/benthamite/dotfiles/tree/master/emacs/extras/org-roam-extras.el
;; Version: 0.2
;; Package-Requires: ((org-roam "2.1") (el-patch "1.0.0") (org-extras "0.1"))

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

;; Extensions for `org-roam'.

;;; Code:

(require 'el-patch)
(require 'org-extras)
(require 'org-roam)
(require 'org-element)
(require 'cl-lib)
(require 'seq)
(require 'paths)

;;;; User options

(defgroup org-roam-extras ()
  "Extensions for `org-roam'."
  :group 'org-roam)

(defcustom org-roam-extras-excluded-dirs
  (list
   paths-dir-inactive
   paths-dir-archive
   paths-dir-google-drive-tlon-leo
   paths-dir-google-drive-tlon-fede
   (file-name-concat paths-dir-google-drive-tlon-fede "archive/"))
  "List of directories to exclude from `org-roam'."
  :type '(repeat directory)
  :group 'org-roam-extras)

(defcustom org-roam-extras-excluded-files
  (list
   paths-file-orb-noter-template
   "quotes-old.org"
   ".org2blog.org"
   "wiki-notes.org" ; removing temporarily
   ".*conflicted copy.*"
   ".*conflicted-copy.*"
   ".* (conflict [0-9-]+)\\.org")
  "List of files to exclude from `org-roam'."
  :type '(repeat string)
  :group 'org-roam-extras)

(defcustom org-roam-extras-auto-show-backlink-buffer nil
  "Whether to show the org-roam buffer when opening a file with backlinks."
  :type 'boolean
  :group 'org-roam-extras)

;;;; Main variables

(defvar-local org-roam-extras-current-backlink-count nil)

;;;; Functions

;;;;; Include function

;;;###autoload
(defun org-roam-extras-node-include-function ()
  "Return t iff point is on a valid node."
  (if (or
       ;; exclude based on tags
       (member "noid" (org-get-tags))
       (member "ARCHIVE" (org-get-tags))
       ;; exclude based on heading names
       (member (org-get-heading) '("Local variables"
                                   "COMMENT Local variables"
                                   "TODO Local variables"
                                   "Evaluation"
                                   "History"
                                   "Further reading"
                                   "External links"
                                   "Related entries"
                                   "Archive :ARCHIVE:"))
       ;; exclude buffers when in list of special dirs and org
       ;; heading at point is of level higher than 1 (i.e.
       ;; don't create unnecessary IDs for article
       ;; subsections)
       (and
        ;; dir condition
        (member
         (file-name-directory (buffer-file-name))
         (mapcar #'file-name-as-directory
                 ;; List of special dirs
                 (list
                  paths-dir-journal
                  (file-name-concat paths-dir-dropbox ".Trash")
                  (file-name-concat paths-dir-notes "gptel"))))
        ;; heading condition
        (> (org-current-level) 1))
       )
      nil
    t))

;;;;; Note management

(defun org-roam-extras-new-note ()
  "Create a new `org-roam' note, prompting for its type."
  (interactive)
  (let* ((props (org-roam-extras-get-note-properties))
	 (dir (car props))
	 (tags (cadr props))
	 (name (read-from-minibuffer "Entry name: ")))
    (org-roam-extras-create-file-for-note name dir)
    (insert "#+title: " name "\n\n")
    (org-insert-heading)
    (insert name)
    (org-set-tags tags)
    (org-id-get-create)
    (org-extras-narrow-to-entry-and-children)
    (goto-char (point-max))))

(declare-function simple-extras-slugify "simple-extras")
(defun org-roam-extras-create-file-for-note (note-name &optional dir)
  "Create a file named after NOTE-NAME.
If DIR is nil, use `paths-dir-notes'."
  (let* ((dir (or dir paths-dir-notes))
	 (slug (simple-extras-slugify note-name))
	 (filename (file-name-with-extension slug "org")))
    (when (file-exists-p filename)
      (user-error (format "File `%s' already exists" filename)))
    (find-file (file-name-concat dir filename))))

(defun org-roam-extras-get-note-properties ()
  "Prompt the user to select a note type and return its directory and tags."
  (let ((note-type (completing-read
		    "Select note type: "
		    '("generic" "person" "Epoch" "Borges" "tango" "tlon-notes")))
	(tags)
	(dir))
    (pcase note-type
      ("generic"
       (setq tags "note")
       (setq dir paths-dir-notes))
      ("person"
       (setq tags "person")
       (setq dir paths-dir-people))
      ("Epoch"
       (setq tags "note")
       (setq dir paths-dir-epoch))
      ((or "Borges" "tango" "tlon-notes")
       (setq dir (file-name-concat paths-dir-dropbox note-type))))
    (list dir tags)))

(defun org-roam-extras-convert-heading-to-note ()
  "Convert the heading at point into a note in a separate file."
  (interactive)
  (let ((note-name (read-string "Note name: " (org-get-heading t t t t))))
    (save-restriction
      (org-narrow-to-subtree)
      (kill-region (point-min) (point-max)))
    (org-roam-extras-create-file-for-note note-name default-directory)
    (insert "#+title: " note-name "\n\n")
    (insert (current-kill 0))
    (goto-char (point-min))
    (org-next-visible-heading 1)
    (org-edit-headline note-name)))

;;;;; Node find

(defun org-roam-extras-node-find ()
  "Find and open an Org-roam node by its title or alias."
  (interactive)
  (widen)
  (org-extras-fold-show-all-headings)
  (org-roam-node-find)
  (recenter 1))

(autoload 'consult--read "consult")
;;;###autoload
(defun org-roam-extras-node-find-special (&optional filter-spec)
  "Return a list of selected headings sorted by priority.
The selection includes all headings with a priority and either no todo status or
the todo status TODO, and excludes all headings with a date (scheduled or
deadline).

Optional FILTER-SPEC can be:
- nil: no filter applied
- t or prefix arg: prompt user to filter by tag or directory
- (:tag TAG): filter by the specified TAG
- (:dir DIRECTORY): filter by the specified DIRECTORY"
  (interactive "P")
  (let* ((filter-spec (if (or (eq filter-spec t) current-prefix-arg)
                          (let ((filter-type (completing-read "Filter by: " '("tag" "directory"))))
                            (cond
                             ((equal filter-type "tag")
                              (cons :tag (org-roam-extras-node-select-tag)))
                             ((equal filter-type "directory")
                              ;; Use file-truename to resolve symlinks/aliases
                              (list :dir (file-truename (read-directory-name "Select directory: "))))
                             (t nil)))
                        filter-spec))
         ;; Extract tag or directory from the determined filter-spec
         (selection (when (eq (car-safe filter-spec) :tag)
                      (cdr filter-spec)))
         (directory (when (eq (car-safe filter-spec) :dir)
                      ;; Get the directory path from the spec (already canonicalized if interactive)
                      (cadr filter-spec)))
         ;; Build the directory clause for the SQL query if a directory was specified
         (dir-clause (when directory
                       ;; Ensure directory has trailing slash for LIKE pattern
                       `(like nodes:file ,(concat (file-name-as-directory directory) "%"))))
         (headings-with-priority
          (cond
           ;; Filter by tag
           (selection
            (org-roam-db-query `[:select [id file title priority]
                                         :from nodes
                                         :left-join tags
                                         :on (= nodes:id tags:node-id)
                                         :where (and
                                                 (= tags:tag ,selection)
                                                 (notnull nodes:priority)
                                                 (not (notnull nodes:scheduled))
                                                 (not (notnull nodes:deadline))
                                                 (or
                                                  (= nodes:todo "TODO")
                                                  (not (notnull nodes:todo))))
                                         :order-by (asc nodes:priority)]))
           ;; Filter by directory (using the original complex query conditions)
           (dir-clause
            (org-roam-db-query `[:select [id file title priority]
                                         :from nodes
                                         :where (and
                                                 (notnull nodes:priority)
                                                 (not (notnull nodes:scheduled))
                                                 (not (notnull nodes:deadline))
                                                 (or
                                                  (= nodes:todo "TODO")
                                                  (not (notnull nodes:todo)))
                                                 ,dir-clause) ; Add the directory clause
                                         :order-by (asc nodes:priority)]))
           ;; No filter (original complex query without tag/dir)
           (t
            (org-roam-db-query `[:select [id file title priority]
                                         :from nodes
                                         :where (and
                                                 (notnull nodes:priority)
                                                 (not (notnull nodes:scheduled))
                                                 (not (notnull nodes:deadline))
                                                 (or
                                                  (= nodes:todo "TODO")
                                                  (not (notnull nodes:todo))))
                                         :order-by (asc nodes:priority)]))))
         (result '()))
    ;; Process the results
    (dolist (record headings-with-priority)
      (let* ((id (nth 0 record))
             (title (nth 2 record))
             (priority (nth 3 record))
             (formatted-priority (if priority
                                     (format "[#%s] "
                                             (org-roam-extras--priority-to-string priority))
                                   ""))
             (formatted-heading (concat formatted-priority title)))
        (push (cons formatted-heading `(lambda ()
					 (org-id-goto ,id)))
              result)))
    (if result
	(let* ((candidates (reverse result))
	       (selection (consult--read
                           candidates
                           :prompt "Jump to heading: "
                           :category 'jump
                           :history t
                           :require-match t
                           :sort nil))
	       (action (cdr (assoc selection candidates))))
          (funcall action))
      (message "No headings found."))))

(defun org-roam-extras-node-select-tag ()
  "Prompt for tag selection from list of org tags."
  (interactive)
  (let* ((query-result (org-roam-db-query [:select :distinct [tag] :from tags]))
	 (tag-candidates (mapcar #'car query-result))
	 (selected-tag (consult--read tag-candidates
				      :prompt "Select a tag: "
				      :history 'org-roam-tag-history
				      :sort t
				      :require-match t)))
    (message "Selected tag: %s" selected-tag)
    selected-tag))

;;;;; Backlinks

;;;;;; backlink count
;; whether the count is shown in the modeline is controlled by the user option
;; `doom-modeline-extras-org-roam', of which see

(defun org-roam-extras-backlink-count ()
  "Return the number of org-roam backlinks for the current buffer."
  (when (derived-mode-p 'org-mode)
    (when-let* ((node-id (org-roam-id-at-point))
		(backlinks (org-roam-db-query
			    [:select [source] :from links :where (= dest $s1)]
			    node-id)))
      (length backlinks))))

(defun org-roam-extras-update-backlink-count ()
  "Update the number of backlinks for the current buffer."
  (setq org-roam-extras-current-backlink-count
	(org-roam-extras-backlink-count)))

(autoload 'doom-modeline-update-buffer-file-name "doom-modeline-segments")
(defun org-roam-extras-update-modeline ()
  "Update the modeline with the number of backlinks for the current buffer."
  (when (derived-mode-p 'org-mode)
    (org-roam-extras-update-backlink-count)
    (doom-modeline-update-buffer-file-name)))

;; (add-hook 'buffer-list-update-hook #'org-roam-extras-update-modeline)

;;;;;; backlink buffer

(defun org-roam-extras-show-backlink-buffer ()
  "Show the org-roam buffer if the current buffer has backlinks."
  (when (and org-roam-extras-auto-show-backlink-buffer
	     (derived-mode-p 'org-mode)
	     (member (org-roam-buffer--visibility) '(exists none)))
    (display-buffer (get-buffer-create org-roam-buffer))
    (org-roam-buffer-persistent-redisplay)))

;; (add-hook 'find-file-hook #'org-roam-extras-show-backlink-buffer)

;;;;; Get people

;;;###autoload
(defun org-roam-extras-get-people ()
  "Query title and ID of level-1 headings in files within the people directory."
  (org-roam-db-query
   [:select [nodes:title nodes:id]
            :from nodes
            :where (and (like nodes:file $s1)
                        (= nodes:level 1))
            :order-by [nodes:title]]
   (file-name-concat paths-dir-people "%")))

;;;;; File check

;;;###autoload
(defun org-roam--list-files-fd-org-roam (executable dir)
  "Return all Org-roam files under DIR, using EXECUTABLE, an fd wrapper.
`org-roam--list-files' calls this for the symbol `fd-org-roam' in
`org-roam-list-files-commands'.  It runs the bin/fd-org-roam wrapper
from the dotfiles, which adds the fd options org-roam has no way to
pass, with the wrapper's path quoted for the shell.  A cons such as
\(fd . PATH) in `org-roam-list-files-commands' does not work: in
`org-roam--list-files' the pattern variable shadows the result
variable, so the entry is skipped and the next method runs."
  (org-roam--list-files-fd (shell-quote-argument executable) dir))


;;;###autoload
(defun org-roam-extras-plainly-descendant-p (a b)
  "Return t if file A's name plainly lies under directory B, else nil.
Intended as `:before-until' advice for `org-roam-descendant-of-p',
which calls `file-truename' on both arguments to rule out A being B.
When A's expanded name extends B's as a directory, A is a descendant
unless a symlink inside B points back at B, so the advice answers
without resolving either name.  `org-roam-file-p' checks every file
in `org-roam-list-files' this way; on Google Drive the truename
calls took about three quarters of a 20-second listing.  Any other
case is left to the advised function."
  (and a b
       (let ((dir (file-name-as-directory (expand-file-name b)))
             (file (expand-file-name a)))
         (and (string-prefix-p dir file)
              (> (length file) (length dir))))))

;;;;; Additional roots

;;;###autoload
(defun org-roam-extras-list-files-in-all-roots (orig-fun)
  "Return ORIG-FUN's files plus the Org-roam files in the additional roots.
Intended as `:around' advice for `org-roam-list-files', which lists
`org-roam-directory' only.  Each existing directory in
`paths-dirs-org-additional' is listed the same way, with
`org-roam-directory' bound to it so that `org-roam-file-p' judges its
files relative to that root."
  (delete-dups
   (apply #'append
          (funcall orig-fun)
          (mapcar (lambda (dir)
                    (when (file-directory-p dir)
                      (let ((org-roam-directory dir))
                        (org-roam--list-files (expand-file-name dir)))))
                  paths-dirs-org-additional))))

;;;###autoload
(defun org-roam-extras-file-in-any-root-p (orig-fun &optional file)
  "Return non-nil if ORIG-FUN accepts FILE under any Org-roam root.
Intended as `:around' advice for `org-roam-file-p', which accepts only
files under `org-roam-directory'.  When it rejects FILE, the check is
repeated with `org-roam-directory' bound to each directory in
`paths-dirs-org-additional' that FILE plainly lies under, so the
extension and exclusion tests still apply.  Roots FILE is not under are
skipped without resolving names, as in
`org-roam-extras-plainly-descendant-p'."
  (or (funcall orig-fun file)
      (when-let* ((path (or file (buffer-file-name (buffer-base-buffer)))))
        (seq-some (lambda (dir)
                    (and (org-roam-extras-plainly-descendant-p path dir)
                         (let ((org-roam-directory dir))
                           (funcall orig-fun path))))
                  paths-dirs-org-additional))))

;;;;; Misc

(defun org-roam-extras-recent (days &optional limit)
  "Return Org-roam files modified in the last DAYS.
Optionally, return such list only if its length is less than LIMIT."
  (let ((cutoff (time-subtract (current-time) (days-to-time days)))
	file-list
	too-many)
    (catch 'done
      (dolist (row (org-roam-db-query
		    [:select [file mtime] :from files :order-by (desc mtime)]))
	(pcase-let ((`(,file ,mtime) row))
	  (unless (and mtime (time-less-p cutoff mtime))
	    (throw 'done nil))
	  (unless (and (stringp org-roam-file-exclude-regexp)
		       (string-match-p org-roam-file-exclude-regexp file))
	    (push file file-list)
	    (when (and limit (>= (length file-list) limit))
	      (setq too-many t)
	      (throw 'done nil))))))
    (unless too-many
      (nreverse file-list))))

(defun org-roam-extras-remove-file-level-properties ()
  "Remove `ID' properties from file-level drawer."
  (when (string= "r" (plist-get org-capture-plist :key))
    (goto-char (point-min))
    (unless (org-get-heading)
      (org-delete-property "ID")
      (org-extras-jump-to-first-heading)
      (org-id-get-create))))

;;;###autoload
(defun org-roam-extras-id-goto (id)
  "Open ID even if narrowed."
  (widen)
  (org-roam-id-open id nil)
  (widen)
  (org-roam-id-open id nil))

;;;;; Link replacement

;;;###autoload
(defun org-roam-extras-replace-star-links-with-id (dir &optional nocase dirs)
  "Replace star-links with id-links in every Org file inside DIR.
Turn links of the form

     [[*Title][Description]]

into

     [[id:UUID][Description]]

where UUID is the Org-ID of the node whose title is exactly TITLE.
When NOCASE (\\[universal-argument]) is non-nil the title match is
case-insensitive.  DIRS, if non-nil, restricts the search scope.

The command is completely automatic -- it visits the file, performs the
substitutions, and saves the buffer when something changed."
  (interactive "DDirectory with Org files: \nP")
  (dolist (file (directory-files dir t "\\.org\\'"))
    (message "Processing %s" file)
    (when (org-roam-extras--replace-star-links-with-id-in-file file nocase dirs)
      (message "Updated %s" file))))

;;;###autoload
(defun org-roam-extras--replace-star-links-with-id-in-file (file &optional nocase dirs)
  "Replace [[*Title][Desc]] links with [[id:UUID][Desc]] in FILE.
Return non-nil when FILE was modified.  When NOCASE is non-nil the title match
is case-insensitive.  DIRS, if non-nil, restricts the search scope."
  (with-current-buffer (find-file-noselect file)
    (save-excursion
      (widen)
      ;; Use org-element to robustly locate internal star links and perform
      ;; replacements.  This avoids the positional drift and malformed edits
      ;; seen with ad-hoc regex scans.
      (let* ((parse-tree (org-element-parse-buffer))
             (matches '())
             (changed nil)
             (case-fold-search nocase))
        ;; Collect every [[*Title][Desc]] link together with its bounds.
        (org-element-map parse-tree 'link
          (lambda (lnk)
            (let* ((type (org-element-property :type lnk))
                   (path (org-element-property :path lnk)))
              (when (and (or (null type) (string= type "fuzzy"))
                         (string-prefix-p "*" path))
                (let* ((title (substring path 1))      ; drop leading “*”
                       (desc  (if-let ((cb (org-element-property :contents-begin lnk)))
                                   (string-trim
                                    (buffer-substring-no-properties
                                     cb (org-element-property :contents-end lnk)))
                                 title))
                       (id    (ignore-errors
                                (org-roam-extras-get-id-of-title title nocase dirs))))
                  (when id
                    (push (list (org-element-property :begin lnk)
                                (org-element-property :end   lnk)
                                (format "[[id:%s][%s]]" id desc))
                          matches)))))))
        ;; Perform the edits from the end of the buffer forward so recorded
        ;; positions remain valid.
        (dolist (m (sort matches (lambda (a b) (> (car a) (car b)))))
          (let ((beg (nth 0 m))
                (end (nth 1 m))
                (replacement (nth 2 m)))
            (setq changed t)
            (goto-char beg)
            (delete-region beg end)
            (insert replacement)))
        (when changed
          (save-buffer))
        changed))))


;;;###autoload
(defun org-roam-extras-get-id-of-title (title &optional nocase dirs)
  "Return the Org-ID of the node whose TITLE matches exactly.

When NOCASE is non-nil the title comparison is case-insensitive.
If DIRS is a list of directories, only nodes whose source file
resides inside one of those directories (or their subdirectories)
are considered.

An error is signalled when no node (or more than one node)
satisfies these criteria."
  (let* ((rows (org-roam-db-query
                (vconcat
                 [:select [id file] :from nodes :where (= title $s1)]
                 (when nocase [:collate NOCASE]))
                title)))
    ;; Restrict to rows whose file is under one of DIRS, if given
    (when dirs
      ;; Accept a single directory string as well as a list.
      (setq dirs (if (listp dirs) dirs (list dirs)))
      (setq rows
            (cl-remove-if-not
             (lambda (row)
               (let ((file (cadr row)))
                 (seq-some
                  (lambda (dir)
                    (string-prefix-p
                     (file-name-as-directory (file-truename dir))
                     (file-truename file)))
                  dirs)))
             rows)))
    (cond
     ((null rows)
      (user-error "No node with title “%s”" title))
     ((> (length rows) 1)
      (user-error "Multiple nodes share the title “%s”" title))
     (t (caar rows)))))

;;;;; Node hierarchy

;; adapted from
;; github.com/org-roam/org-roam/wiki/User-contributed-Tricks#showing-node-hierarchy
(cl-defmethod org-roam-node-hierarchy ((node org-roam-node))
  "Return a hierarchy string for NODE showing file title and outline path."
  (let ((level (org-roam-node-level node)))
    (concat
     (when (> level 0)
       (concat
        (propertize (org-roam-node-file-title node) 'face 'org-level-1)
        " > "))
     ;; This is a hacky propertization because it doesn't color the
     ;; intermediate headings differently, but doing that slowed
     ;; down the function too much.
     (when (> level 1)
       (concat
        (propertize (string-join (org-roam-node-olp node) " > ") 'face 'org-level-2)
        " > "))
     (propertize (org-roam-node-title node) 'face 'org-level-3))))

;;;;; DB sync

(declare-function simple-extras-run-scheduled-job "simple-extras")

(defvar org-roam-extras--db-sync-timer nil
  "Idle timer that syncs the Org Roam database.")

(defun org-roam-extras-setup-db-sync ()
  "Disable autosync and schedule periodic DB sync via an idle timer.
The sync runs through `simple-extras-run-scheduled-job', which reports
its failures.  Calling this again replaces the timer."
  (org-roam-db-autosync-mode -1)
  (when (timerp org-roam-extras--db-sync-timer)
    (cancel-timer org-roam-extras--db-sync-timer))
  (setq org-roam-extras--db-sync-timer
        (run-with-idle-timer (* 20 60) t
                             #'simple-extras-run-scheduled-job #'org-roam-db-sync)))

;;;;; Statistics

(defun org-roam-extras-count-todos-and-efforts ()
  "Count open TODO headings and sum effort estimates in org-roam."
  (interactive)
  (let* ((done-keywords (or (with-temp-buffer
			      (delay-mode-hooks (org-mode))
			      org-done-keywords)
			    '("DONE" "CANCELLED" "DELEGATED")))
	 (rows (org-roam-db-query
		[:select [todo properties] :from nodes
			 :where (notnull todo)]))
	 (todo-count 0)
	 (total-minutes 0))
    (dolist (row rows)
      (let* ((todo (nth 0 row))
	     (props (nth 1 row))
	     (effort (cdr (assoc "EFFORT" props))))
	(unless (member todo done-keywords)
	  (cl-incf todo-count)
	  (when effort
	    (cl-incf total-minutes (org-duration-to-minutes effort))))))
    (let* ((hours (floor total-minutes 60))
	   (mins (mod (floor total-minutes) 60))
	   (msg (format "Org-roam has %d open TODO%s with %d:%02d in effort estimates."
			todo-count
			(if (= todo-count 1) "" "s")
			hours mins)))
      (message msg)
      msg)))

;;;;; Batch processing dump

(defun org-roam-extras-dump-actionable-todos (output-file &optional filter-spec)
  "Write actionable org-roam TODOs to OUTPUT-FILE as a JSON array.
Return the number of records written.

A TODO is actionable when its todo keyword is set, is not in
`org-done-keywords', and the node has no scheduled or deadline date.  Each
record is a JSON object with keys id, file, title, priority, todo, effort,
tags, and olp.

Optional FILTER-SPEC mirrors `org-roam-extras-node-find-special':
- nil: no filter
- (:tag . TAG): only nodes tagged TAG
- (:dir DIRECTORY): only nodes whose file lives under DIRECTORY"
  (let* ((done-keywords (or (with-temp-buffer
			      (delay-mode-hooks (org-mode))
			      org-done-keywords)
			    '("DONE" "CANCELLED" "DELEGATED")))
	 (rows (org-roam-extras--dump-todos-query filter-spec))
	 (records (delq nil
			(mapcar (lambda (row)
				  (org-roam-extras--row-to-todo-record
				   row done-keywords))
				rows))))
    (with-temp-file output-file
      (insert (json-encode (vconcat records))))
    (length records)))

(defun org-roam-extras--dump-todos-query (filter-spec)
  "Query org-roam-db for active TODO node rows.
FILTER-SPEC is nil, (:tag . TAG), or (:dir DIRECTORY).  Returns a list of
rows shaped as (ID FILE TITLE PRIORITY TODO PROPERTIES OLP)."
  (let ((tag (when (eq (car-safe filter-spec) :tag) (cdr filter-spec)))
	(dir (when (eq (car-safe filter-spec) :dir) (cadr filter-spec))))
    (cond
     (tag (org-roam-extras--dump-todos-query-tag tag))
     (dir (org-roam-extras--dump-todos-query-dir dir))
     (t (org-roam-extras--dump-todos-query-all)))))

(defun org-roam-extras--dump-todos-query-tag (tag)
  "Return active TODO rows from org-roam-db tagged with TAG."
  (org-roam-db-query
   `[:select [nodes:id nodes:file nodes:title nodes:priority
		       nodes:todo nodes:properties nodes:olp]
	     :from nodes
	     :left-join tags
	     :on (= nodes:id tags:node-id)
	     :where (and (= tags:tag ,tag)
			 (notnull nodes:todo)
			 (not (notnull nodes:scheduled))
			 (not (notnull nodes:deadline)))]))

(defun org-roam-extras--dump-todos-query-dir (dir)
  "Return active TODO rows from org-roam-db whose file lives under DIR."
  (let ((dir-prefix (concat (file-name-as-directory dir) "%")))
    (org-roam-db-query
     `[:select [id file title priority todo properties olp]
	       :from nodes
	       :where (and (notnull todo)
			   (not (notnull scheduled))
			   (not (notnull deadline))
			   (like nodes:file ,dir-prefix))])))

(defun org-roam-extras--dump-todos-query-all ()
  "Return all active TODO rows from org-roam-db."
  (org-roam-db-query
   `[:select [id file title priority todo properties olp]
	     :from nodes
	     :where (and (notnull todo)
			 (not (notnull scheduled))
			 (not (notnull deadline)))]))

(defun org-roam-extras--row-to-todo-record (row done-keywords)
  "Convert ROW to a TODO record alist, or nil if its todo is in DONE-KEYWORDS.
ROW has shape (ID FILE TITLE PRIORITY TODO PROPERTIES OLP)."
  (let ((id (nth 0 row))
	(todo (nth 4 row)))
    (unless (member todo done-keywords)
      `((id . ,id)
	(file . ,(nth 1 row))
	(title . ,(nth 2 row))
	(priority . ,(org-roam-extras--priority-to-string (nth 3 row)))
	(todo . ,todo)
	(effort . ,(cdr (assoc "EFFORT" (nth 5 row))))
	(tags . ,(vconcat (org-roam-extras--node-tags id)))
	(olp . ,(vconcat (nth 6 row)))))))

(defun org-roam-extras--priority-to-string (priority)
  "Convert a PRIORITY value from org-roam-db to a string, or nil if absent."
  (cond
   ((null priority) nil)
   ((integerp priority) (org-priority-to-string priority))
   ((stringp priority) priority)
   (t (format "%s" priority))))

(defun org-roam-extras--node-tags (id)
  "Return tag strings for org-roam node ID."
  (mapcar #'car
	  (org-roam-db-query `[:select tag :from tags :where (= node-id ,id)])))

(provide 'org-roam-extras)
;;; org-roam-extras.el ends here
