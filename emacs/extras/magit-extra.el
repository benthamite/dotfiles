;;; magit-extra.el --- Extensions for magit -*- lexical-binding: t -*-

;; Copyright (C) 2026

;; Author: Pablo Stafforini
;; URL: https://github.com/benthamite/dotfiles/tree/master/emacs/extras/magit-extras.el
;; Version: 0.2
;; Package-Requires: ((magit "3.1") (paths "0.1"))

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

;; Extensions for `magit'.

;;; Code:

(require 'magit)
(require 'paths)

(declare-function magit-toplevel "magit-git")

;;;; Functions

;; adapted from Sacha Chua
;;;###autoload
(defun magit-extras-stage-commit-and-push (message &optional file no-push)
  "Stage modifications, commit with MESSAGE and push to remote.
If FILE is provided, only stage and commit that file.  If NO-PUSH is non-nil, do
not push to remote."
  (interactive
   (list (progn (magit-diff-unstaged) (read-string "Commit Message: "))))
  (when (or (magit-anything-staged-p)
            (magit-anything-unstaged-p))
    (if file
        (magit-stage-files (list file))
      (magit-stage-modified t))
    (magit-commit-create (list "-m" message)))
  (unless no-push
    (call-interactively #'magit-push-current-to-pushremote)))

(defcustom magit-extras-midnight-repo-sync-program
  (file-name-concat paths-dir-dotfiles "bin/midnight-repo-sync")
  "Program that commits, integrates and pushes the repositories it is given.
It reports every failure through the shared alert service itself."
  :type 'file
  :group 'magit)

;;;###autoload
(defun magit-extras-stage-commit-and-push-all-repos ()
  "Commit, integrate and push every repository in `paths-dir-all-repos'.
First revert unmodified buffers visiting files in them, so that on-disk
changes made outside Emacs are not clobbered by stale buffer contents.
Then run `magit-extras-midnight-repo-sync-program' asynchronously, so
that fetching and pushing never block Emacs, and report its failures."
  (dolist (directory paths-dir-all-repos)
    (magit-extras-revert-clean-buffers-in-directory directory))
  (make-process :name "midnight-repo-sync"
                :buffer (get-buffer-create " *midnight-repo-sync*")
                :command (cons (expand-file-name
                                magit-extras-midnight-repo-sync-program)
                               paths-dir-all-repos)
                :connection-type 'pipe
                :noquery t
                :sentinel #'magit-extras--midnight-repo-sync-sentinel))

(declare-function simple-extras-scheduled-job-failed "simple-extras")

(defun magit-extras--midnight-repo-sync-sentinel (process event)
  "Revert buffers changed by PROCESS's merges and report a failure EVENT.
The program reports each repository's failure through the shared alert
service; a non-zero exit means that report or its heartbeat was not
delivered, so it is reported here with `simple-extras-scheduled-job-failed',
without the grace period: only `midnight-hook' runs the program, once a
day, so nothing reruns it within the hour."
  (when (memq (process-status process) '(exit signal))
    (let ((enable-local-variables :safe))
      (dolist (directory paths-dir-all-repos)
        (magit-extras-revert-clean-buffers-in-directory directory)))
    (unless (zerop (process-exit-status process))
      (simple-extras-scheduled-job-failed
       'magit-extras-stage-commit-and-push-all-repos
       (list 'error (format "midnight-repo-sync %s; see buffer \" *midnight-repo-sync*\""
                            (string-trim event)))
       t))))

(defun magit-extras-revert-clean-buffers-in-directory (directory)
  "Revert unmodified file-visiting buffers under DIRECTORY.
Only buffers whose files still exist on disk and that have no
unsaved edits are reverted."
  (dolist (buf (buffer-list))
    (when-let ((file (buffer-file-name buf)))
      (when (and (file-in-directory-p file directory)
                 (file-exists-p file)
                 (not (buffer-modified-p buf)))
        (with-current-buffer buf
          (revert-buffer t t t))))))

;; gist.github.com/dotemacs/9a0433341e75e01461c9
(defun magit-extras-parse-url (url)
  "Convert a git remote location as a HTTP URL."
  (if (string-match "^http" url)
      url
    (replace-regexp-in-string "\\(.*\\)@\\(.*\\):\\(.*\\)\\(\\.git?\\)"
			      "https://\\2/\\3"
			      url)))

(defun magit-extras-move-point-to-start ()
  "Move point to the start of the buffer."
  (run-at-time 0.3 nil #'(lambda () (goto-char (point-min)))))

(defun magit-extras-get-commit-file (&optional path)
  "Get file to commit.
If more than one file is being committed, get the first one.  By default, the
path of file returned is relative to the current repository.  If PATH is `full',
return instead the full path; if PATH is `sans-dir', return the filename only."
  (let ((file (car (magit-staged-files))))
    (unless file (user-error "No staged file found"))
    (pcase path
      ('full (file-name-concat (magit-toplevel) file))
      ('sans-dir (file-name-nondirectory file))
      (_ file))))

(autoload 'org-entry-get "org")
(defun magit-extras-get-commit-heading ()
  "Get the `org-mode' heading above the code to be committed.
Get the staged diff via git to find the first changed line, then return the Org
heading enclosing that line in the committed file."
  (let* ((relative (magit-extras-get-commit-file))
	 (full (file-name-concat (magit-toplevel) relative))
	 (line (with-temp-buffer
		 (magit-git-insert "diff" "--cached" "--unified=0" "--" relative)
		 (goto-char (point-min))
		 (when (re-search-forward "^@@ -[0-9,]+ \\+\\([0-9]+\\)" nil t)
		   (string-to-number (match-string 1))))))
    (unless line
      (user-error "No staged hunks found for %s" relative))
    (with-current-buffer (find-file-noselect full)
      (save-excursion
	(goto-char (point-min))
	(forward-line (1- line))
	(when-let* ((heading (org-entry-get nil "ITEM")))
	  (replace-regexp-in-string "\\([*/_=~+]\\)\\(.+?\\)\\1" "\\2" heading))))))

;;;###autoload
(defun magit-extras-checkout-tag-with-submodules ()
  "Prompt for a tag and check it out in main repo and all submodules."
  (interactive)
  (let* ((tags (magit-list-tags))
         (choices (append '("main") tags))
         (selection (completing-read "Checkout tag or main: " choices nil t)))
    (magit-run-git "checkout" "-f" selection)  ; force checkout of main repo
    (if (string= selection "main")
        (progn
          (magit-run-git "submodule" "foreach" "--recursive" "git" "checkout" "main")
          (magit-run-git "submodule" "foreach" "--recursive" "git" "pull"))
      (progn
        (magit-run-git "submodule" "foreach" "--recursive" "git" "reset" "--hard")
        (magit-run-git "submodule" "update" "--recursive" "--init" "--force")))))

;;;;; dirty repo

;;;###autoload
(defun magit-extras-repo-is-dirty-p (&optional repo-path)
  "Return t iff the repository at REPO-PATH is dirty.
If REPO-PATH is nil, use the current repository."
  (let ((default-directory (or repo-path default-directory)))
    (and (file-directory-p default-directory)
	 (magit-git-repo-p default-directory)
	 (magit-anything-modified-p))))

(declare-function alert "alert")
;;;###autoload
(defun magit-extras-warn-if-repo-is-dirty (&optional repo-path)
  "Check if repository at REPO-PATH is dirty and emit an alert if so.
If REPO-PATH is nil, use the current repository."
  (when (magit-extras-repo-is-dirty-p repo-path)
    (alert (format "Repository at %s is dirty!" repo-path))))

;;;;; auto-pull

;;;###autoload
(defun magit-extra-async-pull (repo)
  "Asynchronously pull from the remote repository at REPO."
  (unless (file-exists-p repo) (user-error "Repo %S not on disk" repo))
  (let ((default-directory repo))
    (make-process
     :name "git-async-pull"
     :buffer "*git-async-pull*"
     :command (list "git" "pull")
     :sentinel
     (lambda (_ event)
       (unless (string= event "finished\n")
	 (message "[magit-extra-async-pull] Error Fetching %s" repo))))))

;;;;; pull all submodules

(defun magit-extras-pull-including-submodules (&rest _)
  "Pull all submodules in repos containing submodules."
  (let ((toplevel (magit-toplevel)))
    (when (and toplevel (file-exists-p (expand-file-name ".gitmodules" toplevel)))
      (message "Magit: Updating submodules...")
      (magit-extras-pull-all-submodules (magit-submodule-arguments "--recursive")))))

(advice-add 'magit-pull :after #'magit-extras-pull-including-submodules)

;;;;; confirm when pushing

(defun magit-extras--guard-production (&rest _args)
  "Warn before pushing to production branches."
  (when-let ((branch (or (ignore-errors (magit-get-push-branch))
                         (magit-get-upstream-branch))))
    (when (and branch (string-match-p "production" branch))
      (unless (yes-or-no-p (format "WARNING: Push to '%s'? " branch))
        (user-error "Push cancelled")))))

(advice-add 'magit-push-current-to-pushremote :before #'magit-extras--guard-production)
(advice-add 'magit-push-current-to-upstream   :before #'magit-extras--guard-production)

;;;;; transient

(defun magit-extras-get-unstaged-files ()
  "Get a list of unstaged files in the current Git repository."
  (magit-git-lines "diff" "--name-only" "--diff-filter=d"))

(defun magit-extras-track-file (file)
  "Track FILE in the current Git repository."
  (magit-call-git "add" (expand-file-name file)))

(transient-define-suffix magit-extras-update-all-submodules (args)
  "Update submodules to the commit recorded in the superproject."
  :class 'magit--git-submodule-suffix
  :description "Update recorded       git submodule update --init [--recursive]"
  (interactive (list (magit-submodule-arguments "--recursive")))
  (magit-with-toplevel
    (magit-run-git-async "submodule" "update" "--init" args)))

(transient-define-suffix magit-extras-pull-all-submodules (_args)
  "Pull latest changes in all submodules."
  :class 'magit--git-submodule-suffix
  :description "Pull all modules      git submodule foreach --recursive git pull"
  (interactive (list (magit-submodule-arguments "--recursive"))) ; Pass --recursive if needed, though foreach already has it
  (magit-with-toplevel
    (magit-run-git-async "submodule" "foreach" "--recursive" "git" "pull")))

(transient-define-prefix magit-extras-dispatch ()
  "Invoke a Magit command from a list of available commands."
  :info-manual "(magit)Top"
  ["Transient and dwim commands"
   ;; → bound in magit-mode-map or magit-section-mode-map
   ;; ↓ bound below
   [("A" "Apply"          magit-cherry-pick)
    ;; a                  ↓
    ("b" "Branch"         magit-branch)
    ("B" "Bisect"         magit-bisect)
    ("c" "Commit"         magit-commit)
    ("C" "Clone"          magit-clone)
    ("d" "Diff"           magit-diff)
    ("D" "Diff (change)"  magit-diff-refresh)
    ("e" "Ediff (dwim)"   magit-ediff-dwim)
    ("E" "Ediff"          magit-ediff)
    ("f" "Fetch"          magit-fetch)
    ("F" "Pull"           magit-pull)
    ;; g                  ↓
    ;; G                → magit-refresh-all
    ("h" "Help"           magit-info)
    ("H" "Section info"   magit-describe-section :if-derived magit-mode)]
   [("i" "Ignore"         magit-gitignore)
    ("I" "Init"           magit-init)
    ("j" "Jump to section"magit-status-jump  :if-mode     magit-status-mode)
    ("j" "Display status" magit-status-quick :if-not-mode magit-status-mode)
    ("J" "Display buffer" magit-display-repository-buffer)
    ;; k                  ↓
    ;; K                → magit-file-untrack
    ("l" "Log"            magit-log)
    ("L" "Log (change)"   magit-log-refresh)
    ("m" "Merge"          magit-merge)
    ("M" "Remote"         magit-remote)
    ("n" "Forge"          forge-dispatch)
    ;; N       reserved → forge-dispatch
    ("o" "Submodule"      magit-submodule)
    ("O" "Subtree"        magit-subtree)
    ("p" "Pull"           magit-pull)
    ;; P                → magit-section-backward
    ;; q                → magit-mode-bury-buffer
    ("Q" "Command"        magit-git-command)]
   [("r" "Rebase"         magit-rebase)
    ;; R                → magit-file-rename
    ;; s                  ↓
    ;; S                  ↓
    ("t" "Tag"            magit-tag)
    ("T" "Note"           magit-notes)
    ;; u                  ↓
    ;; U                  ↓
    ;; v                  ↓
    ("V" "Revert"         magit-revert)
    ("w" "Apply patches"  magit-am)
    ("W" "Format patches" magit-patch)
    ;; x                → magit-reset-quickly
    ("X" "Reset"          magit-reset)
    ("y" "Show Refs"      magit-show-refs)
    ("Y" "Cherries"       magit-cherry)
    ("z" "Stash"          magit-stash)
    ("Z" "Worktree"       magit-worktree)
    ("." "Push"           magit-push)
    ("!" "Run"            magit-run)]]
  ["Applying changes"
   :if-derived magit-mode
   [("a" "Apply"          magit-apply)
    ("v" "Reverse"        magit-reverse)
    ("k" "Discard"        magit-discard)]
   [("s" "Stage"          magit-stage)
    ("u" "Unstage"        magit-unstage)]
   [("S" "Stage all"      magit-stage-modified)
    ("U" "Unstage all"    magit-unstage-all)]]
  ["Essential commands"
   :if-derived magit-mode
   [("g" "       refresh current buffer"   magit-refresh)
    ("q" "       bury current buffer"      magit-mode-bury-buffer)
    ("<tab>" "   toggle section at point"  magit-section-toggle)
    ("<return>" "visit thing at point"     magit-visit-thing)]
   [("C-x m"    "show all key bindings"    describe-mode)
    ("C-x i"    "show Info manual"         magit-info)]])

(advice-add 'magit-dispatch :override #'magit-extras-dispatch)

(defun magit-extras-with-editor-finish-and-push ()
  "Finish editing and push commit."
  (interactive)
  (with-editor-finish nil)
  (call-interactively #'magit-push-current-to-pushremote))

(provide 'magit-extra)
;;; magit-extra.el ends here
