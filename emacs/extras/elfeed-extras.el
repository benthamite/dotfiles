;;; elfeed-extras.el --- Extensions for elfeed -*- lexical-binding: t -*-

;; Copyright (C) 2026

;; Author: Pablo Stafforini
;; URL: https://github.com/benthamite/dotfiles/tree/master/emacs/extras/elfeed-extras.el
;; Version: 0.2
;; Package-Requires: ((elfeed))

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

;; Extensions for `elfeed'.

;;; Code:

(require 'elfeed)
(require 'elfeed-show)

;;;; Functions

;; Borrowed from Prot
(defun elfeed-extras-show-visit-in-eww (&optional link)
  "Browse current entry's link or optional LINK in `eww'.
Only show the readable part once the website loads.  This can fail on
poorly-designed websites."
  (interactive)
  (let* ((entry (if (derived-mode-p 'elfeed-show-mode)
                    elfeed-show-entry
                  (elfeed-search-selected :ignore-region)))
         (link (or link (elfeed-entry-link entry))))
    (eww link)
    (add-hook 'eww-after-render-hook 'eww-readable nil t)))

(defun elfeed-extras-mark-all-as-read ()
  "Mark all entries as read."
  (interactive)
  (call-interactively 'mark-whole-buffer)
  (elfeed-search-untag-all-unread))

(defun elfeed-extras-kill-link-url-of-entry ()
  "Add link of current entry to kill ring."
  (interactive)
  (let ((link (elfeed-entry-link elfeed-show-entry)))
    (when link
      (message "Copied link: %s" link)
      (kill-new link))))

(defun elfeed-extras-filter-tags (tags)
  "Restrict entries to those with TAGS, or to all entries if already restricted."
  (elfeed-search-set-filter tags)
  (if (string= tags "")
      (message "Showing everything")
    (message (concat "Showing " tags))))

(defvar elfeed-extras-toggle-read-entries t)
(defun elfeed-extras-toggle-read-entries ()
  "Toggle between showing and hiding read entries."
  (interactive)
  (if elfeed-extras-toggle-read-entries
      (elfeed-extras-filter-tags "")
    (elfeed-extras-filter-tags "+unread"))
  (setq elfeed-extras-toggle-read-entries (not elfeed-extras-toggle-read-entries)))

(defvar elfeed-extras-toggle-wiki-entries t)
(defun elfeed-extras-toggle-wiki-entries ()
  "Toggle between showing all, or only `wiki', unread entries."
  (interactive)
  (if elfeed-extras-toggle-wiki-entries
      (elfeed-extras-filter-tags "+unread +wiki")
    (elfeed-extras-filter-tags "+unread -wiki"))
  (setq elfeed-extras-toggle-wiki-entries (not elfeed-extras-toggle-wiki-entries)))

(declare-function zotra-extras-add-entry "zotra-extras")
(declare-function rmh-elfeed-org-process "elfeed-org")
(defvar rmh-elfeed-org-files)
(defvar rmh-elfeed-org-tree-id)
(defun elfeed-extras-add-entry ()
  "Add current URL to bibfile and generate associated PDF and HTML files."
  (interactive)
  (when (derived-mode-p 'elfeed-show-mode)
    (zotra-extras-add-entry (elfeed-entry-link elfeed-show-entry))))

(defun elfeed-extras-jump-to-next-link ()
  "Jump to next link after point in the current entry."
  (interactive)
  (elfeed-show-next-link)
  (recenter))

;;;###autoload
(defun elfeed-extras-update ()
  "Update all feeds in `elfeed-feeds'.
Unlike `elfeed-update', this function will update the database even if `elfeed'
isn’t open."
  (when (fboundp 'rmh-elfeed-org-process)
    (rmh-elfeed-org-process rmh-elfeed-org-files rmh-elfeed-org-tree-id))
  (elfeed-db-ensure)
  (elfeed-update)
  (message "Elfeed update started in background."))

;;;;; Feeds that keep failing

;; A feed that fails once is retried by the next update; one that fails
;; every update for a day has moved, died or changed format.  Until 7 Dec
;; 2026 both only reached elfeed's log.  The second is reported under the job
;; `elfeed-feed', which the launchd registry's `emacs_jobs' sends to the
;; responder's weekly digest: worth knowing, never urgent (Pablo, 8 Dec
;; 2026).  The first is not reported, since the next update covers it
;; (dotfiles claude/context/alerting.md, "Nothing to do, no alert").

(defvar simple-extras-scheduled-job-current)
(declare-function simple-extras-scheduled-job-failed "simple-extras")

(defcustom elfeed-extras-feed-failure-report-after (* 24 60 60)
  "Seconds a feed must fail every update before its failure is reported."
  :type 'natnum
  :group 'elfeed)

(defvar elfeed-extras--feed-failures (make-hash-table :test #'equal)
  "Feeds failing since their last successful update.
Each URL maps to (SINCE ERROR REPORTED): when the failures began, the
latest error, and whether they were reported.")

(defvar elfeed-extras--feeds-failed-now (make-hash-table :test #'equal)
  "Feeds whose current update failed, until `elfeed-update-hook' runs for it.")

(defun elfeed-extras-record-feed-failure (url error)
  "Record that updating the feed at URL failed with ERROR.
Run from `elfeed-http-error-hook' and `elfeed-parse-error-hook'.  Report
the feed once it has failed every update for
`elfeed-extras-feed-failure-report-after' seconds, without the grace period
of `simple-extras-scheduled-job-failed': this report is made only once and
already waited for the failure to persist."
  (let* ((now (float-time))
         (text (if (stringp error) error (format "%S" error)))
         (entry (or (gethash url elfeed-extras--feed-failures) (list now nil nil))))
    (setf (nth 1 entry) text)
    (puthash url entry elfeed-extras--feed-failures)
    (puthash url t elfeed-extras--feeds-failed-now)
    (when (and (not (nth 2 entry))
               (>= (- now (car entry)) elfeed-extras-feed-failure-report-after))
      (setf (nth 2 entry) t)
      (simple-extras-scheduled-job-failed
       'elfeed-feed
       (list 'error (format "the feed %s has failed every update for over %s; last error: %s"
                            url (format-seconds "%Y, %D, %H" elfeed-extras-feed-failure-report-after)
                            (truncate-string-to-width text 200)))
       t))))

(defun elfeed-extras-record-feed-update (url)
  "Forget the failures of the feed at URL if its update just succeeded.
Run from `elfeed-update-hook', which elfeed runs after every update,
failed or not."
  (if (gethash url elfeed-extras--feeds-failed-now)
      (remhash url elfeed-extras--feeds-failed-now)
    (remhash url elfeed-extras--feed-failures)))

(defun elfeed-extras-disable-undo ()
  "Disable undo in the *elfeed-search* buffer."
  (when (eq major-mode 'elfeed-search-mode)
    (setq-local buffer-undo-list nil)))

;;;;; elfeed ‘follow mode’

;; this implements an analogy of `org-agenda-follow-mode': as point is moved
;; across the `elfeed' search buffer, the corresponding entry is shown in the
;; other window
(defun elfeed-extras-display-buffer (buffer)
  "Display BUFFER in the other window, without focusing on it."
  (pop-to-buffer buffer 'window-extras-switch-to-last-window))

(defun elfeed-extras-follow-entry (lines)
  "Move LINES down and display the corresponding entry in the other window."
  (forward-line lines)
  (recenter)
  (call-interactively #'elfeed-search-show-entry)
  (select-window (previous-window))
  (unless elfeed-search-remain-on-entry (forward-line -1)))

(defun elfeed-extras-follow-next ()
  "Move point to the next entry and display it in the other window."
  (interactive)
  (elfeed-extras-follow-entry 1))

(defun elfeed-extras-follow-previous ()
  "Move point to the previous entry and display it in the other window."
  (interactive)
  (elfeed-extras-follow-entry -1))

(provide 'elfeed-extras)
;;; elfeed-extras.el ends here

