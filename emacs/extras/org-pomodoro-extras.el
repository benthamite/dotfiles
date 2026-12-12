;;; org-pomodoro-extras.el --- Extensions for org-pomodoro -*- lexical-binding: t -*-

;; Copyright (C) 2026

;; Author: Pablo Stafforini
;; URL: https://github.com/benthamite/dotfiles/tree/master/emacs/extras/org-pomodoro-extras.el
;; Version: 0.2
;; Package-Requires: ((emacs "24.4") (org-pomodoro "2.1") (el-patch "1.1"))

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

;; Extensions for `org-pomodoro', including a lock that covers the screen when
;; a pomodoro finishes until an NFC tag elsewhere in the house is tapped, and
;; the start of the next pomodoro a few minutes after the tap.

;;; Code:

(require 'el-patch)
(require 'org-clock)
(require 'org-pomodoro)

;;;; Options

(defgroup org-pomodoro-extras nil
  "Extensions for `org-pomodoro'."
  :group 'org-pomodoro)

(defcustom org-pomodoro-extras-break-lock-command
  (list (expand-file-name "~/repos/dotfiles/bin/pomodoro-break-lock"))
  "Command that locks the screen until the break tag is tapped.
A list of the program and its arguments."
  :type '(repeat string)
  :group 'org-pomodoro-extras)

(defcustom org-pomodoro-extras-auto-start-delay 4
  "Minutes between the end of the break lock and the next pomodoro.
When the lock ends, a break of this length starts, unless the running break
has longer left.  When that break finishes, a pomodoro starts on the task
clocked last.  If nil, no pomodoro is started automatically."
  :type '(choice (number :tag "Minutes")
		 (const :tag "Do not start the next pomodoro" nil))
  :group 'org-pomodoro-extras)

(defcustom org-pomodoro-extras-auto-start-limit 120
  "Minutes after a pomodoro finishes within which the next one may start.
The next pomodoro is not started when the break lock ends later than this, or
when you come back to the computer later than this.  If nil, there is no
limit."
  :type '(choice (number :tag "Minutes")
		 (const :tag "No limit" nil))
  :group 'org-pomodoro-extras)

;;;; Variables

(defvar org-pomodoro-extras--break-lock-process nil
  "Process of the latest break lock, or nil if none was started.")

(defvar org-pomodoro-extras--auto-start-timer nil
  "Timer that starts the next pomodoro once you are at the computer.")

(defvar org-pomodoro-extras--last-finished nil
  "Time at which the latest pomodoro finished, or nil if none did.")

(defconst org-pomodoro-extras--away-seconds 60
  "Seconds without input after which you count as away from the computer.")

(defconst org-pomodoro-extras--auto-start-poll-seconds 5
  "Seconds between checks for your return while the next pomodoro waits.")

;;;; Functions

(defun org-extras-pomodoro-format-timer ()
  "Format the `org-pomodoro' timer.
We set this value by advising `org-pomodoro' so that the pomodoro count is
updated."
  (setq org-pomodoro-format
	(concat "🍅 %s"
		(format "|%s" (number-to-string org-pomodoro-count)))))

;;;;; Break lock

;;;###autoload
(define-minor-mode org-pomodoro-extras-break-lock-mode
  "Lock the screen after each pomodoro until the break tag is tapped.
The next pomodoro then starts by itself, as
`org-pomodoro-extras-auto-start-delay' describes.  Turning the mode off does
not remove a lock that has already started."
  :global t
  :group 'org-pomodoro-extras
  (cond
   (org-pomodoro-extras-break-lock-mode
    (add-hook 'org-pomodoro-finished-hook #'org-pomodoro-extras-start-break-lock)
    (add-hook 'org-pomodoro-finished-hook #'org-pomodoro-extras--note-finished)
    (add-hook 'org-pomodoro-break-finished-hook #'org-pomodoro-extras--await-return))
   (t
    (remove-hook 'org-pomodoro-finished-hook #'org-pomodoro-extras-start-break-lock)
    (remove-hook 'org-pomodoro-finished-hook #'org-pomodoro-extras--note-finished)
    (remove-hook 'org-pomodoro-break-finished-hook #'org-pomodoro-extras--await-return)
    (org-pomodoro-extras--cancel-auto-start))))

(defun org-pomodoro-extras-start-break-lock ()
  "Start the break lock unless one is already running."
  (interactive)
  (unless (process-live-p org-pomodoro-extras--break-lock-process)
    (let ((default-directory (expand-file-name "~/")))
      (setq org-pomodoro-extras--break-lock-process
	    (make-process
	     :name "pomodoro-break-lock"
	     :buffer (generate-new-buffer " *pomodoro-break-lock*")
	     :command org-pomodoro-extras-break-lock-command
	     :connection-type 'pipe
	     :noquery t
	     :sentinel #'org-pomodoro-extras--break-lock-sentinel)))))

(defun org-pomodoro-extras--break-lock-sentinel (process _event)
  "Report how the break lock PROCESS ended and kill its buffer.
Only a failure reaches the echo area; the lock itself announces an outage.
Then start the break that the next pomodoro follows."
  (unless (process-live-p process)
    (let* ((buffer (process-buffer process))
	   (output (if (buffer-live-p buffer)
		       (with-current-buffer buffer (string-trim (buffer-string)))
		     ""))
	   (succeeded (and (eq (process-status process) 'exit)
			   (zerop (process-exit-status process))))
	   (inhibit-message succeeded))
      (message (if succeeded "Break lock ended: %s" "Break lock failed: %s") output)
      (when (buffer-live-p buffer)
	(kill-buffer buffer)))
    (org-pomodoro-extras--start-rest)))

;;;;; Automatic start

(defun org-pomodoro-extras--note-finished ()
  "Record that a pomodoro has just finished."
  (setq org-pomodoro-extras--last-finished (current-time)))

(defun org-pomodoro-extras--start-rest ()
  "Start the break that the next pomodoro follows.
Leave a running pomodoro alone, and a running break that has more time left
than `org-pomodoro-extras-auto-start-delay'.  Start none when no pomodoro
finished recently."
  (when (and org-pomodoro-extras-break-lock-mode
	     org-pomodoro-extras-auto-start-delay
	     (not (memq org-pomodoro-state '(:pomodoro :overtime)))
	     (not (org-pomodoro-extras--break-outlasts-delay-p)))
    (if (not (org-pomodoro-extras--finished-recently-p))
	(org-pomodoro-extras--log-too-late)
      (let ((org-pomodoro-short-break-length org-pomodoro-extras-auto-start-delay)
	    (org-pomodoro-long-break-length org-pomodoro-extras-auto-start-delay))
	(org-pomodoro-start
	 (if (eq org-pomodoro-state :long-break) :long-break :short-break))))))

(defun org-pomodoro-extras--break-outlasts-delay-p ()
  "Return non-nil if a break is running that ends after the delay would."
  (and (memq org-pomodoro-state '(:short-break :long-break))
       (>= (org-pomodoro-remaining-seconds)
	   (* 60 org-pomodoro-extras-auto-start-delay))))

(defun org-pomodoro-extras--finished-recently-p ()
  "Return non-nil if a pomodoro finished recently enough to start the next.
`org-pomodoro-extras-auto-start-limit' says how recently."
  (and org-pomodoro-extras--last-finished
       (or (null org-pomodoro-extras-auto-start-limit)
	   (time-less-p nil (time-add org-pomodoro-extras--last-finished
				      (* 60 org-pomodoro-extras-auto-start-limit))))))

(defun org-pomodoro-extras--log-too-late ()
  "Log that no pomodoro follows because none finished recently."
  (let ((inhibit-message t))
    (message "Pomodoro not started: no pomodoro finished recently")))

(defun org-pomodoro-extras--await-return ()
  "Start the next pomodoro as soon as you are at the computer.
Run when a break finishes.  Do nothing while the break lock is running, because
its end starts a new break."
  (org-pomodoro-extras--cancel-auto-start)
  (when (and org-pomodoro-extras-auto-start-delay
	     (not (process-live-p org-pomodoro-extras--break-lock-process)))
    (setq org-pomodoro-extras--auto-start-timer
	  (run-at-time 0 org-pomodoro-extras--auto-start-poll-seconds
		       #'org-pomodoro-extras--start-if-present))))

(defun org-pomodoro-extras--start-if-present ()
  "Start the next pomodoro if you are at the computer, or stop waiting.
Stop waiting when a pomodoro, a break or the break lock has started meanwhile,
and when the last pomodoro finished too long ago."
  (cond
   ((or (org-pomodoro-active-p)
	(process-live-p org-pomodoro-extras--break-lock-process))
    (org-pomodoro-extras--cancel-auto-start))
   ((not (org-pomodoro-extras--finished-recently-p))
    (org-pomodoro-extras--cancel-auto-start)
    (org-pomodoro-extras--log-too-late))
   ((< (org-user-idle-seconds) org-pomodoro-extras--away-seconds)
    (org-pomodoro-extras--cancel-auto-start)
    (org-pomodoro-extras--start-next))))

(defun org-pomodoro-extras--cancel-auto-start ()
  "Stop waiting to start the next pomodoro."
  (when (timerp org-pomodoro-extras--auto-start-timer)
    (cancel-timer org-pomodoro-extras--auto-start-timer))
  (setq org-pomodoro-extras--auto-start-timer nil))

(defun org-pomodoro-extras--start-next ()
  "Start a pomodoro on the task clocked last, without asking anything.
Start none when there is no such task or when it is done."
  (let ((task (car org-clock-history)))
    (cond
     ((not (and (markerp task) (marker-buffer task)))
      (org-pomodoro-extras--report-not-started "there is no task to clock in"))
     ((org-with-point-at task (org-entry-is-done-p))
      (org-pomodoro-extras--report-not-started "the task clocked last is done"))
     (t
      (org-pomodoro-extras--clock-in-last)
      (setq org-pomodoro-last-clock-in (current-time))
      (org-pomodoro-extras--start-at-clocked-task)
      (org-pomodoro-notify "Pomodoro started"
			   (substring-no-properties org-clock-heading))))))

(defun org-pomodoro-extras--report-not-started (reason)
  "Tell the user that the next pomodoro was not started, and the REASON.
REASON is a clause that starts in lower case and has no final period."
  (message "Pomodoro not started: %s" reason)
  (org-pomodoro-notify
   "Pomodoro not started"
   (concat (upcase (substring reason 0 1)) (substring reason 1) ".")))

(defun org-pomodoro-extras--clock-in-last ()
  "Clock in the task clocked last, quietly and without resolving idle clocks.
Resolving them asks questions, which code run by a timer must not do."
  (let ((org-clock-auto-clock-resolution nil)
	(inhibit-message t))
    (org-clock-in-last)))

(defun org-pomodoro-extras--start-at-clocked-task ()
  "Start a pomodoro with point on the heading of the clocked task.
`org-pomodoro-started-hook' then runs where `org-pomodoro' would have run it."
  (with-current-buffer (marker-buffer org-clock-hd-marker)
    (save-excursion
      (unless (and (>= org-clock-hd-marker (point-min))
		   (< org-clock-hd-marker (point-max)))
	(widen))
      (goto-char org-clock-hd-marker)
      (org-pomodoro-start :pomodoro))))

;;;; Patched functions

;; silence silly lecture about killing pomodoros
(el-patch-defun org-pomodoro-killed ()
  "Is invoked when a pomodoro was killed.
This may send a notification, play a sound and adds log."
  (org-pomodoro-reset)
  (org-pomodoro-notify "Pomodoro killed." (el-patch-swap "One does not simply kill a pomodoro!" ""))
  (org-pomodoro-maybe-play-sound :killed)
  (when (org-clocking-p)
    (if org-pomodoro-keep-killed-pomodoro-time
	(org-clock-out nil t)
      (org-clock-cancel)))
  (run-hooks 'org-pomodoro-killed-hook))

(provide 'org-pomodoro-extras)
;;; org-pomodoro-extras.el ends here

