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
;; the start of the next pomodoro when the break finishes, if you agree.

;;; Code:

(require 'el-patch)
(require 'org-clock)
(require 'org-pomodoro)
(require 'org-refile)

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

(defcustom org-pomodoro-extras-auto-start t
  "Whether the next pomodoro starts by itself after the break lock ends.
If non-nil, a pomodoro starts when the break that followed the last pomodoro
finishes, or when the lock ends if that is later, provided you agree to it as
`org-pomodoro-extras-ask-command' describes."
  :type 'boolean
  :group 'org-pomodoro-extras)

(defcustom org-pomodoro-extras-ask-command
  (list (expand-file-name "~/repos/dotfiles/bin/pomodoro-ask-next"))
  "Command that asks on the phone whether the next pomodoro should start.
A list of the program and its arguments.  It runs when the break lock ends, and
the next pomodoro starts only if the last line it prints is \"yes\".  If nil,
nothing is asked and the next pomodoro always starts."
  :type '(choice (repeat :tag "Command" string)
		 (const :tag "Do not ask" nil))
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

(defvar org-pomodoro-extras--ask-process nil
  "Process that is asking whether the next pomodoro should start, or nil.")

(defvar org-pomodoro-extras--answer nil
  "Answer to whether the next pomodoro should start.
One of the symbols `yes', `no' and `failed', or nil while there is no answer.")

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
The next pomodoro then starts when the break finishes, as
`org-pomodoro-extras-auto-start' describes.  Turning the mode off does not
remove a lock that has already started."
  :global t
  :group 'org-pomodoro-extras
  (cond
   (org-pomodoro-extras-break-lock-mode
    (add-hook 'org-pomodoro-finished-hook #'org-pomodoro-extras-start-break-lock)
    (add-hook 'org-pomodoro-finished-hook #'org-pomodoro-extras--note-finished)
    (add-hook 'org-pomodoro-break-finished-hook #'org-pomodoro-extras--await-return)
    (add-hook 'org-pomodoro-started-hook #'org-pomodoro-extras--cancel-auto-start)
    (add-hook 'org-pomodoro-killed-hook #'org-pomodoro-extras--cancel-auto-start))
   (t
    (remove-hook 'org-pomodoro-finished-hook #'org-pomodoro-extras-start-break-lock)
    (remove-hook 'org-pomodoro-finished-hook #'org-pomodoro-extras--note-finished)
    (remove-hook 'org-pomodoro-break-finished-hook #'org-pomodoro-extras--await-return)
    (remove-hook 'org-pomodoro-started-hook #'org-pomodoro-extras--cancel-auto-start)
    (remove-hook 'org-pomodoro-killed-hook #'org-pomodoro-extras--cancel-auto-start)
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
Then ask about the next pomodoro."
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
    (org-pomodoro-extras--ask-after-lock)))

;;;;; Automatic start

(defun org-pomodoro-extras--note-finished ()
  "Record that a pomodoro has just finished."
  (setq org-pomodoro-extras--last-finished (current-time)))

(defun org-pomodoro-extras--ask-after-lock ()
  "Ask whether the next pomodoro should start, now that the lock has ended.
Leave a running break alone: the pomodoro follows it.  Do nothing while a
pomodoro runs or when no pomodoro finished recently."
  (when (and org-pomodoro-extras-break-lock-mode
	     org-pomodoro-extras-auto-start
	     (not (memq org-pomodoro-state '(:pomodoro :overtime))))
    (if (not (org-pomodoro-extras--finished-recently-p))
	(org-pomodoro-extras--log-too-late)
      (org-pomodoro-extras--cancel-auto-start)
      (org-pomodoro-extras--ask))))

(defun org-pomodoro-extras--ask ()
  "Ask on the phone whether the next pomodoro should start.
If `org-pomodoro-extras-ask-command' is nil, take the answer to be yes."
  (if (null org-pomodoro-extras-ask-command)
      (org-pomodoro-extras--accept)
    (let ((default-directory (expand-file-name "~/")))
      (setq org-pomodoro-extras--ask-process
	    (make-process
	     :name "pomodoro-ask-next"
	     :buffer (generate-new-buffer " *pomodoro-ask-next*")
	     :command (append org-pomodoro-extras-ask-command
			      (org-pomodoro-extras--ask-timeout-arguments))
	     :connection-type 'pipe
	     :noquery t
	     :sentinel #'org-pomodoro-extras--ask-sentinel)))))

(defun org-pomodoro-extras--ask-timeout-arguments ()
  "Return the arguments that make the question end when the limit is reached.
`org-pomodoro-extras-auto-start-limit' is that limit."
  (when org-pomodoro-extras-auto-start-limit
    (let ((end (time-add org-pomodoro-extras--last-finished
			 (* 60 org-pomodoro-extras-auto-start-limit))))
      (list "--timeout"
	    (number-to-string (max 1 (ceiling (float-time (time-subtract end nil)))))))))

(defun org-pomodoro-extras--ask-sentinel (process _event)
  "Record the answer that PROCESS printed and kill its buffer.
Ignore a PROCESS whose question has been withdrawn."
  (unless (process-live-p process)
    (let* ((buffer (process-buffer process))
	   (output (if (buffer-live-p buffer)
		       (with-current-buffer buffer (string-trim (buffer-string)))
		     "")))
      (when (buffer-live-p buffer)
	(kill-buffer buffer))
      (when (eq process org-pomodoro-extras--ask-process)
	(setq org-pomodoro-extras--ask-process nil)
	(org-pomodoro-extras--note-answer output)))))

(defun org-pomodoro-extras--note-answer (output)
  "Act on OUTPUT, what the program that asked about the next pomodoro printed.
Its last line is the answer.  Anything but yes, no and unanswered is a failure
to ask, which is reported."
  (pcase (car (last (split-string output "\n" t)))
    ("yes"
     (org-pomodoro-extras--log-answer "accepted")
     (org-pomodoro-extras--accept))
    ((or "no" "unanswered")
     (setq org-pomodoro-extras--answer 'no)
     (org-pomodoro-extras--log-answer "declined or left unanswered"))
    (_
     (setq org-pomodoro-extras--answer 'failed)
     (org-pomodoro-extras--report-not-started
      (format "your phone could not be asked (%s)" output)))))

(defun org-pomodoro-extras--accept ()
  "Record that the next pomodoro should start.
If the break is already over, start waiting for you to be at the computer."
  (setq org-pomodoro-extras--answer 'yes)
  (unless (org-pomodoro-active-p)
    (org-pomodoro-extras--await-return)))

(defun org-pomodoro-extras--log-answer (answer)
  "Log ANSWER, a phrase that says how the question was answered."
  (let ((inhibit-message t))
    (message "Next pomodoro %s on the phone" answer)))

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
  "Start the next pomodoro as soon as you are at the computer, if you agreed.
Run when a break finishes.  Do nothing while the break lock is running: the
question is asked when it ends.  If the question is still open, say so: the
pomodoro then waits for the answer."
  (org-pomodoro-extras--cancel-wait)
  (when (and org-pomodoro-extras-auto-start
	     (not (process-live-p org-pomodoro-extras--break-lock-process)))
    (cond
     ((eq org-pomodoro-extras--answer 'yes)
      (setq org-pomodoro-extras--auto-start-timer
	    (run-at-time 0 org-pomodoro-extras--auto-start-poll-seconds
			 #'org-pomodoro-extras--start-if-present)))
     ((process-live-p org-pomodoro-extras--ask-process)
      (org-pomodoro-extras--remind-to-answer)))))

(defun org-pomodoro-extras--remind-to-answer ()
  "Tell the user that the next pomodoro waits for an answer on the phone."
  (message "The next pomodoro starts when you answer on your phone")
  (org-pomodoro-notify "Break finished"
		       "The next pomodoro starts when you answer on your phone."))

(defun org-pomodoro-extras--start-if-present ()
  "Start the next pomodoro if you are at the computer, or stop waiting.
Stop waiting when a pomodoro, a break or the break lock has started meanwhile,
and when the last pomodoro finished too long ago.  Keep waiting while the
minibuffer is in use, because starting may have to ask for a task."
  (cond
   ((or (org-pomodoro-active-p)
	(process-live-p org-pomodoro-extras--break-lock-process))
    (org-pomodoro-extras--cancel-wait))
   ((not (org-pomodoro-extras--finished-recently-p))
    (org-pomodoro-extras--cancel-wait)
    (org-pomodoro-extras--log-too-late))
   ((active-minibuffer-window))
   ((< (org-user-idle-seconds) org-pomodoro-extras--away-seconds)
    (org-pomodoro-extras--cancel-wait)
    (org-pomodoro-extras--start-next))))

(defun org-pomodoro-extras--cancel-wait ()
  "Stop waiting for you to be at the computer."
  (when (timerp org-pomodoro-extras--auto-start-timer)
    (cancel-timer org-pomodoro-extras--auto-start-timer))
  (setq org-pomodoro-extras--auto-start-timer nil))

(defun org-pomodoro-extras--cancel-auto-start ()
  "Give up starting the next pomodoro, and withdraw the question about it.
Run when a pomodoro starts or is killed, so that an answer given later starts
nothing."
  (org-pomodoro-extras--cancel-wait)
  (setq org-pomodoro-extras--answer nil)
  (when (process-live-p org-pomodoro-extras--ask-process)
    (interrupt-process org-pomodoro-extras--ask-process))
  (setq org-pomodoro-extras--ask-process nil))

(defun org-pomodoro-extras--start-next ()
  "Start a pomodoro on the task clocked last.
If that task is done, or if there is none, ask which task to work on instead."
  (setq org-pomodoro-extras--answer nil)
  (let ((task (or (org-pomodoro-extras--unfinished-last-task)
		  (org-pomodoro-extras--read-task))))
    (if (not task)
	(org-pomodoro-extras--report-not-started "no task was chosen")
      (org-pomodoro-extras--clock-in task)
      (setq org-pomodoro-last-clock-in (current-time))
      (org-pomodoro-extras--start-at-clocked-task)
      (org-pomodoro-notify "Pomodoro started"
			   (substring-no-properties org-clock-heading)))))

(defun org-pomodoro-extras--unfinished-last-task ()
  "Return a marker at the task clocked last, or nil if it is done or gone."
  (let ((task (car org-clock-history)))
    (and (markerp task)
	 (marker-buffer task)
	 (not (org-with-point-at task (org-entry-is-done-p)))
	 task)))

(defun org-pomodoro-extras--read-task ()
  "Ask for the task of the next pomodoro and return a marker at its heading.
The candidates are the refile targets, and none is offered as the default.
Return nil if the prompt is quit or fails.  A timer runs this with quitting
inhibited, so allow it again for the prompt."
  (let ((org-refile-history nil))
    (condition-case err
	(pcase-let ((`(,_ ,file ,_ ,position)
		     (let ((inhibit-quit nil))
		       (with-temp-buffer
			 (org-refile-get-location "Task for the next pomodoro")))))
	  (and position
	       (with-current-buffer (find-file-noselect file)
		 (copy-marker position))))
      (quit nil)
      (error
       (message "Could not ask for a task: %s" (error-message-string err))
       nil))))

(defun org-pomodoro-extras--report-not-started (reason)
  "Tell the user that the next pomodoro was not started, and the REASON.
REASON is a clause that starts in lower case and has no final period."
  (message "Pomodoro not started: %s" reason)
  (org-pomodoro-notify
   "Pomodoro not started"
   (concat (upcase (substring reason 0 1)) (substring reason 1) ".")))

(defun org-pomodoro-extras--clock-in (task)
  "Clock in TASK, a marker at a heading, quietly and without resolving clocks.
Resolving idle clocks asks questions unrelated to the pomodoro."
  (let ((org-clock-auto-clock-resolution nil)
	(inhibit-message t))
    (org-with-point-at task
      (org-clock-in))))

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

