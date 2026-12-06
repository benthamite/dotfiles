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
;; a pomodoro finishes until an NFC tag elsewhere in the house is tapped.

;;; Code:

(require 'el-patch)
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

;;;; Variables

(defvar org-pomodoro-extras--break-lock-process nil
  "Process of the latest break lock, or nil if none was started.")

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
Turning the mode off does not remove a lock that has already started."
  :global t
  :group 'org-pomodoro-extras
  (if org-pomodoro-extras-break-lock-mode
      (add-hook 'org-pomodoro-finished-hook #'org-pomodoro-extras-start-break-lock)
    (remove-hook 'org-pomodoro-finished-hook #'org-pomodoro-extras-start-break-lock)))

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
Only a failure reaches the echo area; the lock itself announces an outage."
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
	(kill-buffer buffer)))))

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

