;;; org-gcal-extras.el --- Extensions for org-gcal -*- lexical-binding: t -*-

;; Copyright (C) 2026

;; Author: Pablo Stafforini
;; URL: https://github.com/benthamite/dotfiles/tree/master/emacs/extras/org-gcal-extras.el
;; Version: 0.2
;; Package-Requires: ((org-gcal "0.4") (el-patch "1.1"))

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

;; Extensions for `org-gcal'.

;;; Code:

(require 'aio)
(require 'cl-lib)
(require 'deferred)
(require 'oauth2-auto)
(require 'org-gcal)
(require 'plstore)
(require 'el-patch)
(require 'transient)

(defvar simple-extras-scheduled-job-current)
(defvar simple-extras-scheduled-job-immediate)
(declare-function simple-extras-scheduled-job-failed "simple-extras")

;;;; Re-entrancy and prompt guards

(defvar org-gcal-extras--sync-active nil
  "Non-nil during the synchronous portion of an `org-gcal' call.
`let'-bound by `org-gcal-extras--prevent-reentrant-sync', so it is only
`t' while one of the advised functions is on the stack synchronously.
Prevents re-entrant calls when timers fire during
`accept-process-output' inside `aio-wait-for' or
`url-retrieve-synchronously'.  Without this guard, nested timer entry
triggers OAuth2 token refresh and GPG decryption concurrently, which can
deadlock Emacs (e.g. a native save-panel dialog from `plstore-save'
blocks the event loop while inner timers stack up).")

(defvar org-gcal-extras--sync-chain-active nil
  "Non-nil while a top-level `org-gcal' sync chain is in flight.
Held with `setq' from the moment a top-level entry point is invoked
until its deferred chain settles (success or error).  Used to block
concurrent top-level syncs and to suppress `org-read-date' prompts that
the chain would otherwise raise on entries with missing or unparseable
dates.

If this flag gets stuck, call `org-gcal-extras--reset-sync-chain' to
clear it manually.  `org-gcal--sync-unlock' also clears it via :after
advice.")

;;;;; Inner guard: synchronous-portion re-entrancy

(defun org-gcal-extras--prevent-reentrant-sync (orig-fun &rest args)
  "Call ORIG-FUN with ARGS unless an `org-gcal' sync is already active.
The guard is `let'-bound, so it only catches re-entrant calls during the
synchronous portion of ORIG-FUN (e.g. a timer that fires inside
`accept-process-output')."
  (unless org-gcal-extras--sync-active
    (let ((org-gcal-extras--sync-active t))
      (apply orig-fun args))))

;; `org-gcal-fetch' and `org-gcal-fetch-buffer' are not advised: they only
;; call `org-gcal-sync' and `org-gcal-sync-buffer', whose guards then cover
;; them.  Advising both levels made each guard refuse the inner call.
(dolist (fn '(org-gcal-sync
              org-gcal-sync-buffer
              org-gcal-post-at-point
              org-gcal-delete-at-point))
  (advice-add fn :around #'org-gcal-extras--prevent-reentrant-sync))

;;;;; Outer guard: chain-spanning, top-level entry points only

(defun org-gcal-extras--prevent-concurrent-sync (orig-fun &rest args)
  "Call ORIG-FUN with ARGS unless a sync chain is already in flight.
Holds `org-gcal-extras--sync-chain-active' for the entire deferred chain
returned by ORIG-FUN, clearing it when the chain settles.  Applied only
to top-level sync entry points so that internal calls within the chain
\(e.g. per-entry `org-gcal-post-at-point') are not blocked."
  (if org-gcal-extras--sync-chain-active
      (user-error "org-gcal sync already in progress; \
call `org-gcal-extras--reset-sync-chain' if it is stuck")
    (setq org-gcal-extras--sync-chain-active t)
    (condition-case err
        (let ((result (apply orig-fun args))
              (job (bound-and-true-p simple-extras-scheduled-job-current))
              (immediate (bound-and-true-p simple-extras-scheduled-job-immediate)))
          (if (deferred-p result)
              (deferred:error
                (deferred:nextc result #'org-gcal-extras--clear-sync-chain)
                (lambda (err)
                  (org-gcal-extras--clear-sync-chain-on-error err job immediate)))
            (setq org-gcal-extras--sync-chain-active nil)
            result))
      (error
       (setq org-gcal-extras--sync-chain-active nil)
       (signal (car err) (cdr err))))))

(defun org-gcal-extras--clear-sync-chain (value)
  "Clear `org-gcal-extras--sync-chain-active' and return VALUE."
  (setq org-gcal-extras--sync-chain-active nil)
  value)

(defun org-gcal-extras--clear-sync-chain-on-error (err &optional job immediate)
  "Clear `org-gcal-extras--sync-chain-active' and re-raise ERR.
When JOB, the scheduled job that started the chain, is non-nil, report
ERR under it first: the chain fails in a callback, after the job's run
has returned.  IMMEDIATE, which JOB's run bound
`simple-extras-scheduled-job-immediate' to, is passed on with it."
  (setq org-gcal-extras--sync-chain-active nil)
  (when job
    (simple-extras-scheduled-job-failed
     job (if (and (consp err) (symbolp (car err))) err (list 'error (format "%S" err)))
     immediate))
  (signal (car-safe err) (cdr-safe err)))

(dolist (fn '(org-gcal-sync
              org-gcal-sync-buffer))
  (advice-add fn :around #'org-gcal-extras--prevent-concurrent-sync))

(defun org-gcal-extras--reset-sync-chain ()
  "Clear `org-gcal-extras--sync-chain-active' to recover from a stuck flag."
  (interactive)
  (setq org-gcal-extras--sync-chain-active nil)
  (when (called-interactively-p 'any)
    (message "org-gcal-extras: sync chain flag cleared")))

(advice-add 'org-gcal--sync-unlock :after #'org-gcal-extras--reset-sync-chain)

;;;;; Prompt suppression during sync chain

(defun org-gcal-extras--avoid-prompt-during-sync-chain (orig-fun &rest args)
  "Signal an error instead of prompting if called from a sync chain.
When `org-gcal-extras--sync-chain-active' is non-nil and `deferred:worker'
is on the stack (i.e. we are running inside the chain's processing, not
on a user keypress), signal an error rather than calling ORIG-FUN with
ARGS.  The error propagates back to the chain's existing
`deferred:error' handler, which logs it and proceeds with the next
entry.

Direct user calls, calls when no sync is running, and `org-read-date'
invocations outside the chain all proceed normally."
  (if (and org-gcal-extras--sync-chain-active
           (org-gcal-extras--in-deferred-worker-p))
      (error "org-gcal-extras: refusing to prompt for date during sync chain; entry skipped")
    (apply orig-fun args)))

(defun org-gcal-extras--in-deferred-worker-p ()
  "Return non-nil if `deferred:worker' is on the call stack."
  (cl-some (lambda (frame)
             (eq (cadr frame) 'deferred:worker))
           (backtrace-frames)))

(advice-add 'org-read-date :around #'org-gcal-extras--avoid-prompt-during-sync-chain)

;;;;; Interactive login suppression during sync chain

(defun org-gcal-extras--avoid-login-during-sync-chain (orig-fun &rest args)
  "Signal an error instead of opening a browser login from a sync chain.
ORIG-FUN is `oauth2-auto-authenticate', which opens a browser and returns
a promise that resolves only once a Google login completes.  Its caller
`org-gcal--get-access-token' waits for that promise with `aio-wait-for',
which busy-waits on the main thread, so an unattended background sync
freezes Emacs for as long as nobody logs in.  Signalling resolves the
promise with an error instead, which ends the wait and lets the chain's
`deferred:error' handler report it.  Repair the account afterwards with
`org-gcal-extras-reauthenticate'.

ORIG-FUN is applied to ARGS for direct user calls and whenever no sync
chain is running."
  (if (and org-gcal-extras--sync-chain-active
	   (org-gcal-extras--in-deferred-worker-p))
      (error "org-gcal-extras: refusing to open a browser login during sync chain; \
call `org-gcal-extras-reauthenticate'")
    (apply orig-fun args)))

(advice-add 'oauth2-auto-authenticate :around
	    #'org-gcal-extras--avoid-login-during-sync-chain)

;;;; Saved sign-ins

;; Workaround (approved 2026-12-08) for a defect of Emacs's plstore.el, not
;; reported upstream yet.  `plstore-save' erases the store's buffer and inserts
;; the public part before it encrypts the secrets.  If encryption fails, or
;; something else saves the buffer meanwhile, the file can end up without its
;; secrets.  The calendar sign-ins of all three accounts were found gone that
;; way on 8 Dec 2026, in a file last written on 27 Nov.

(defun org-gcal-extras--plstore-save-whole (plstore)
  "Save PLSTORE, changing its buffer only once its secrets are encrypted.
Override advice for `plstore-save'.  Signal an error, leaving the buffer
and the file as they were, if encryption fails or yields nothing."
  (let* ((buffer (plstore--get-buffer plstore))
	 (recipients (buffer-local-value 'plstore-encrypt-to buffer))
	 (local (local-variable-p 'plstore-encrypt-to buffer))
	 (text (with-temp-buffer
		 (when local
		   (setq-local plstore-encrypt-to recipients))
		 (plstore--insert-buffer plstore)
		 (buffer-string))))
    (when (and (org-gcal-extras--plstore-secrets-p plstore)
	       (not (string-search "-----BEGIN PGP MESSAGE-----" text)))
      (error "Refusing to save %s without its secrets" (plstore-get-file plstore)))
    (with-current-buffer buffer
      (erase-buffer)
      (insert text)
      (save-buffer))))

(defun org-gcal-extras--plstore-secrets-p (plstore)
  "Return non-nil if an entry of PLSTORE has a secret property."
  (cl-some (lambda (entry)
	     (cl-loop for key in (cdr entry) by #'cddr
		      thereis (string-prefix-p ":secret-" (symbol-name key))))
	   (plstore--get-alist plstore)))

(advice-add 'plstore-save :override #'org-gcal-extras--plstore-save-whole)

;;;; Event filters

(defun org-gcal-extras-not-birthday-p (event)
  "Return non-nil unless EVENT is a Google Contacts birthday event.
Google adds contact birthdays and anniversaries to the primary calendar
as events whose `eventType' is \"birthday\".  Use this predicate in
`org-gcal-fetch-event-filters' to keep them out of the Org calendar
file, where they would show up in the agenda as overdue deadlines."
  (not (equal (plist-get event :eventType) "birthday")))

(defun org-gcal-extras-not-working-location-p (event)
  "Return non-nil unless EVENT is a Google Calendar working-location event.
Workspace calendars add an all-day event such as \"Office\" or \"Home\"
for each working day, with `eventType' \"workingLocation\".  Use this
predicate in `org-gcal-fetch-event-filters' to keep them out of the agenda."
  (not (equal (plist-get event :eventType) "workingLocation")))

;;;; Functions

(defun org-gcal-extras--reset-element-cache ()
  "Reset the org-element cache if active in the current buffer."
  (when (and (derived-mode-p 'org-mode)
	     (fboundp 'org-element--cache-active-p)
	     (org-element--cache-active-p))
    (org-element-cache-reset)))

(defun org-gcal-extras--reset-open-org-buffer-caches ()
  "Reset org-element caches in all open Org buffers."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (org-gcal-extras--reset-element-cache))))

(defun org-gcal-extras--inhibit-modification-hooks (orig-fun &rest args)
  "Call ORIG-FUN with ARGS while inhibiting modification hooks.
This prevents `org-modern-indent' and `track-changes' from triggering
`org-element-at-point' during buffer modifications, which can fail with
\"Invalid search bound\" errors in async contexts (e.g. timer-based sync).
Also resets the org-element cache before and after to prevent
emergency exits from stale cache state.

The cache resets must run outside the `let' that binds
`inhibit-modification-hooks', because `org-element--cache-active-p'
returns nil when that variable is non-nil."
  (org-gcal-extras--reset-element-cache)
  (unwind-protect
      (let ((inhibit-modification-hooks t))
	(apply orig-fun args))
    (org-gcal-extras--reset-element-cache)))

(advice-add 'org-gcal-post-at-point :around #'org-gcal-extras--inhibit-modification-hooks)
(advice-add 'org-gcal--update-entry :around #'org-gcal-extras--inhibit-modification-hooks)
(advice-add 'org-gcal--sync-handle-events :around #'org-gcal-extras--inhibit-modification-hooks)

(defun org-gcal-extras--reset-caches-around-entry-id-scan
    (orig-fun id-prop &rest args)
  "Call ORIG-FUN with ID-PROP and ARGS after resetting Org caches.
Only reset caches for `org-gcal-entry-id-property' scans.  The generic ID
scanner reuses open Org buffers when possible, so it can otherwise read a
stale org-element cache after an async calendar sync has edited a buffer."
  (if (equal id-prop org-gcal-entry-id-property)
      (progn
        (org-gcal-extras--reset-open-org-buffer-caches)
        (unwind-protect
            (apply orig-fun id-prop args)
          (org-gcal-extras--reset-open-org-buffer-caches)))
    (apply orig-fun id-prop args)))

(advice-add 'org-generic-id-update-id-locations
            :around #'org-gcal-extras--reset-caches-around-entry-id-scan)

;;;###autoload
(defun org-gcal-extras-open-at-point ()
  "Open the event at point in a Google Calendar."
  (interactive)
  (if-let* ((id (org-entry-get nil "entry-id")))
      (browse-url
       (concat
	"https://calendar.google.com/calendar/u/0/r/eventedit/"
	(replace-regexp-in-string "\n" ""
				  (base64-encode-string
				   (replace-regexp-in-string "/" " " id)))))
    (user-error "No id found")))

;;;###autoload
(defun org-gcal-extras-reauthenticate (calendar-id)
  "Replace the stored OAuth tokens for CALENDAR-ID with freshly issued ones.
Opens a browser login and returns immediately, so Emacs stays responsive
while you complete it; the new tokens are stored once the login finishes.
Interactively, prompt for CALENDAR-ID with completion over
`org-gcal-fetch-file-alist'."
  (interactive
   (list (completing-read "Re-authenticate calendar: "
			  (mapcar #'car org-gcal-fetch-file-alist) nil t)))
  (aio-listen (oauth2-auto-force-reauth calendar-id 'org-gcal)
	      (apply-partially #'org-gcal-extras--report-reauthentication
			       calendar-id))
  (message "Complete the login in your browser to re-authenticate %s" calendar-id))

(defun org-gcal-extras--report-reauthentication (calendar-id result)
  "Report the outcome of re-authenticating CALENDAR-ID.
RESULT is the `aio' result function, which re-signals any error raised by
the authentication flow."
  (condition-case err
      (progn (funcall result)
	     (message "Re-authenticated %s" calendar-id))
    (error (message "Re-authentication of %s failed: %s"
		    calendar-id (error-message-string err)))))

;;;###autoload (autoload 'org-gcal-extras-menu "org-gcal-extras" nil t)
(transient-define-prefix org-gcal-extras-menu ()
  "Dispatch an `org-gcal' command."
  [["Fetch"
    ("f" "fetch all" org-gcal-fetch)
    ("F" "fetch buffer" org-gcal-fetch-buffer)]
   ["Sync"
    ("s" "sync all" org-gcal-sync)
    ("S" "sync buffer" org-gcal-sync-buffer)]
   ["Act"
    ("p" "post at point" org-gcal-post-at-point)
    ("o" "open at point" org-gcal-extras-open-at-point)
    ("d" "delete at point" org-gcal-delete-at-point)]
   ["Setup"
    ("a" "re-authenticate" org-gcal-extras-reauthenticate)
    ("u" "unlock sync" org-gcal--sync-unlock)
    ("c" "clear token" org-gcal-sync-tokens-clear)
    ("t" "toggle debug" org-gcal-toggle-debug)
    ("l" "reload secret" org-gcal-reload-client-id-secret)]])

;;;;; Patched functions

(el-patch-defun org-gcal--get-time-and-desc ()
  "Get the timestamp and description of the event at point.

  Return a plist with :start, :end, and :desc keys. The value for a key is nil
  if not present."
  (let (start end desc tobj elem)
    (save-excursion
      (org-gcal--back-to-heading)
      (setq elem (org-element-at-point))
      ;; Parse :org-gcal: drawer for event time and description.
      (when
	  (re-search-forward
	   (format "^[ \t]*:%s:[ \t]*$" org-gcal-drawer-name)
	   (save-excursion (outline-next-heading) (point))
	   'noerror)
	;; First read any event time from the drawer if present. It's located
	;; at the beginning of the drawer.
	(save-excursion
	  (when
	      (re-search-forward "<[0-9][0-9][0-9][0-9]-[0-9][0-9]-[0-9][0-9]"
				 (save-excursion (outline-next-heading) (point))
				 'noerror)
	    (goto-char (match-beginning 0))
	    (setq tobj (org-element-timestamp-parser))))
	;; Lines after the timestamp contain the description. Skip leading
	;; blank lines.
	(forward-line)
	(beginning-of-line)
	(re-search-forward
	 "\\(?:^[ \t]*$\\)*\\([^z-a]*?\\)\n?[ \t]*:END:"
	 (save-excursion (outline-next-heading) (point)))
	(setq desc (match-string-no-properties 1))
	(setq desc
	      (if (string-match-p "\\‘\n*\\’" desc)
		  nil
		(replace-regexp-in-string
		 "^✱" "*"
		 (replace-regexp-in-string
		  "\\`\\(?: *<[0-9][0-9][0-9][0-9]-[0-9][0-9]-[0-9][0-9].*?>$\\)\n?\n?"
		  ""
		  (replace-regexp-in-string
		   " *:PROPERTIES:\n *\\(.*\\(?:\n.*\\)*?\\) *:END:\n+"
		   ""
		   desc)))))))
    ;; Prefer to read event time from the SCHEDULED property if present.
    (setq tobj (or (el-patch-swap (org-element-property :scheduled elem)
				  (org-element-property :deadline elem))
		   tobj))
    (when tobj
      (when (plist-get (cadr tobj) :year-start)
	(setq
	 start
	 (org-gcal--format-org2iso
	  (plist-get (cadr tobj) :year-start)
	  (plist-get (cadr tobj) :month-start)
	  (plist-get (cadr tobj) :day-start)
	  (plist-get (cadr tobj) :hour-start)
	  (plist-get (cadr tobj) :minute-start)
	  (when (plist-get (cadr tobj) :hour-start) t))))
      (when (plist-get (cadr tobj) :year-end)
	(setq
	 end
	 (org-gcal--format-org2iso
	  (plist-get (cadr tobj) :year-end)
	  (plist-get (cadr tobj) :month-end)
	  (plist-get (cadr tobj) :day-end)
	  (plist-get (cadr tobj) :hour-end)
	  (plist-get (cadr tobj) :minute-end)
	  (when (plist-get (cadr tobj) :hour-end) t)))))
    (list :start start :end end :desc desc)))

;; Do not create a new `org-gcal' drawer; insert description as part of the heading contents;
;; set date as a deadline.
(with-no-warnings
  (el-patch-defun org-gcal--update-entry (calendar-id event &optional update-mode)
    "Update the entry at the current heading with information from EVENT.

EVENT is parsed from the Calendar API JSON response using ‘org-gcal--json-read’.
CALENDAR-ID must be passed as well. Point must be located on an Org-mode heading
line or an error will be thrown. Point is not preserved.

If UPDATE-MODE is passed, then the functions in
‘org-gcal-after-update-entry-functions' are called in order with the same
arguments as passed to this function and the point moved to the beginning of the
heading."
    (unless (org-at-heading-p)
      (user-error "Must be on Org-mode heading."))
    (let* ((smry  (plist-get event :summary))
	   (desc  (when-let* ((d (plist-get event :description)))
		    (if (org-gcal--strip-html-p calendar-id)
			(org-gcal--strip-html d)
		      d)))
	   (loc   (plist-get event :location))
	   (source (plist-get event :source))
	   (transparency   (plist-get event :transparency))
	   (_link  (plist-get event :htmlLink))
	   (meet  (plist-get event :hangoutLink))
	   (etag (plist-get event :etag))
	   (event-id    (plist-get event :id))
	   (stime (plist-get (plist-get event :start)
			     :dateTime))
	   (etime (plist-get (plist-get event :end)
			     :dateTime))
	   (sday  (plist-get (plist-get event :start)
			     :date))
	   (eday  (plist-get (plist-get event :end)
			     :date))
	   (start (if stime (org-gcal--convert-time-to-local-timezone stime org-gcal-local-timezone) sday))
	   (end   (if etime (org-gcal--convert-time-to-local-timezone etime org-gcal-local-timezone) eday))
	   (old-time-desc (org-gcal--get-time-and-desc))
	   (old-start (plist-get old-time-desc :start))
	   (old-end (plist-get old-time-desc :start))
	   (recurrence (plist-get event :recurrence))
	   (elem (org-element-at-point)))
      (when loc (replace-regexp-in-string "\n" ", " loc))
      (org-edit-headline
       (cond
	;; Don’t update headline if the new summary is the same as the CANCELLED
	;; todo keyword.
	((equal smry org-gcal-cancelled-todo-keyword) (org-gcal--headline))
	(smry smry)
	;; Set headline to “busy” if there is no existing headline and no summary
	;; from server.
	((or (null (org-gcal--headline))
	     (string-empty-p (org-gcal--headline)))
	 "busy")
	(t (org-gcal--headline))))
      (org-entry-put (point) org-gcal-etag-property etag)
      (when recurrence (org-entry-put (point) "recurrence" (format "%s" recurrence)))
      (when loc (org-entry-put (point) "LOCATION" loc))
      (when source
	(let ((roam-refs
	       (org-entry-get-multivalued-property (point) "ROAM_REFS"))
	      (link (org-entry-get (point) "link")))
	  (cond
	   ;; ROAM_REFS can contain multiple references, but only bare URLs are
	   ;; supported. To make sure we can round-trip between ROAM_REFS and
	   ;; Google Calendar, only import to ROAM_REFS if there is no title in
	   ;; the source, and if ROAM_REFS has at most one entry.
	   ((and (null link)
		 (<= (length roam-refs) 1)
		 (or (null (plist-get source :title))
		     (string-empty-p (plist-get source :title))))
	    (org-entry-put (point) "ROAM_REFS"
			   (plist-get source :url)))
	   (t
	    (org-entry-put (point) "link"
			   (org-gcal--make-link-string
			    (plist-get source :url)
			    (plist-get source :title)))))))
      (when transparency (org-entry-put (point) "TRANSPARENCY" transparency))
      (when meet
	(org-entry-put
	 (point)
	 "HANGOUTS"
	 (format "[[%s][%s]]"
		 meet
		 "Join Hangouts Meet")))
      (org-entry-put (point) org-gcal-calendar-id-property calendar-id)
      (org-gcal--put-id (point) calendar-id event-id)
      ;; Insert event time and description in :ORG-GCAL: drawer, erasing the
      ;; current contents.
      (org-gcal--back-to-heading)
      (save-excursion
	(when (re-search-forward
	       (format
		"^[ \t]*:%s:[^z-a]*?\n[ \t]*:END:[ \t]*\n?"
		(regexp-quote org-gcal-drawer-name))
	       (save-excursion (outline-next-heading) (point))
	       'noerror)
	  (replace-match "" 'fixedcase)))
      (unless (re-search-forward ":PROPERTIES:[^z-a]*?:END:"
				 (save-excursion (outline-next-heading) (point))
				 'noerror)
	(message "PROPERTIES not found: %s (%s) %d"
		 (buffer-name) (buffer-file-name) (point)))
      (end-of-line)
      (newline)
      (el-patch-remove (insert (format ":%s:" org-gcal-drawer-name)))
      (el-patch-remove (newline))
      ;; Keep existing timestamps for parent recurring events.
      (when (and recurrence old-start old-end)
	(setq start old-start
	      end old-end))
      (let*
	  ((timestamp
	    (if (or (string= start end) (org-gcal--alldayp start end))
		(org-gcal--format-iso2org start)
	      (if (and
		   (= (plist-get (org-gcal--parse-date start) :year)
		      (plist-get (org-gcal--parse-date end)   :year))
		   (= (plist-get (org-gcal--parse-date start) :mon)
		      (plist-get (org-gcal--parse-date end)   :mon))
		   (= (plist-get (org-gcal--parse-date start) :day)
		      (plist-get (org-gcal--parse-date end)   :day)))
		  (format "<%s-%s>"
			  (org-gcal--format-date start "%Y-%m-%d %a %H:%M")
			  (org-gcal--format-date end "%H:%M"))
		(format "%s--%s"
			(org-gcal--format-iso2org start)
			(org-gcal--format-iso2org
			 (if (< 11 (length end))
			     end
			   (org-gcal--iso-previous-day end))))))))
	(if (el-patch-swap (org-element-property :scheduled elem)
			   (org-element-property :deadline elem))
	    (unless (and recurrence old-start)
	      ;; Ensure CLOSED timestamp isn’t wiped out by ‘org-gcal-sync’ (see
	      ;; https://github.com/kidd/org-gcal.el/issues/218).
	      (let ((org-closed-keep-when-no-todo t))
		(el-patch-swap (org-schedule nil timestamp)
			       (org-deadline nil timestamp))))
	  (el-patch-swap (insert timestamp) (org-deadline nil timestamp))
	  (el-patch-remove (newline))
	  (when desc (newline))))
      ;; Insert event description if present.
      (when desc
	(insert (replace-regexp-in-string "^\*" "✱" desc))
	(insert (if (string= "\n" (org-gcal--safe-substring desc -1)) "" "\n")))
      (el-patch-remove (insert ":END:"))
      (when (org-gcal--event-cancelled-p event)
	(save-excursion
	  (org-back-to-heading t)
	  (org-gcal--handle-cancelled-entry)))
      (when update-mode
	(cl-dolist (f org-gcal-after-update-entry-functions)
	  (save-excursion
	    (org-back-to-heading t)
	    (funcall f calendar-id event update-mode)))))))

;; Respect a pre-set `calendar-id' (e.g. from a capture template) instead of
;; clobbering it with the first match in `org-gcal-fetch-file-alist'.
(el-patch-defun org-gcal--capture-post ()
  "Create gcal event for headline when captured or refiled into a gcal Org file."
  (when (not org-note-abort)
    (save-excursion
      (save-window-excursion
        (let ((inhibit-message t))
          (org-capture-goto-last-stored))
        (el-patch-swap
          (dolist (i org-gcal-fetch-file-alist)
            (when (and (buffer-file-name)
                       (string= (file-truename (cdr i))
                                (file-truename (buffer-file-name))))
              (org-entry-put (point) org-gcal-calendar-id-property (car i))
              (org-gcal-post-at-point)))
          (progn
            (org-gcal-extras--ensure-capture-calendar-id)
            (when (org-entry-get (point) org-gcal-calendar-id-property)
              (org-gcal-post-at-point))))))))

(defun org-gcal-extras--ensure-capture-calendar-id ()
  "Ensure a `calendar-id' property is set on the entry at point.
If missing, default to the first entry in `org-gcal-fetch-file-alist' whose
file matches the current buffer."
  (when (and (buffer-file-name)
             (not (org-entry-get (point) org-gcal-calendar-id-property)))
    (cl-loop for (id . file) in org-gcal-fetch-file-alist
             when (string= (file-truename file)
                           (file-truename (buffer-file-name)))
             return (org-entry-put (point) org-gcal-calendar-id-property id))))

(provide 'org-gcal-extras)
;;; org-gcal-extras.el ends here
