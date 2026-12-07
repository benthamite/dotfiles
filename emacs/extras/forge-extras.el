;;; forge-extras.el --- Extensions for forge -*- lexical-binding: t -*-

;; Copyright (C) 2026

;; Author: Pablo Stafforini
;; URL: https://github.com/benthamite/dotfiles/tree/master/emacs/extras/forge-extras.el
;; Version: 0.2
;; Package-Requires: ((forge "0.3.1"))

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

;; Extensions for `forge'.

;;; Code:

(require 'forge)
(require 'json)
(require 'seq)
(require 'cl-lib)

(defvar forge-extras-debug nil
  "When non-nil, enable verbose debugging messages for forge-extras.")

;;;; User options

(defgroup forge-extras ()
  "Extensions for `forge'."
  :group 'forge)

(defcustom forge-extras-project-owner nil
  "The GitHub owner (organization or user) for the target project."
  :type 'string
  :group 'forge-extras)

(defcustom forge-extras-project-number nil
  "The GitHub Project number to use for fetching/setting issue status."
  :type 'integer
  :group 'forge-extras)

(defcustom forge-extras-project-node-id nil
  "The global Relay Node ID of the target GitHub project."
  :type 'string
  :group 'forge-extras)

(defcustom forge-extras-status-field-node-id nil
  "The global Relay Node ID of the \"Status\" field in project."
  :type 'string
  :group 'forge-extras)

(defcustom forge-extras-estimate-field-node-id nil
  "The global Relay Node ID of the \"Estimate\" field in project."
  :type 'string
  :group 'forge-extras)

(defcustom forge-extras-status-option-ids-alist nil
  "Alist mapping status names to Option IDs for the \"Status\" field in project."
  :type '(alist :key-type string :value-type string)
  :group 'forge-extras)

(defcustom forge-extras-issue-link-state "open"
  "Which issues to retrieve with `gh issue list`.
Allowed values are \"open\", \"closed\" or \"all\"."
  :type '(choice (const "open") (const "closed") (const "all"))
  :group 'forge-extras)


;;;; Functions

(defmacro forge-extras-message-debug (format-string &rest args)
  "Display a debugging message using FORMAT-STRING and ARGS.
The message is only displayed if `forge-extras-debug' is non-nil or if
`tlon-debug' is bound and non-nil."
  `(when (or forge-extras-debug (and (boundp 'tlon-debug) tlon-debug))
     (message ,format-string ,@args)))

(declare-function org-store-link "ol")
(defun forge-extras-orgit-store-link (_arg)
  "Like `org-store-link' but store links to all selected commits, if any."
  (interactive "P")
  (if-let* ((sections (magit-region-sections 'commit)))
      (save-excursion
        (dolist (section sections)
          (goto-char (oref section start))
          (set-mark (point))
          (activate-mark)
          (call-interactively #'org-store-link))
        (deactivate-mark))
    (save-window-excursion
      (let ((topic (forge-topic-at-point)))
        (cond ((forge-pullreq-p topic)
               (forge-visit-pullreq topic))
              ((forge-issue-p topic)
               (forge-visit-issue topic)))
        (call-interactively #'org-store-link)))))

(defun forge-extras-browse-github-inbox ()
  "Browse the GitHub notification inbox."
  (interactive)
  (browse-url "https://github.com/notifications"))

(defun forge-extras-state-set-dwim (&optional issue)
  "Close ISSUE at point if open, or reopen it if closed.
If ISSUE is nil, use the issue at point or in the current buffer."
  (interactive)
  (let* ((issue (or issue (forge-current-topic)))
	 (repo (forge-get-repository issue))
	 (state (oref issue state)))
    (pcase state
      ('open (forge--set-topic-state repo issue 'completed))
      ('completed (forge--set-topic-state repo issue 'open)))))

(defun forge-extras-massage-notification-gracefully (fn data githost)
  "Advice around FN to skip unsupported notification types.
Call FN with DATA and GITHOST.  GitHub may introduce new notification
types that Forge does not yet handle.  Store supported no-topic types
through `forge-extras--massage-orphan-notification' and return nil for
unsupported types so `seq-keep' filters them."
  (let-alist data
    (let ((type (forge-extras--normalize-github-notification-type .subject.type)))
      (condition-case nil
          (if (forge-extras--orphan-notification-type-p type)
              (forge-extras--massage-orphan-notification data githost)
            (funcall fn data githost))
        (error nil)))))

(advice-add 'forge--ghub-massage-notification :around
            #'forge-extras-massage-notification-gracefully)

(defconst forge-extras-orphan-notification-types '(checksuite)
  "GitHub notification types that do not correspond to Forge topics.")

(defun forge-extras--normalize-github-notification-type (type)
  "Return Forge's symbol for GitHub notification TYPE."
  (let ((symbol (intern (downcase (or type "")))))
    (if (eq symbol 'pullrequest) 'pullreq symbol)))

(defun forge-extras--orphan-notification-type-p (type)
  "Return non-nil when TYPE is a supported no-topic notification type."
  (memq type forge-extras-orphan-notification-types))

(defun forge-extras--massage-orphan-notification (data githost)
  "Return Forge pull tuple for orphan notification DATA from GITHOST."
  (let-alist data
    (let* ((type (forge-extras--normalize-github-notification-type .subject.type))
           (repo (forge-get-repository
                  (list githost .repository.owner.login .repository.name)
                  nil :insert!))
           (repoid (oref repo id))
           (id (forge--object-id repoid (string-to-number .id)))
           (alias (intern (concat "_" (string-replace "=" "_" id)))))
      (and (forge-extras--orphan-notification-type-p type)
           (list alias id nil repo type data)))))

(defun forge-extras--repository-actions-url (owner name)
  "Return the GitHub Actions URL for repository OWNER and NAME."
  (format "https://github.com/%s/%s/actions" owner name))

(defvar forge-extras--query-active nil
  "Non-nil while `forge--query' is executing.
Prevents re-entrant forge queries when timers fire during
synchronous GPG decryption or network waits inside
`accept-process-output'.")

(defun forge-extras--prevent-reentrant-query (orig-fun &rest args)
  "Call ORIG-FUN with ARGS unless a forge query is already active.
During `epg-wait-for-status' and `url-retrieve-synchronously',
`accept-process-output' services the event loop, allowing timers
to fire re-entrantly.  Each re-entrant `forge--query' blocks on
GPG again, creating unbounded nesting that freezes Emacs."
  (if forge-extras--query-active
      (forge-extras-message-debug "Dropped re-entrant forge query")
    (let ((forge-extras--query-active t))
      (apply orig-fun args))))

(advice-add 'forge--query :around #'forge-extras--prevent-reentrant-query)

(defvar forge-extras-pull-notifications-githost "github.com"
  "Git host whose notifications `forge-extras-pull-notifications' fetches.
It must be the first element of a `forge-alist' entry whose class is
`forge-github-repository'.")

(defvar forge-extras-pull-notifications-stale-seconds 300
  "Seconds after which an unfinished notification pull counts as abandoned.
Every stage of the pull runs in a network callback.  If a callback never
fires, the in-progress guard would otherwise block all later pulls.")

(defvar forge-extras--pull-started nil
  "Time at which the current notification pull began, or nil when none runs.
Set by `forge-extras--pull-notifications-now' and cleared when the pull
finishes or fails.")

(defvar forge-extras--pull-job nil
  "Scheduled job that started the current notification pull, or nil.
Its failure is reported under this job (`simple-extras-scheduled-job-failed').")

(defvar simple-extras-scheduled-job-current)
(declare-function simple-extras-scheduled-job-failed "simple-extras")

(defun forge-extras-pull-notifications ()
  "Fetch notifications for all repositories from the current forge.
Probe DNS resolution of the GitHub API host in a subprocess first, and
skip the pull when the probe fails, so that Emacs does not freeze inside
the synchronous resolver call in `open-network-stream' when offline.
When a scheduled job asks for the pull, report its failure under that job."
  (let ((job (bound-and-true-p simple-extras-scheduled-job-current)))
    (forge-extras--call-when-host-resolves
     "api.github.com"
     (lambda () (forge-extras--pull-notifications-now job)))))

(defun forge-extras--pull-notifications-now (&optional job)
  "Start an asynchronous pull of GitHub notifications for scheduled JOB.
JOB, if non-nil, is the scheduled job whose failure report covers it.
Do nothing while a pull is in progress or while `elfeed' is updating,
since concurrent database access caused problems.  Every network request
carries a callback, so Emacs never blocks on the connection.  An error
or quit raised while starting the pull ends it and is logged as a debug
message rather than allowed to escape from a background job, since an
unhandled quit enters the debugger whenever `debug-on-quit' is enabled."
  (unless (or (forge-extras--pull-in-progress-p)
              (bound-and-true-p elfeed-extras-auto-update-in-process))
    (setq forge-extras--pull-started (current-time)
          forge-extras--pull-job job)
    (condition-case err
        (forge-extras--pull-notifications-async
         forge-extras-pull-notifications-githost
         #'forge-extras--pull-finished
         #'forge-extras--pull-failed)
      (error (forge-extras--pull-failed err))
      (quit (forge-extras--pull-failed 'quit)))))

(defun forge-extras--pull-in-progress-p ()
  "Return non-nil when a pull started less than the stale limit ago.
The limit is `forge-extras-pull-notifications-stale-seconds'."
  (and forge-extras--pull-started
       (< (float-time (time-since forge-extras--pull-started))
          forge-extras-pull-notifications-stale-seconds)))

(defun forge-extras--pull-finished ()
  "Record that the current notification pull completed."
  (setq forge-extras--pull-started nil)
  (forge-extras-message-debug "Pulled notifications"))

(defun forge-extras--pull-failed (err &rest _)
  "Record that the current notification pull failed with ERR.
Accept and ignore the extra arguments ghub passes to error callbacks.
Report the failure when a scheduled job started the pull."
  (setq forge-extras--pull-started nil)
  (forge-extras-message-debug "Skipping notifications due to error: %S" err)
  (when forge-extras--pull-job
    (simple-extras-scheduled-job-failed forge-extras--pull-job
                                        (forge-extras--error-object err))))

(defun forge-extras--error-object (err)
  "Return ERR as an error object, as `condition-case' binds one.
ERR is what ghub or a handler passed: an error object, `quit', or other
data, which is printed into the message."
  (cond ((and (consp err) (symbolp (car err)) (get (car err) 'error-conditions))
         err)
        ((eq err 'quit) '(quit))
        (t (list 'error (truncate-string-to-width (format "%S" err) 300)))))

;;;;; Failures of scheduled GraphQL requests

;; Workaround (2026-12-07): Forge pulls (`forge--pull') send GraphQL
;; requests without an errorback, so ghub signals their failure inside a
;; network callback, where it only reaches *Messages*.  The scheduled jobs
;; that pull Forge topics (Tlön's and Epoch's) would then fail silently
;; (dotfiles claude/context/repair.md, principle 4).  So a request started
;; while a scheduled job runs is tagged with that job, and its failure is
;; reported under it at ghub's single failure point.  Requests with their
;; own errorback are left to it.  Remove once Forge takes an errorback.

(defvar forge-extras--scheduled-requests (make-hash-table :test #'eq :weakness 'key)
  "GraphQL requests started by a scheduled job, mapped to that job.")

(defun forge-extras--tag-scheduled-request (req &rest _)
  "Remember the scheduled job, if any, that started the GraphQL request REQ.
Only a request with no errorback of its own is tagged."
  (when-let* ((job (bound-and-true-p simple-extras-scheduled-job-current))
              ((memq (ghub--req-errorback req) '(nil t)))
              ((not (gethash req forge-extras--scheduled-requests))))
    (puthash req job forge-extras--scheduled-requests)))

(defun forge-extras--report-scheduled-request-failure (req errors &rest _)
  "Report that the GraphQL request REQ failed with ERRORS, if a job started it."
  (when-let* ((job (gethash req forge-extras--scheduled-requests)))
    (remhash req forge-extras--scheduled-requests)
    (simple-extras-scheduled-job-failed
     job (list 'error (format "GitHub GraphQL request failed: %s"
                              (truncate-string-to-width
                               (if (and (consp errors) (symbolp (car errors)))
                                   (error-message-string errors)
                                 (format "%S" errors))
                               300))))))

(advice-add 'ghub--graphql-retrieve :before #'forge-extras--tag-scheduled-request)
(advice-add 'ghub--graphql-handle-failure :before
            #'forge-extras--report-scheduled-request-failure)

(defmacro forge-extras--pull-stage (errorback &rest body)
  "Run BODY as one stage of the pull, reporting any error to ERRORBACK.
Stages run inside network callbacks, where an escaping error would be
reported by the process machinery and leave the pull marked as running."
  (declare (indent 1))
  `(condition-case err
       (progn ,@body)
     (error (funcall ,errorback err))))

(defun forge-extras--pull-notifications-async (githost callback errorback)
  "Fetch GitHub notifications for GITHOST without blocking Emacs.
This is an asynchronous reimplementation of `forge--pull-notifications'
for `forge-github-repository'.  Forge's version issues the initial REST
request synchronously and, while massaging the results, synchronously
looks up the id of every repository not yet in the database; both waits
block Emacs.  Here every request carries a callback: fetch the
notification list, resolve unknown repositories, fetch the topics in
batches, then store everything and call CALLBACK with no arguments.
Call ERRORBACK with the error data when a stage fails."
  (pcase-let* ((`(,_ ,apihost ,forge ,_) (forge--get-forge-host githost t))
               (since (forge--ghub-notifications-since forge))
               (buffer (current-buffer)))
    (forge--rest apihost "GET" "/notifications"
      (cons '(all . t) (and since (list (cons 'since since))))
      :unpaginate t
      :errorback errorback
      :callback
      (lambda (data &rest _)
        (forge-extras--pull-stage errorback
          (forge-extras--resolve-notification-repositories
           apihost githost data
           (lambda (ids)
             (forge-extras--pull-stage errorback
               (forge-extras--fetch-notification-topics
                apihost
                (forge-extras--massage-notifications data githost ids)
                (lambda (notifs topics)
                  (forge-extras--pull-stage errorback
                    (forge--ghub-update-notifications notifs topics (not since))
                    (forge-refresh-buffer buffer)
                    (funcall callback)))
                errorback)))))))))

(defun forge-extras--resolve-notification-repositories
    (apihost githost data callback)
  "Look up the repositories in notification DATA that Forge does not know.
Query APIHOST asynchronously for the id of each distinct repository of
GITHOST that is not yet in the database, then call CALLBACK with an
alist mapping (OWNER . NAME) to the id, or to nil when the lookup
failed, for example because access to the repository was revoked."
  (let* ((unknown (forge-extras--unknown-notification-repositories githost data))
         (pending (length unknown))
         (ids nil))
    (if (null unknown)
        (funcall callback nil)
      (dolist (key unknown)
        (let ((done (lambda (id)
                      (push (cons key id) ids)
                      (when (zerop (cl-decf pending))
                        (funcall callback ids)))))
          (forge-extras--when-query-idle
           (lambda ()
             (forge--query apihost
               '(query (repository [(owner $owner String!)
                                    (name  $name  String!)]
                                   id))
               `((owner . ,(car key)) (name . ,(cdr key)))
               :callback (lambda (d &rest _)
                           (funcall done (let-alist d .repository.id)))
               :errorback (lambda (&rest _) (funcall done nil))))))))))

(defun forge-extras--unknown-notification-repositories (githost data)
  "Return the distinct (OWNER . NAME) pairs in DATA unknown to Forge.
DATA is a list of GitHub notification alists for GITHOST."
  (let (keys)
    (dolist (datum data)
      (let-alist datum
        (let ((key (cons .repository.owner.login .repository.name)))
          (unless (or (member key keys)
                      (forge-get-repository (list githost (car key) (cdr key))
                                            nil :known?))
            (push key keys)))))
    keys))

(defun forge-extras--when-query-idle (thunk)
  "Call THUNK now unless a synchronous forge query is waiting; else retry.
`forge-extras--prevent-reentrant-query' drops queries issued while
another one waits, which would stall the asynchronous pull.  Defer the
request by a second instead, so it is issued once the wait ends."
  (if forge-extras--query-active
      (run-at-time 1 nil #'forge-extras--when-query-idle thunk)
    (funcall thunk)))

(defun forge-extras--massage-notifications (data githost ids)
  "Convert notification DATA from GITHOST into Forge's pull tuples.
IDS is the alist built by `forge-extras--resolve-notification-repositories'.
Forge's massaging inserts unknown repositories through
`forge-get-repository', which calls `ghub-repository-id' synchronously.
Serve those calls from IDS so that no network wait happens here.  A
repository whose id could not be resolved signals an error, which
`forge-extras-massage-notification-gracefully' turns into a dropped
notification."
  (cl-letf (((symbol-function 'ghub-repository-id)
             (lambda (owner name &rest _)
               (or (cdr (assoc (cons owner name) ids))
                   (error "Repository %s/%s is not accessible" owner name)))))
    (seq-keep (lambda (datum)
                (forge--ghub-massage-notification datum githost))
              data)))

(defun forge-extras--fetch-notification-topics
    (apihost notifs callback errorback)
  "Fetch the topics behind NOTIFS from APIHOST asynchronously.
NOTIFS are pull tuples as returned by `forge--ghub-massage-notification'.
Request them in batches of 50 as `forge--pull-notifications' does, then
call CALLBACK with NOTIFS and the topic data, or ERRORBACK with the
GraphQL errors.  Drop topics GitHub reports as NOT_FOUND, which happens
for repositories that disabled issues, and retry the batch up to three
times."
  (let ((groups (seq-partition notifs 50))
        (topics nil))
    (cl-labels
        ((next (&optional data &rest _)
           (when data
             (setq topics (nconc topics (cdr data))))
           (if (null groups)
               (funcall callback notifs topics)
             (let ((query (cons 'query (seq-keep #'caddr (pop groups))))
                   (tries 3))
               (cl-labels
                   ((vacuum ()
                      (forge-extras--when-query-idle
                       (lambda ()
                         (forge--query apihost query nil
                           :callback #'next
                           :errorback #'retry))))
                    (retry (errors &rest _)
                      (let ((notfound (forge-extras--not-found-aliases errors)))
                        (if (or (zerop tries) (null notfound))
                            (funcall errorback errors)
                          (cl-decf tries)
                          (setq query
                                (cons 'query
                                      (cl-remove-if (lambda (item)
                                                      (memq (caar item) notfound))
                                                    (cdr query))))
                          (vacuum)))))
                 (vacuum))))))
      (next))))

(defun forge-extras--not-found-aliases (errors)
  "Return the query aliases that GraphQL ERRORS report as NOT_FOUND."
  (seq-keep (lambda (err)
              (and (equal (cdr (assq 'type err)) "NOT_FOUND")
                   (cadr (assq 'path err))
                   (intern (cadr (assq 'path err)))))
            (cdr errors)))

(defvar forge-extras-dns-probe-timeout 3
  "Seconds to wait for a DNS probe subprocess before assuming Emacs is offline.")

(defun forge-extras--call-when-host-resolves (host callback)
  "Call CALLBACK once HOST resolves in a background subprocess.
Emacs resolves hostnames synchronously inside `open-network-stream' on
systems without async DNS support, such as macOS, so a dead network
freezes Emacs for the duration of the resolver timeout.  Probing in a
subprocess avoids the freeze and warms the system resolver cache, which
makes the subsequent in-process lookup return instantly.  When HOST does
not resolve within `forge-extras-dns-probe-timeout', log a debug message
instead of calling CALLBACK.  When no resolver command is available,
call CALLBACK directly."
  (if-let* ((command (forge-extras--dns-probe-command host)))
      ;; Timers run in whatever buffer is current, whose directory may
      ;; no longer exist; `make-process' would then fail to start.
      (let* ((default-directory temporary-file-directory)
             (proc (make-process
                    :name "forge-extras-dns-probe"
                    :buffer (generate-new-buffer " *forge-extras-dns-probe*")
                    :command command
                    :noquery t
                    :sentinel (forge-extras--dns-probe-sentinel callback))))
        (run-at-time forge-extras-dns-probe-timeout nil
                     #'forge-extras--kill-dns-probe proc))
    (funcall callback)))

(defun forge-extras--dns-probe-command (host)
  "Return the resolver command used to probe HOST, or nil when unavailable."
  (cond ((executable-find "dscacheutil")
         (list "dscacheutil" "-q" "host" "-a" "name" host))
        ((executable-find "getent")
         (list "getent" "ahosts" host))))

(defun forge-extras--dns-probe-sentinel (callback)
  "Return a DNS probe sentinel that calls CALLBACK on successful resolution."
  (lambda (proc _event)
    (unless (process-live-p proc)
      (let ((output (with-current-buffer (process-buffer proc)
                      (buffer-string))))
        (kill-buffer (process-buffer proc))
        (if (and (eq (process-exit-status proc) 0)
                 (string-match-p "[0-9]" output))
            (funcall callback)
          (forge-extras-message-debug "Skipping notifications: host unresolvable"))))))

(defun forge-extras--kill-dns-probe (proc)
  "Kill the DNS probe process PROC if it is still running."
  (when (process-live-p proc)
    (delete-process proc)))

;;;;; sync read status

(autoload 'doom-modeline--github-fetch-notifications "doom-modeline-segments")
(defun forge-extras-sync-read-status (&optional _)
  "Mark the notification at point as read on GitHub via the REST API.
When the notification has no Forge topic, mark the notification thread
directly.  Otherwise, when the topic at point has an `unread' status,
call the GitHub notifications API to mark its thread as read."
  (if-let* ((notif (forge-current-notification))
            ((forge-extras--orphan-notification-p notif)))
      (forge-extras-sync-orphan-read-status notif)
    (when-let* ((topic (forge-current-topic))
                ((eq (oref topic status) 'unread))
                ;; Query the notification table directly because
                ;; `forge-get-notification' looks up by topic number,
                ;; but the table stores the full topic id.
                (thread-id (caar (forge-sql
                                  [:select [thread-id] :from notification
                                   :where (= topic $s1)]
                                  (oref topic id))))
                (repo (forge-get-repository topic)))
      (forge--rest repo "PATCH"
        (format "/notifications/threads/%s" thread-id)
        nil
        :callback (lambda (&rest _)
                    (when (bound-and-true-p doom-modeline-github)
                      (doom-modeline--github-fetch-notifications)))
        :errorback (lambda (&rest _)
                     (forge-extras-message-debug
                      "Failed to mark notification thread %s as read on GitHub"
                      thread-id))))))

(defun forge-extras-sync-orphan-read-status (&optional notif)
  "Mark orphan notification NOTIF, or the current notification, as read."
  (when-let* ((notif (or notif (forge-current-notification)))
              ((forge-extras--orphan-notification-p notif))
              ((null (oref notif last-read)))
              (repo (forge-get-repository notif))
              (thread-id (oref notif thread-id)))
    (forge--rest repo "PATCH"
      (format "/notifications/threads/%s" thread-id)
      nil
      :callback (lambda (&rest _)
                  (oset notif last-read (format-time-string "%FT%TZ" nil t))
                  (when (bound-and-true-p doom-modeline-github)
                    (doom-modeline--github-fetch-notifications)))
      :errorback (lambda (&rest _)
                   (forge-extras-message-debug
                    "Failed to mark orphan notification thread %s as read"
                    thread-id)))))

;;;;; Sync unread status from GitHub

(defun forge-extras-update-notifications-with-orphans
    (fn notifs topics initial-pull)
  "Call FN for normal NOTIFS and store no-topic notifications.
TOPICS and INITIAL-PULL have the same meanings as in
`forge--ghub-update-notifications'."
  (let* ((split (forge-extras--split-orphan-notifications notifs))
         (normal (car split))
         (orphan (cdr split)))
    (funcall fn normal topics initial-pull)
    (closql-with-transaction (forge-db)
      (pcase-dolist (`(,_alias ,id ,_query ,repo ,type ,data) orphan)
        (forge-extras--store-orphan-notification id repo type data)))))

(defun forge-extras-sync-unread-from-github (_notifs _topics initial-pull)
  "Sync unread notification status from GitHub after storing notifications.
On GitHub, marking a notification as unread does not update its
`updated_at' timestamp.  Forge's `since' filter then skips it during
the normal pull.  This function runs `gh api /notifications' in a
subprocess and, once it exits, marks the corresponding local topics as
unread, so that Emacs never blocks on the request.
INITIAL-PULL is non-nil on the first pull and is skipped since all
notifications are already fetched in that case."
  (when (and (not initial-pull) (executable-find "gh"))
    (let* ((default-directory temporary-file-directory)
           (stderr (generate-new-buffer " *forge-extras-gh-notifications-stderr*"))
           (proc (make-process
                  :name "forge-extras-gh-notifications"
                  :buffer (generate-new-buffer " *forge-extras-gh-notifications*")
                  :stderr stderr
                  :command '("gh" "api" "/notifications")
                  :noquery t
                  :sentinel #'forge-extras--sync-unread-sentinel)))
      (process-put proc 'forge-extras-stderr stderr))))

(defun forge-extras--sync-unread-sentinel (proc _event)
  "Mark local topics unread from the notifications that PROC fetched.
Log a debug message when `gh' fails or its output cannot be processed,
then delete the output buffers."
  (unless (process-live-p proc)
    (let ((stdout (process-buffer proc))
          (stderr (process-get proc 'forge-extras-stderr)))
      (unwind-protect
          (condition-case err
              (if (zerop (process-exit-status proc))
                  (forge-extras--mark-unread-topics
                   (forge-extras--read-json-buffer stdout))
                (forge-extras-message-debug
                 "gh api /notifications failed: %s"
                 (with-current-buffer stderr (string-trim (buffer-string)))))
            (error
             (forge-extras-message-debug
              "forge-extras-sync-unread-from-github: %S" err)))
        (forge-extras--kill-process-buffer stdout)
        (forge-extras--kill-process-buffer stderr)))))

(defun forge-extras--read-json-buffer (buffer)
  "Parse the JSON value at the beginning of BUFFER into lists and alists."
  (with-current-buffer buffer
    (goto-char (point-min))
    (let ((json-array-type 'list)
          (json-object-type 'alist)
          (json-key-type 'symbol))
      (json-read))))

(defun forge-extras--mark-unread-topics (notifications)
  "Mark the local topics behind unread GitHub NOTIFICATIONS as unread.
NOTIFICATIONS is the parsed response of `gh api /notifications'.  Only
issues and pull requests of repositories Forge already knows are
updated."
  (let ((synced 0))
    (closql-with-transaction (forge-db)
      (dolist (data notifications)
        (let-alist data
          (when (and .subject.url
                     (string-match "[^/]*\\'" .subject.url))
            (let ((type (forge-extras--normalize-github-notification-type
                         .subject.type))
                  (number (string-to-number (match-string 0 .subject.url))))
              (when (and (memq type '(issue pullreq))
                         (> number 0))
                (when-let*
                    ((repo (ignore-errors
                             (forge-get-repository
                              (list forge-extras-pull-notifications-githost
                                    .repository.owner.login
                                    .repository.name)
                              nil :known?)))
                     (topic (ignore-errors (forge-get-topic repo number))))
                  (unless (eq (oref topic status) 'unread)
                    (oset topic status 'unread)
                    (cl-incf synced)))))))))
    (when (> synced 0)
      (forge-extras-message-debug
       "Synced %d unread notification(s) from GitHub" synced))))

(defun forge-extras--kill-process-buffer (buffer)
  "Delete the process attached to BUFFER, if any, and kill BUFFER."
  (when (buffer-live-p buffer)
    (when-let* ((proc (get-buffer-process buffer)))
      (delete-process proc))
    (kill-buffer buffer)))

(advice-add 'forge--ghub-update-notifications :around
            #'forge-extras-update-notifications-with-orphans)
(advice-add 'forge--ghub-update-notifications :after
            #'forge-extras-sync-unread-from-github)

(defun forge-extras--store-orphan-notification (id repo type data)
  "Store orphan notification ID for REPO with TYPE and DATA."
  (let-alist data
    (let ((notif (or (forge-get-notification id)
                     (closql-insert
                      (forge-db)
                      (forge-notification
                       :id id
                       :thread-id .id
                       :repository (oref repo id)
                       :type type
                       :topic nil
                       :url (forge-extras--orphan-notification-url data))))))
      (oset notif title .subject.title)
      (oset notif reason (intern (downcase .reason)))
      (oset notif last-read .last_read_at)
      (oset notif updated .updated_at)
      notif)))

(defun forge-extras--orphan-notification-url (data)
  "Return the best browser URL for orphan notification DATA."
  (let-alist data
    (or .subject.url
        (forge-extras--repository-actions-url
         .repository.owner.login
         .repository.name))))

(defun forge-extras--split-orphan-notifications (notifs)
  "Return a cons of normal and orphan NOTIFS."
  (let (normal orphan)
    (dolist (notif notifs)
      (if (forge-extras--orphan-notification-type-p (nth 4 notif))
          (push notif orphan)
        (push notif normal)))
    (cons (nreverse normal) (nreverse orphan))))

(defun forge-extras-ls-notifications-with-orphans (fn status)
  "Append orphan notifications to FN result for STATUS."
  (sort (append (seq-remove #'forge-extras--orphan-notification-p
                            (funcall fn status))
                (forge-extras--ls-orphan-notifications status))
        (lambda (a b)
          (string> (or (oref a updated) "")
                   (or (oref b updated) "")))))

(advice-add 'forge--ls-notifications :around
            #'forge-extras-ls-notifications-with-orphans)

(defun forge-extras--ls-orphan-notifications (status)
  "Return orphan notifications matching STATUS."
  (seq-filter
   (lambda (notif)
     (and (forge-extras--orphan-notification-p notif)
          (forge-extras--orphan-notification-selected-p notif status)))
   (mapcar
    (lambda (row)
      (closql--remake-instance 'forge-notification (forge-db) row))
    (forge-sql
     [:select * :from notification
      :where (in type $v1)
      :order-by [(desc updated)]]
     (vconcat forge-extras-orphan-notification-types)))))

(defun forge-extras--orphan-notification-p (notif)
  "Return non-nil when NOTIF has no Forge topic."
  (and (forge-extras--orphan-notification-type-p (oref notif type))
       (null (oref notif topic))))

(defun forge-extras--orphan-notification-selected-p (notif status)
  "Return non-nil when orphan NOTIF matches STATUS selection."
  (let ((status (ensure-list status)))
    (cond
     ((seq-set-equal-p status '(unread pending done) #'eq) t)
     ((memq 'unread status) (null (oref notif last-read)))
     ((memq 'done status) (oref notif last-read)))))

(defun forge-extras-insert-notification-with-orphans (fn notif)
  "Call FN for normal NOTIF and custom-render orphan notifications."
  (if (forge-extras--orphan-notification-p notif)
      (forge-extras-insert-orphan-notification notif)
    (funcall fn notif)))

(advice-add 'forge-insert-notification :around
            #'forge-extras-insert-notification-with-orphans)

(defvar-keymap forge-extras-orphan-notification-section-map
  "<remap> <magit-visit-thing>" #'forge-extras-visit-orphan-notification)

(defun forge-extras-visit-orphan-notification (&optional notif)
  "Visit orphan notification NOTIF, or the current notification."
  (interactive)
  (let ((notif (or notif (forge-current-notification t))))
    (unless (forge-extras--orphan-notification-p notif)
      (user-error "No orphan notification at point"))
    (if-let* ((url (oref notif url)))
        (progn
          (forge-extras-sync-orphan-read-status notif)
          (browse-url url))
      (user-error "Notification has no URL"))))

(defun forge-extras-visit-thing-with-orphan-notifications (fn &rest args)
  "Handle orphan notifications before calling FN with ARGS."
  (if-let* (((derived-mode-p 'forge-notifications-mode))
            (notif (forge-current-notification))
            ((forge-extras--orphan-notification-p notif)))
      (forge-extras-visit-orphan-notification notif)
    (apply fn args)))

(advice-add 'magit-visit-thing :around
            #'forge-extras-visit-thing-with-orphan-notifications)

(defun forge-extras-insert-orphan-notification (notif)
  "Insert orphan notification NOTIF into a Forge notifications buffer."
  (magit-insert-section section (notification notif)
    (oset section keymap 'forge-extras-orphan-notification-section-map)
    (insert
     (propertize
      (forge-extras--orphan-notification-display-title notif)
      'font-lock-face
      (if (null (oref notif last-read))
          'forge-topic-unread
        'forge-topic-done)))
    (insert "\n")))

(defun forge-extras--orphan-notification-display-title (notif)
  "Return display title for orphan notification NOTIF."
  (pcase (oref notif type)
    ('checksuite (format "CI: %s" (oref notif title)))
    (_ (format "%s: %s" (oref notif type) (oref notif title)))))

;;;;; Track repos

(declare-function magit-status "magit-status")
(autoload 'vc-extras-is-git-dir-p "vc-extras")
;;;###autoload
(defun forge-extras-track-repository (&optional dir)
  "Add DIR to the Forge database.
If DIR is nil, use the current directory."
  (interactive)
  (let ((default-directory (or dir default-directory)))
    (if (vc-extras-is-git-dir-p default-directory)
	(let ((url (and-let*
		       ((repo (forge-get-repository :stub))
			(remote (oref repo remote)))
		     (magit-git-string "remote" "get-url" remote))))
	  (forge-extras-track-repo-all-topics url)
	  (magit-status-setup-buffer dir))
      (user-error "`%s' is not a Git repository" default-directory))))

(defun forge-extras-track-repo-all-topics (&optional url-or-path)
  "Add a repository to the forge database, pulling all topics.
If URL-OR-PATH is provided, add that repository.  Otherwise, add the current
repo."
  (let* ((default-directory (if (and url-or-path (file-directory-p url-or-path))
				(expand-file-name url-or-path)
			      (or (locate-dominating-file default-directory ".git")
				  default-directory)))
	 (remote (forge--get-remote))
	 (repo-url (cond
		    ((and url-or-path (string-match-p "^\\(https?\\|git@\\)" url-or-path))
		     url-or-path)
		    (remote
		     (magit-git-string "remote" "get-url" remote))
		    (t
		     (user-error "No suitable repository found"))))
	 (repo (forge-get-repository repo-url nil :insert!)))
    (forge--pull repo nil nil)))

;;;;; Navigate messages

(defun forge--goto-message (direction)
  "Move to a post in the current topic in the specified DIRECTION.
DIRECTION should be either `next' or `prev'."
  (let ((section (magit-current-section)))
    (cond
     ;; If we're on a post, try to find the next/previous post
     ((magit-section-match 'post section)
      (if-let ((target (car (magit-section-siblings section direction))))
          (progn
            (goto-char (oref target start))
            (magit-section-update-highlight))
        (message "No %s post" direction)))
     ;; If we're not on a post, find the first/last post
     (t
      (let* ((posts (seq-filter
                     (lambda (s) (eq (oref s type) 'post))
                     (oref (or (magit-section-at (point))
                               (magit-current-section))
                           children)))
             ;; For 'next, take the first post; for 'prev, take the last
             (target (if (eq direction 'next)
                         (car posts)
                       (car (last posts)))))
        (if target
            (progn
              (goto-char (oref target start))
              (magit-section-update-highlight))
          (message "No posts found")))))))

(defun forge-next-message ()
  "Move to the next message in the current topic."
  (interactive)
  (forge--goto-message 'next))

(defun forge-previous-message ()
  "Move to the previous message in the current topic."
  (interactive)
  (forge--goto-message 'prev))

;;;;; Copy message at point

(defun forge-extras-copy-message-at-point-as-kill ()
  "Copy the body of the message at point to the kill ring.
The formatting of the message is preserved."
  (interactive)
  (when-let ((message (forge-post-at-point t)))
    (kill-new (oref message body))
    (message "Message copied to kill ring.")))

;;;; Insert Markdown link to GitHub Issue

;;;###autoload
(defun forge-extras-test-fetch-issues (&optional repo)
  "Fetch issues for REPO and echo the result for debugging."
  (interactive
   (list (read-string "Repository (owner/repo): ")))
  (let ((issues (forge-extras--fetch-issues-for-repo repo)))
    (if issues
        (message "Fetched %d issues for %s"
                 (length issues) repo)
      (message "No issues fetched for %s" repo))))

(defun forge-extras--parse-gh-issue-json (json-string repo-string)
  "Parse JSON-STRING from `gh issue list` for REPO-STRING.
Return a list of issue plists."
  (condition-case err
      ;; read the json with string keys and list arrays
      (let* ((json-object-type 'alist)
             (json-array-type  'list)
             (json-key-type    'string)
             (raw-issues       (json-read-from-string json-string))) ; ⇒ list of alists
	;; transform each gh issue alist into our internal plist,
	;; dropping any record whose number is missing
	(cl-remove-if
	 #'null
	 (mapcar
          (lambda (issue)
            (let ((num   (alist-get "number" issue nil nil #'equal))
                  (title (alist-get "title"  issue nil nil #'equal))
                  (url   (alist-get "url"    issue nil nil #'equal)))
              (when num
		`(:repo ,repo-string  :number ,num  :title ,title  :url ,url))))
          raw-issues)))
    (error
     (message "Error parsing JSON for %s: %s" repo-string err)
     nil)))

(defun forge-extras--parse-gh-issue-table (table-string repo-string)
  "Parse the default (tabular) output of `gh issue list`.
Return a list of plists with :repo :number :title :url.
TABLE-STRING is the output string from `gh issue list`.  REPO-STRING is the
repository string in the format \"owner/repo\"."
  (let ((lines   (split-string table-string "\n" t))
        (issues  nil))
    (dolist (ln lines)
      (when (string-match "^#?\\([0-9]+\\)\\s-+\\(.+\\)$" ln)
        (let* ((num   (string-to-number (match-string 1 ln)))
               (rest  (string-trim (match-string 2 ln)))
               ;; strip a trailing state word (Open, Closed, etc.) if present
               (title (if (string-match "\\(.*?\\)\\s-+\\(Open\\|Closed\\|Draft\\|Done\\|Merged\\)$" rest)
                          (match-string 1 rest)
                        rest)))
          (push (list :repo   repo-string
                      :number num
                      :title  title
                      :url    (format "https://github.com/%s/issues/%s"
                                      repo-string num))
                issues))))
    (nreverse issues)))

(defun forge-extras--fetch-issues-for-repo (repo-string)
  "Fetch open issues for REPO-STRING using `gh` CLI.
Return a list of issue plists, or nil on error."
  (let ((gh-executable (executable-find "gh")))
    (unless gh-executable
      ;; This error is better handled by the calling function once.
      (cl-return-from forge-extras--fetch-issues-for-repo nil))

    (let ((output-buffer (generate-new-buffer (format "*gh-issues-%s*" (replace-regexp-in-string "/" "-" repo-string))))
          (error-file (make-temp-file "gh-issues-err-"))
          (process-args (list "issue" "list"
                              "--repo" repo-string
                              "--state" forge-extras-issue-link-state
                              "--limit" "300"))
          issues)
      (unwind-protect
          (let ((exit-status
                 (apply #'call-process gh-executable
                        nil (list output-buffer error-file) nil process-args)))
            (if (zerop exit-status)
                ;; plain-text table → plist list
                (setq issues (forge-extras--parse-gh-issue-table
                              (with-current-buffer output-buffer (buffer-string))
                              repo-string))
              ;; non-zero exit, capture stderr
              (let ((err (with-temp-buffer
                           (insert-file-contents error-file)
                           (buffer-string))))
                (message "Error fetching issues for %s (exit status %d): %s"
                         repo-string exit-status err))))
        (kill-buffer output-buffer)
        (when (file-exists-p error-file)
          (delete-file error-file)))
      issues)))

;;;###autoload
(defun forge-extras-insert-issue-markdown-link (&optional repositories)
  "Fetch issues from REPOSITORIES, prompt the user, then insert a markdown link.
REPOSITORIES should be a list of \"owner/repo\" strings."
  (interactive
   (list (split-string
          (read-string "Repositories (space or comma separated owner/repo): ")
          "[ ,]+" t)))
  (unless (executable-find "gh")
    (user-error "The 'gh' command-line tool is not installed or not in PATH")
    (cl-return-from forge-extras-insert-issue-markdown-link))

  (unless repositories
    (user-error "No repositories supplied")
    (cl-return-from forge-extras-insert-issue-markdown-link))

  (let ((all-issues nil)
        (completion-alist nil))
    (dolist (repo repositories)
      (let ((repo-issues (forge-extras--fetch-issues-for-repo repo)))
        (when repo-issues
          (setq all-issues (append all-issues repo-issues)))))

    (unless all-issues
      (user-error "No issues found in the configured repositories, or an error occurred")
      (cl-return-from forge-extras-insert-issue-markdown-link))

    ;; Sort issues by repository name (ascending), then by issue number (descending).
    (setq all-issues
          (sort all-issues
                (lambda (i1 i2)
                  (if (string= (plist-get i1 :repo) (plist-get i2 :repo))
                      (> (plist-get i1 :number) (plist-get i2 :number))
                    (string< (plist-get i1 :repo) (plist-get i2 :repo))))))

    (setq completion-alist
          (mapcar (lambda (issue)
                    (cons (format "%s #%s: %s"
                                  (plist-get issue :repo)
                                  (plist-get issue :number)
                                  (plist-get issue :title))
                          issue))
                  all-issues))

    (let* ((selected-key (completing-read
                          "Select issue: " completion-alist nil 'require-match))
           (selected-issue-plist (cdr (assoc selected-key completion-alist))))
      (when selected-issue-plist
        (let* ((repo   (plist-get selected-issue-plist :repo))
               (number (plist-get selected-issue-plist :number))
               (url    (plist-get selected-issue-plist :url))
               (markdown-link (format "[%s#%s](%s)" repo number url)))
          (insert markdown-link)
          (message "Inserted: %s" markdown-link))))))

;;;; GitHub Project Integration

(defconst forge-extras-gh-project-query
  "{
  repository(owner: \"%s\", name: \"%s\") {
    issue(number: %s) {
      id # Issue's global Node ID
      title
      assignees(first: 10) {
	nodes {
	  login
	}
      }
      labels(first: 10) {
	nodes {
	  name
	}
      }
      projectItems(first: 10) { # Assuming an issue is in few projects, or we filter later
	nodes {
          id # Project item's global Node ID
          project {
            number
            id # Project's global Node ID (useful for verification)
          }
	  fieldValues(first: 10) {
	    nodes {
              __typename # Helpful for debugging
	      ... on ProjectV2ItemFieldTextValue {
		textValue: text
		field {
		  ... on ProjectV2FieldCommon {
		    name
		  }
		}
	      }
	      ... on ProjectV2ItemFieldNumberValue {
		numberValue: number
		field {
		  ... on ProjectV2FieldCommon {
		    name
		  }
		}
	      }
	      ... on ProjectV2ItemFieldSingleSelectValue {
		singleSelectValue: name
                optionId # ID of the selected option
		field {
		  ... on ProjectV2FieldCommon {
		    name
                    id # Field's global Node ID
		  }
		}
	      }
	      ... on ProjectV2ItemFieldIterationValue {
		iterationValue: title
		field {
		  ... on ProjectV2FieldCommon {
		    name
		  }
		}
	      }
	      ... on ProjectV2ItemFieldDateValue {
		dateValue: date
		field {
		  ... on ProjectV2FieldCommon {
		    name
		  }
		}
	      }
	    }
	  }
	}
      }
    }
  }
}"
  "Raw GraphQL query string to get project fields for an issue.
This string is intended to be formatted with owner name, repository name,
and issue number.")

(defconst forge-extras-gh-add-item-to-project-mutation-query
  "mutation($projectNodeId:ID!, $issueNodeId:ID!) {
    addProjectV2ItemById(input:{projectId:$projectNodeId contentId:$issueNodeId}) {
      item {
        id
      }
    }
  }"
  "GraphQL mutation to add an issue (contentId) to a project (projectId).")

(defconst forge-extras-gh-update-project-item-field-mutation-query
  "mutation($projectNodeId:ID!, $itemNodeId:ID!, $fieldNodeId:ID!, $statusOptionId:String!) {
    updateProjectV2ItemFieldValue(input:{
      projectId:$projectNodeId,
      itemId:$itemNodeId,
      fieldId:$fieldNodeId,
      value:{ singleSelectOptionId:$statusOptionId }
    }) {
      projectV2Item {
        id
      }
    }
  }"
  "GraphQL mutation to update a single field (e.g., Status) of a project item.")

(defconst forge-extras-gh-update-project-item-estimate-field-mutation-query
  "mutation($projectNodeId:ID!, $itemNodeId:ID!, $fieldNodeId:ID!, $estimateValue:Float!) {
    updateProjectV2ItemFieldValue(input:{
      projectId:$projectNodeId,
      itemId:$itemNodeId,
      fieldId:$fieldNodeId,
      value:{ number: $estimateValue }
    }) {
      projectV2Item {
        id
      }
    }
  }"
  "GraphQL mutation to update a numeric field (e.g., Estimate) of a project item.")

(defun forge-extras--execute-gh-graphql-query (query-string variables)
  "Execute a GitHub GraphQL QUERY-STRING with VARIABLES.
VARIABLES is an alist of (var-name . value) suitable for a JSON `variables'
object.  Returns the parsed JSON response as an Elisp data structure, or nil on
failure."
  (let* ((lines (split-string query-string "\n" t))
         (lines-without-comments (mapcar (lambda (line) (replace-regexp-in-string "#.*" "" line)) lines))
         (query-almost-single-line (string-join lines-without-comments " "))
         (single-line-query (string-trim (replace-regexp-in-string "\\s-+" " " query-almost-single-line)))
         ;; Construct JSON payload
         (payload-alist `(("query" . ,single-line-query)))
         (json-payload-string "")
         (output-buffer (generate-new-buffer "*gh-graphql-query-output*"))
         (json-string "")
         (parsed-json nil)
         (exit-status nil))

    ;; Add variables to payload if they exist
    (when variables
      (setq payload-alist (append payload-alist `(("variables" . ,variables)))))
    (setq json-payload-string (json-encode payload-alist))

    (let* ((process-args (list "api" "--method" "POST" "-H" "Content-Type: application/json" "/graphql" "--input" "-"))
           (gh-executable (executable-find "gh")))
      (unless gh-executable
        (error "The 'gh' command-line tool was not found.  Please ensure it is installed and accessible"))
      (with-temp-buffer
        (insert json-payload-string)
        (setq exit-status
              (apply #'call-process-region
                     (point-min) (point-max)
                     gh-executable
                     nil ; no infile
                     output-buffer ; capture stdout
                     nil ; display stdout: no
                     process-args))))

    (with-current-buffer output-buffer
      (setq json-string (buffer-string)))
    (kill-buffer output-buffer)

    (if (not (zerop exit-status))
        (forge-extras-message-debug "forge-extras--execute-gh-graphql-query: 'gh' process exited with status %s. Output:\n%s" exit-status json-string))

    (if (or (null json-string) (string-empty-p json-string) (not (zerop exit-status)))
        (progn
          (forge-extras-message-debug "forge-extras--execute-gh-graphql-query: Received empty or error response from gh command.")
          nil)
      (with-temp-buffer
        (insert json-string)
        (goto-char (point-min))
        (setq parsed-json (condition-case err
                              (let ((json-array-type 'list)
                                    (json-object-type 'alist))
                                (json-read-from-string (buffer-string)))
                            (error
                             (forge-extras-message-debug "forge-extras--execute-gh-graphql-query: Error parsing JSON: %s" err)
                             nil))))
      parsed-json)))

(defconst forge-extras-gh-project-fields-query
  "query($projectNodeId:ID!) {
    node(id: $projectNodeId) {
      ... on ProjectV2 {
        fields(first: 100) { # Assuming max 100 fields
          nodes {
            ... on ProjectV2FieldCommon {
              id
              name
            }
          }
        }
      }
    }
  }"
  "GraphQL query to fetch all fields (name and ID) for a given project Node ID.")

(defun forge-extras-gh--call-api-graphql-mutation (mutation-query-string variables)
  "Execute a GitHub GraphQL MUTATION-QUERY-STRING with VARIABLES.
VARIABLES is an alist of (var-name . value) for GraphQL variables.
Values should be Elisp strings for GraphQL Strings/IDs, and Elisp numbers
for GraphQL Ints/Floats.  This function sends the request by piping a
JSON payload to `gh api ... --input -'."
  (let* ((lines (split-string mutation-query-string "\n" t))
         (lines-without-comments (mapcar (lambda (line) (replace-regexp-in-string "#.*" "" line)) lines))
         (query-almost-single-line (string-join lines-without-comments " "))
         (single-line-mutation (string-trim (replace-regexp-in-string "\\s-+" " " query-almost-single-line)))
         ;; Construct the JSON payload for gh api --input -
         (payload-alist `(("query" . ,single-line-mutation)))
         (json-payload-string "")
         (output-buffer (generate-new-buffer "*gh-graphql-mutation-output*"))
         (json-string "")
         (parsed-json nil)
         (exit-status nil))
    (when variables
      (setq payload-alist (append payload-alist `(("variables" . ,variables)))))
    ;; `json-encode' will correctly handle Elisp numbers (integers, floats)
    ;; as JSON numbers, and Elisp strings as JSON strings.
    (setq json-payload-string (json-encode payload-alist))
    (forge-extras-message-debug "forge-extras-gh--call-api-graphql-mutation: JSON payload for gh api:\n%s" json-payload-string)
    ;; Arguments for gh api --method POST -H "Content-Type: application/json" /graphql --input -
    (let* ((process-args (list "api" "--method" "POST" "-H" "Content-Type: application/json" "/graphql" "--input" "-"))
           (gh-executable (executable-find "gh")))
      (unless gh-executable
        (error "The 'gh' command-line tool was not found.  Please ensure it is installed and accessible"))
      (forge-extras-message-debug "forge-extras-gh--call-api-graphql-mutation: Executing 'gh %s' with payload via stdin" (string-join process-args " "))
      ;; Pass json-payload-string via stdin using call-process-region
      (with-temp-buffer
        (insert json-payload-string)
        (setq exit-status
              (apply #'call-process-region
                     (point-min) (point-max)
                     gh-executable
                     nil
                     output-buffer
                     nil
                     process-args))))
    (with-current-buffer output-buffer
      (setq json-string (buffer-string)))
    (kill-buffer output-buffer)
    ;; No temporary query file was created with this method
    (if (not (zerop exit-status))
        (forge-extras-message-debug "forge-extras-gh--call-api-graphql-mutation: 'gh' process exited with status %s. Output:\n%s"
		 exit-status json-string)
      (forge-extras-message-debug "forge-extras-gh--call-api-graphql-mutation: 'gh' process exited successfully."))
    (forge-extras-message-debug "forge-extras-gh--call-api-graphql-mutation: Raw JSON response:\n%s" json-string)
    (if (or (null json-string) (string-empty-p json-string) (not (zerop exit-status)))
        (progn
          (forge-extras-message-debug "forge-extras-gh--call-api-graphql-mutation: Received empty or error response from gh command.")
          nil)
      (with-temp-buffer
        (insert json-string)
        (goto-char (point-min))
        (setq parsed-json (condition-case err
                              (json-read-from-string (buffer-string)) ; Using json-read-from-string
                            (error
                             (forge-extras-message-debug "forge-extras-gh--call-api-graphql-mutation: Error parsing JSON: %s" err)
                             nil))))
      (if parsed-json
          (forge-extras-message-debug "forge-extras-gh--call-api-graphql-mutation: Successfully parsed JSON.")
        (forge-extras-message-debug "forge-extras-gh--call-api-graphql-mutation: Failed to parse JSON from response."))
      parsed-json)))

(defun forge-extras-gh-get-issue-fields (issue-number repo-name)
  "Return the relevant fields for ISSUE-NUMBER in REPO-NAME as a raw list."
  (let* ((formatted-query-string (format forge-extras-gh-project-query
                                         forge-extras-project-owner
                                         repo-name
                                         issue-number))
         (parsed-json (forge-extras--execute-gh-graphql-query formatted-query-string nil)))
    (forge-extras-message-debug "forge-extras-gh-get-issue-fields: Executed query for issue %s in %s. Success: %s"
             issue-number repo-name (if parsed-json "yes" "no"))
    parsed-json))

(defun forge-extras-gh-parse-issue-fields (raw-list)
  "Parse RAW-LIST of issue fields into a property list.
This function specifically looks for data related to project number
`forge-extras-project-number'."
  (let* ((data (cdr (assoc 'data raw-list)))
         (repository (cdr (assoc 'repository data)))
         (issue (cdr (assoc 'issue repository)))
         (issue-node-id (cdr (assoc 'id issue)))
         (title (cdr (assoc 'title issue))))
    (let* ((assignees (mapcar (lambda (node) (cdr (assoc 'login node)))
                              (cdr (assoc 'nodes (cdr (assoc 'assignees issue))))))
           (labels (mapcar (lambda (node) (cdr (assoc 'name node)))
                           (cdr (assoc 'nodes (cdr (assoc 'labels issue))))))
           (project-items-nodes (cdr (assoc 'nodes (cdr (assoc 'projectItems issue)))))
           (project-item-id nil)
           (status-field-id nil)
           (selected-status-option-id nil)
           (status-name nil)
           (effort nil))
      ;; Locate the project item that belongs to `forge-extras-project-number'.
      (when-let* ((target-item
                   (seq-find
                    (lambda (it)
                      (let* ((proj      (cdr (assoc 'project it)))
                             (proj-num  (cdr (assoc 'number proj))))
                        (eql proj-num forge-extras-project-number)))
                    project-items-nodes)))
        (setq project-item-id (cdr (assoc 'id target-item)))
        (let ((field-values (cdr (assoc 'nodes (cdr (assoc 'fieldValues target-item))))))
          ;; Effort
          (when-let ((effort-node
                      (seq-find
                       (lambda (fv)
                         (string= "Estimate"
                                  (forge-extras--get-field-property-value
                                   (cdr (assoc 'field fv)) 'name)))
                       field-values)))
            (setq effort (cdr (assoc 'numberValue effort-node))))
          ;; Status
          (when-let ((status-node
                      (seq-find
                       (lambda (fv)
                         (string= "Status"
                                  (forge-extras--get-field-property-value
                                   (cdr (assoc 'field fv)) 'name)))
                       field-values)))
            (setq status-name               (cdr (assoc 'singleSelectValue status-node)))
            (setq selected-status-option-id (cdr (assoc 'optionId status-node)))
            (setq status-field-id
                  (forge-extras--get-field-property-value
                   (cdr (assoc 'field status-node)) 'id)))))
      (list :issue-node-id issue-node-id
            :title title
            :assignees assignees
            :labels labels
            :effort effort
            :status status-name
            :project-item-id project-item-id
            :status-field-id status-field-id
            :selected-status-option-id selected-status-option-id))))

(defun forge-extras-gh-get-project-fields (project-node-id)
  "Fetch all fields for PROJECT-NODE-ID using GitHub GraphQL API.
Returns the raw parsed JSON response, or nil on failure."
  (let* ((query-string forge-extras-gh-project-fields-query)
         (variables `(("projectNodeId" . ,project-node-id)))
         (parsed-json (forge-extras--execute-gh-graphql-query query-string variables)))
    (forge-extras-message-debug "forge-extras-gh-get-project-fields: Executed query for project %s. Success: %s"
             project-node-id (if parsed-json "yes" "no"))
    parsed-json))

(defun forge-extras-gh-parse-project-fields (raw-json-response)
  "Parse RAW-JSON-RESPONSE from project fields query into a list of cons cells."
  (if-let* ((data (cdr (assoc 'data raw-json-response)))
            (node (cdr (assoc 'node data)))
            (fields (cdr (assoc 'fields node)))
            (field-nodes (cdr (assoc 'nodes fields))))
      (mapcar (lambda (field-node)
                (cons (cdr (assoc 'name field-node))
                      (cdr (assoc 'id field-node))))
              field-nodes)
    nil))

(defun forge-extras--get-field-property-value (field-obj property-key)
  "Return the value of PROPERTY-KEY within FIELD-OBJ.
FIELD-OBJ might be a single cons pair like (PROPERTY-KEY . value) or an
alist like ((PROPERTY-KEY . value) ...)."
  (cond ((null field-obj) nil)
        ((and (consp field-obj) (not (consp (car field-obj)))) ; Single pair (KEY . VAL)
         (if (eq (car field-obj) property-key)
             (cdr field-obj)
           nil))
        (t ; Alist ((KEY . VAL) ...)
         (cdr (assoc property-key field-obj)))))

(defun forge-extras--ensure-issue-in-project (issue-number issue-node-id current-project-item-id)
  "Add issue to project when needed and return its project item ID.
ISSUE-NUMBER is the human-readable issue number.  ISSUE-NODE-ID is the
GraphQL node ID for that issue.  CURRENT-PROJECT-ITEM-ID is an existing
project item ID or nil.  If the issue is not in the project, it is
automatically added and the new item ID is returned."
  (or current-project-item-id
      (let ((new-id (forge-extras-gh-add-issue-to-project
                     forge-extras-project-node-id
                     issue-node-id)))
        (if new-id
            (message "Added issue #%s to project." issue-number)
          (message "Failed to add issue #%s to project." issue-number))
        new-id)))

(defun forge-extras-gh-add-issue-to-project (project-node-id issue-node-id)
  "Add ISSUE-NODE-ID to PROJECT-NODE-ID.
Returns the new project item's Node ID, or nil on failure."
  (let* ((variables `(("projectNodeId" . ,project-node-id)
                      ("issueNodeId" . ,issue-node-id)))
         (response (forge-extras-gh--call-api-graphql-mutation forge-extras-gh-add-item-to-project-mutation-query variables)))
    (if-let* ((data (cdr (assoc 'data response)))
              (add-item (cdr (assoc 'addProjectV2ItemById data)))
              (item (cdr (assoc 'item add-item)))
              (item-id (cdr (assoc 'id item))))
        item-id
      (message "Failed to add issue to project. Response: %s" response)
      nil)))

(defun forge-extras-gh-update-project-item-status-field (project-node-id item-node-id field-node-id status-option-id)
  "Update the project item's status field.
PROJECT-NODE-ID is the project's Node ID.  ITEM-NODE-ID is the project item's
Node ID.  FIELD-NODE-ID is the \"Status\" field's Node ID.  STATUS-OPTION-ID is
the Node ID of the desired status option (e.g., for \"Doing\")."
  (let* ((variables `(("projectNodeId" . ,project-node-id)
                      ("itemNodeId" . ,item-node-id)
                      ("fieldNodeId" . ,field-node-id)
                      ("statusOptionId" . ,status-option-id)))
         (response (forge-extras-gh--call-api-graphql-mutation forge-extras-gh-update-project-item-field-mutation-query variables)))
    (if-let* ((data (cdr (assoc 'data response)))
              (update-value (cdr (assoc 'updateProjectV2ItemFieldValue data)))
              (projectV2Item (cdr (assoc 'projectV2Item update-value)))
              (item-id (cdr (assoc 'id projectV2Item))))
        (progn
          (forge-extras-message-debug "Successfully updated project item status.")
          t)
      (message "Failed to update project item status. Response: %s" response)
      nil)))

(defun forge-extras-gh-update-project-item-estimate-field (project-node-id item-node-id field-node-id estimate-value)
  "Update the project item's estimate field.
PROJECT-NODE-ID is the project's Node ID.  ITEM-NODE-ID is the project item's
Node ID.  FIELD-NODE-ID is the \"Estimate\" field's Node ID.  ESTIMATE-VALUE is
the numerical estimate to set."
  (let* ((variables `(("projectNodeId" . ,project-node-id)
                      ("itemNodeId" . ,item-node-id)
                      ("fieldNodeId" . ,field-node-id)
                      ("estimateValue" . ,(float estimate-value))))
	 (response (forge-extras-gh--call-api-graphql-mutation forge-extras-gh-update-project-item-estimate-field-mutation-query variables)))
    (if-let* ((data (cdr (assoc 'data response)))
              (update-value (cdr (assoc 'updateProjectV2ItemFieldValue data)))
              (projectV2Item (cdr (assoc 'projectV2Item update-value)))
              (item-id (cdr (assoc 'id projectV2Item))))
	(progn
          (forge-extras-message-debug "Successfully updated project item estimate.")
          t)
      (message "Failed to update project item estimate. Response: %s" response)
      nil)))

;;;###autoload
(defun forge-extras-set-project-status (&optional issue status)
  "Set the GitHub Project status for the current ISSUE to STATUS.
ISSUE defaults to `forge-current-topic'.
If STATUS is provided, use it directly.  Otherwise, prompt for a status from
`forge-extras-status-option-ids-alist'.
If the issue is not yet in `forge-extras-project-number', automatically add it.
Updates are performed via GitHub API calls."
  (interactive (list (forge-current-topic) nil))
  (unless issue
    (user-error "No current issue/topic found"))
  (let* ((repo (forge-get-repository issue))
         (issue-number (oref issue number))
         (repo-name (oref repo name))
         ;; Fetch current project data once so we can offer its status as default
         (gh-fields (forge-extras-gh-get-issue-fields issue-number repo-name))
         (parsed-fields (when gh-fields
                          (forge-extras-gh-parse-issue-fields gh-fields)))
         (current-status-name (plist-get parsed-fields :status))
         (status-choices (mapcar #'car forge-extras-status-option-ids-alist))
         (default-status (if (member current-status-name status-choices)
                             current-status-name
                           (caar forge-extras-status-option-ids-alist)))
         (chosen-status-name (or status
                                 (completing-read "Set project status: "
                                                  status-choices nil 'require-match default-status)))
         (chosen-status-option-id (cdr (assoc chosen-status-name forge-extras-status-option-ids-alist))))
    (unless chosen-status-option-id
      (user-error "Invalid status selected or selection cancelled")
      (cl-return-from forge-extras-set-project-status))
    (forge-extras-message-debug "Fetching current project fields for issue #%s in %s/%s..."
	     issue-number forge-extras-project-owner repo-name)
    (unless parsed-fields
      (user-error "Could not retrieve project data for issue.  Aborting"))
    (let* ((issue-node-id (plist-get parsed-fields :issue-node-id))
           (current-project-item-id (plist-get parsed-fields :project-item-id))
           (target-project-item-id current-project-item-id))
      (unless issue-node-id
        (user-error "Could not retrieve GitHub Issue Node ID.  Aborting")
        (cl-return-from forge-extras-set-project-status))
      (when (string= chosen-status-name current-status-name)
        (forge-extras-message-debug "Issue #%s is already in status '%s'.  No change needed." issue-number chosen-status-name)
        (cl-return-from forge-extras-set-project-status))
      (setq target-project-item-id
            (forge-extras--ensure-issue-in-project
             issue-number issue-node-id current-project-item-id))
      (unless target-project-item-id
        (cl-return-from forge-extras-set-project-status))
      (forge-extras-message-debug "Updating project status for item %s to '%s' (Option ID: %s)..."
               target-project-item-id chosen-status-name chosen-status-option-id)
      (if (forge-extras-gh-update-project-item-status-field
           forge-extras-project-node-id
           target-project-item-id
           forge-extras-status-field-node-id
           chosen-status-option-id)
          (progn
            (message "Project status updated successfully for issue #%s." issue-number)
            ;; Refresh the topic to reflect potential changes
            (when (derived-mode-p 'forge-topic-mode)
              (forge-topic-refresh-buffer)))
        (user-error "Failed to update project status for issue #%s" issue-number)))))

;;;###autoload
(defun forge-extras-set-project-estimate (&optional issue estimate)
  "Set the GitHub Project estimate for the current ISSUE to ESTIMATE.
ISSUE defaults to `forge-current-topic'.
If ESTIMATE is provided, use it directly.  Otherwise, prompt for a numerical
estimate.  The current estimate (if any, from a field named \"Estimate\") is
offered as default when prompting.
If the issue is not yet in `forge-extras-project-number', automatically add it.
Updates are performed via GitHub API calls using the field ID from
`forge-extras-estimate-field-node-id'."
  (interactive (list (forge-current-topic) nil))
  (unless issue
    (user-error "No current issue/topic found"))
  (unless (and (boundp 'forge-extras-estimate-field-node-id)
               (stringp forge-extras-estimate-field-node-id)
               (not (string-empty-p forge-extras-estimate-field-node-id)))
    (user-error "`forge-extras-estimate-field-node-id' is not configured.  Please set it"))
  (let* ((repo (forge-get-repository issue))
         (issue-number (oref issue number))
         (repo-name (oref repo name))
         (gh-fields (forge-extras-gh-get-issue-fields issue-number repo-name))
         (parsed-fields (when gh-fields
                          (forge-extras-gh-parse-issue-fields gh-fields)))
         (current-estimate (plist-get parsed-fields :effort)) ; :effort is from "Estimate" field
         (chosen-estimate (or estimate
                              (read-number "Set project estimate: " current-estimate))))
    (unless (numberp chosen-estimate)
      (user-error "Invalid estimate entered or selection cancelled")
      (cl-return-from forge-extras-set-project-estimate))
    (forge-extras-message-debug "Fetching current project fields for issue #%s in %s/%s..."
	     issue-number forge-extras-project-owner repo-name)
    (unless parsed-fields
      (user-error "Could not retrieve project data for issue.  Aborting"))
    (let* ((issue-node-id (plist-get parsed-fields :issue-node-id))
           (current-project-item-id (plist-get parsed-fields :project-item-id))
           (target-project-item-id current-project-item-id))
      (unless issue-node-id
        (user-error "Could not retrieve GitHub Issue Node ID.  Aborting")
        (cl-return-from forge-extras-set-project-estimate))
      (if (and current-estimate (= chosen-estimate current-estimate))
          (forge-extras-message-debug "Issue #%s already has estimate '%s'.  No change needed." issue-number current-estimate)
        (progn ; Proceed with update
          (setq target-project-item-id
                (forge-extras--ensure-issue-in-project
                 issue-number issue-node-id current-project-item-id))
          (unless target-project-item-id
            (cl-return-from forge-extras-set-project-estimate))
          (forge-extras-message-debug "Updating project estimate for item %s to '%s'..."
                   target-project-item-id chosen-estimate)
          (if (forge-extras-gh-update-project-item-estimate-field
               forge-extras-project-node-id
               target-project-item-id
               forge-extras-estimate-field-node-id ; Use the configured estimate field ID
               chosen-estimate)
              (progn
                (message "Project estimate updated successfully for issue #%s." issue-number)
                ;; Refresh the topic to reflect potential changes
                (when (derived-mode-p 'forge-topic-mode)
                  (forge-topic-refresh-buffer)))
            (user-error "Failed to update project estimate for issue #%s" issue-number)))))))

;;;###autoload
(defun forge-extras-get-project-field-ids ()
  "Fetch and display all field names and their Node IDs for the Project.
The project is determined by `forge-extras-project-node-id'.  The results are
shown in a new buffer, \"*GitHub Project Fields*\".  This command helps in
finding the Node ID required for variables like
`forge-extras-estimate-field-node-id' and `forge-extras-status-field-node-id'."
  (interactive)
  (unless (and (boundp 'forge-extras-project-node-id)
               (stringp forge-extras-project-node-id)
               (not (string-empty-p forge-extras-project-node-id)))
    (user-error "`forge-extras-project-node-id' is not configured.  Please set it first"))
  (message "Fetching project fields for Project Node ID: %s..." forge-extras-project-node-id)
  (let* ((raw-response (forge-extras-gh-get-project-fields forge-extras-project-node-id))
         (fields (if raw-response
                     (forge-extras-gh-parse-project-fields raw-response)
                   nil)))
    (if fields
        (let ((buffer (get-buffer-create "*GitHub Project Fields*"))
              (max-name-len 0))
          ;; Determine max field name length for formatting
          (dolist (field fields)
            (setq max-name-len (max max-name-len (length (car field)))))
          (setq max-name-len (max max-name-len (length "Field Name"))) ; Ensure header fits

          (with-current-buffer buffer
            (erase-buffer)
            (insert (format "Project Fields for Project Node ID: %s\n\n" forge-extras-project-node-id))
            (insert (format (format "%%-%ds | Field ID\n" max-name-len) "Field Name"))
            (insert (format "%s-|-%s\n"
			    (make-string max-name-len ?-)
			    (make-string 30 ?-))) ; Adjust 30 if ID length varies significantly
            (dolist (field fields)
              (insert (format (format "%%-%ds | %%s\n" max-name-len) (car field) (cdr field)))))
          (display-buffer buffer)
          (message "Project fields displayed in *GitHub Project Fields* buffer."))
      (user-error "Could not retrieve or parse project fields for Project Node ID: %s" forge-extras-project-node-id))))

(defconst forge-extras-gh-project-items-by-repo-query
  "query($projectNodeId:ID!, $cursor:String) {
    node(id: $projectNodeId) {
      ... on ProjectV2 {
        items(first: 100, orderBy: {field: POSITION, direction: ASC}, after: $cursor) {
          nodes {
            fieldValues(first: 10) {
              nodes {
                __typename
                ... on ProjectV2ItemFieldTextValue {
                  textValue: text
                  field {
                    ... on ProjectV2FieldCommon {
                      name
                    }
                  }
                }
                ... on ProjectV2ItemFieldNumberValue {
                  numberValue: number
                  field {
                    ... on ProjectV2FieldCommon {
                      name
                    }
                  }
                }
                ... on ProjectV2ItemFieldSingleSelectValue {
                  singleSelectValue: name
                  field {
                    ... on ProjectV2FieldCommon {
                      name
                    }
                  }
                }
                ... on ProjectV2ItemFieldIterationValue {
                  iterationValue: title
                  field {
                    ... on ProjectV2FieldCommon {
                      name
                    }
                  }
                }
                ... on ProjectV2ItemFieldDateValue {
                  dateValue: date
                  field {
                    ... on ProjectV2FieldCommon {
                      name
                    }
                  }
                }
              }
            }
            content {
              __typename
              ... on Issue {
                id
                number
                title
                url
                state # Issue state (e.g., OPEN, CLOSED)
                repository {
                  nameWithOwner
                }
              }
              ... on PullRequest {
                id
                number
                title
                url
                state # PR state (e.g., OPEN, CLOSED, MERGED)
                repository {
                  nameWithOwner
                }
              }
            }
          }
          pageInfo {
            endCursor
            hasNextPage
          }
        }
      }
    }
  }"
  "GraphQL query to fetch items for a project, ordered by position.")

(defun forge-extras--parse-project-items (raw-json-response &optional target-repo-name-with-owner include-closed-p)
  "Parse RAW-JSON-RESPONSE from project items query.
If TARGET-REPO-NAME-WITH-OWNER is non-nil, filter items for that
repository.  If INCLUDE-CLOSED-P is nil, filter out closed/merged
items.  Filters for type (Issue or PullRequest).  Returns a cons
cell (LIST-OF-ITEMS . PAGE-INFO-ALIST).  Each item is a plist with
:type :number :title :url :repo :state and optionally :status
:estimate if the data includes project field values."
  (let ((items-and-prs nil)
        (page-info nil))
    (when-let* ((data (cdr (assoc 'data raw-json-response)))
                (node (cdr (assoc 'node data)))
                (items-connection (cdr (assoc 'items node))))
      (setq page-info (cdr (assoc 'pageInfo items-connection)))
      (when-let* ((item-nodes (cdr (assoc 'nodes items-connection))))
        (dolist (item-node item-nodes)
          (when-let* ((content (cdr (assoc 'content item-node)))
                      (type-name (cdr (assoc '__typename content)))
                      (item-state (cdr (assoc 'state content)))
                      (repo-info (cdr (assoc 'repository content)))
                      (repo-name (cdr (assoc 'nameWithOwner repo-info))))
            (when (and (member type-name '("Issue" "PullRequest"))
                       (or (null target-repo-name-with-owner)
                           (and repo-name (string= repo-name target-repo-name-with-owner)))
                       (or include-closed-p
                           (not (cond ((string= type-name "Issue")
                                       (string= item-state "CLOSED"))
                                      ((string= type-name "PullRequest")
                                       (member item-state '("CLOSED" "MERGED")))))))
              (let ((number (cdr (assoc 'number content)))
                    (title (cdr (assoc 'title content)))
                    (url (cdr (assoc 'url content)))
                    (status nil)
                    (estimate nil))
                ;; Extract project field values if present
                (when-let ((field-values (cdr (assoc 'nodes (cdr (assoc 'fieldValues item-node))))))
                  (dolist (field-value field-values)
                    (when-let ((field (cdr (assoc 'field field-value)))
                               (field-name (forge-extras--get-field-property-value field 'name)))
                      (cond
                       ((string= field-name "Status")
                        (setq status (cdr (assoc 'singleSelectValue field-value))))
                       ((string= field-name "Estimate")
                        (setq estimate (cdr (assoc 'numberValue field-value))))))))
                (when (and number title url)
                  (let ((item-plist `(:type ,(if (string= type-name "Issue") 'issue 'pullreq)
					    :repo ,repo-name
					    :number ,number
					    :title ,title
					    :url ,url
					    :state ,item-state)))
                    (when status
                      (setq item-plist (plist-put item-plist :status status)))
                    (when estimate
                      (setq item-plist (plist-put item-plist :estimate estimate)))
                    (push item-plist items-and-prs)))))))))
    (cons (nreverse items-and-prs) page-info)))

;;;###autoload
(defun forge-extras-list-project-issues-by-repo-ordered (repo-name-with-owner)
  "List issues and pull requests from REPO-NAME-WITH-OWNER in the GitHub project.
The items are listed in the order they appear on the project board.
REPO-NAME-WITH-OWNER should be in \"owner/repo\" format.  Results are displayed
in a new buffer \"*Project Issues for REPO-NAME-WITH-OWNER*\".  Returns the list
of issue/PR plists."
  (interactive
   (list (read-string "Repository (owner/repo): ")))
  (unless (and (boundp 'forge-extras-project-node-id)
               (stringp forge-extras-project-node-id)
               (not (string-empty-p forge-extras-project-node-id)))
    (user-error "`forge-extras-project-node-id' is not configured.  Please set it first"))
  (unless (executable-find "gh")
    (user-error "The 'gh' command-line tool is not installed or not in PATH"))
  (unless (string-match-p ".+/.+" repo-name-with-owner)
    (user-error "Invalid repository format.  Expected \"owner/repo\""))

  (message "Fetching project items for %s from project %s..."
           repo-name-with-owner forge-extras-project-node-id)

  (let* ((variables `(("projectNodeId" . ,forge-extras-project-node-id)))
         (raw-response (forge-extras--execute-gh-graphql-query
                        forge-extras-gh-project-items-by-repo-query
                        variables)) ; variables will not include cursor for this func
         (parsed-result (if raw-response
                            ;; Pass t to include closed items, maintaining previous behavior for this command.
                            (forge-extras--parse-project-items raw-response repo-name-with-owner t)
                          nil))
         (items (car parsed-result))) ; Get items from (items . pageInfo)
    (if items
        (let* ((buffer-name (format "*Project Issues for %s*" repo-name-with-owner))
               (buffer (get-buffer-create buffer-name))
               (max-title-len 0)
               (max-repo-len (length repo-name-with-owner))
               (max-num-len 0))

          ;; Determine max lengths for formatting
          (dolist (item items)
            (setq max-title-len (max max-title-len (length (plist-get item :title))))
            (setq max-num-len (max max-num-len (length (number-to-string (plist-get item :number))))))
          (setq max-title-len (min max-title-len 80)) ; Cap title length for display
          (setq max-repo-len (max max-repo-len (length "Repo")))
          (setq max-num-len (max max-num-len (length "Number")))


          (with-current-buffer buffer
            (erase-buffer)
            (insert (format "Project items for %s (Project Node ID: %s)\n"
                            repo-name-with-owner forge-extras-project-node-id))
            (insert (format "Order reflects the project board.\n\n"))
            (insert (format (format "%%-%ds | %%-%ds | %%s\n" max-repo-len max-num-len)
                            "Repo" "Number" "Title"))
            (insert (format "%s-|-%s-|-%s\n"
                            (make-string max-repo-len ?-)
                            (make-string max-num-len ?-)
                            (make-string max-title-len ?-)))
            (dolist (item items)
              (insert (format (format "%%-%ds | %%-%ds | %%s\n" max-repo-len max-num-len)
                              (plist-get item :repo)
                              (plist-get item :number)
                              (truncate-string-to-width (plist-get item :title) max-title-len nil nil "…")))))
          (display-buffer buffer)
          (message "Project items for %s displayed in %s buffer." repo-name-with-owner buffer-name))
      (message "No items found for %s in project %s, or an error occurred."
               repo-name-with-owner forge-extras-project-node-id))
    items))

(defvar forge-extras--cached-project-items nil
  "Cache for items returned by `forge-extras-list-project-items-ordered`.
This variable stores the list of project items (issues and pull requests) the
last time `forge-extras-list-project-items-ordered` was successfully executed.
It can be inspected or cleared manually if needed.")

;;;###autoload
(defun forge-extras-list-project-items-ordered (&optional include-closed-p display-buffer-p use-cache-p)
  "List all issues and pull requests from the configured GitHub project.
Items are fetched page by page and listed in the order they appear on the
project board.

If USE-CACHE-P is non-nil and `forge-extras--cached-project-items` is non-nil,
the cached list is used.  Otherwise, items are fetched from the
GitHub API.  Note:
If cached data is used, the `include-closed-p` argument from the current call
does not re-filter the cached items; it only applies if new data is fetched.

If INCLUDE-CLOSED-P is non-nil (e.g., when called with any prefix argument and
not using a populated cache for fetching), closed and merged items are included
in the fetch.  Otherwise, they are excluded.

If DISPLAY-BUFFER-P is non-nil (e.g., when called without a prefix argument),
results are displayed in a new buffer \"*All Project Items (Ordered by
Board)*\". Otherwise, the buffer is not displayed.

Default behavior (no prefix argument): Exclude closed items, display buffer.
With a prefix argument (e.g., \\<mapvar> & \\[command]): Include closed items,
do NOT display buffer.

The returned list (whether fetched or from cache) is always (re)cached in
`forge-extras--cached-project-items`. Returns the list of issue/PR plists."
  (interactive
   (list (prefix-numeric-value current-prefix-arg) ; include-closed-p: non-nil if any prefix
         (not current-prefix-arg)                ; display-buffer-p: t if no prefix, nil if any prefix
         nil))                                   ; use-cache-p: nil for interactive calls, meaning fetch fresh

  (let ((items-to-process nil))
    (if (and use-cache-p forge-extras--cached-project-items)
        (progn
          (forge-extras-message-debug "Using cached list of %d project items." (length forge-extras--cached-project-items))
          (setq items-to-process forge-extras--cached-project-items))
      (progn ; Fetch from GitHub (or if use-cache-p was true but cache was empty)
        (when (and use-cache-p (not forge-extras--cached-project-items))
          (forge-extras-message-debug "Cache is empty, fetching fresh data."))
        (unless (and (boundp 'forge-extras-project-node-id)
                     (stringp forge-extras-project-node-id)
                     (not (string-empty-p forge-extras-project-node-id)))
          (user-error "`forge-extras-project-node-id' is not configured.  Please set it first"))
        (unless (executable-find "gh")
          (user-error "The 'gh' command-line tool is not installed or not in PATH"))
        (forge-extras-message-debug "Fetching all project items from project %s (Include closed: %s)..."
                 forge-extras-project-node-id (if include-closed-p "yes" "no"))
        (let ((fetched-items-accumulator nil)
              (current-cursor nil)
              (has-next-page t)
              (page-counter 1)) ; Initialize page counter
          (while has-next-page
            (forge-extras-message-debug "Fetching project items page %d..." page-counter) ; Use page counter
            (let* ((variables `(("projectNodeId" . ,forge-extras-project-node-id)
                                ,@(when current-cursor `(("cursor" . ,current-cursor)))))
                   (raw-response (forge-extras--execute-gh-graphql-query
                                  forge-extras-gh-project-items-by-repo-query
                                  variables))
                   (parsed-result (if raw-response
                                      (forge-extras--parse-project-items raw-response nil include-closed-p)
                                    nil))
                   (current-page-items (car parsed-result))
                   (page-info (cdr parsed-result)))
	      (when (and raw-response parsed-result current-page-items)
		(setq fetched-items-accumulator (nconc fetched-items-accumulator current-page-items)))
              (let ((new-cursor (and page-info (cdr (assoc 'endCursor page-info)))))
                (if (and page-info (cdr (assoc 'hasNextPage page-info)) new-cursor)
                    (progn
                      (setq current-cursor new-cursor)
                      (setq page-counter (1+ page-counter)))
                  ;; else, stop pagination
                  (setq has-next-page nil)
                  (cond
                   ((not page-info) ; Case 1: pageInfo itself is nil
                    (forge-extras-message-debug "Warning: pageInfo not found in GraphQL response. Assuming no more pages."))
                   ((not (cdr (assoc 'hasNextPage page-info))) ; Case 2: pageInfo exists, but hasNextPage is false
                    (forge-extras-message-debug "Reached end of project items (hasNextPage is false)."))
                   ;; Case 3: pageInfo exists, hasNextPage is true, but new-cursor is nil
                   ((not new-cursor)
                    (forge-extras-message-debug "Reached end of project items (hasNextPage was true, but no further cursor was provided)."))
                   )))))
          (setq items-to-process fetched-items-accumulator))))
    (setq forge-extras--cached-project-items items-to-process)
    (if items-to-process
	(progn
          (if display-buffer-p
              (let* ((buffer-name "*All Project Items (Ordered by Board)*")
                     (buffer (get-buffer-create buffer-name))
                     (max-repo-len 0)
                     (max-title-len 0)
                     (max-num-len 0))

		;; Determine max lengths for formatting
		(dolist (item items-to-process)
                  (setq max-repo-len (max max-repo-len (length (plist-get item :repo))))
                  (setq max-title-len (max max-title-len (length (plist-get item :title))))
                  (setq max-num-len (max max-num-len (length (number-to-string (plist-get item :number))))))
		(setq max-repo-len (max max-repo-len (length "Repo"))) ; Ensure header fits
		(setq max-title-len (min max-title-len 80)) ; Cap title length for display
		(setq max-num-len (max max-num-len (length "Number")))

		(with-current-buffer buffer
                  (erase-buffer)
                  (insert (format "All project items (Project Node ID: %s)\n" forge-extras-project-node-id))
                  (insert (format "Order reflects the project board.\n\n"))
                  (insert (format (format "%%-%ds | %%-%ds | %%s\n" max-repo-len max-num-len)
                                  "Repo" "Number" "Title"))
                  (insert (format "%s-|-%s-|-%s\n"
                                  (make-string max-repo-len ?-)
                                  (make-string max-num-len ?-)
                                  (make-string max-title-len ?-)))
                  (dolist (item items-to-process)
                    (insert (format (format "%%-%ds | %%-%ds | %%s\n" max-repo-len max-num-len)
                                    (plist-get item :repo)
                                    (plist-get item :number)
                                    (truncate-string-to-width (plist-get item :title) max-title-len nil nil "…")))))
		(display-buffer buffer)
		(message "All project items displayed in %s buffer. Total: %d" buffer-name (length items-to-process)))
            (forge-extras-message-debug "Processed %d project items. Buffer not displayed." (length items-to-process)))
          items-to-process) ; Return the items
      (progn
	(if (and use-cache-p forge-extras--cached-project-items) ; This case should ideally not be hit if items-to-process is nil
            (forge-extras-message-debug "Cached items list was empty.")
          (forge-extras-message-debug "No items found in project %s, or an error occurred." forge-extras-project-node-id))
	nil))))

;;;;; Discover IDs

(defconst forge-extras-gh-project-status-options-query
  "query($statusFieldNodeId:ID!) {
    node(id: $statusFieldNodeId) {
      ... on ProjectV2SingleSelectField {
        name # Field name, e.g., \"Status\"
        options {
          id   # Option ID
          name # Option Name, e.g., \"Todo\", \"In Progress\", \"Done\"
        }
      }
    }
  }"
  "GraphQL query to fetch all options for a given single-select field.
The field is fetched by its Node ID using `node(id: $statusFieldNodeId)`.")

(defun forge-extras-discover-project-status-options ()
  "Fetch and display status options and Node IDs for a project/status field.
The project is determined by `forge-extras-project-node-id`.
The status field is determined by `forge-extras-status-field-node-id`.
Results are shown in the \"*GitHub Project Status Options*\" buffer,
formatted for `forge-extras-status-option-ids-alist'."
  (interactive)
  (unless (and (boundp 'forge-extras-project-node-id)
               (stringp forge-extras-project-node-id)
               (not (string-empty-p forge-extras-project-node-id)))
    (user-error "`forge-extras-project-node-id' is not configured.  Please set it first"))
  (unless (and (boundp 'forge-extras-status-field-node-id)
               (stringp forge-extras-status-field-node-id)
               (not (string-empty-p forge-extras-status-field-node-id)))
    (user-error "`forge-extras-status-field-node-id' is not configured.  Please set it first.  You can use `forge-extras-get-project-field-ids` to find it"))
  (message "Fetching status options for Project Node ID: %s, Status Field ID: %s..."
           forge-extras-project-node-id forge-extras-status-field-node-id)
  (let* ((variables `(("statusFieldNodeId" . ,forge-extras-status-field-node-id)))
         (raw-response (forge-extras--execute-gh-graphql-query
                        forge-extras-gh-project-status-options-query
                        variables)))
    (if raw-response
        (let ((parsed-options (forge-extras--parse-project-status-options raw-response)))
          (if parsed-options
              (let ((buffer (get-buffer-create "*GitHub Project Status Options*"))
                    (max-name-len 0))
                (dolist (option parsed-options)
                  (setq max-name-len (max max-name-len (length (car option)))))
                (setq max-name-len (max max-name-len (length "Status Name")))
                (with-current-buffer buffer
                  (erase-buffer)
                  (insert (format "Status Options for Project Node ID: %s\n" forge-extras-project-node-id))
                  (insert (format "Status Field Node ID (e.g., for \"Status\"): %s\n\n" forge-extras-status-field-node-id))
                  (insert "This output can be used to populate `forge-extras-status-option-ids-alist':\n\n")
                  (insert "(\n")
                  (dolist (option parsed-options)
                    (insert (format " (\"%s\" . \"%s\")\n" (car option) (cdr option))))
                  (insert ")\n\n")
                  (insert ";; Raw data for reference:\n")
                  (insert (format (format "%%-%ds | Option ID\n" max-name-len) "Status Name"))
                  (insert (format "%s-|-%s\n"
                                  (make-string max-name-len ?-)
                                  (make-string 30 ?-)))
                  (dolist (option parsed-options)
                    (insert (format (format "%%-%ds | %%s\n" max-name-len) (car option) (cdr option)))))
                (display-buffer buffer)
                (message "Project status options displayed in *GitHub Project Status Options* buffer."))
            ;; else (parsed-options is nil after parsing)
            (user-error "Failed to parse project status options from GraphQL response.  Project Node ID: %s, Status Field ID: %s.  This often means the 'Status Field ID' (%s) does not refer to a 'Single-Select' field type or has no options.  Check *Messages* for parsing details"
                        forge-extras-project-node-id forge-extras-status-field-node-id forge-extras-status-field-node-id)))
      ;; else (raw-response is nil - query failed)
      (user-error "Failed to retrieve project status options (GraphQL query failed or `gh` command returned no data).  Project Node ID: %s, Status Field ID: %s.  Check *Messages* for `gh` command output or errors"
                  forge-extras-project-node-id forge-extras-status-field-node-id))))

;;;###autoload
(defun forge-extras-get-project-status-option-id (status-name)
  "Fetch and display the Node ID for STATUS-NAME in a project's status field.
The project is determined by `forge-extras-project-node-id`.
The status field is determined by `forge-extras-status-field-node-id`.
The found Option ID is displayed in the echo area."
  (interactive
   (list (read-string "Status name to find ID for (e.g., Waiting): ")))
  (unless (and (boundp 'forge-extras-project-node-id)
               (stringp forge-extras-project-node-id)
               (not (string-empty-p forge-extras-project-node-id)))
    (user-error "`forge-extras-project-node-id' is not configured.  Please set it first"))
  (unless (and (boundp 'forge-extras-status-field-node-id)
               (stringp forge-extras-status-field-node-id)
               (not (string-empty-p forge-extras-status-field-node-id)))
    (user-error "`forge-extras-status-field-node-id' is not configured.  Please set it first.  You can use `forge-extras-get-project-field-ids` to find it"))
  (when (string-empty-p status-name)
    (user-error "Status name cannot be empty"))

  (message "Fetching status options to find ID for '%s'..." status-name)
  (let* ((variables `(("statusFieldNodeId" . ,forge-extras-status-field-node-id)))
         (raw-response (forge-extras--execute-gh-graphql-query
                        forge-extras-gh-project-status-options-query
                        variables))
         (all-options (if raw-response
                          (forge-extras--parse-project-status-options raw-response)
                        nil))
         (found-option nil))
    (if all-options
        (progn
          (setq found-option (assoc-string status-name all-options t)) ; t for case-insensitive
          (if found-option
              (message "Option ID for '%s': %s" (car found-option) (cdr found-option))
            (user-error "Status option '%s' not found for field ID %s in project %s. Available options: %s"
                        status-name
                        forge-extras-status-field-node-id
                        forge-extras-project-node-id
                        (mapcar #'car all-options))))
      (user-error "Could not retrieve or parse status options for Project Node ID: %s, Status Field ID: %s. Check *Messages*"
                  forge-extras-project-node-id forge-extras-status-field-node-id))))

(defun forge-extras--parse-project-status-options (raw-json-response)
  "Parse RAW-JSON-RESPONSE from project status options query.
Returns a list of (\"Status Name\" . \"OptionID\") cons cells."
  (let* ((data (cdr (assoc 'data raw-json-response)))
         ;; 'field-node' here is the ProjectV2SingleSelectField itself,
         ;; fetched via node(id: $statusFieldNodeId)
         (field-node (cdr (assoc 'node data))))
    (if-let* ((options-list (and field-node (cdr (assoc 'options field-node)))))
        (mapcar (lambda (option-alist)
                  (cons (cdr (assoc 'name option-alist))
                        (cdr (assoc 'id option-alist))))
                options-list)
      (progn
        ;; If GraphQL returned an 'errors' object, log that specifically.
        ;; Otherwise, log the general parsed response that couldn't be processed.
        (if-let ((errors (assoc 'errors raw-json-response)))
            (forge-extras-message-debug "forge-extras--parse-project-status-options: GraphQL query returned errors: %S" (cdr errors))
          (forge-extras-message-debug "forge-extras--parse-project-status-options: Could not parse options. Parsed response: %S" raw-json-response))

        (cond
         ;; This 'data' check might be redundant if 'errors' key is present and handled above,
         ;; but it's useful for other unexpected response structures.
         ((not data)
          (forge-extras-message-debug "forge-extras--parse-project-status-options: 'data' key missing or invalid in GraphQL response."))
         ((not field-node)
          (forge-extras-message-debug "forge-extras--parse-project-status-options: 'node' key (representing the field itself) missing under 'data', or is null. The Status Field ID ('%s') might be incorrect or the object it refers to is not a field." forge-extras-status-field-node-id))
         ((not (assoc 'options field-node))
          (forge-extras-message-debug "forge-extras--parse-project-status-options: 'options' key missing for the specified field node. This usually means the field ID ('%s') does not refer to a 'Single-Select' type, or it's a Single-Select field with no defined options. Field node received: %S" forge-extras-status-field-node-id field-node))
         (t ; This case implies (assoc 'options field-node) is true, but (cdr (assoc 'options field-node)) is nil (e.g. "options": null)
          (forge-extras-message-debug "forge-extras--parse-project-status-options: 'options' key found, but its value is null or not a list. Field node received: %S" field-node)))
        nil))))

(provide 'forge-extras)
;;; forge-extras.el ends here
