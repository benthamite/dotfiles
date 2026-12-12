;;; slack-extras.el --- Extensions for slack -*- lexical-binding: t -*-

;; Copyright (C) 2026

;; Author: Pablo Stafforini
;; URL: https://github.com/benthamite/dotfiles/tree/master/emacs/extras/slack-extras.el
;; Version: 0.1
;; Package-Requires: ((slack "0.0.2") (simple-extras "0.2"))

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

;; Extensions for `slack'.

;;; Code:

(require 'cl-lib)
(require 'ol)
(require 'seq)
(require 'slack)
(require 'subr-x)
(require 'simple-extras)
(require 'url-parse)

;;;; Functions

;;;;; Link storage

(declare-function ol/slack-store-link "ol-emacs-slack")
(declare-function ol/slack-format-link "ol-emacs-slack")

(defun slack-extras--store-link ()
  "Store an org link to the Slack message at point.
Extends `ol/slack-store-link' with support for
`slack-activity-feed-buffer-mode'."
  (cond
   ((derived-mode-p 'slack-message-buffer-mode 'slack-thread-message-buffer-mode)
    (ol/slack-store-link))
   ((derived-mode-p 'slack-activity-feed-buffer-mode)
    (let* ((ts (get-text-property (point) 'ts))
           (room-id (get-text-property (point) 'room-id))
           (team (slack-buffer-team slack-current-buffer))
           (room (and room-id (slack-room-find room-id team))))
      (when (and ts room)
        (let* ((room-name (slack-room-name room team))
               (formatted-ts (get-text-property (point) 'lui-formatted-time-stamp))
               (link (ol/slack-format-link team room ts))
               (description (concat
                             "Slack message in #" room-name
                             (if formatted-ts (format " at %s" formatted-ts) ""))))
          (org-link-store-props
           :type "emacs-slack"
           :link (concat "emacs-slack:" link)
           :description description)))))))

(org-link-set-parameters "emacs-slack" :store #'slack-extras--store-link)

;;;;; Capture

;;;###autoload
(defun slack-extras-personal-capture ()
  "Capture Slack message at point to the personal inbox."
  (interactive)
  (org-capture nil "s"))

;;;###autoload
(defun slack-extras-work-capture ()
  "Capture Slack message at point to the work inbox."
  (interactive)
  (org-capture nil "S"))

;;;;; ActivityWatch context

(defvar activity-watch-data-functions)

(defun slack-extras-activity-watch-data ()
  "Return local workspace and channel metadata for a sampled Slack buffer.
Read the actual room object, not the buffer name or inherited directory.
Direct messages, group direct messages and mixed-room views do not provide
channel metadata.  No messages or network requests are involved."
  (when (and (bound-and-true-p slack-current-buffer)
             (object-of-class-p slack-current-buffer 'slack-buffer))
    (let* ((team (slack-buffer-team slack-current-buffer))
           (room (and team
                      (object-of-class-p slack-current-buffer 'slack-room-buffer)
                      (slack-buffer-room slack-current-buffer))))
      (when team
        (append `((app . "Slack")
                  (workspace . ,(slack-team-name team))
                  (workspace_id . ,(oref team id)))
                (when (and room (object-of-class-p room 'slack-group)
                           (not (slack-mpim-p room))
                           (not (oref room is-im)))
                  `((channel . ,(slack-room-name room team))
                    (channel_id . ,(oref room id)))))))))

(with-eval-after-load 'activity-watch-mode
  (add-hook 'activity-watch-data-functions #'slack-extras-activity-watch-data))

;;;;; Tab-bar notifications

(defvar tab-bar-extras-slack-notifications-enabled t
  "Whether the Slack element displays notifications in the Tab Bar.")

(defvar slack-has-unreads)
(defvar slack-unread-count)
(defvar slack-teams-by-token)
(defvar slack-tokens-by-id)
(defvar slack-current-buffer)
(defvar slack-current-team)
(defvar tab-bar-extras-global-mode-string)
(defvar slack-activity-last-refresh-time)
(defvar slack-activity-refresh-debounce)
(declare-function slack-activity-feed-refresh-unread-summary
                  "slack-activity-feed-buffer")
(declare-function doom-modeline-icon "doom-modeline-core")
(declare-function doom-modeline-vspc "doom-modeline-core")

(defun slack-extras-actionable-unreads-p ()
  "Return non-nil when Slack Activity has unseen notifications.
Also triggers a debounced Activity feed refresh so the value
stays current with the Slack UI."
  (slack-extras--maybe-refresh-activity)
  slack-has-unreads)

(defun slack-extras--maybe-refresh-activity ()
  "Refresh Activity feed state if stale.
Calls `slack-activity-feed-refresh-unread-summary' when more than
`slack-activity-refresh-debounce' seconds have elapsed since the
last refresh.  The Activity feed API works over HTTP and does not
require an active WebSocket."
  (when (and (bound-and-true-p slack-activity-refresh-debounce)
             (not (hash-table-empty-p slack-teams-by-token))
             (> (- (float-time) (or slack-activity-last-refresh-time 0))
                slack-activity-refresh-debounce))
    (setq slack-activity-last-refresh-time (float-time))
    (slack-activity-feed-refresh-unread-summary)))

(defconst tab-bar-extras-slack-element
  '(:eval (when (and tab-bar-extras-slack-notifications-enabled
                     (bound-and-true-p slack-teams-by-token)
                     (slack-extras-actionable-unreads-p))
            (let ((count (or (bound-and-true-p slack-unread-count) 0)))
              (concat
               " | "
               (doom-modeline-icon 'mdicon "nf-md-slack" "💬" "S"
                                   :face 'doom-modeline-notification)
               (doom-modeline-vspc)
               (propertize
                (if (> count 0)
                    (if (> count 99) "99+" (number-to-string count))
                  "•")
                'face '(:inherit
                        (doom-modeline-unread-number
                         doom-modeline-notification)))))))
  "Tab-bar element showing Slack unread/mention count.")

(declare-function tab-bar-extras-toggle-individual-notifications
                  "tab-bar-extras")
;;;###autoload
(defun tab-bar-extras-toggle-slack-notifications (&optional action)
  "Toggle Slack notifications in the Tab Bar.
If ACTION is `enable', enable notifications.  If ACTION is
`disable', disable them."
  (tab-bar-extras-toggle-individual-notifications
   'tab-bar-extras-slack-notifications-enabled action))

(defun slack-extras--also-toggle-slack (fn &optional action)
  "Around advice for `tab-bar-extras-toggle-notifications'.
Call FN with ACTION, then also toggle Slack notifications."
  (funcall fn action)
  (tab-bar-extras-toggle-slack-notifications action))

(declare-function tab-bar-extras-set-global-mode-string "tab-bar-extras")
(defun slack-extras--register-tab-bar-element ()
  "Append the Slack element to `tab-bar-extras-global-mode-string'.
The symbol is appended rather than its value so that `memq' can
find it across reloads (interned symbols are always `eq').  Also
syncs `global-mode-string', which is what the tab bar actually
displays, so the element is visible even when registration
happens after the initial mode-string sync."
  (unless (memq 'tab-bar-extras-slack-element
                tab-bar-extras-global-mode-string)
    (setq tab-bar-extras-global-mode-string
          (append tab-bar-extras-global-mode-string
                  '(tab-bar-extras-slack-element))))
  (when (fboundp 'tab-bar-extras-set-global-mode-string)
    (tab-bar-extras-set-global-mode-string)))

(with-eval-after-load 'tab-bar-extras
  (advice-add 'tab-bar-extras-toggle-notifications
              :around #'slack-extras--also-toggle-slack)
  (slack-extras--register-tab-bar-element))

;;;;; Credentials from the Slack desktop app

(defvar slack-extras-chrome-program
  (expand-file-name "~/repos/dotfiles/claude/bin/slack_chrome.py")
  "Program that refreshes Slack session credentials from the Slack desktop app.
Run as `slack_chrome.py ensure DOMAIN', it leaves a verified token and
cookie for DOMAIN in `slack-extras-chrome-cache-directory', reading them
from the Slack desktop app when the cached pair is stale.  It read them
from Chrome until 2026-12-11, hence the \"chrome\" in these names.")

(defvar slack-extras-chrome-cache-directory
  (expand-file-name "~/.cache/slack-chrome/")
  "Directory where `slack-extras-chrome-program' caches credentials.")

(defvar slack-extras-teams nil
  "Slack teams that `slack-extras-register-teams' registers.
Each element is a plist with `:domain' (the workspace host, such as
\"epochai.slack.com\"), `:fallback', a function of no arguments returning
a cons (TOKEN . COOKIE) read from 1Password, and the remaining
`slack-register-team' options, such as `:name'.")

(defun slack-extras-register-teams ()
  "Register every team in `slack-extras-teams' with current credentials.
A team's credentials come from the Slack desktop app through
`slack-extras-chrome-program' and, when that fails, from its `:fallback'
function.  A team registered
under a stale token is disconnected and removed first, so a refresh does
not leave a duplicate behind."
  (interactive)
  (dolist (team slack-extras-teams)
    (slack-extras--register-team team)))

(defun slack-extras--register-team (team)
  "Register TEAM, a `slack-extras-teams' plist, with current credentials.
Every team of the same name registered under another token is stale and is
unregistered first.  If a stale team was connected, connect the current one,
and if a stale team was `slack-current-team', make the current one current."
  (let* ((name (plist-get team :name))
         (credentials (or (slack-extras-chrome-credentials (plist-get team :domain))
                          (funcall (plist-get team :fallback))))
         (token (car credentials))
         (options (slack-extras--plist-without team '(:domain :fallback)))
         (stale (seq-remove (lambda (registered)
                              (equal (oref registered token) token))
                            (slack-extras--registered-teams name)))
         (reconnect (seq-some #'slack-team-connectedp stale))
         (was-current (memq slack-current-team stale)))
    (mapc #'slack-extras--unregister-team stale)
    (unless (slack-team-find-by-token token)
      (apply #'slack-register-team
             :token token :cookie (cdr credentials) options))
    (let ((current (slack-team-find-by-token token)))
      (when was-current
        (setq slack-current-team current))
      (when (and reconnect (not (slack-team-connectedp current)))
        (slack-start current)))))

(defun slack-extras-chrome-credentials (domain)
  "Return a cons (TOKEN . COOKIE) for Slack DOMAIN, or nil.
The pair comes from the Slack desktop app.  Run
`slack-extras-chrome-program' to verify or refresh the cached pair, then
read it from `slack-extras-chrome-cache-directory'."
  (when (and domain
             (zerop (call-process "python3" nil nil nil
                                  slack-extras-chrome-program "ensure" domain)))
    (let ((file (expand-file-name (concat domain ".json")
                                  slack-extras-chrome-cache-directory)))
      (when (file-readable-p file)
        (let ((data (json-parse-string
                     (with-temp-buffer
                       (insert-file-contents file)
                       (buffer-string))
                     :object-type 'alist)))
          (cons (alist-get 'token data) (alist-get 'cookie data)))))))

(defun slack-extras--registered-teams (name)
  "Return every registered Slack team called NAME."
  (seq-filter (lambda (team) (equal (oref team name) name))
              (hash-table-values slack-teams-by-token)))

(defun slack-extras--unregister-team (team)
  "Disconnect TEAM, kill its buffers and remove it from the team registries.
The buffers and `slack-current-team' hold TEAM itself, and the Activity feed
registers again the team it is handed, so a remaining reference would bring
TEAM back as a duplicate."
  (when (slack-team-connectedp team)
    (slack-team-disconnect team))
  (mapc #'kill-buffer (slack-extras--team-buffers team))
  (when (eq slack-current-team team)
    (setq slack-current-team nil))
  (let ((id (and (slot-boundp team 'id) (oref team id))))
    (when (and id (equal (gethash id slack-tokens-by-id) (oref team token)))
      (remhash id slack-tokens-by-id)))
  (remhash (oref team token) slack-teams-by-token))

(defun slack-extras--team-buffers (team)
  "Return the live Slack buffers whose team is TEAM."
  (seq-filter (lambda (buffer)
                (let ((slack-buffer (buffer-local-value 'slack-current-buffer
                                                        buffer)))
                  (and slack-buffer
                       (eq (slack-buffer-team slack-buffer) team))))
              (buffer-list)))

(defun slack-extras--plist-without (plist keys)
  "Return PLIST without the properties in KEYS."
  (let (result)
    (while plist
      (unless (memq (car plist) keys)
        (setq result (append result (list (car plist) (cadr plist)))))
      (setq plist (cddr plist)))
    result))

;;;;; Reachability before connecting

(defconst slack-extras-default-ws-url "wss://wss-primary.slack.com/"
  "Websocket URL `slack-ws-open' uses when it is given none.")

(defun slack-extras--open-when-reachable (open ws team &rest args)
  "Call OPEN with WS, TEAM and ARGS once the websocket host answers.
OPEN is `slack-ws-open', which this advises.  Opening a websocket resolves
its host on the main thread, which freezes Emacs while the resolver is slow;
`simple-extras-probe-url' checks the host from a subprocess first.  When the
host does not answer, schedule a reconnect with `slack-ws-reconnect', which
backs off.  Drop the call if, by the time the probe ends, TEAM was replaced,
reconnection was turned off, or another connection was opened.  A call made
while a probe for TEAM still runs is dropped too."
  (let ((host (url-host (url-generic-parse-url
                         (or (plist-get args :ws-url)
                             slack-extras-default-ws-url))))
        (team-id (slack-team-id team))
        (conn (oref ws conn)))
    (simple-extras-probe-url
     (format "https://%s/" host) (list 'slack-ws-open team-id)
     (lambda (reachable)
       (when (slack-extras--open-still-wanted-p ws team team-id conn)
         (if reachable
             (apply open ws team args)
           (slack-log (format "Websocket host %s did not answer" host)
                      team :level 'warn)
           (slack-ws-reconnect ws team)))))))

(defun slack-extras--open-still-wanted-p (ws team team-id conn)
  "Return non-nil if WS of TEAM should still be opened.
TEAM-ID is TEAM's id and CONN its connection when the open was requested."
  (and (eq (slack-team-find team-id) team)
       (eq (oref team ws) ws)
       (eq (oref ws conn) conn)
       (not (oref ws inhibit-reconnection))
       (not (oref ws connected))))

(advice-add 'slack-ws-open :around #'slack-extras--open-when-reachable)

;;;;; Keeping to-dos in step with Protean's tasks

(defvar slack-extras-slack-program "~/repos/dotfiles/claude/bin/slack.py"
  "The Slack client script that completes and restores a to-do.
Its commands `complete-todo' and `uncomplete-todo' do the writing.")

(defvar slack-extras-todo-retry-seconds 300
  "Seconds before a to-do write Protean still asks for is tried again.")

(defvar slack-extras-todo-timeout-seconds 120
  "Seconds after which an attempt to write a to-do is abandoned.")

(defvar slack-extras--todo-attempts (make-hash-table :test #'equal)
  "When each to-do write was last tried.
The keys are lists (ACTION WORKSPACE CHANNEL TS MARK), the values times
as `float-time' returns them.")

(defun slack-extras-protean-slack-todo (item action)
  "Complete or restore in Slack the to-do ITEM names, as ACTION says.
ITEM is the plist `protean-slack-todo-function' passes, with the strings
`:workspace', `:channel', `:ts' and `:mark' of a to-do whose task Protean
keeps.  ACTION is the symbol `complete', for a to-do whose task is
closed, or `restore', for one Protean completed whose task is open again.

Protean asks again at each pass until Slack's own list shows the write,
so nothing is queued here and a failed write is tried again.  A write
tried less than `slack-extras-todo-retry-seconds' ago is skipped, which
also covers one still running."
  (when-let* ((key (slack-extras--todo-key item action))
              ((slack-extras--todo-due-p key)))
    (puthash key (float-time) slack-extras--todo-attempts)
    (slack-extras--todo-start key)))

(defun slack-extras--todo-key (item action)
  "Return the list (ACTION WORKSPACE CHANNEL TS MARK) for ITEM, or nil.
ITEM is a plist naming a Slack to-do and ACTION the symbol `complete' or
`restore'.  Return nil when ACTION is neither or a value is missing."
  (let ((values (mapcar (lambda (key) (plist-get item key))
                        '(:workspace :channel :ts :mark))))
    (when (and (memq action '(complete restore))
               (seq-every-p (lambda (value)
                              (and (stringp value) (not (string-empty-p value))))
                            values))
      (cons action values))))

(defun slack-extras--todo-due-p (key)
  "Return non-nil if the to-do write KEY names was not tried lately.
KEY is a list (ACTION WORKSPACE CHANNEL TS MARK)."
  (let ((tried (gethash key slack-extras--todo-attempts)))
    (or (null tried)
        (>= (- (float-time) tried) slack-extras-todo-retry-seconds))))

(defun slack-extras--todo-command (key)
  "Return the command that makes the to-do write KEY names.
KEY is a list (ACTION WORKSPACE CHANNEL TS MARK)."
  (pcase-let ((`(,action ,workspace ,channel ,ts ,mark) key))
    (append (list (expand-file-name slack-extras-slack-program) "-w" workspace)
            (if (eq action 'complete)
                (list "complete-todo" channel ts (concat "--mark=" mark))
              (list "uncomplete-todo" channel ts)))))

(defun slack-extras--todo-start (key)
  "Start the to-do write KEY names in Slack.
KEY is a list (ACTION WORKSPACE CHANNEL TS MARK)."
  (let ((process
         (make-process
          :name "slack-extras-todo"
          :buffer (generate-new-buffer " *slack-extras-todo*")
          :command (slack-extras--todo-command key)
          :connection-type 'pipe
          :sentinel (lambda (process _event)
                      (unless (process-live-p process)
                        (slack-extras--todo-finished key process))))))
    (run-with-timer slack-extras-todo-timeout-seconds nil
                    (lambda ()
                      (when (process-live-p process)
                        (delete-process process))))))

(defun slack-extras--todo-finished (key process)
  "Report how PROCESS, making the to-do write KEY names, ended.
KEY is a list (ACTION WORKSPACE CHANNEL TS MARK).  Exit status 0 means
the write is settled, which is logged quietly.  Anything else is said in
the echo area, and Protean's next request after
`slack-extras-todo-retry-seconds' tries again."
  (let ((output (with-current-buffer (process-buffer process)
                  (string-trim (buffer-string)))))
    (kill-buffer (process-buffer process))
    (if (and (eq (process-status process) 'exit)
             (zerop (process-exit-status process)))
        (let ((inhibit-message t))
          (message "Slack to-do %s, %s: %s" (nth 3 key) (car key) output))
      (message "Slack to-do %s: %s failed, will retry: %s"
               (nth 3 key) (car key) (car (last (split-string output "\n")))))))

(provide 'slack-extras)
;;; slack-extras.el ends here
