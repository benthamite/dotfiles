;;; gptel-extras.el --- Extensions for gptel -*- lexical-binding: t -*-

;; Copyright (C) 2026

;; Author: Pablo Stafforini
;; URL: https://github.com/benthamite/dotfiles/tree/master/emacs/extras/gptel-extras.el
;; Version: 0.2
;; Package-Requires: ((gptel "0.7.1") (paths "0.1") (simple-extras "0.2"))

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

;; Extensions for `gptel'.

;;; Code:

(require 'cl-lib)
(require 'gptel)
(require 'gptel-context)
(require 'org)
(require 'seq)
(require 'paths)
(require 'simple-extras)
(require 'subr-x)
(require 'url-util)

(defvar gptel-use-tools)

;;;; User options

(defgroup gptel-extras ()
  "Extensions for `gptel'."
  :group 'gptel)

;;;;; Automatic Claude model discovery

(defvar claude-opus-latest nil
  "Concrete model symbol for the newest discovered Claude Opus release.
Nil until discovery succeeds, and after a failed refresh.")

(defvar claude-sonnet-latest nil
  "Concrete model symbol for the newest discovered Claude Sonnet release.
Nil until discovery succeeds, and after a failed refresh.")

(defvar claude-haiku-latest nil
  "Concrete model symbol for the newest discovered Claude Haiku release.
Nil until discovery succeeds, and after a failed refresh.")

(defcustom gptel-extras-model-bindings nil
  "Settings whose default values should track discovered model variables.
Each entry is (SETTING . ALIAS), where ALIAS is `claude-opus-latest',
`claude-sonnet-latest' or `claude-haiku-latest'.  Buffer-local choices
are left alone.  These defaults become unavailable if discovery fails."
  :type '(alist :key-type symbol :value-type symbol)
  :group 'gptel-extras)

(defcustom gptel-extras-model-backend-bindings nil
  "Gptel backends whose model lists should track a discovered model.
Each entry is (BACKEND-NAME . ALIAS), where ALIAS is a discovered Claude
model variable.  The backend must already exist.  Its model list is
replaced with the alias's current value on each refresh."
  :type '(alist :key-type string :value-type symbol)
  :group 'gptel-extras)

(defvar gptel-extras-model-discovery-status nil
  "Discovery state: nil, `refreshing', `ready', or an error string.")

(defvar gptel-extras-model-discovery-time nil
  "Time of the last successful model discovery.")

(defvar gptel-extras--model-timer nil)
(defvar gptel-extras--model-process nil)

(defconst gptel-extras--model-retry-delays '(300 900 3600)
  "Seconds to wait before each retry after a failed model discovery.
The last delay repeats until a refresh succeeds.  Without retries, a
transient failure at startup, such as an API key that 1Password could
not deliver in time, would block managed Claude models until the next
daily refresh.")

(defvar gptel-extras--model-retry-timer nil
  "Timer for the next retry after a failed model discovery, or nil.")

(defvar gptel-extras--model-retry-count 0
  "Number of retries scheduled since the last successful discovery.")

(defvar gptel-extras--model-last-failure nil
  "Message of the last failed discovery since the last success, or nil.")
(defvar gptel-extras-model-discovery-mode nil)

(defconst gptel-extras--model-aliases
  '(("opus" . claude-opus-latest)
    ("sonnet" . claude-sonnet-latest)
    ("haiku" . claude-haiku-latest)))

;;;###autoload
(define-minor-mode gptel-extras-model-discovery-mode
  "Discover Claude models asynchronously on enable and every 24 hours.
Uses the existing Claude backend's API key.  No inference requests are
made.  Failures are reported and managed defaults are blocked rather
than silently using an old or unrelated model."
  :global t
  :group 'gptel-extras
  (when (timerp gptel-extras--model-timer)
    (cancel-timer gptel-extras--model-timer))
  (setq gptel-extras--model-timer nil)
  (gptel-extras--cancel-model-retry)
  (if gptel-extras-model-discovery-mode
      (progn
        (gptel-extras--apply-model-bindings)
        (advice-add 'gptel--sanitize-model :before
                    #'gptel-extras--require-discovered-model)
        (setq gptel-extras--model-timer
              (run-at-time 0 86400 #'gptel-extras-refresh-models)))
    (when (process-live-p gptel-extras--model-process)
      (set-process-sentinel gptel-extras--model-process #'ignore)
      (let ((buffer (process-buffer gptel-extras--model-process)))
        (delete-process gptel-extras--model-process)
        (when (buffer-live-p buffer) (kill-buffer buffer))))
    (setq gptel-extras--model-process nil)))

(defun gptel-extras--require-discovered-model (&rest args)
  "Reject an unresolved managed Claude model before sanitizing ARGS."
  (let ((backend (or (plist-get args :backend) gptel-backend))
        (model (if (plist-member args :model)
                   (plist-get args :model)
                 gptel-model)))
    (when (or (eq model 'gptel-extras-model-unavailable)
              (and backend
                   (memq 'gptel-extras-model-unavailable
                         (gptel-backend-models backend)))
              (and gptel-extras-model-discovery-mode (null model) backend
                   (equal (gptel-backend-name backend) "Claude")))
      (user-error "Claude model discovery is not ready: %s"
                  gptel-extras-model-discovery-status))))

;;;###autoload
(defun gptel-extras-refresh-models ()
  "Refresh the three latest Claude model variables and managed settings.
Fetch every Models API page before publishing any result.  Select by
numeric release version, then snapshot date, creation time, and ID.
Preview and unrecognized ID formats are excluded."
  (interactive)
  (unless (process-live-p gptel-extras--model-process)
    (setq gptel-extras-model-discovery-status 'refreshing)
    (condition-case err
        (let* ((backend (gptel-get-backend "Claude"))
               (source (gptel-backend-key backend))
               ;; Call a key function here, so that a nil result is reported
               ;; as a missing key rather than as gptel's `stringp' error.
               (value (if (functionp source) (funcall source) source))
               (key (and value (gptel--get-api-key value))))
          (unless (and (stringp key) (not (string-empty-p key))
                       (not (string-match-p "[\r\n]" key)))
            (error "Claude API key is unavailable or invalid"))
          (gptel-extras--fetch-model-page backend key nil nil nil))
      (error (gptel-extras--model-discovery-failed
              (error-message-string err))))))

(defun gptel-extras--fetch-model-page (backend key cursor models cursors)
  "Fetch a Models page for BACKEND with KEY after CURSOR.
MODELS accumulates earlier pages; CURSORS detects pagination loops.
The API key travels on standard input, never in process arguments."
  (let* ((buffer (generate-new-buffer " *Claude model discovery*"))
         (url (concat "https://api.anthropic.com/v1/models?limit=100"
                      (when cursor
                        (concat "&after_id=" (url-hexify-string cursor))))))
    (condition-case err
        (progn
          (setq gptel-extras--model-process
                (make-process
                 :name "claude-model-discovery" :buffer buffer :noquery t
                 :connection-type 'pipe
                 :command (list "curl" "--disable" "--silent" "--show-error"
                                "--fail" "--max-time" "30" "--header" "@-" url)
                 :sentinel
                 (lambda (process _event)
                   (when (memq (process-status process) '(exit signal))
                     (setq gptel-extras--model-process nil)
                     (unwind-protect
                         (condition-case error-data
                             (with-current-buffer buffer
                               (unless (zerop (process-exit-status process))
                                 (error "Models API request failed (curl %s)"
                                        (process-exit-status process)))
                               (gptel-extras--receive-model-page
                                backend key
                                (json-parse-string
                                 (buffer-string) :object-type 'plist
                                 :array-type 'list :null-object nil
                                 :false-object nil)
                                models cursors))
                           (error
                            (gptel-extras--model-discovery-failed
                             (error-message-string error-data))))
                       (kill-buffer buffer))))))
          (process-send-string
           gptel-extras--model-process
           (concat "x-api-key: " key "\nanthropic-version: 2023-06-01\n"))
          (process-send-eof gptel-extras--model-process))
      (error
       (when (buffer-live-p buffer) (kill-buffer buffer))
       (signal (car err) (cdr err))))))

(defun gptel-extras--receive-model-page (backend key page models cursors)
  "Process PAGE from BACKEND with KEY, earlier MODELS and CURSORS."
  (unless (and (plist-member page :data) (listp (plist-get page :data))
               (plist-member page :has_more))
    (error "Malformed Models API response"))
  (setq models (append models (plist-get page :data)))
  (if (plist-get page :has_more)
      (let ((cursor (plist-get page :last_id)))
        (unless (and (stringp cursor) (not (string-empty-p cursor))
                     (not (member cursor cursors)))
          (error "Invalid or repeated Models API pagination cursor"))
        (gptel-extras--fetch-model-page
         backend key cursor models (cons cursor cursors)))
    (gptel-extras--publish-models backend models)))

(defun gptel-extras--publish-models (backend models)
  "Register and publish the newest family releases from MODELS in BACKEND."
  (let ((selected
         (mapcar (lambda (entry)
                   (cons (cdr entry)
                         (gptel-extras--latest-model (car entry) models)))
                 gptel-extras--model-aliases)))
    (dolist (binding (append gptel-extras-model-bindings
                             gptel-extras-model-backend-bindings))
      (unless (assq (cdr binding) selected)
        (error "Unknown model alias: %s" (cdr binding))))
    (dolist (binding gptel-extras-model-backend-bindings)
      (gptel-get-backend (car binding)))
    (dolist (entry selected)
      (let* ((info (cdr entry))
             (model (intern (plist-get info :id))))
        (gptel-extras--register-model backend model info)
        (set (car entry) model)))
    (gptel-extras--apply-model-bindings)
    (gptel-extras--cancel-model-retry)
    (setq gptel-extras-model-discovery-status 'ready
          gptel-extras-model-discovery-time (current-time))
    (message "Claude models: Opus %s; Sonnet %s; Haiku %s"
             claude-opus-latest claude-sonnet-latest claude-haiku-latest)))

(defun gptel-extras--latest-model (family models)
  "Return the newest recognized release in FAMILY from MODELS."
  (let (best best-rank)
    (dolist (model models)
      (when-let* ((rank (gptel-extras--model-rank family model)))
        (when (or (null best-rank) (string< best-rank rank))
          (setq best model best-rank rank))))
    (or best (error "No stable Claude %s model was discovered" family))))

(defun gptel-extras--model-rank (family model)
  "Return a sortable release key for MODEL in FAMILY, or nil."
  (let ((id (plist-get model :id)))
    (when (and (stringp id)
               (string-match
                (concat "\\`claude-" (regexp-quote family)
                        "-\\([0-9]\\{1,3\\}\\)"
                        "\\(?:-\\([0-9]\\{1,3\\}\\)\\)?"
                        "\\(?:-\\([0-9]\\{8\\}\\)\\)?\\'") id))
      (format "%03d.%03d.%s.%s.%s"
              (string-to-number (match-string 1 id))
              (string-to-number (or (match-string 2 id) "0"))
              (or (match-string 3 id) "00000000")
              (or (plist-get model :created_at) "") id))))

(defun gptel-extras--register-model (backend model info)
  "Register MODEL with BACKEND using Models API INFO.
Preserve existing gptel metadata, including pricing.  Do not invent prices
or inherit another release's request parameters."
  (unless (get model :description)
    (put model :description (plist-get info :display_name)))
  (when-let* ((tokens (plist-get info :max_input_tokens))
              ((numberp tokens)) ((> tokens 0)))
    (put model :context-window (/ tokens 1000.0)))
  (when-let* ((capabilities (plist-get info :capabilities)))
    (let ((mimes
           (append
            (when (plist-get (plist-get capabilities :image_input) :supported)
              '("image/jpeg" "image/png" "image/gif" "image/webp"))
            (when (plist-get (plist-get capabilities :pdf_input) :supported)
              '("application/pdf")))))
      (put model :mime-types mimes)
      (put model :capabilities
           (append (when mimes '(media)) '(tool-use cache)))))
  (cl-pushnew model (gptel-backend-models backend)))

(defun gptel-extras--apply-model-bindings (&optional unavailable)
  "Update configured defaults and backend lists from their model aliases.
Preserve buffer-local choices.  If UNAVAILABLE is non-nil, invalidate
managed settings without resolving aliases or requiring missing backends."
  (dolist (binding gptel-extras-model-bindings)
    (set-default (car binding)
                 (if unavailable 'gptel-extras-model-unavailable
                   (or (symbol-value (cdr binding))
                       'gptel-extras-model-unavailable))))
  (dolist (binding gptel-extras-model-backend-bindings)
    (when-let* ((backend (if unavailable
                            (alist-get (car binding) gptel--known-backends
                                       nil nil #'equal)
                          (gptel-get-backend (car binding)))))
      (setf (gptel-backend-models backend)
            (list (if unavailable 'gptel-extras-model-unavailable
                    (or (symbol-value (cdr binding))
                        'gptel-extras-model-unavailable)))))))

(defun gptel-extras--model-discovery-failed (message)
  "Invalidate managed defaults, report failure MESSAGE and schedule a retry.
A retry that fails with the same MESSAGE is not reported again."
  (let ((repeated (equal message gptel-extras--model-last-failure)))
    (setq gptel-extras-model-discovery-status message
          gptel-extras--model-last-failure message)
    (dolist (entry gptel-extras--model-aliases)
      (set (cdr entry) nil))
    (gptel-extras--apply-model-bindings t)
    (when gptel-extras-model-discovery-mode
      (gptel-extras--schedule-model-retry))
    (unless repeated
      (display-warning
       'gptel-extras
       (concat "Claude model discovery failed: " message
               (when gptel-extras--model-retry-timer
                 (format "; retrying in %d minutes"
                         (/ (gptel-extras--model-retry-delay) 60))))))))

(defun gptel-extras--model-retry-delay ()
  "Return the delay in seconds before the scheduled retry."
  (nth (min (1- gptel-extras--model-retry-count)
            (1- (length gptel-extras--model-retry-delays)))
       gptel-extras--model-retry-delays))

(defun gptel-extras--schedule-model-retry ()
  "Schedule the next model discovery after a failure."
  (when (timerp gptel-extras--model-retry-timer)
    (cancel-timer gptel-extras--model-retry-timer))
  (setq gptel-extras--model-retry-count (1+ gptel-extras--model-retry-count)
        gptel-extras--model-retry-timer
        (run-at-time (gptel-extras--model-retry-delay) nil
                     #'gptel-extras--retry-models)))

(defun gptel-extras--retry-models ()
  "Run a scheduled retry of model discovery."
  (setq gptel-extras--model-retry-timer nil)
  (gptel-extras-refresh-models))

(defun gptel-extras--cancel-model-retry ()
  "Cancel any scheduled discovery retry and reset the backoff."
  (when (timerp gptel-extras--model-retry-timer)
    (cancel-timer gptel-extras--model-retry-timer))
  (setq gptel-extras--model-retry-timer nil
        gptel-extras--model-retry-count 0
        gptel-extras--model-last-failure nil))

(declare-function make-llm-claude "llm-claude" (&rest args))

;;;###autoload
(defun gptel-extras-make-claude-provider (alias)
  "Make an llm Claude provider using the current value of ALIAS.
ALIAS must name one of the discovered Claude model variables.  Call
this when starting a request rather than storing the provider, so later
refreshes take effect.  Reuse the Claude gptel backend's API key."
  (unless (memq alias (mapcar #'cdr gptel-extras--model-aliases))
    (user-error "Unknown Claude model alias: %s" alias))
  (let ((model (symbol-value alias)))
    (unless model
      (user-error "Claude model discovery is not ready: %s"
                  gptel-extras-model-discovery-status))
    (require 'llm-claude)
    (make-llm-claude
     :key (gptel--get-api-key (gptel-backend-key (gptel-get-backend "Claude")))
     :chat-model (symbol-name model))))

;;;;; Aider

(defcustom gptel-extras-add-repo-map-to-context nil
  "Whether to add the repository map to the context when sending a request."
  :type 'boolean
  :group 'gptel-extras)

(defcustom gptel-extras-add-conventions-to-context nil
  "Whether to add the conventions file to the context when sending a request."
  :type 'boolean
  :group 'gptel-extras)

(defcustom gptel-extras-repo-map-cache-ttl 3600
  "Time-to-live for repository map cache entries, in seconds.
After this time, the cache entry is considered stale and will be regenerated."
  :type 'integer
  :group 'gptel-extras)

(defcustom gptel-extras-repo-map-invalidate-on-git-changes t
  "Whether to invalidate the repository map cache when git changes are detected.
If non-nil, the cache entry is considered stale when the git HEAD reference
changes."
  :type 'boolean
  :group 'gptel-extras)

;;;;; mu4e

(defcustom gptel-extras-email-to-calendar-system-prompt
  "Extract events from the email below and return a JSON object with two keys:
- \"summary\": a brief description for user confirmation, e.g. \"4 flight-related events\", \"1 hotel reservation\", \"2 concert tickets\"
- \"events\": an array of objects, each with:
  - \"title\": concise event title (e.g. \"Flight EZE→JFK (DL 114, H42AOO)\")
  - \"start\": ISO 8601 datetime WITHOUT offset (e.g. \"2026-03-14T22:25:00\")
  - \"end\": ISO 8601 datetime WITHOUT offset (e.g. \"2026-03-15T08:25:00\")
  - \"startTimeZone\": IANA timezone for start (e.g. \"America/Argentina/Buenos_Aires\")
  - \"endTimeZone\": IANA timezone for end (e.g. \"America/New_York\")

Use the LOCAL timezone of each location (e.g. for flights, departure city timezone
for start, arrival city timezone for end).
Include flight numbers and booking references in titles when available.
Use arrow notation (→) for routes.
Return ONLY valid JSON, no markdown fences or other text."
  "System prompt for extracting calendar events from emails."
  :type 'string
  :group 'gptel-extras)

(defcustom gptel-extras-mu4e-draft-reply-prompt
  (format "Attached is an email thread. Please draft an appropriate message on my behalf (my name is %s) based on it. If you see a partial draft in the attached buffer, it means I already started it myself, so I want you to finish it. This draft may or may not contain additional instructions for you to follow. Include only the body of the draft reply, skipping the subject and headers. Do not include my name at the end, since a signature is always automatically appended." user-full-name)
  "Prompt to use for drafting a reply to the current message."
  :type 'string
  :group 'gptel-extras)

;;;;; Misc

(defcustom gptel-extras-gemini-mullvad-disconnect-after 1
  "The number of minutes to disconnect `mullvad' after starting the Gemini session."
  :type 'integer
  :group 'gptel-extras)

(defcustom gptel-extras-dir (file-name-concat paths-dir-notes "gptel/")
  "The directory where to save the `gptel' buffers.
In Dired, this directory is sorted chronologically rather than
alphabetically, since the typical use case is to look for a
recently modified `gptel' file.  This directory-local sorting is
set via the `.dir-locals.el' file in the directory."
  :type 'directory
  :group 'gptel-extras)

(defcustom gptel-extras-chatgpt-import-dir
  (file-name-concat paths-dir-notes "chatgpt/")
  "The directory where to save the imported ChatGPT conversations."
  :type 'directory
  :group 'gptel-extras)

(defcustom gptel-extras-alert-when-finished '()
  "List of models for which an alert is displayed when the response is inserted.
If t, always display an alert.  If nil, never display an alert."
  :type '(choice (const :tag "Always" t)
		 (const :tag "Never" nil)
		 (repeat :tag "Models" symbol))
  :group 'gptel-extras)

;;;;; Search

(defcustom gptel-extras-search-model '("Perplexity" . sonar)
  "The model to use for search queries."
  :type '(cons (string :tag "Backend") (symbol :tag "Model"))
  :group 'gptel-extras)

(defcustom gptel-extras-search-prefix "https://www.google.com/search?q="
  "The prefix to use for search queries."
  :type 'string
  :group 'gptel-extras)

;;;; Variables

(defconst gptel-extras-changelog-file
  (file-name-concat paths-dir-dotemacs "extras/etc/gptel-extras-changelog-template.org")
  "The file with the changelog template for `gptel-extras-summarize-commit-diffs'.")

;;;; Functions

;;;;; Summarize commit diffs

(autoload 'magit-commit-at-point "magit-git")
(autoload 'magit-git-insert "magit-git")
(defun gptel-extras-summarize-commit-diffs (beg end &optional include-stats)
  "Summarize the diffs of commits in the selected region using an LLM.
BEG and END mark the region of commits to summarize in `magit-log-mode'.  When
INCLUDE-STATS is non-nil (with prefix arg), include diffstats in the prompt."
  (interactive "r\nP")
  (unless (derived-mode-p 'magit-log-mode)
    (user-error "This function is meant to be called from the Magit log (`M-x magit RET ll')"))
  (save-excursion
    (let* ((commits (save-restriction
		      (narrow-to-region beg end)
		      (goto-char (point-min))
		      ;; Get list of selected commit hashes
		      (cl-loop while (not (eobp))
			       collect (magit-commit-at-point)
			       do (forward-line))))
	   ;; Get diffs of all commits
	   (commit-diffs
	    (with-temp-buffer
	      (magit-git-insert "show" "--patch"
				(and (not include-stats) "--unified=3")
				commits)
	      (buffer-string)))
	   ;; Create appropriate prompt
	   (prompt (format
		    "Here are several git commit diffs:\n\n%s\n\nPlease analyze these commits and
provide a concise summary of the main changes. Include any significant patterns \
you notice. Write the summary using org-mode syntax, NOT Markdown. When writing the summary, \
focus on making it useful for someone who is already familiar with the code and \
wants to learn about the changes made in these commits, so that they can quickly \
determine if they need to handle any breaking changes or if they want to start \
using any of the new functionality. Organize the summary into sections, one for \
each package or feature, following this model:\n\n%s"
		    commit-diffs
		    (let ((file gptel-extras-changelog-file))
		      (with-temp-buffer (insert-file-contents file) (buffer-string)))))
	   (gptel-stream t)
	   (gptel-use-tools nil))
      ;; Display summary in new buffer
      (with-current-buffer (get-buffer-create "*Commit Summary*")
	(let ((inhibit-read-only t))
	  (erase-buffer)
	  (read-only-mode -1)
	  (insert "Commit Summary:\n"
		  "==============\n\n"
		  (format "Selected commits: %s\n\n"
			  (mapconcat #'identity commits ", ")))
	  (gptel-request
	      prompt
	    :buffer (current-buffer)
	    :position (point)
	    :in-place t
	    :system
	    "You are a software developer's assistant focused on git commit analysis. \
Be concise but thorough when analyzing changes. Group related changes together if \
you notice patterns. If commit messages are included, use them to inform your analysis.")
	  (pop-to-buffer (current-buffer)))))))

;;;;; Activate Mullvad

(declare-function mullvad-connect-to-website "mullvad")
(defun gptel-extras-set-mullvad (orig-fun &rest args)
  "Enable `mullvad’ when connecting to Gemini, then call ORIG-FUN with ARGS.
Use to circumvent Gemini’s location restrictions."
  (when (eq gptel-model 'gemini-pro)
    (mullvad-connect-to-website "Gemini"
				gptel-extras-gemini-mullvad-disconnect-after
				'silently))
  (apply orig-fun args))

(advice-add 'gptel-curl-get-response :around #'gptel-extras-set-mullvad)

;;;;; Start curl from a directory that exists

(declare-function gptel-fsm-info "gptel-request")
(defun gptel-extras-start-in-existing-directory (orig-fun fsm)
  "Call ORIG-FUN with FSM in the request's buffer, from a directory that exists.
`gptel--realize-query' kills its prompt buffer before it starts the
request, so `gptel-curl-get-response' would otherwise start curl in
whichever buffer Emacs falls back to.  When that buffer's
`default-directory' names a directory since renamed or deleted,
`make-process' signals `file-missing' and no request is made."
  (let ((buffer (plist-get (gptel-fsm-info fsm) :buffer)))
    (with-current-buffer (if (buffer-live-p buffer) buffer (current-buffer))
      (let ((default-directory (gptel-extras--existing-directory default-directory)))
        (funcall orig-fun fsm)))))

(defun gptel-extras--existing-directory (directory)
  "Return DIRECTORY, or `temporary-file-directory' when DIRECTORY is missing.
A remote DIRECTORY is returned as it is, without contacting its host."
  (if (or (file-remote-p directory) (file-directory-p directory))
      directory
    temporary-file-directory))

(advice-add 'gptel-curl-get-response :around #'gptel-extras-start-in-existing-directory)

;;;;; Fast JSON logging

(defun gptel-extras--fast-log (_orig-fun data &optional type no-json)
  "Advise `gptel--log’ to avoid `replace-buffer-contents’.
`json-pretty-print’ uses `replace-region-contents’ internally, whose O(n²)
`compareseq’ diff algorithm freezes Emacs on large JSON payloads.  This advice
pretty-prints via parse-then-insert instead.  DATA is the payload string,
TYPE is the log entry type, and NO-JSON skips JSON formatting."
  (with-current-buffer (get-buffer-create gptel--log-buffer-name)
    (goto-char (point-max))
    (unless (bobp) (insert "\n"))
    (let ((json-encoding-pretty-print t)
	  (json-encoding-default-indentation "  "))
      ;; Header
      (insert (json-encode
	       `((gptel . ,(or type "none"))
		 (timestamp . ,(format-time-string "%Y-%m-%d %H:%M:%S"))))
	      "\n")
      ;; Data
      (if no-json
	  (insert data)
	(condition-case nil
	    (insert (json-encode
		     (json-parse-string data :object-type 'alist)))
	  (error (insert data)))))))

(advice-add 'gptel--log :around #'gptel-extras--fast-log)

;;;;; Save buffer

(declare-function simple-extras-slugify "simple-extras")
(autoload 'org-insert-heading "org")
(autoload 'org-next-visible-heading "org")
;;;###autoload
(defun gptel-extras-save-buffer (name _ _ interactivep)
  "Save the `gptel' buffer with NAME right after it is created.
The buffer is saved to a file in `gptel-extras-dir'.  INTERACTIVEP is t when
gptel is called interactively.

This function is meant to be an `:after' advice to `gptel'."
  (when interactivep
    ;; do not run if the buffer is visiting a file, because that means the user
    ;; selected an existing buffer
    (unless (buffer-file-name (get-buffer name))
      (switch-to-buffer name)
      (let* ((extension (pcase major-mode
			  ('org-mode "org")
			  ('markdown-mode "md")
			  (_ (user-error "Unsupported major mode"))))
	     (filename (file-name-concat gptel-extras-dir
					 (file-name-with-extension (simple-extras-slugify name) extension))))
	(when (derived-mode-p 'org-mode)
	  (goto-char (point-min))
	  (org-insert-heading nil nil 1)
	  (insert name)
	  (org-next-visible-heading 1)
	  (end-of-line))
	;; we temporarily remove the hook because `gptel--save-state' throws an
	;; error if called at this early stage
	(remove-hook 'before-save-hook #'gptel--save-state t)
	(write-file filename 'confirm)
	(add-hook 'before-save-hook #'gptel--save-state nil t)))))

;;;;; post-response

(autoload 'org-latex-preview "org")
(defun gptel-extras-generate-latex-previews (_ _)
  "Generate LaTeX previews in the current `gptel' buffer."
  (when (and (derived-mode-p 'org-mode)
	     (string= default-directory gptel-extras-dir))
    (org-latex-preview)))

(autoload 'org-fold-show-all "org-fold")
(declare-function files-extras-kill-this-buffer "files-extras")
;;;###autoload
(defun gptel-extras-kill-buffer-then-reopen-file (&optional _ _)
  "Kill the current buffer then reopen the file it was visiting.
This hack command is meant to be added to `gptel-post-response-functions', if
necessary, or called manually, whenever `gptel' starts refusing to process the
request (mysteriously, just killing the buffer and reopening the visited file is
often enough to fix this)."
  (interactive)
  (when-let* ((file (buffer-file-name)))
    (save-buffer)
    (save-buffer)
    (files-extras-kill-this-buffer)
    (find-file file)
    (when (derived-mode-p 'org-mode)
      (org-fold-show-all))))

;;;;; Alert

(declare-function alert "alert")
(defun gptel-extras-alert-when-finished (_ _)
  "Alert the user when `gptel' finishes inserting its response.
START and END are the positions of the inserted response.
To enable this feature, customize `gptel-extras-alert-when-finished'."
  (when (or (eq gptel-extras-alert-when-finished t)
            (memq gptel-model gptel-extras-alert-when-finished))
    (alert "Response inserted" :title "gptel")))

(add-hook 'gptel-post-response-functions #'gptel-extras-alert-when-finished)

;;;;; Continue in new buffer

(defmacro gptel-extras--with-top-level-heading (&rest body)
  "Execute BODY after moving point to the first top-level heading."
  `(org-with-wide-buffer
    (goto-char (point-min))
    (while (not (and
                 (org-at-heading-p)
                 (= (org-current-level) 1)))
      (org-next-visible-heading 1))
    ,@body))

(defun gptel-extras-continue-in-new-buffer ()
  "Continue the conversation in a new buffer with a link from the original.
Create a new buffer with the same heading as the current buffer, but with a
number appended to it.  Then insert a link to the new buffer at the end of the
current buffer."
  (interactive)
  (gptel-extras-ensure-gptel-mode)
  (let* ((original-buffer (current-buffer))
         (heading (gptel-extras--with-top-level-heading
		   (substring-no-properties (org-get-heading t t t t))))
         (new-buffer-name (gptel-extras--generate-next-heading heading)))
    (gptel new-buffer-name nil nil t)
    (let ((new-buffer-id (gptel-extras--with-top-level-heading
			  (org-id-get-create))))
      (with-current-buffer original-buffer
        (gptel-extras--insert-continuation-link new-buffer-id)))))

(defun gptel-extras--generate-next-heading (heading)
  "Generate the next heading based on HEADING, incrementing any number suffix."
  (if (string-match "\\(.*\\) \\([0-9]+\\)$" heading)
      (format "%s %d"
              (match-string 1 heading)
              (1+ (string-to-number (match-string 2 heading))))
    (concat heading " 2")))

(defun gptel-extras--insert-continuation-link (buffer-id)
  "Insert a link to continuation with BUFFER-ID at the end of the current buffer."
  (save-excursion
    (goto-char (point-max))
    (insert (format "Continued [[id:%s][here]]" buffer-id))))

;;;;; Aider

(defvar gptel-extras--repo-map-cache (make-hash-table :test 'equal)
  "Cache for repository maps.
Keys are repository paths, values are cons cells of the form (TIMESTAMP . MAP).")

(defconst gptel-extras-repo-map-buffer-name-formatter "*Repo Map: %s*"
  "The buffer where the repository map is shown.")

(autoload 'project-name "project")
(autoload 'project-root "project")
(defun gptel-extras-get-repo-map-buffer-name ()
  "Return the name of the repository map buffer."
  (let* ((repo (gptel-extras-get-repo))
	 (name (project-name (project-current nil repo))))
    (format gptel-extras-repo-map-buffer-name-formatter name)))

(defun gptel-extras-get-repo ()
  "Return the repository for the current request."
  (let ((prompt (lambda () (expand-file-name
		       (read-directory-name "Repository: " paths-dir-personal-repos)))))
    (pcase major-mode
      ('org-mode
       (or (org-entry-get (point-min) "GPTEL_REPO")
	   (let ((repo (funcall prompt)))
	     (org-entry-put (point-min) "GPTEL_REPO" repo)
	     repo)))
      ('markdown-mode
       (or (gptel-extras-get-markdown-repo)
	   (let ((repo (funcall prompt)))
	     (gptel-extras-set-markdown-repo repo)
	     repo)))
      (_ (if-let* ((project (project-current)))
	     (project-root project)
	   (funcall prompt))))))

(defun gptel-extras-get-markdown-repo ()
  "Return GPTEL_REPO from the current Markdown buffer, if present."
  (save-excursion
    (goto-char (point-min))
    (when (looking-at "---\n")
      (let ((end (save-excursion
		   (forward-line 1)
		   (re-search-forward "^---$" nil t))))
	(when end
	  (goto-char (line-beginning-position))
	  (when (re-search-forward "^GPTEL_REPO:[[:space:]]*\\(.+\\)$" end t)
	    (string-trim (match-string 1))))))))

(defun gptel-extras-set-markdown-repo (repo)
  "Set GPTEL_REPO to REPO in the current Markdown buffer."
  (save-excursion
    (goto-char (point-min))
    (if (looking-at "---\n")
	(let ((end (save-excursion
		     (forward-line 1)
		     (re-search-forward "^---$" nil t))))
	  (if (and end (re-search-forward "^GPTEL_REPO:.*$" end t))
	      (replace-match (format "GPTEL_REPO: %s" repo))
	    (forward-line 1)
	    (insert (format "GPTEL_REPO: %s\n" repo))))
      (insert (format "---\nGPTEL_REPO: %s\n---\n\n" repo)))))

(defun gptel-extras-get-git-head-ref (repo)
  "Return the current git HEAD reference for REPO."
  (let ((default-directory repo))
    (when (file-exists-p ".git")
      (string-trim (shell-command-to-string "git rev-parse HEAD")))))

(defun gptel-extras-repo-map-cache-valid-p (repo)
  "Check if the cached repository map for REPO is still valid."
  (when-let* ((cache-entry (gethash repo gptel-extras--repo-map-cache)))
    (and
     ;; Check if the cache entry is still fresh
     (when-let ((timestamp (cdr (assoc 'timestamp cache-entry))))
       (< (- (float-time) timestamp) gptel-extras-repo-map-cache-ttl))
     ;; Check if git HEAD has changed (if enabled)
     (or (not gptel-extras-repo-map-invalidate-on-git-changes)
         (let ((cached-head (cdr (assoc 'git-head cache-entry)))
               (current-head (gptel-extras-get-git-head-ref repo)))
           (or (not current-head) ; Not a git repo
               (and cached-head (string= cached-head current-head))))))))

(defun gptel-extras-get-repo-map ()
  "Return a map of current repository, if available.
Uses cached version if available and not stale."
  (let* ((repo (gptel-extras-get-repo))
         (cache-entry (gethash repo gptel-extras--repo-map-cache)))
    (if (and cache-entry (gptel-extras-repo-map-cache-valid-p repo))
        ;; Return cached map
        (cdr (assoc 'map cache-entry))
      ;; Generate new map
      (when (and (project-current nil repo)
                 (executable-find "aider"))
        (let* ((default-directory repo)
               (map (shell-command-to-string "aider --show-repo-map"))
               (git-head (gptel-extras-get-git-head-ref repo))
               (new-cache-entry `((timestamp . ,(float-time))
                                  (git-head . ,git-head)
                                  (map . ,map))))
          ;; Update cache
          (puthash repo new-cache-entry gptel-extras--repo-map-cache)
          map)))))

(defun gptel-extras-create-repo-map ()
  "Create and return a repo map buffer for the current project."
  (when-let* ((repo-map (gptel-extras-get-repo-map)))
    (with-current-buffer (get-buffer-create (gptel-extras-get-repo-map-buffer-name))
      (erase-buffer)
      (insert repo-map)
      (goto-char (point-min))
      (current-buffer))))

(defun gptel-extras-show-repo-map ()
  "Show the repository map in a new buffer."
  (interactive)
  (when-let* ((buffer (gptel-extras-create-repo-map)))
    (pop-to-buffer buffer)))

(defun gptel-extras-add-repo-map-to-context ()
  "Add the repository map to the gptel context."
  (interactive)
  (when-let* ((buffer (gptel-extras-create-repo-map)))
    (gptel-extras-remove-repo-map-from-context)
    (with-current-buffer buffer
      (insert "This is repository map of the current project. Please use it to get a sense of the project structure and to request any files you think might help you answer the prompt.\n\n")
      (gptel-context-add))))

(defun gptel-extras-add-conventions-to-context ()
  "Add the conventions file to the gptel context."
  (interactive)
  (let* ((default-directory (gptel-extras-get-repo))
	 (file (file-name-concat default-directory "conventions.md")))
    (gptel-context-add-file file)))

(defun gptel-extras-remove-repo-map-from-context ()
  "Remove the repository map from the gptel context."
  (interactive)
  (when-let ((buffer (get-buffer (gptel-extras-get-repo-map-buffer-name))))
    (setq gptel-context (assq-delete-all buffer gptel-context))))

(defun gptel-extras-invalidate-repo-map-cache (&optional repo)
  "Invalidate the repository map cache for REPO.
If REPO is nil, use the current repository."
  (interactive)
  (let ((repo (or repo (gptel-extras-get-repo))))
    (remhash repo gptel-extras--repo-map-cache)
    (message "Repository map cache invalidated for %s" repo)))

(defun gptel-extras-add-context-files (&optional _)
  "Add relevant context files to the `gptel' context.
The files added is controlled by the user options
`gptel-extras-add-repo-map-to-context' and
`gptel-extras-add-conventions-to-context'."
  (when gptel-extras-add-repo-map-to-context
    (gptel-extras-add-repo-map-to-context))
  (when gptel-extras-add-conventions-to-context
    (gptel-extras-add-conventions-to-context)))

(advice-add 'gptel-send :before #'gptel-extras-add-context-files)

(defun gptel-extras-toggle-aider-files ()
  "Toggle inclusion or exclusion of Aider files."
  (interactive)
  (let ((state gptel-extras-add-conventions-to-context))
    (setq gptel-extras-add-conventions-to-context (not state)
	  gptel-extras-add-repo-map-to-context (not state))
    (message (concat (if state "Disabled" "Enabled") " Aider files."))))

;;;;; ChatGPT Import

;;;###autoload
(defun gptel-extras-import-chatgpt-conversations (json-file &optional include-archived)
  "Import ChatGPT conversations from JSON-FILE into Org files.
This command processes the \"conversations.json\" file included in the ChatGPT
export, importing the text part of ChatGPT conversations only and ignoring
media, metadata and other non-textual parts. The conversations are saved in
`gptel-extras-chatgpt-import-dir' as Org files, with the title of each
conversation as the file name. The title is slugified to ensure it is a valid
file name.

If INCLUDE-ARCHIVED is non-nil, or the command is called with a prefix argument,
include archived conversations in the import."
  (interactive "fImport ChatGPT conversations from file: \nP")
  (unless (file-exists-p gptel-extras-chatgpt-import-dir)
    (make-directory gptel-extras-chatgpt-import-dir t))
  (let ((json-object-type 'hash-table)
        (json-array-type  'list))
    (let* ((conversations (gptel-extras--filter-conversations json-file include-archived))
	   (total (length conversations)))
      (dotimes (i total)
        (let* ((conv      (elt conversations i))
               (title     (or (gethash "title" conv) "Untitled"))
               (mapping   (gethash "mapping" conv))
               (conv-id   (or (gethash "conversation_id" conv)
                              (gethash "id" conv)))
               (file-name (concat gptel-extras-chatgpt-import-dir
                                  (simple-extras-slugify title) ".org"))
               (messages  (gptel-extras--collect-message-nodes mapping)))
          (setq messages (gptel-extras--sort-messages-by-timestamp messages))
          (gptel-extras--write-conversation-to-file title conv-id messages file-name)
	  (message "Imported \"%s\" to %s (%d/%d)" title file-name (1+ i) total))))))

(defun gptel-extras--filter-conversations (json-file include-archived)
  "Filter conversations in JSON-FILE based on INCLUDE-ARCHIVED flag.
If INCLUDE-ARCHIVED is non-nil, include all conversations.
Otherwise, exclude archived conversations."
  (seq-filter
   (lambda (conv)
     (or include-archived
         ;; keep if flag is missing or explicitly json-false
         (not (gethash "is_archived" conv))
         (eq (gethash "is_archived" conv) json-false)))
   (json-read-file json-file)))

;;;###autoload
(defun gptel-extras--collect-message-nodes (mapping)
  "Collect message nodes from MAPPING hash table."
  (let ((messages '()))
    (maphash
     (lambda (_ node)
       (let ((msg (gethash "message" node)))
         (when (and msg
                    (gethash "content" msg)
                    (member (gethash "role" (gethash "author" msg))
                            '("user" "assistant")))
           (push msg messages))))
     mapping)
    messages))

(defun gptel-extras--sort-messages-by-timestamp (messages)
  "Sort MESSAGES safely by timestamp."
  (sort messages
        (lambda (a b)
          (< (or (gethash "create_time" a) most-positive-fixnum)
             (or (gethash "create_time" b) most-positive-fixnum)))))

(defun gptel-extras--write-conversation-to-file (title conv-id messages file-name)
  "Write conversation with TITLE, CONV-ID and MESSAGES to FILE-NAME."
  (with-temp-buffer
    (insert (format "#+title: %s\n\n" title))
    (insert (format "* %s\n" title))
    (when conv-id
      (insert (format "[[https://chatgpt.com/c/%s][Open in ChatGPT]]\n\n" conv-id)))
    (dolist (msg messages)
      (let* ((role (gethash "role" (gethash "author" msg)))
             (content (gethash "content" msg))
             (parts (and content (gethash "parts" content)))
             (texts (seq-filter #'identity
                                (gptel-extras--extract-parts-text parts))))
        (when (and role texts)
          (insert (format "** %s\n\n%s\n\n"
                          (capitalize role)
                          (org-extras-convert-markdown-to-org
                           (mapconcat #'identity texts "\n\n")))))))
    (write-region (point-min) (point-max) file-name)))

(declare-function simple-extras-pandoc-convert "simple-extras")
(defun org-extras-convert-markdown-to-org (markdown)
  "Convert MARKDOWN string to Org using Pandoc and postprocess cleanup."
  (let ((output (simple-extras-pandoc-convert "org" "markdown" markdown)))
    (with-temp-buffer
      (insert output)
      (dolist (regexp '(("^\\\\\\\\" . "")
                        ("\\\\\\\\$" . "")
                        (" " . " ")))
        (goto-char (point-min))
        (while (re-search-forward (car regexp) nil t)
          (replace-match (cdr regexp) nil nil)))
      (buffer-string))))

(defun gptel-extras--extract-parts-text (parts)
  "Extract text strings from a list of PARTS (which may be strings or hash-tables)."
  (mapcar (lambda (p)
            (cond
             ((stringp p) p)
             ((and (hash-table-p p)
                   (gethash "text" p))
              (gethash "text" p))
             (t nil)))
          parts))

;;;;; Tools

;;;;;; Presets

(defmacro gptel-extras-make-tool-presets (name description tools)
  "Create two gptel presets for TOOLS with NAME and DESCRIPTION.
Create a base preset named NAME that sets the tools to TOOLS,
and an additive preset named NAME+ that appends TOOLS to existing
tools.  TOOLS is a list of tool name strings.  NAME is a symbol
for the preset name (e.g., `tools-web-search').  DESCRIPTION is a
string describing the tools (e.g., \"web search tools\")."
  (let* ((name-str (symbol-name name))
         (base-symbol name)
         (additive-symbol (intern (concat name-str "+")))
         (base-desc (concat "Set tools to " description))
         (additive-desc (concat "Add " description " to existing tools"))
	 (actual-tools (if (and (consp tools)
				(eq (car tools) 'quote)
				(consp (cdr tools))
				(listp (cadr tools)))
			   (cadr tools)
			 tools))
         (normalized-tools (mapcar (lambda (tool) (if (symbolp tool) (symbol-name tool) tool))
				   actual-tools)))
    `(progn
       (gptel-make-preset ',base-symbol
	 :description ,base-desc
	 :tools ',normalized-tools)
       (gptel-make-preset ',additive-symbol
	 :description ,additive-desc
	 :tools ',(list :append normalized-tools)))))

;;;;;; MCP servers

(declare-function auth-source-extras-op-get "auth-source-extras")
(declare-function mcp--server-running-p "mcp")
(declare-function mcp-hub-start-all-server "mcp-hub")
(defvar mcp-server-connections)

;;;###autoload
(defun gptel-extras-mcp-secret (item field &optional account)
  "Return a function that reads FIELD of ITEM from 1Password.
Use it for a credential in an MCP server's `:env' in `mcp-hub-servers', so
that the credential is read when the server starts, not when the
configuration loads; `gptel-extras-mcp-resolve-env' calls it.  The function
signals an error when the credential cannot be read, so the server does not
start without it.  ITEM, FIELD and ACCOUNT are as in
`auth-source-extras-op-get'."
  (lambda ()
    (or (auth-source-extras-op-get item field account)
        (error "Cannot read `%s' from 1Password" item))))

;;;###autoload
(defun gptel-extras-mcp-resolve-env (args)
  "Return ARGS of `mcp-connect-server' with the functions in its `:env' called.
`mcp-connect-server' formats every `:env' value as a string.  As
`:filter-args' advice, this replaces each value that is a function with what
it returns, so a credential is read when its server starts."
  (if-let* ((env (plist-get (cdr args) :env)))
      (cons (car args)
            (plist-put (copy-sequence (cdr args)) :env
                       (gptel-extras--mcp-call-env-functions env)))
    args))

(defun gptel-extras--mcp-call-env-functions (env)
  "Return plist ENV with each function value replaced by its return value."
  (cl-loop for (key value) on env by #'cddr
           append (list key (if (functionp value) (funcall value) value))))

(defun gptel-extras--with-mcp-server (name function)
  "Call FUNCTION with the connection of MCP server NAME, starting it if needed.
When the server does not start, report that instead."
  (require 'mcp-hub)
  (if (mcp--server-running-p name)
      (funcall function (gethash name mcp-server-connections))
    (message "Starting MCP server `%s'..." name)
    (mcp-hub-start-all-server
     (lambda ()
       (if (mcp--server-running-p name)
           (funcall function (gethash name mcp-server-connections))
         (message "MCP server `%s' did not start" name)))
     (list name))))

;;;;;; Robustify gptel :append specs

(defun gptel-extras--modify-value-append-fix (orig-fn original new-spec)
  "Around advice for `gptel--modify-value' to normalize :append specs.
If ORIGINAL is a list and NEW-SPEC provides :append followed by one or
more non-keyword atoms (strings/symbols) that are not wrapped in a list,
wrap them into a list.  Also coalesce multiple consecutive non-keyword
values after :append into a single list.  This avoids treating tool
names as string appends, which would error.

ORIG-FN is the original function being advised.  NEW-SPEC is the modification
specification plist."
  (let ((fixed-spec new-spec))
    (when (and (consp new-spec) (keywordp (car new-spec)))
      (let ((tail new-spec)
            (result '()))
        (while tail
          (let ((key (pop tail)))
            (if (eq key :append)
                (let (vals)
                  ;; Collect all consecutive non-keyword values after :append
                  (while (and tail (not (keywordp (car tail))))
                    (push (pop tail) vals))
                  (setq vals (nreverse vals))
                  ;; Use single value if only one provided, else the list
                  (let ((value (cond
                                ((null vals) nil)
                                ((= (length vals) 1) (car vals))
                                (t vals))))
                    ;; If appending onto a list, ensure VALUE is a list
                    (when (and (listp original) (not (listp value)))
                      (setq value (list value)))
                    (push :append result)
                    (push value result)))
              ;; Pass other keys through unchanged
              (push key result)
              (when tail (push (pop tail) result)))))
        (setq fixed-spec (nreverse result))))
    (funcall orig-fn original fixed-spec)))

(advice-add 'gptel--modify-value :around #'gptel-extras--modify-value-append-fix)

;;;;;; Filesystem tools

;;;;;;; edit_file

;; https://github.com/munen/emacs.d?tab=readme-ov-file#edit_file
(defun gptel-extras-edit-file (file-path &optional file-edits)
  "Edit FILE-PATH by applying FILE-EDITS using fuzzy matching.

This function directly modifies the file on disk without user
confirmation.  Each edit in FILE-EDITS should specify:

- `:old_string': the string to find and replace (fuzzy matched)

- `:new_string': the replacement string

EDITING RULES:

- The `old_string' is matched using fuzzy search throughout the file.

- If multiple matches exist, only the first occurrence is replaced.

- Include enough context in `old_string' to uniquely identify the location.

- Whitespace differences are normalized during matching.

- Keep edits focused on the specific change requested.

Returns a success/failure message indicating whether edits were applied."
  (if (and file-path (not (string= file-path "")) file-edits)
      (with-current-buffer (get-buffer-create "*edit-file*")
        (erase-buffer)
        (insert-file-contents (expand-file-name file-path))
        (let ((inhibit-read-only t)
              (target-file-name (expand-file-name file-path))
              (edit-success nil)
              (applied-edits 0)
              (total-edits (length file-edits)))
          ;; Apply changes
          (dolist (file-edit (seq-into file-edits 'list))
            (when-let ((old-string (plist-get file-edit :old_string))
                       (new-string (plist-get file-edit :new_string))
                       (is-valid-old-string (not (string= old-string ""))))
              (goto-char (point-min))
              ;; Try exact match first
              (if (search-forward old-string nil t)
                  (progn
                    (replace-match new-string t t)
                    (setq edit-success t)
                    (setq applied-edits (1+ applied-edits)))
                ;; If exact match fails, try fuzzy match
                (goto-char (point-min))
                (when (gptel-extras-fuzzy-search old-string)
                  (replace-match new-string t t)
                  (setq edit-success t)
                  (setq applied-edits (1+ applied-edits))))))
          ;; Return result
          (if edit-success
              (progn
                (write-file target-file-name nil)
                (format "Successfully edited and saved %s (%d/%d edits applied)"
                        target-file-name applied-edits total-edits))
            (format "Failed to apply edits to %s. No matching strings found." target-file-name))))
    (format "Failed to edit %s (invalid path or no edits provided)." file-path)))

(defun gptel-extras-normalize-whitespace (string)
  "Normalize whitespace in STRING for fuzzy matching.
Converts multiple whitespace characters to single spaces and trims."
  (string-trim (replace-regexp-in-string "[ \t\n\r]+" " " string)))

(defun gptel-extras-fuzzy-search (target-string)
  "Search for TARGET-STRING using fuzzy matching.
Returns t if found and positions point after the match, nil otherwise.
Tries multiple matching strategies in order of preference."
  (let ((normalized-target (gptel-extras-normalize-whitespace target-string))
        (case-fold-search nil))
    (or
     ;; Strategy 1: Normalized whitespace matching
     (progn
       (goto-char (point-min))
       (let ((found nil))
         (while (and (not found) (not (eobp)))
           (let* ((line-start (line-beginning-position))
                  (line-end (line-end-position))
                  (line-text (buffer-substring-no-properties line-start line-end))
                  (normalized-line (gptel-extras-normalize-whitespace line-text)))
             (when (string-match-p (regexp-quote normalized-target) normalized-line)
               ;; Found a match, now find the actual position in the original text
               (goto-char line-start)
               (when (re-search-forward
                      (gptel-extras-create-fuzzy-regex target-string)
                      line-end t)
                 (setq found t)))
             (unless found (forward-line 1))))
         found))
     ;; Strategy 2: Case-insensitive search
     (progn
       (goto-char (point-min))
       (let ((case-fold-search t))
         (search-forward target-string nil t)))
     ;; Strategy 3: Regex-based flexible matching
     (progn
       (goto-char (point-min))
       (re-search-forward (gptel-extras-create-flexible-regex target-string) nil t)))))

(defun gptel-extras-create-fuzzy-regex (string)
  "Create a regex pattern for fuzzy matching STRING.
Allows flexible whitespace matching between words."
  (let ((escaped (regexp-quote string)))
    ;; Replace escaped whitespace with flexible whitespace pattern
    (replace-regexp-in-string
     "\\\\[ \t\n\r]+"
     "[ \t\n\r]+"
     escaped)))

(defun gptel-extras-create-flexible-regex (string)
  "Create a very flexible regex pattern for STRING.
Allows optional whitespace between characters and words."
  (let* ((chars (string-to-list string))
         (pattern-parts '()))
    (dolist (char chars)
      (cond
       ((memq char '(?\s ?\t ?\n ?\r))
        ;; For whitespace, allow flexible matching
        (push "[ \t\n\r]*" pattern-parts))
       (t
        ;; For regular characters, escape and add optional whitespace after
        (push (concat (regexp-quote (char-to-string char)) "[ \t\n\r]*")
              pattern-parts))))
    (concat "\\(" (string-join (reverse pattern-parts) "") "\\)")))

(gptel-make-tool
 :function #'gptel-extras-edit-file
 :name "edit_file"
 :description "Edits a file by applying fuzzy string matching changes. This is a primary method for file modification.

If this tool fails, try 'apply_diff'. As a last resort, use 'replace_file_contents'.
This tool modifies the file directly on disk without user confirmation.

Each edit requires an old string to find (fuzzy matched) and a new string to replace it with."
 :args (list '(:name "file-path"
                     :type string
                     :description "The full path of the file to edit.")
             '(:name "file-edits"
                     :type array
                     :items (:type object
                                   :properties
                                   (:old_string
                                    (:type string :description "The exact string to be replaced (will be fuzzy matched if exact match fails).")
                                    :new_string
                                    (:type string :description "The new string to replace old_string.")))
                     :description "A list of edits to apply to the file. Each edit must contain old_string and new_string."))
 :category "filesystem"
 :include t)

;;;;;;; apply_diff

;; https://github.com/munen/emacs.d?tab=readme-ov-file#apply_diff
(gptel-make-tool
 :name "apply_diff"
 :description (concat
               "Applies a diff (patch) to a file. This is a primary method for file modification. "
               "If this tool fails, try 'edit_file'. As a last resort, use 'replace_file_contents'. "
               "The diff must be in the unified format ('diff -u'). "
               "Ensure file paths in the diff (e.g., '--- a/file', '+++ b/file') match the 'file_path' argument and 'patch_options'. "
               "Common 'patch_options' include: '' (for exact/relative paths), "
               "'-p0' (if diff paths are full), '-p1' (to strip one leading directory). "
               "Default options are '-N' (ignore already applied patches).")
 :args (list
        '(:name "file_path"
                :type string
                :description "The path to the file that needs to be patched.")
        '(:name "diff_content"
                :type string
                :description "The diff content in unified format (e.g., from 'diff -u').")
        '(:name "patch_options"
                :type string
                :optional t
                :description "Optional: Additional options for the 'patch' command (e.g., '-p1', '-p0', '-R'). Defaults to '-N'. Prepend other options if needed, e.g., '-p1 -N'.")
        '(:name "working_dir"
                :type string
                :optional t
                :description "Optional: The directory in which to interpret file_path and run patch. Defaults to the current buffer's directory if not specified."))
 :category "filesystem"
 :function
 (lambda (file_path diff_content &optional patch_options working_dir)
   (let ((original-default-directory default-directory)
         (user-patch-options (if (and patch_options (not (string-empty-p patch_options)))
                                 (split-string patch_options " " t)
                               nil))
         ;; Combine user options with -N, ensuring -N is there.
         ;; If user provides -N or --forward, use their version. Otherwise, add -N.
         (base-options '("-N"))
         (effective-patch-options '()))

     (if user-patch-options
         (if (or (member "-N" user-patch-options) (member "--forward" user-patch-options))
             (setq effective-patch-options user-patch-options)
           (setq effective-patch-options (append user-patch-options base-options)))
       (setq effective-patch-options base-options))

     (let* ((out-buf-name (generate-new-buffer-name "*patch-stdout*"))
            (err-buf-name (generate-new-buffer-name "*patch-stderr*"))
            (target-file nil)
            (exit-status -1) ; Initialize to a known non-zero value
            (result-output "")
            (result-error ""))
       (unwind-protect
           (progn
             (when (and working_dir (not (string-empty-p working_dir)))
               (setq default-directory (expand-file-name working_dir)))

             (setq target-file (expand-file-name file_path))

             (unless (file-exists-p target-file)
               ;; Use error to signal failure, which gptel should catch.
               (error "File to patch does not exist: %s" target-file))

             (with-temp-message (format "Applying diff to: `%s` with options: %s" target-file effective-patch-options)
               (with-temp-buffer
                 (insert diff_content)
                 (unless (eq (char-before (point-max)) ?\n)
                   (goto-char (point-max))
                   (insert "\n"))

                 ;; Pass buffer *names* to call-process-region
                 (setq exit-status (apply #'call-process-region
                                          (point-min) (point-max)
                                          "patch"       ; Command
                                          nil           ; delete region (no)
                                          (list out-buf-name err-buf-name) ; stdout/stderr buffer names
                                          nil           ; display (no)
                                          (append effective-patch-options (list target-file))))))

             ;; Retrieve content from buffers using their names
             (let ((stdout-buf (get-buffer out-buf-name))
                   (stderr-buf (get-buffer err-buf-name)))
               (when stdout-buf
                 (with-current-buffer stdout-buf
                   (setq result-output (buffer-string))))
               (when stderr-buf
                 (with-current-buffer stderr-buf
                   (setq result-error (buffer-string)))))
             (if (= exit-status 0)
                 (format "Diff successfully applied to %s.\nPatch command options: %s\nPatch STDOUT:\n%s\nPatch STDERR:\n%s"
                         target-file effective-patch-options result-output result-error)
               ;; Signal an Elisp error, which gptel will catch and display.
               ;; The arguments to 'error' become the error message.
               (error "Failed to apply diff to %s (exit status %s).\nPatch command options: %s\nPatch STDOUT:\n%s\nPatch STDERR:\n%s"
                      target-file exit-status effective-patch-options result-output result-error)))
         ;; Cleanup clause of unwind-protect
         (setq default-directory original-default-directory)))))
 :include t)

;;;;;;; replace_file_contents

;; https://github.com/munen/emacs.d?tab=readme-ov-file#misc
(gptel-make-tool
 :function (lambda (file_path new_content)
             (with-temp-message (format "Replacing content in file: `%s`" file_path)
               (let ((full-path (expand-file-name file_path)))
                 (with-temp-file full-path
                   (insert new_content))
                 (format "Successfully replaced content in %s" full-path))))
 :name "replace_file_contents"
 :description "Replaces the entire content of a file. Use this tool ONLY as a last resort if both 'edit_file' and 'apply_diff' fail. It is highly token-inefficient as it requires sending the full file content. WARNING: This operation completely overwrites the target file."
 :args (list
        '(:name "file_path"
                :type string
                :description "The path to the file that needs to be replaced.")
        '(:name "new_content"
                :type string
                :description "The new content for the file."))
 :category "filesystem"
 :include t)

;;;;;; BibTeX tools

(declare-function citar--format-candidates "citar")
(defun gptel-extras-citar-search (search-string &optional limit offset)
  "Search bibliography for SEARCH-STRING and return matching results.

This is a non-interactive search function intended for programmatic use.

SEARCH-STRING is the string to search for.
LIMIT, if non-nil, is the maximum number of results to return.  Defaults to 10.
Use -1 for no limit.
OFFSET, if non-nil, is the starting position in the list of matches.

Returns a list of pairs (FORMATTED-STRING . CITE-KEY).  FORMATTED-STRING is
the human-readable representation of a search result.  CITE-KEY is the
corresponding citation key.

If no matches are found, returns nil."
  (let* ((candidates (or (citar--format-candidates)
                         (user-error "No bibliography set")))
         (matches (let ((found '())
                        (case-fold-search t)
                        (terms (split-string search-string nil t)))
                    (maphash (lambda (k _v)
                               (when (cl-every (lambda (term)
                                                 (string-match-p (concat "\\b" (regexp-quote term) "\\b") k))
                                               terms)
                                 (push k found)))
                             candidates)
                    (nreverse found))))
    (when matches
      (let* ((limit (cond ((null limit) 10)
                          ((and (numberp limit) (= limit -1)) nil)
                          (t limit)))
             (start (or offset 0))
             (end (when limit (min (+ start limit) (length matches))))
             (results (seq-subseq matches start end)))
        (mapcar (lambda (res) (cons (substring-no-properties res) (gethash res candidates))) results)))))

(gptel-make-tool
 :function #'gptel-extras-citar-search
 :name "search_bibliography"
 :description "Search the user's bibliography. The search string is split into space-separated terms, and the search returns entries that match all terms as whole words. Returns a list of matching entries, with pagination support. Each entry is a pair of [formatted citation, citation key]. To narrow down results, consider using the title of the work, if you know it, or combining multiple fields (such as 'ord 2020' for all works by Ord published in 2020). If you want to search for an author, use the last name only, since the search tool does not support full names. The search is case-insensitive."
 :args (list '(:name "search-string"
		     :type string
		     :description "One or more space-separated terms to search for in the bibliography.")
             '(:name "limit"
		     :type integer
		     :optional t
		     :description "The maximum number of results to return. Defaults to 10. Use -1 for no limit.")
             '(:name "offset"
		     :type integer
		     :optional t
		     :description "The starting position in the list of matches for pagination."))
 :category "bibtex")

(defvar zotra-extras-most-recent-bibkey)
(defvar zotra-extras-most-recent-bibfile)
(defvar ebib--cur-db)
(defvar ebib--databases)
(defvar ebib--buffer-alist)
(defvar ebib-extras--annas-archive-pending-key nil)
(declare-function ebib-db-modified-p "ebib-db")
(declare-function ebib--db-get-current-entry-key "ebib-db")
(declare-function ebib-extras-process-entry "ebib-extras")
(declare-function ebib-extras--check-processing-entry "ebib-extras")
(declare-function ebib--get-db-from-filename "ebib")
(declare-function ebib--buffer "ebib-utils")
(declare-function ebib--load-bibtex-file-internal "ebib")
(declare-function ebib--reload-database "ebib")
(declare-function ebib--get-file-modtime "ebib-utils")
(declare-function ebib-db-get-modtime "ebib-db")
(declare-function ebib-db-get-entry "ebib-db")
(declare-function zotra-extras-add-entry "zotra-extras")
(declare-function ebib "ebib")
(declare-function ebib--get-key-at-point "ebib")
(declare-function ebib--split-files "ebib")
(declare-function ebib--update-buffers "ebib")
(declare-function ebib-db-get-filename "ebib-db")
(declare-function ebib-edit-entry "ebib")
(declare-function ebib-extras-attach-files "ebib-extras")
(declare-function ebib-extras-check-crossref "ebib-extras")
(declare-function ebib-extras-get-db-number "ebib-extras")
(declare-function ebib-extras-get-field "ebib-extras")
(declare-function ebib-extras-get-or-set-language "ebib-extras")
(declare-function ebib-extras-open-key "ebib-extras")
(declare-function ebib-extras-open-or-switch "ebib-extras")
(declare-function ebib-extras-reload-database-no-confirm "ebib-extras")
(declare-function ebib-extras-sort "ebib-extras")
(declare-function ebib-generate-autokey "ebib-autokey")
(declare-function ebib-save-current-database "ebib")
(declare-function ebib-switch-to-database-nth "ebib")
(defun gptel-extras-add-bib-entry (identifier bibfile)
  "Add bibliographic entry for IDENTIFIER to BIBFILE and return the entry’s bibkey.
IDENTIFIER can be a URL, ISBN, or DOI.  This function calls
`zotra-extras-add-entry' with nil as the second argument and t as the fourth
argument, in a neutral buffer that does not copy the user's browser URL."
  (with-temp-buffer
    (zotra-extras-add-entry identifier nil bibfile t)))

(defcustom gptel-extras-bib-entry-process-timeout 45
  "Seconds to wait for asynchronous bibliography attachment processing."
  :type 'integer
  :group 'gptel-extras)

(defun gptel-extras--open-bib-entry-for-processing (bibfile key)
  "Load KEY from BIBFILE in the background and return its validated database.
Refresh a clean loaded database when its file changed or KEY was just added.
Do not change the selected entry, display buffers, sort or save the file."
  (require 'ebib)
  (require 'ebib-extras)
  (let ((bibfile (file-truename bibfile)))
    (unless (file-readable-p bibfile)
      (user-error "Bibliography file is not readable: %s" bibfile))
    (gptel-extras--bib-import-preflight bibfile)
    ;; The background reader logs without creating or displaying Ebib's UI.
    (unless (buffer-live-p (ebib--buffer 'log))
      (setf (alist-get 'log ebib--buffer-alist) (get-buffer-create "*Ebib-log*")))
    (let* ((existing
            (cl-find-if (lambda (db)
                          (when-let ((file (ebib-db-get-filename db)))
                            (equal (file-truename file) bibfile)))
                        ebib--databases))
           (db (or existing (ebib--load-bibtex-file-internal bibfile))))
      (when (and existing
                 (or (not (ebib-db-get-entry key db 'noerror))
                     (not (equal (ebib-db-get-modtime db) (ebib--get-file-modtime bibfile)))))
        (gptel-extras--revert-stale-bib-buffer bibfile)
        (let ((ebib--cur-db db))
          (ebib--reload-database db)))
      (unless (ebib-db-get-entry key db 'noerror)
        (user-error "Entry %s is missing from bibliography %s" key bibfile))
      db)))

(defun gptel-extras--revert-stale-bib-buffer (bibfile)
  "Revert an unmodified buffer visiting BIBFILE when the file changed on disk.
Ebib reads a bibliography through the buffer visiting it, so a reload after an
external change would otherwise return the buffer's stale contents.  A buffer
with unsaved edits is left alone."
  (when-let* ((buffer (find-buffer-visiting bibfile)))
    (with-current-buffer buffer
      (when (and (not (buffer-modified-p))
                 (not (verify-visited-file-modtime buffer)))
        (revert-buffer :ignore-auto :noconfirm :preserve-modes)))))

(defun gptel-extras--bib-files-for-key (key &optional db)
  "Return existing attachment files for bibliography entry KEY in DB.
Use the current Ebib database when DB is nil."
  (let ((ebib--cur-db (or db ebib--cur-db)))
    (when-let* ((file-field (ebib-extras-get-field "file" key)))
      (seq-filter #'file-exists-p
                  (mapcar (lambda (file)
                            (expand-file-name (string-trim file)))
                          (ebib--split-files file-field))))))

(defun gptel-extras--wait-for-bib-attachments (key timeout &optional db operation)
  "Wait TIMEOUT seconds for OPERATION's own tasks for KEY in DB.
An existing file does not imply that its pending callbacks have completed."
  (let ((deadline (+ (float-time) timeout)))
    (while (and operation
                (> (ebib-extras-operation-pending operation) 0)
                (< (float-time) deadline))
      (accept-process-output nil (min 1 (max 0 (- deadline (float-time))))))
  (gptel-extras--bib-files-for-key key db)))

(defun gptel-extras--process-bib-entry-headless (&optional timeout key db operation)
  "Process KEY in DB without prompts and report OPERATION's actual status.
TIMEOUT bounds waiting for this operation's asynchronous tasks.  An existing
OPERATION can include a staged attachment started before entry processing."
  (let* ((timeout (or timeout gptel-extras-bib-entry-process-timeout))
         (db (or db ebib--cur-db))
         (key (or key (ebib--get-key-at-point)))
         (operation (or operation (ebib-extras-make-operation key db t)))
         started)
    (unless (and (equal key (ebib-extras-operation-key operation))
                 (eq db (ebib-extras-operation-db operation))
                 (ebib-extras-operation-noninteractive-p operation))
      (user-error "Headless operation does not match the explicit target"))
    (condition-case err
        (progn
          (ebib-extras--operation-start operation)
          (setq started t)
          (setq key (gptel-extras--call-bib-processing key db operation))
          (ebib-extras--operation-check operation)
          (ebib-extras--operation-finish operation 'complete))
      ((error quit)
       (if started
           (ebib-extras--operation-finish operation 'failed (error-message-string err))
         (ebib-extras-operation-block operation (error-message-string err)))
       (when (eq (car err) 'quit) (signal (car err) (cdr err)))))
    (let ((files (gptel-extras--wait-for-bib-attachments key timeout db operation)))
      (when (and (null files)
                 (eq (ebib-extras-operation-status operation) 'complete))
        (ebib-extras-operation-block operation "No existing attachment file was located"))
      (list :operation-id (ebib-extras-operation-id operation)
            :key key :bibfile (ebib-db-get-filename db)
            :files files :file-count (length files)
            :status (ebib-extras-operation-status operation)
            :pending (ebib-extras-operation-pending operation)
            :errors (reverse (ebib-extras-operation-errors operation))
            :file-field (let ((ebib--cur-db db))
                          (ebib-extras-get-field "file" key))))))

(defun gptel-extras--call-bib-processing (&optional key db operation)
  "Process KEY in DB using OPERATION's explicit noninteractive policy.
No global input function is rebound, including during delayed callbacks."
  (let* ((db (or db ebib--cur-db))
         (key (or key (ebib--get-key-at-point)))
         (operation (or operation (ebib-extras-make-operation key db t))))
    (ebib-extras-process-entry key db operation)))

(defun gptel-extras-add-bib-entry-and-process (identifier bibfile &optional timeout)
  "Add IDENTIFIER to BIBFILE, run Ebib processing, and return attachment status.
IDENTIFIER can be a URL, ISBN, DOI, or other string supported by Zotra.  This
function is intended for agent/headless use: it imports metadata with
`zotra-extras-add-entry', loads its database in the background, runs the same file
attachment path as `ebib-extras-process-entry', waits for asynchronous
attachment work for TIMEOUT seconds, and returns a plist with the final key and
attached files."
  (require 'zotra-extras)
  (require 'ebib-extras)
  (gptel-extras--bib-import-preflight bibfile)
  (let ((zotra-extras-most-recent-bibfile bibfile))
    (let* ((key (gptel-extras-add-bib-entry identifier bibfile))
           (db (gptel-extras--open-bib-entry-for-processing bibfile key)))
      (gptel-extras--process-bib-entry-headless timeout key db))))

(defun gptel-extras--bib-import-preflight (bibfile)
  "Reject an import into BIBFILE with unsaved or conflicting changes."
  (let ((target (file-truename bibfile)))
    (dolist (buffer (buffer-list))
      (when-let* ((file (buffer-file-name buffer))
                  ((equal (file-truename file) target))
                  ((buffer-modified-p buffer)))
        (user-error "Bibliography buffer has unsaved changes: %s" bibfile)))
    (dolist (db ebib--databases)
      (when-let* ((file (ebib-db-get-filename db))
                  ((equal (file-truename file) target))
                  ((ebib-db-modified-p db)))
        (user-error "Ebib database has unsaved changes: %s" bibfile)))))

(gptel-make-tool
 :function #'gptel-extras-add-bib-entry
 :name "add_bib_entry"
 :description "Adds a bibliographic entry for a URL, ISBN, or DOI to a BibTeX file."
 :args (list '(:name "identifier"
		     :type string
		     :description "The URL, ISBN, or DOI of the item to add.")
             '(:name "bibfile"
		     :type string
		     :description "The path to the BibTeX file to add the entry to."))
 :category "bibtex")

(gptel-make-tool
 :function #'gptel-extras-add-bib-entry-and-process
 :name "add_bib_entry_and_process"
 :description "Adds a bibliographic entry and runs Ebib processing to attach associated files."
 :args (list '(:name "identifier"
		     :type string
		     :description "The URL, ISBN, DOI, or search string of the item to add.")
             '(:name "bibfile"
		     :type string
		     :description "The path to the BibTeX file to add the entry to.")
             '(:name "timeout"
                     :type integer
                     :description "Optional seconds to wait for attachment processing."))
 :category "bibtex")

;;;;; mu4e

(declare-function org-msg-extras-end-of-meta-data "org-msg-extras")
;;;###autoload
(defun gptel-extras-mu4e-draft-reply (&optional edit-prompt)
  "Draft a reply to the current message and insert it at point.
Use `gptel-extras-mu4e-draft-reply-prompt' as the prompt, If EDIT-PROMPT is
non-nil, or the command is called with a prefix argument, allow the user to edit
this prompt."
  (interactive "P")
  (unless (bound-and-true-p mu4e-compose-parent-message)
    (user-error "You do not currently appear to be replying to a message"))
  (gptel-extras-warn-when-context)
  (gptel-extras-add-buffer)
  (save-excursion
    (org-msg-extras-end-of-meta-data)
    (let ((prompt (if edit-prompt
		      (read-string "Prompt: " gptel-extras-mu4e-draft-reply-prompt)
		    gptel-extras-mu4e-draft-reply-prompt))
	  (gptel-use-tools nil))
      (gptel-request prompt
	:transforms (cons 'gptel--transform-add-context gptel-prompt-transform-functions))
      (gptel-context-remove-all))))

(declare-function mu4e-message-at-point "mu4e-message")
(declare-function mu4e-message-field "mu4e-message")
(declare-function mcp-call-tool "mcp")

;;;###autoload
(defun gptel-extras-email-to-calendar ()
  "Extract events from the email at point and add them to Google Calendar.
Uses the `google-calendar' MCP server, starting it if needed, to create events
with per-field timezones."
  (interactive)
  (unless (or (derived-mode-p 'mu4e-view-mode)
	      (derived-mode-p 'mu4e-headers-mode))
    (user-error "Not in a mu4e buffer"))
  (let* ((msg (mu4e-message-at-point))
	 (subject (or (mu4e-message-field msg :subject) ""))
	 (body (or (mu4e-message-field msg :body-txt)
		   (mu4e-message-field msg :body-html)
		   (when (derived-mode-p 'mu4e-view-mode)
		     (buffer-substring-no-properties (point-min) (point-max)))
		   ""))
	 (gptel-use-tools nil))
    (when (string-empty-p body)
      (user-error "Email body is empty"))
    (message "Extracting events from email...")
    (gptel-request
	(format "Subject: %s\n\n%s" subject body)
      :system gptel-extras-email-to-calendar-system-prompt
      :callback
      (lambda (response info)
	(if (not response)
	    (message "gptel request failed: %s" (plist-get info :status))
	  (condition-case err
	      (let* ((json (if (string-match "```\\(?:json\\)?\n\\(\\(?:.\\|\n\\)*?\\)\n```" response)
			       (match-string 1 response)
			     response))
		     (data (json-parse-string json :object-type 'alist
					      :array-type 'list))
		     (summary (alist-get 'summary data))
		     (events (alist-get 'events data)))
		(if (null events)
		    (message "No events found in email.")
		  (when (y-or-n-p (format "Create %s in Google Calendar? " summary))
		    (gptel-extras--with-mcp-server
		     "google-calendar"
		     (lambda (connection)
		       (gptel-extras--create-calendar-events connection events summary))))))
	    (error
	     (message "Failed to parse response: %s\nRaw: %s" err response))))))))

(defun gptel-extras--create-calendar-events (connection events summary)
  "Create EVENTS in Google Calendar through MCP CONNECTION.
EVENTS is the list of event alists extracted from the email, and SUMMARY
describes them in the final message."
  (let ((calendar-id (getenv "PERSONAL_GMAIL")))
    (dolist (event events)
      (let* ((title (alist-get 'title event))
	     (start (alist-get 'start event))
	     (end (alist-get 'end event))
	     (start-tz (alist-get 'startTimeZone event))
	     (end-tz (alist-get 'endTimeZone event))
	     (start-val (json-encode
			 `((dateTime . ,start) (timeZone . ,start-tz))))
	     (end-val (json-encode
		       `((dateTime . ,end) (timeZone . ,end-tz)))))
	(mcp-call-tool
	 connection "create-event"
	 `(:calendarId ,calendar-id
	   :summary ,title
	   :start ,start-val
	   :end ,end-val
	   :sendUpdates "none"))))
    (message "Created %s in Google Calendar." summary)))

;;;;; Misc

;;;###autoload
(defun gptel-extras-set-backend-and-model (&optional backend model)
  "Set the model and backend for the current `gptel' buffer.
If MODEL is nil, use `gptel-model'.  If BACKEND is nil, use `gptel-backend'."
  (unless (derived-mode-p 'org-mode)
    (user-error "Not in an `org-mode' buffer"))
  (setq-local gptel-backend
	      (if backend
		  (alist-get backend gptel--known-backends nil nil #'string=)
		gptel-backend))
  (setq-local gptel-model
	      (or model gptel-model)))

(defun gptel-extras-run-query (query &optional backend model)
  "Prompt for QUERY with MODEL and BACKEND and run it in a gptel buffer.
If MODEL and BACKEND are nil, use the default model and backend."
  (let* ((buffer-name (file-name-with-extension (simple-extras-slugify query)
						(pcase gptel-default-mode
						  ('markdown-mode "md")
						  ('org-mode "org"))))
	 (gptel-use-tools nil))
    (gptel query nil nil t)
    (with-current-buffer buffer-name
      (gptel-extras-set-backend-and-model backend model))
    (goto-char (point-max))
    (gptel-request query
      :buffer (current-buffer)
      :position (point)
      :in-place t)))

;;;###autoload
(defun gptel-extras-search-and-ask-model (query)
  "Prompt for QUERY, search it externally, and ask a configured AI model via gptel.
Opens the search results in a browser using `gptel-extras-search-prefix'.
Creates a new gptel buffer, sets the model and backend according to
`gptel-extras-search-model' buffer-locally, and sends the QUERY to that model."
  (interactive (list (progn
		       (gptel-extras-warn-when-context)
		       (read-string "Search query: "))))
  (let ((browse-url-browser-function 'browse-url-chrome))
    (browse-url (concat gptel-extras-search-prefix (url-hexify-string query))))
  (gptel-extras-run-query query
			  (car gptel-extras-search-model)
			  (cdr gptel-extras-search-model)))

;;;###autoload
(defun gptel-extras-toggle-major-mode ()
  "Toggle between `markdown-mode' and `org-mode'."
  (interactive)
  (setq gptel-default-mode
	(pcase gptel-default-mode
	  ('markdown-mode 'org-mode)
	  ('org-mode 'markdown-mode)))
  (message "Switched to %s." gptel-default-mode))

;;;###autoload
(defun gptel-extras-goto-end-and-send ()
  "Go to the end of the buffer and send the prompt."
  (interactive)
  (goto-char (point-max))
  (gptel-send))

(declare-function gptel-rewrite "gptel-rewrite")
;;;###autoload
(defun gptel-extras-rewrite-defun ()
  "Rewrite the current function definition, marking it first.
This command is meant to be invoked via `embark'; simply binding `gptel-rewrite'
won't work because it needs the function to be selected."
  (interactive)
  (if (thing-at-point 'defun t)
      (progn (mark-defun)
             (gptel-rewrite))
    (user-error "Not on a function definition")))

(defun gptel-extras-fix-garbled-chars ()
  "Replace `let/' and `=(' with proper `let*' and `\`(' from point to end of buffer."
  (interactive)
  (save-excursion
    (while (search-forward "let/" nil t)
      (replace-match "let*"))
    (goto-char (point))
    (while (search-forward "=(" nil t)
      (replace-match "`("))))

(defun gptel-extras-ensure-gptel-mode ()
  "Throw an error unless `gptel-mode' is non-nil in the current buffer."
  (unless gptel-mode
    (user-error "Not in a `gptel' buffer")))

;;;###autoload
(defun gptel-extras-add-buffer (&optional buffer)
  "Add entire BUFFER to gptel context.
When called interactively, add the current buffer.  If BUFFER is
non-nil, it should be a buffer object whose whole contents will be
added as a single context chunk."
  (interactive)
  (let ((buf (or buffer (current-buffer))))
    (gptel-context--add-region buf
                               (with-current-buffer buf (point-min))
                               (with-current-buffer buf (point-max))
                               t)
    (message "Buffer '%s' added as context." (buffer-name buf))))

;;;###autoload
(defun gptel-extras-warn-when-context ()
  "Prompt for confirmation to proceed when `gptel' context is not empty."
  (unless (or (null gptel-context)
	      (y-or-n-p "The `gptel' context is not empty.  Proceed? "))
    (let ((message "Aborted"))
      (when (y-or-n-p "Clear the `gptel' context? ")
	(gptel-context-remove-all)
	(setq message (concat message " (context cleared)")))
      (user-error message))))


;;;;; Redact credentials

(defcustom gptel-extras-redact-secrets t
  "Whether to strip credentials out of a query before it is sent.
Set this to nil only to debug the redaction itself."
  :type 'boolean
  :group 'gptel-extras)

(defun gptel-extras-redact-secrets-in-query (&optional _info)
  "Replace any credential in the query about to be sent with a placeholder.
Runs from `gptel-prompt-transform-functions', which is called in a temporary
buffer holding the exact text bound for the LLM provider.  Whatever reaches that
buffer leaves the machine verbatim, and context added from a buffer or file
routinely carries credentials: an agent transcript, a shell history, a backtrace
whose frames include an API key as an argument.  Redacting here covers every
route into a query, rather than one command at a time.
INFO is the request plist, which this function does not use."
  (when gptel-extras-redact-secrets
    (let ((count 0))
      (save-excursion
        (goto-char (point-min))
        (while (re-search-forward simple-extras-secret-regexp nil t)
          (replace-match "[REDACTED-CREDENTIAL]" t t)
          (setq count (1+ count))))
      (when (> count 0)
        (message "gptel: redacted %d credential%s from the outgoing query"
                 count (if (= count 1) "" "s"))))))

(add-hook 'gptel-prompt-transform-functions
          #'gptel-extras-redact-secrets-in-query t)

(provide 'gptel-extras)
;;; gptel-extras.el ends here
