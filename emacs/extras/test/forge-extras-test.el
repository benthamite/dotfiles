;;; forge-extras-test.el --- Tests for forge-extras -*- lexical-binding: t -*-

;; Tests for GitHub issue parsing, GraphQL data transformation,
;; and project field extraction in forge-extras.el.

;;; Code:

(require 'ert)
(require 'forge-extras)

;;;; Parse gh issue JSON

(ert-deftest forge-extras-test-parse-gh-issue-json-basic ()
  "Parse-gh-issue-json extracts issue plists from JSON array."
  (let* ((json "[{\"number\":1,\"title\":\"Bug fix\",\"url\":\"https://github.com/owner/repo/issues/1\"}]")
         (result (forge-extras--parse-gh-issue-json json "owner/repo")))
    (should (= (length result) 1))
    (should (equal (plist-get (car result) :repo) "owner/repo"))
    (should (= (plist-get (car result) :number) 1))
    (should (equal (plist-get (car result) :title) "Bug fix"))
    (should (equal (plist-get (car result) :url) "https://github.com/owner/repo/issues/1"))))

(ert-deftest forge-extras-test-parse-gh-issue-json-multiple ()
  "Parse-gh-issue-json handles multiple issues."
  (let* ((json "[{\"number\":1,\"title\":\"First\",\"url\":\"u1\"},{\"number\":2,\"title\":\"Second\",\"url\":\"u2\"}]")
         (result (forge-extras--parse-gh-issue-json json "test/repo")))
    (should (= (length result) 2))
    (should (= (plist-get (car result) :number) 1))
    (should (= (plist-get (cadr result) :number) 2))))

(ert-deftest forge-extras-test-parse-gh-issue-json-empty ()
  "Parse-gh-issue-json returns nil for empty array."
  (let ((result (forge-extras--parse-gh-issue-json "[]" "test/repo")))
    (should (null result))))

(ert-deftest forge-extras-test-parse-gh-issue-json-missing-number ()
  "Parse-gh-issue-json skips entries without a number."
  (let* ((json "[{\"title\":\"No number\",\"url\":\"u1\"},{\"number\":2,\"title\":\"Has number\",\"url\":\"u2\"}]")
         (result (forge-extras--parse-gh-issue-json json "test/repo")))
    (should (= (length result) 1))
    (should (= (plist-get (car result) :number) 2))))

(ert-deftest forge-extras-test-parse-gh-issue-json-invalid ()
  "Parse-gh-issue-json returns nil for invalid JSON."
  (let ((result (forge-extras--parse-gh-issue-json "not json" "test/repo")))
    (should (null result))))

;;;; Parse gh issue table

(ert-deftest forge-extras-test-parse-gh-issue-table-basic ()
  "Parse-gh-issue-table parses standard gh output lines."
  (let* ((table "#1\tFix login bug\tOpen")
         (result (forge-extras--parse-gh-issue-table table "owner/repo")))
    (should (= (length result) 1))
    (should (= (plist-get (car result) :number) 1))
    (should (equal (plist-get (car result) :title) "Fix login bug"))
    (should (equal (plist-get (car result) :repo) "owner/repo"))
    (should (string-match-p "owner/repo/issues/1" (plist-get (car result) :url)))))

(ert-deftest forge-extras-test-parse-gh-issue-table-multiple ()
  "Parse-gh-issue-table parses multiple lines."
  (let* ((table "1\tFirst issue\tOpen\n2\tSecond issue\tClosed\n3\tThird issue\tOpen")
         (result (forge-extras--parse-gh-issue-table table "test/repo")))
    (should (= (length result) 3))
    (should (= (plist-get (car result) :number) 1))
    (should (= (plist-get (caddr result) :number) 3))))

(ert-deftest forge-extras-test-parse-gh-issue-table-strips-state ()
  "Parse-gh-issue-table strips trailing state words from title."
  (let* ((table "1\tSome issue title\tOpen")
         (result (forge-extras--parse-gh-issue-table table "test/repo")))
    (should (equal (plist-get (car result) :title) "Some issue title"))))

(ert-deftest forge-extras-test-parse-gh-issue-table-empty ()
  "Parse-gh-issue-table returns nil for empty string."
  (let ((result (forge-extras--parse-gh-issue-table "" "test/repo")))
    (should (null result))))

(ert-deftest forge-extras-test-parse-gh-issue-table-constructs-url ()
  "Parse-gh-issue-table constructs proper GitHub URLs."
  (let* ((table "42\tTest issue\tOpen")
         (result (forge-extras--parse-gh-issue-table table "owner/repo")))
    (should (equal (plist-get (car result) :url) "https://github.com/owner/repo/issues/42"))))

;;;; Orphan GitHub notifications

(ert-deftest forge-extras-test-orphan-notification-type-p ()
  "Recognize GitHub notification types that have no Forge topic."
  (should (forge-extras--orphan-notification-type-p 'checksuite))
  (should-not (forge-extras--orphan-notification-type-p 'issue))
  (should-not (forge-extras--orphan-notification-type-p 'pullreq))
  (should-not (forge-extras--orphan-notification-type-p 'discussion)))

(ert-deftest forge-extras-test-checksuite-actions-url ()
  "Build the fallback Actions URL for a CheckSuite notification."
  (should
   (equal (forge-extras--repository-actions-url "benthamite" "agent-log")
          "https://github.com/benthamite/agent-log/actions")))

(ert-deftest forge-extras-test-normalize-github-notification-type ()
  "Normalize GitHub notification subject types to Forge symbols."
  (should (eq (forge-extras--normalize-github-notification-type "PullRequest")
              'pullreq))
  (should (eq (forge-extras--normalize-github-notification-type "CheckSuite")
              'checksuite))
  (should (eq (forge-extras--normalize-github-notification-type "Issue")
              'issue)))

(ert-deftest forge-extras-test-massage-orphan-checksuite-notification ()
  "Build a Forge notification tuple for a CheckSuite notification."
  (cl-letf (((symbol-function 'forge-get-repository)
             (lambda (_repo &optional _stub _insert)
               (make-instance 'forge-github-repository
                              :id "github.com/benthamite/agent-log"
                              :owner "benthamite"
                              :name "agent-log")))
            ((symbol-function 'forge--object-id)
             (lambda (repoid number)
               (format "%s:%s" repoid number))))
    (let* ((data '((id . "24153295400")
                   (reason . "ci_activity")
                   (updated_at . "2026-06-08T15:22:03Z")
                   (last_read_at . nil)
                   (subject
                    (title . "test workflow run failed for main branch")
                    (type . "CheckSuite")
                    (url . nil))
                   (repository
                    (owner (login . "benthamite"))
                    (name . "agent-log"))))
           (result (forge-extras--massage-orphan-notification data "github.com")))
      (should (equal (nth 1 result)
                     "github.com/benthamite/agent-log:24153295400"))
      (should (null (nth 2 result)))
      (should (eq (nth 4 result) 'checksuite))
      (should (eq (nth 5 result) data)))))

(ert-deftest forge-extras-test-orphan-notification-url-prefers-subject-url ()
  "Use subject.url when GitHub provides one."
  (let ((data '((subject (url . "https://api.github.com/example"))
                (repository
                 (owner (login . "benthamite"))
                 (name . "agent-log")))))
    (should (equal (forge-extras--orphan-notification-url data)
                   "https://api.github.com/example"))))

(ert-deftest forge-extras-test-orphan-notification-url-falls-back-to-actions ()
  "Use the repository Actions page when subject.url is nil."
  (let ((data '((subject (url . nil))
                (repository
                 (owner (login . "benthamite"))
                 (name . "agent-log")))))
    (should (equal (forge-extras--orphan-notification-url data)
                   "https://github.com/benthamite/agent-log/actions"))))

(ert-deftest forge-extras-test-orphan-notification-selected-p-inbox ()
  "Inbox selection includes unread orphan notifications only."
  (let ((unread (make-instance 'forge-notification
                               :type 'checksuite
                               :topic nil
                               :last-read nil))
        (read (make-instance 'forge-notification
                             :type 'checksuite
                             :topic nil
                             :last-read "2026-06-08T15:23:30Z")))
    (should (forge-extras--orphan-notification-selected-p
             unread '(unread pending)))
    (should-not (forge-extras--orphan-notification-selected-p
                 read '(unread pending)))))

(ert-deftest forge-extras-test-orphan-notification-selected-p-all ()
  "All selection includes read and unread orphan notifications."
  (let ((read (make-instance 'forge-notification
                             :type 'checksuite
                             :topic nil
                             :last-read "2026-06-08T15:23:30Z")))
    (should (forge-extras--orphan-notification-selected-p
             read '(unread pending done)))))

(ert-deftest forge-extras-test-orphan-notification-display-title ()
  "Format a concise display title for orphan notifications."
  (let ((notif (make-instance 'forge-notification
                              :type 'checksuite
                              :title "test workflow run failed for main branch"
                              :reason 'ci_activity)))
    (should (equal (forge-extras--orphan-notification-display-title notif)
                   "CI: test workflow run failed for main branch"))))

(ert-deftest forge-extras-test-visit-orphan-notification-browses-url ()
  "Visit orphan notifications by browsing their stored URL."
  (let ((visited nil)
        (synced nil)
        (notif (make-instance 'forge-notification
                              :type 'checksuite
                              :topic nil
                              :url "https://github.com/benthamite/agent-log/actions")))
    (cl-letf (((symbol-function 'browse-url)
               (lambda (url &rest _args)
                 (setq visited url)))
              ((symbol-function 'forge-extras-sync-orphan-read-status)
               (lambda (arg)
                 (setq synced arg))))
      (forge-extras-visit-orphan-notification notif)
      (should (equal visited "https://github.com/benthamite/agent-log/actions"))
      (should (eq synced notif)))))

(ert-deftest forge-extras-test-insert-orphan-notification-remaps-visit ()
  "Orphan notification sections have a RET visitor."
  (let ((notif (make-instance 'forge-notification
                              :id "github.com/benthamite/agent-log:24153295400"
                              :repository "github.com/benthamite/agent-log"
                              :type 'checksuite
                              :topic nil
                              :title "test workflow run failed for main branch"
                              :last-read "2026-06-08T15:23:30Z"
                              :url "https://github.com/benthamite/agent-log/actions")))
    (with-temp-buffer
      (magit-section-mode)
      (let ((inhibit-read-only t))
        (forge-extras-insert-orphan-notification notif))
      (goto-char (point-min))
      (let ((section (magit-current-section)))
        (should (eq (oref section type) 'notification))
        (should (eq (oref section value) notif))
        (should (eq (symbol-value (oref section keymap))
                    forge-extras-orphan-notification-section-map))
        (should (eq (lookup-key (symbol-value (oref section keymap))
                                [remap magit-visit-thing])
                    #'forge-extras-visit-orphan-notification))))))

(ert-deftest forge-extras-test-magit-visit-thing-visits-existing-orphan-section ()
  "Existing orphan notification sections visit through `magit-visit-thing'."
  (let ((visited nil)
        (notif (make-instance 'forge-notification
                              :id "github.com/benthamite/agent-log:24153295400"
                              :repository "github.com/benthamite/agent-log"
                              :type 'checksuite
                              :topic nil
                              :title "test workflow run failed for main branch"
                              :last-read "2026-06-08T15:23:30Z"
                              :url "https://github.com/benthamite/agent-log/actions")))
    (with-temp-buffer
      (magit-section-mode)
      (let ((inhibit-read-only t))
        (magit-insert-section (notification notif)
          (insert "CI: test workflow run failed for main branch\n")))
      (goto-char (point-min))
      (cl-letf (((symbol-function 'browse-url)
                 (lambda (url &rest _args)
                   (setq visited url)))
                ((symbol-function 'derived-mode-p)
                 (lambda (&rest modes)
                   (memq 'forge-notifications-mode modes))))
        (magit-visit-thing)
        (should (equal visited "https://github.com/benthamite/agent-log/actions"))))))

(ert-deftest forge-extras-test-sync-orphan-read-status-calls-thread-api ()
  "Mark orphan notifications read through the notification thread API."
  (let ((called nil)
        (notif (make-instance 'forge-notification
                              :type 'checksuite
                              :topic nil
                              :thread-id "24153295400"
                              :last-read nil)))
    (cl-letf (((symbol-function 'forge-current-notification)
               (lambda (&optional _demand) notif))
              ((symbol-function 'forge-get-repository)
               (lambda (_notif) 'repo))
              ((symbol-function 'forge--rest)
               (lambda (_repo method path _data &rest _args)
                 (setq called (list method path)))))
      (forge-extras-sync-orphan-read-status)
      (should (equal called
                     '("PATCH" "/notifications/threads/24153295400"))))))

;;;; Parse issue fields (GraphQL)

(ert-deftest forge-extras-test-dns-probe-missing-default-directory ()
  "The DNS probe starts even when the current buffer's directory is gone."
  (let ((default-directory "/nonexistent-forge-extras-test-directory/")
        (forge-extras-dns-probe-timeout 5)
        resolved)
    (cl-letf (((symbol-function 'forge-extras--dns-probe-command)
               (lambda (_host) '("sh" "-c" "echo 192.0.2.1"))))
      (forge-extras--call-when-host-resolves
       "api.github.com" (lambda () (setq resolved t)))
      (with-timeout (5 nil)
        (while (not resolved)
          (accept-process-output nil 0.05))))
    (should resolved)))

(ert-deftest forge-extras-test-parse-issue-fields-basic ()
  "Parse a complete issue fields response with status and effort."
  (let* ((forge-extras-project-number 1)
         (raw
          `((data
             (repository
              (issue
               (id . "I_abc123")
               (title . "Fix the widget")
               (assignees (nodes ((login . "alice")) ((login . "bob"))))
               (labels (nodes ((name . "bug")) ((name . "urgent"))))
               (projectItems
                (nodes
                 ((project (number . 1))
                  (id . "PVTI_item1")
                  (fieldValues
                   (nodes
                    ((field (name . "Status") (id . "FID_status"))
                     (singleSelectValue . "In Progress")
                     (optionId . "OPT_inprog"))
                    ((field (name . "Estimate") (id . "FID_estimate"))
                     (numberValue . 5)))))))))))))
    (let ((result (forge-extras-gh-parse-issue-fields raw)))
      (should (equal (plist-get result :issue-node-id) "I_abc123"))
      (should (equal (plist-get result :title) "Fix the widget"))
      (should (equal (plist-get result :assignees) '("alice" "bob")))
      (should (equal (plist-get result :labels) '("bug" "urgent")))
      (should (equal (plist-get result :effort) 5))
      (should (equal (plist-get result :status) "In Progress"))
      (should (equal (plist-get result :project-item-id) "PVTI_item1"))
      (should (equal (plist-get result :status-field-id) "FID_status"))
      (should (equal (plist-get result :selected-status-option-id) "OPT_inprog")))))

(ert-deftest forge-extras-test-parse-issue-fields-no-matching-project ()
  "Return nil project fields when no project matches the configured number."
  (let* ((forge-extras-project-number 99)
         (raw
          `((data
             (repository
              (issue
               (id . "I_abc123")
               (title . "Orphan issue")
               (assignees (nodes))
               (labels (nodes))
               (projectItems
                (nodes
                 ((project (number . 1))
                  (id . "PVTI_item1")
                  (fieldValues (nodes)))))))))))
    (let ((result (forge-extras-gh-parse-issue-fields raw)))
      (should (equal (plist-get result :issue-node-id) "I_abc123"))
      (should (equal (plist-get result :title) "Orphan issue"))
      (should (null (plist-get result :project-item-id)))
      (should (null (plist-get result :status)))
      (should (null (plist-get result :effort))))))

(ert-deftest forge-extras-test-parse-issue-fields-empty-field-values ()
  "Handle a matching project item that has no field values."
  (let* ((forge-extras-project-number 5)
         (raw
          `((data
             (repository
              (issue
               (id . "I_xyz")
               (title . "Empty fields")
               (assignees (nodes))
               (labels (nodes))
               (projectItems
                (nodes
                 ((project (number . 5))
                  (id . "PVTI_item5")
                  (fieldValues (nodes)))))))))))
    (let ((result (forge-extras-gh-parse-issue-fields raw)))
      (should (equal (plist-get result :project-item-id) "PVTI_item5"))
      (should (null (plist-get result :status)))
      (should (null (plist-get result :effort))))))

;;;; Parse project fields

(ert-deftest forge-extras-test-parse-project-fields-basic ()
  "Parse a standard project fields response into cons cells."
  (let* ((raw
          `((data
             (node
              (fields
               (nodes ((name . "Title") (id . "FID_1"))
                      ((name . "Status") (id . "FID_2"))
                      ((name . "Estimate") (id . "FID_3")))))))))
    (let ((result (forge-extras-gh-parse-project-fields raw)))
      (should (= (length result) 3))
      (should (equal (car result) '("Title" . "FID_1")))
      (should (equal (cadr result) '("Status" . "FID_2")))
      (should (equal (caddr result) '("Estimate" . "FID_3"))))))

(ert-deftest forge-extras-test-parse-project-fields-empty-nodes ()
  "Return nil when field nodes list is empty."
  (should (null (forge-extras-gh-parse-project-fields '((data (node (fields (nodes)))))))))

(ert-deftest forge-extras-test-parse-project-fields-missing-data ()
  "Return nil when the response has no data key."
  (should (null (forge-extras-gh-parse-project-fields '((errors . "something"))))))

(ert-deftest forge-extras-test-parse-project-fields-missing-node ()
  "Return nil when data has no node key."
  (should (null (forge-extras-gh-parse-project-fields '((data (other . "stuff")))))))

;;;; Get field property value

(ert-deftest forge-extras-test-get-field-property-value-single-pair ()
  "Extract value from a single cons pair when key matches."
  (should (equal (forge-extras--get-field-property-value '(name . "Status") 'name)
                 "Status")))

(ert-deftest forge-extras-test-get-field-property-value-single-pair-mismatch ()
  "Return nil from a single cons pair when key does not match."
  (should (null (forge-extras--get-field-property-value '(name . "Status") 'id))))

(ert-deftest forge-extras-test-get-field-property-value-alist ()
  "Extract value from an alist by key."
  (let ((alist '((name . "Status") (id . "FID_42"))))
    (should (equal (forge-extras--get-field-property-value alist 'name) "Status"))
    (should (equal (forge-extras--get-field-property-value alist 'id) "FID_42"))))

(ert-deftest forge-extras-test-get-field-property-value-alist-missing-key ()
  "Return nil from an alist when key is absent."
  (should (null (forge-extras--get-field-property-value '((name . "Status") (id . "FID_42")) 'color))))

(ert-deftest forge-extras-test-get-field-property-value-nil ()
  "Return nil when field-obj is nil."
  (should (null (forge-extras--get-field-property-value nil 'name))))

;;;; Parse project items

(ert-deftest forge-extras-test-parse-project-items-basic ()
  "Parse a response with one open issue and extract fields."
  (let* ((raw
          `((data
             (node
              (items
               (pageInfo (hasNextPage . :json-false) (endCursor . "cur1"))
               (nodes
                ((content
                  (__typename . "Issue")
                  (state . "OPEN")
                  (repository (nameWithOwner . "owner/repo"))
                  (number . 42)
                  (title . "Fix bug")
                  (url . "https://github.com/owner/repo/issues/42"))
                 (fieldValues
                  (nodes
                   ((field (name . "Status"))
                    (singleSelectValue . "Todo"))
                   ((field (name . "Estimate"))
                    (numberValue . 3))))))))))))
    (let* ((result (forge-extras--parse-project-items raw))
           (items (car result))
           (page-info (cdr result))
           (item (car items)))
      (should (= (length items) 1))
      (should (equal (plist-get item :type) 'issue))
      (should (equal (plist-get item :number) 42))
      (should (equal (plist-get item :title) "Fix bug"))
      (should (equal (plist-get item :url) "https://github.com/owner/repo/issues/42"))
      (should (equal (plist-get item :repo) "owner/repo"))
      (should (equal (plist-get item :state) "OPEN"))
      (should (equal (plist-get item :status) "Todo"))
      (should (equal (plist-get item :estimate) 3))
      (should (equal (cdr (assoc 'hasNextPage page-info)) :json-false))
      (should (equal (cdr (assoc 'endCursor page-info)) "cur1")))))

(ert-deftest forge-extras-test-parse-project-items-filters-closed ()
  "Filter out closed issues when include-closed-p is nil."
  (let* ((raw
          `((data
             (node
              (items
               (pageInfo (hasNextPage . :json-false))
               (nodes
                ((content (__typename . "Issue") (state . "OPEN")
                          (repository (nameWithOwner . "o/r"))
                          (number . 1) (title . "Open") (url . "u1"))
                 (fieldValues (nodes)))
                ((content (__typename . "Issue") (state . "CLOSED")
                          (repository (nameWithOwner . "o/r"))
                          (number . 2) (title . "Closed") (url . "u2"))
                 (fieldValues (nodes))))))))))
    (let* ((result (forge-extras--parse-project-items raw nil nil))
           (items (car result)))
      (should (= (length items) 1))
      (should (= (plist-get (car items) :number) 1)))))

(ert-deftest forge-extras-test-parse-project-items-includes-closed ()
  "Include closed issues when include-closed-p is non-nil."
  (let* ((raw
          `((data
             (node
              (items
               (pageInfo (hasNextPage . :json-false))
               (nodes
                ((content (__typename . "Issue") (state . "OPEN")
                          (repository (nameWithOwner . "o/r"))
                          (number . 1) (title . "Open") (url . "u1"))
                 (fieldValues (nodes)))
                ((content (__typename . "Issue") (state . "CLOSED")
                          (repository (nameWithOwner . "o/r"))
                          (number . 2) (title . "Closed") (url . "u2"))
                 (fieldValues (nodes))))))))))
    (let* ((result (forge-extras--parse-project-items raw nil t))
           (items (car result)))
      (should (= (length items) 2)))))

(ert-deftest forge-extras-test-parse-project-items-filters-by-repo ()
  "Filter items to a specific repository."
  (let* ((raw
          `((data
             (node
              (items
               (pageInfo (hasNextPage . :json-false))
               (nodes
                ((content (__typename . "Issue") (state . "OPEN")
                          (repository (nameWithOwner . "owner/repo-a"))
                          (number . 1) (title . "A") (url . "u1"))
                 (fieldValues (nodes)))
                ((content (__typename . "Issue") (state . "OPEN")
                          (repository (nameWithOwner . "owner/repo-b"))
                          (number . 2) (title . "B") (url . "u2"))
                 (fieldValues (nodes))))))))))
    (let* ((result (forge-extras--parse-project-items raw "owner/repo-a"))
           (items (car result)))
      (should (= (length items) 1))
      (should (equal (plist-get (car items) :repo) "owner/repo-a")))))

(ert-deftest forge-extras-test-parse-project-items-pull-request ()
  "Parse PullRequest items and filter merged PRs when not including closed."
  (let* ((raw
          `((data
             (node
              (items
               (pageInfo (hasNextPage . :json-false))
               (nodes
                ((content (__typename . "PullRequest") (state . "OPEN")
                          (repository (nameWithOwner . "o/r"))
                          (number . 10) (title . "Open PR") (url . "u1"))
                 (fieldValues (nodes)))
                ((content (__typename . "PullRequest") (state . "MERGED")
                          (repository (nameWithOwner . "o/r"))
                          (number . 11) (title . "Merged PR") (url . "u2"))
                 (fieldValues (nodes))))))))))
    (let* ((result (forge-extras--parse-project-items raw nil nil))
           (items (car result)))
      (should (= (length items) 1))
      (should (equal (plist-get (car items) :type) 'pullreq))
      (should (= (plist-get (car items) :number) 10)))))

(ert-deftest forge-extras-test-parse-project-items-empty-response ()
  "Return empty items and nil page-info for a nil response."
  (let* ((result (forge-extras--parse-project-items nil)))
    (should (null (car result)))
    (should (null (cdr result)))))

(ert-deftest forge-extras-test-parse-project-items-skips-non-issue-types ()
  "Skip items whose __typename is not Issue or PullRequest."
  (let* ((raw
          `((data
             (node
              (items
               (pageInfo (hasNextPage . :json-false))
               (nodes
                ((content (__typename . "DraftIssue") (state . "OPEN")
                          (repository (nameWithOwner . "o/r"))
                          (number . 1) (title . "Draft") (url . "u1"))
                 (fieldValues (nodes))))))))))
    (let* ((result (forge-extras--parse-project-items raw))
           (items (car result)))
      (should (= (length items) 0)))))

;;;; Parse project status options

(ert-deftest forge-extras-test-parse-project-status-options-basic ()
  "Parse status options into (name . id) cons cells."
  (let* ((raw
          `((data
             (node
              (options ((name . "Todo") (id . "OPT_1"))
                       ((name . "In Progress") (id . "OPT_2"))
                       ((name . "Done") (id . "OPT_3"))))))))
    (let ((result (forge-extras--parse-project-status-options raw)))
      (should (= (length result) 3))
      (should (equal (car result) '("Todo" . "OPT_1")))
      (should (equal (cadr result) '("In Progress" . "OPT_2")))
      (should (equal (caddr result) '("Done" . "OPT_3"))))))

(ert-deftest forge-extras-test-parse-project-status-options-empty ()
  "Return nil when options list is empty."
  (should (null (forge-extras--parse-project-status-options '((data (node (options))))))))

(ert-deftest forge-extras-test-parse-project-status-options-missing-data ()
  "Return nil when the response has no data key."
  (should (null (forge-extras--parse-project-status-options '((errors . "bad"))))))

(ert-deftest forge-extras-test-parse-project-status-options-missing-node ()
  "Return nil when data has no node key."
  (should (null (forge-extras--parse-project-status-options '((data (other . "stuff")))))))

(ert-deftest forge-extras-test-parse-project-status-options-single ()
  "Parse a response with a single status option."
  (let* ((raw
          `((data
             (node
              (options ((name . "Backlog") (id . "OPT_only"))))))))
    (let ((result (forge-extras--parse-project-status-options raw)))
      (should (= (length result) 1))
      (should (equal (car result) '("Backlog" . "OPT_only"))))))

;;;; Asynchronous notification pull

(ert-deftest forge-extras-test-pull-in-progress-p ()
  "A pull counts as running until the stale limit passes."
  (let ((forge-extras-pull-notifications-stale-seconds 300))
    (let ((forge-extras--pull-started nil))
      (should-not (forge-extras--pull-in-progress-p)))
    (let ((forge-extras--pull-started (current-time)))
      (should (forge-extras--pull-in-progress-p)))
    (let ((forge-extras--pull-started (time-subtract (current-time) 400)))
      (should-not (forge-extras--pull-in-progress-p)))))

(ert-deftest forge-extras-test-pull-notifications-now-clears-guard-on-failure ()
  "An error or quit while starting the pull releases the guard."
  (dolist (signal '(error quit))
    (let ((forge-extras--pull-started nil)
          (elfeed-extras-auto-update-in-process nil)
          (debug-on-quit t))
      (cl-letf (((symbol-function 'forge-extras--pull-notifications-async)
                 (lambda (&rest _) (signal signal (list "boom")))))
        (forge-extras--pull-notifications-now)
        (should-not forge-extras--pull-started)))))

(ert-deftest forge-extras-test-pull-failed-reports-scheduled-pull ()
  "A failed pull is reported under the scheduled job that started it."
  (require 'simple-extras)
  (let (reported)
    (cl-letf (((symbol-function 'simple-extras-scheduled-job-failed)
               (lambda (job err) (push (cons job (error-message-string err)) reported))))
      (let ((forge-extras--pull-job 'forge-extras-pull-notifications))
        (forge-extras--pull-failed '(ghub-http-error 502 "Bad Gateway") nil nil nil))
      (let ((forge-extras--pull-job nil))
        (forge-extras--pull-failed '(error "not scheduled"))))
    (should (equal (length reported) 1))
    (should (eq (caar reported) 'forge-extras-pull-notifications))))

(ert-deftest forge-extras-test-pull-notifications-keeps-the-scheduled-job ()
  "The job running when the pull is asked for is kept past the DNS probe."
  (require 'simple-extras)
  (let ((forge-extras--pull-started nil)
        (forge-extras--pull-job nil)
        (elfeed-extras-auto-update-in-process nil)
        pending)
    (cl-letf (((symbol-function 'forge-extras--call-when-host-resolves)
               (lambda (_host callback) (setq pending callback)))
              ((symbol-function 'forge-extras--pull-notifications-async) #'ignore))
      (let ((simple-extras-scheduled-job-current 'forge-extras-pull-notifications))
        (forge-extras-pull-notifications))
      (funcall pending)
      (should (eq forge-extras--pull-job 'forge-extras-pull-notifications)))))

(ert-deftest forge-extras-test-scheduled-graphql-failure-is-reported ()
  "A GraphQL request a scheduled job started without an errorback reports its failure."
  (require 'simple-extras)
  (let (reported)
    (cl-letf (((symbol-function 'simple-extras-scheduled-job-failed)
               (lambda (job err) (push (cons job (error-message-string err)) reported))))
      (let ((scheduled (ghub--make-graphql-req))
            (own-errorback (ghub--make-graphql-req :errorback #'ignore))
            (unscheduled (ghub--make-graphql-req)))
        (let ((simple-extras-scheduled-job-current 'tlon-pull-issues-in-all-repos))
          (forge-extras--tag-scheduled-request scheduled)
          (forge-extras--tag-scheduled-request own-errorback))
        (forge-extras--tag-scheduled-request unscheduled)
        (dolist (req (list scheduled own-errorback unscheduled))
          (forge-extras--report-scheduled-request-failure
           req '(((message . "Could not resolve to a Repository")))))))
    (should (equal (mapcar #'car reported) '(tlon-pull-issues-in-all-repos)))
    (should (string-match-p "Could not resolve" (cdar reported)))
    (should (advice-member-p #'forge-extras--tag-scheduled-request 'ghub--graphql-retrieve))
    (should (advice-member-p #'forge-extras--report-scheduled-request-failure
                             'ghub--graphql-handle-failure))))

(ert-deftest forge-extras-test-pull-notifications-now-skips-when-running ()
  "No second pull starts while one is in progress."
  (let ((forge-extras--pull-started (current-time))
        (forge-extras-pull-notifications-stale-seconds 300)
        (called nil))
    (cl-letf (((symbol-function 'forge-extras--pull-notifications-async)
               (lambda (&rest _) (setq called t))))
      (forge-extras--pull-notifications-now)
      (should-not called))))

(ert-deftest forge-extras-test-pull-notifications-async-wires-stages ()
  "The pipeline stores the fetched topics and calls the final callback."
  (let ((rest-args nil) (stored nil) (finished nil))
    (cl-letf (((symbol-function 'forge--get-forge-host)
               (lambda (&rest _)
                 '("github.com" "api.github.com" "github.com"
                   forge-github-repository)))
              ((symbol-function 'forge--ghub-notifications-since)
               (lambda (_forge) nil))
              ((symbol-function 'forge--rest)
               (lambda (host method resource params &rest keys)
                 (setq rest-args (list host method resource params
                                       (plist-get keys :unpaginate)))
                 (funcall (plist-get keys :callback) '(n1 n2) nil nil nil)))
              ((symbol-function 'forge-extras--resolve-notification-repositories)
               (lambda (_apihost _githost _data callback)
                 (funcall callback '((("o" . "r") . "ID")))))
              ((symbol-function 'forge-extras--massage-notifications)
               (lambda (data _githost ids)
                 (should (equal ids '((("o" . "r") . "ID"))))
                 (mapcar #'symbol-name data)))
              ((symbol-function 'forge-extras--fetch-notification-topics)
               (lambda (_apihost notifs callback _errorback)
                 (funcall callback notifs '(t1 t2))))
              ((symbol-function 'forge--ghub-update-notifications)
               (lambda (notifs topics initial)
                 (setq stored (list notifs topics initial))))
              ((symbol-function 'forge-refresh-buffer) #'ignore))
      (forge-extras--pull-notifications-async
       "github.com" (lambda () (setq finished t)) #'error))
    (should (equal rest-args
                   '("api.github.com" "GET" "/notifications" ((all . t)) t)))
    (should (equal stored '(("n1" "n2") (t1 t2) t)))
    (should finished)))

(ert-deftest forge-extras-test-pull-notifications-async-reports-stage-errors ()
  "An error inside a callback stage reaches the errorback."
  (let ((reported nil))
    (cl-letf (((symbol-function 'forge--get-forge-host)
               (lambda (&rest _)
                 '("github.com" "api.github.com" "github.com"
                   forge-github-repository)))
              ((symbol-function 'forge--ghub-notifications-since)
               (lambda (_forge) "2026-01-01T00:00:00Z"))
              ((symbol-function 'forge--rest)
               (lambda (_host _method _resource params &rest keys)
                 (should (equal params
                                '((all . t) (since . "2026-01-01T00:00:00Z"))))
                 (funcall (plist-get keys :callback) nil)))
              ((symbol-function 'forge-extras--resolve-notification-repositories)
               (lambda (&rest _) (error "Stage failed"))))
      (forge-extras--pull-notifications-async
       "github.com" (lambda () (ert-fail "callback ran"))
       (lambda (err &rest _) (setq reported err))))
    (should (equal reported '(error "Stage failed")))))

(ert-deftest forge-extras-test-unknown-notification-repositories ()
  "Only distinct repositories absent from the database are returned."
  (let ((data '(((repository (owner (login . "a")) (name . "known")))
                ((repository (owner (login . "b")) (name . "new")))
                ((repository (owner (login . "b")) (name . "new"))))))
    (cl-letf (((symbol-function 'forge-get-repository)
               (lambda (spec _remote demand)
                 (should (eq demand :known?))
                 (and (equal (nth 2 spec) "known") 'repo))))
      (should (equal (forge-extras--unknown-notification-repositories
                      "github.com" data)
                     '(("b" . "new")))))))

(ert-deftest forge-extras-test-resolve-notification-repositories ()
  "Unknown repositories are resolved with one query each, failures as nil."
  (let ((data '(((repository (owner (login . "a")) (name . "ok")))
                ((repository (owner (login . "a")) (name . "gone")))))
        (queries nil)
        (result 'unset)
        (forge-extras--query-active nil))
    (cl-letf (((symbol-function 'forge-get-repository) (lambda (&rest _) nil))
              ((symbol-function 'forge--query)
               (lambda (_host _query variables &rest keys)
                 (push variables queries)
                 (if (equal (alist-get 'name variables) "ok")
                     (funcall (plist-get keys :callback)
                              '((repository (id . "R_ok"))))
                   (funcall (plist-get keys :errorback) '(errors))))))
      (forge-extras--resolve-notification-repositories
       "api.github.com" "github.com" data (lambda (ids) (setq result ids))))
    (should (= (length queries) 2))
    (should (equal (assoc '("a" . "ok") result) '(("a" . "ok") . "R_ok")))
    (should (equal (assoc '("a" . "gone") result) '(("a" . "gone") . nil)))))

(ert-deftest forge-extras-test-resolve-notification-repositories-none ()
  "With nothing to resolve the callback runs at once with nil."
  (let ((result 'unset))
    (cl-letf (((symbol-function 'forge-get-repository) (lambda (&rest _) 'repo))
              ((symbol-function 'forge--query)
               (lambda (&rest _) (ert-fail "queried"))))
      (forge-extras--resolve-notification-repositories
       "api.github.com" "github.com"
       '(((repository (owner (login . "a")) (name . "r"))))
       (lambda (ids) (setq result ids))))
    (should (null result))))

(ert-deftest forge-extras-test-massage-notifications-serves-ids ()
  "Massaging reads repository ids from the resolved alist."
  (cl-letf (((symbol-function 'forge--ghub-massage-notification)
             (lambda (datum _githost)
               (let-alist datum
                 (ghub-repository-id .owner .name :host "api.github.com")))))
    (should (equal (forge-extras--massage-notifications
                    '(((owner . "a") (name . "r"))) "github.com"
                    '((("a" . "r") . "R_1")))
                   '("R_1")))
    (should-error (forge-extras--massage-notifications
                   '(((owner . "a") (name . "r"))) "github.com" nil))))

(ert-deftest forge-extras-test-fetch-notification-topics-batches ()
  "Topics are fetched in batches of 50 and concatenated."
  (let* ((notifs (mapcar (lambda (i)
                           (let ((alias (intern (format "_n%d" i))))
                             (list alias (format "id%d" i)
                                   (list (list alias 'repository)))))
                         (number-sequence 1 60)))
         (queries nil)
         (result nil)
         (forge-extras--query-active nil))
    (cl-letf (((symbol-function 'forge--query)
               (lambda (_host query _variables &rest keys)
                 (push query queries)
                 (funcall (plist-get keys :callback)
                          (cons 'data (list (list (caar (cadr query)) 'topic)))))))
      (forge-extras--fetch-notification-topics
       "api.github.com" notifs
       (lambda (n topics) (setq result (list n topics)))
       (lambda (&rest _) (ert-fail "errorback ran"))))
    (should (= (length queries) 2))
    (should (= (length (cdr (cadr queries))) 50))
    (should (= (length (cdr (car queries))) 10))
    (should (eq (car result) notifs))
    (should (equal (cadr result) '((_n1 topic) (_n51 topic))))))

(ert-deftest forge-extras-test-fetch-notification-topics-retries-not-found ()
  "A NOT_FOUND alias is dropped and the batch retried."
  (let ((notifs '((_a "ida" ((_a repository))) (_b "idb" ((_b repository)))))
        (attempts nil)
        (result nil)
        (forge-extras--query-active nil))
    (cl-letf (((symbol-function 'forge--query)
               (lambda (_host query _variables &rest keys)
                 (push (mapcar #'caar (cdr query)) attempts)
                 (if (memq '_b (car attempts))
                     (funcall (plist-get keys :errorback)
                              '(errors ((type . "NOT_FOUND") (path "_b"))))
                   (funcall (plist-get keys :callback) '(data (_a topic)))))))
      (forge-extras--fetch-notification-topics
       "api.github.com" notifs
       (lambda (_n topics) (setq result topics))
       (lambda (&rest _) (ert-fail "errorback ran"))))
    (should (equal (nreverse attempts) '((_a _b) (_a))))
    (should (equal result '((_a topic))))))

(ert-deftest forge-extras-test-fetch-notification-topics-gives-up ()
  "Errors without NOT_FOUND aliases reach the errorback."
  (let ((reported nil)
        (forge-extras--query-active nil))
    (cl-letf (((symbol-function 'forge--query)
               (lambda (_host _query _variables &rest keys)
                 (funcall (plist-get keys :errorback)
                          '(errors ((type . "RATE_LIMITED")))))))
      (forge-extras--fetch-notification-topics
       "api.github.com" '((_a "ida" ((_a repository))))
       (lambda (&rest _) (ert-fail "callback ran"))
       (lambda (errors &rest _) (setq reported errors))))
    (should (equal reported '(errors ((type . "RATE_LIMITED")))))))

(ert-deftest forge-extras-test-not-found-aliases ()
  "Aliases are extracted from NOT_FOUND GraphQL errors only."
  (should (equal (forge-extras--not-found-aliases
                  '(errors ((type . "NOT_FOUND") (path "_x"))
                           ((type . "FORBIDDEN") (path "_y"))
                           ((type . "NOT_FOUND"))))
                 '(_x))))

(ert-deftest forge-extras-test-when-query-idle-defers ()
  "A query issued while another waits is deferred, not dropped."
  (let ((ran nil) (scheduled nil))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (&rest args) (setq scheduled args))))
      (let ((forge-extras--query-active t))
        (forge-extras--when-query-idle (lambda () (setq ran t))))
      (should-not ran)
      (should (= (car scheduled) 1))
      (let ((forge-extras--query-active nil))
        (forge-extras--when-query-idle (lambda () (setq ran t))))
      (should ran))))

(ert-deftest forge-extras-test-read-json-buffer ()
  "JSON output is parsed into lists and alists keyed by symbols."
  (with-temp-buffer
    (insert "[{\"id\": \"1\", \"subject\": {\"type\": \"Issue\"}}]")
    (should (equal (forge-extras--read-json-buffer (current-buffer))
                   '(((id . "1") (subject (type . "Issue"))))))))

(provide 'forge-extras-test)
;;; forge-extras-test.el ends here
