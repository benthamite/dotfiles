;;; gptel-extras-test.el --- Tests for gptel-extras -*- lexical-binding: t -*-

;; Tests for pure and near-pure helper functions in gptel-extras.el.

;;; Code:

(require 'ert)
(require 'gptel-extras)
(require 'gptel-anthropic)

(defvar tlon-languages-properties)

;;;; Model discovery

(defvar gptel-extras-test-model nil)

(ert-deftest gptel-extras-test-model-release-order ()
  "Prefer numeric release versions over dates, aliases, and previews."
  (let ((models '((:id "claude-opus-4-9-20261231")
                  (:id "claude-opus-4-10")
                  (:id "claude-opus-5")
                  (:id "claude-opus-5-1-preview")
                  (:id "claude-opus-99-latest")
                  (:id "claude-sonnet-99"))))
    (should (equal (plist-get (gptel-extras--latest-model "opus" models) :id)
                   "claude-opus-5"))
    (should (equal (plist-get (gptel-extras--latest-model "opus" (seq-take models 2)) :id)
                   "claude-opus-4-10")))
  (should (equal
           (plist-get (gptel-extras--latest-model
                       "haiku" '((:id "claude-haiku-4-5")
                                 (:id "claude-haiku-4-5-20251001"))) :id)
           "claude-haiku-4-5-20251001"))
  (should-error (gptel-extras--latest-model "opus" '((:id "unknown")))))

(ert-deftest gptel-extras-test-model-pagination ()
  "Publish only after the final page, and reject repeated cursors."
  (let (published fetched)
    (cl-letf (((symbol-function 'gptel-extras--fetch-model-page)
               (lambda (&rest args) (setq fetched args)))
              ((symbol-function 'gptel-extras--publish-models)
               (lambda (_backend models) (setq published models))))
      (gptel-extras--receive-model-page
       'backend "test" '(:data ((:id "first")) :has_more t :last_id "first") nil nil)
      (should-not published)
      (should (equal fetched '(backend "test" "first" ((:id "first")) ("first"))))
      (gptel-extras--receive-model-page
       'backend "test" '(:data ((:id "second")) :has_more nil)
       '((:id "first")) '("first"))
      (should (equal published '((:id "first") (:id "second"))))
      (should-error
       (gptel-extras--receive-model-page
        'backend "test" '(:data nil :has_more t :last_id "first") nil '("first")))
      (should-error
       (gptel-extras--receive-model-page 'backend "test" '(:error "bad") nil nil)))))

(ert-deftest gptel-extras-test-model-publish-and-request ()
  "Publish concrete registered models and serialize the selected request ID."
  (let* ((gptel-backend (gptel--make-anthropic :name "Claude" :models '(old)))
         (gptel-extras-model-bindings '((gptel-extras-test-model . claude-sonnet-latest)))
         (gptel-extras-test-model nil)
         (claude-opus-latest nil) (claude-sonnet-latest nil) (claude-haiku-latest nil)
         (gptel-extras-model-discovery-status nil)
         (gptel-extras-model-discovery-time nil)
         (models '((:id "claude-opus-99") (:id "claude-sonnet-99")
                   (:id "claude-haiku-99")))
         (model (intern "claude-sonnet-99"))
         (original (symbol-plist model)))
    (unwind-protect
        (progn
          (put model :input-cost 123)
          (with-temp-buffer
            (setq-local gptel-extras-test-model 'pinned)
            (gptel-extras--publish-models gptel-backend models)
            (should (eq gptel-extras-test-model 'pinned))
            (should (eq (default-value 'gptel-extras-test-model) model)))
          (should (eq gptel-extras-model-discovery-status 'ready))
          (should (= (get model :input-cost) 123))
          (let ((gptel-model claude-sonnet-latest)
                (gptel-use-tools nil))
            (gptel--sanitize-model)
            (should (eq gptel-model model))
            (should (equal (plist-get (gptel--request-data gptel-backend nil) :model)
                           "claude-sonnet-99"))))
      (setplist model original))))

(ert-deftest gptel-extras-test-model-failure-blocks-fallback ()
  "A failed refresh cannot silently select gptel's first backend model."
  (let ((gptel-backend (gptel--make-anthropic :name "Claude" :models '(old)))
        (gptel-extras-model-bindings '((gptel-extras-test-model . claude-sonnet-latest)))
        (gptel-extras-test-model 'old)
        (claude-opus-latest 'old) (claude-sonnet-latest 'old) (claude-haiku-latest 'old)
        (gptel-extras-model-discovery-status 'ready))
    (cl-letf (((symbol-function 'display-warning) #'ignore))
      (gptel-extras--model-discovery-failed "offline"))
    (should-not claude-sonnet-latest)
    (let ((gptel-model gptel-extras-test-model))
      (should-error (gptel-extras--require-discovered-model) :type 'user-error))
    (let ((gptel-model 'explicit-pin))
      (should-not (gptel-extras--require-discovered-model)))))

(ert-deftest gptel-extras-test-model-missing-family-is-atomic ()
  "Incomplete discovery leaves every alias untouched before failure handling."
  (let ((claude-opus-latest 'old-opus)
        (claude-sonnet-latest 'old-sonnet)
        (claude-haiku-latest 'old-haiku))
    (should-error (gptel-extras--publish-models
                   nil '((:id "claude-opus-99") (:id "claude-sonnet-99"))))
    (should (eq claude-opus-latest 'old-opus))
    (should (eq claude-sonnet-latest 'old-sonnet))))

(ert-deftest gptel-extras-test-model-timer-idempotent ()
  "Re-enabling replaces the daily timer, and disabling removes it."
  (let ((gptel-extras--model-timer nil)
        (gptel-extras--model-process nil)
        (gptel-extras-model-discovery-mode nil)
        (gptel-extras-model-bindings nil)
        timers cancelled)
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (time repeat function)
                 (should (= time 0)) (should (= repeat 86400))
                 (should (eq function #'gptel-extras-refresh-models))
                 (let ((timer (timer-create))) (push timer timers) timer)))
              ((symbol-function 'cancel-timer)
               (lambda (timer) (push timer cancelled))))
      (unwind-protect
          (progn
            (gptel-extras-model-discovery-mode 1)
            (gptel-extras-model-discovery-mode 1)
            (should (= (length cancelled) 1))
            (gptel-extras-model-discovery-mode -1)
            (should (= (length cancelled) 2))
            (should-not gptel-extras--model-timer)
            (let ((gptel-model 'gptel-extras-model-unavailable))
              (should-error (gptel--sanitize-model) :type 'user-error)))
        (advice-remove 'gptel--sanitize-model
                       #'gptel-extras--require-discovered-model)))))

(ert-deftest gptel-extras-test-model-managed-backend-refresh ()
  "Refresh a secondary backend and reject old selections after failure."
  (let* ((backend (gptel--make-anthropic :name "Claude-thinking" :models '(old)))
         (gptel--known-backends `(("Claude-thinking" . ,backend)))
         (gptel-extras-model-bindings nil)
         (gptel-extras-model-backend-bindings '(("Claude-thinking" . claude-sonnet-latest)))
         (claude-opus-latest nil) (claude-haiku-latest nil)
         (claude-sonnet-latest 'claude-sonnet-99)
         (gptel-extras-model-discovery-status 'ready))
    (gptel-extras--apply-model-bindings)
    (should (equal (gptel-backend-models backend) '(claude-sonnet-99)))
    (setq claude-sonnet-latest 'claude-sonnet-100)
    (gptel-extras--apply-model-bindings)
    (should (equal (gptel-backend-models backend) '(claude-sonnet-100)))
    (cl-letf (((symbol-function 'display-warning) #'ignore))
      (gptel-extras--model-discovery-failed "offline"))
    (let ((gptel-backend backend) (gptel-model 'claude-sonnet-99))
      (should-error (gptel-extras--require-discovered-model) :type 'user-error))))

(ert-deftest gptel-extras-test-model-llm-provider-reads-current-alias ()
  "Construct each llm provider from the current alias rather than a saved ID."
  (require 'llm-claude)
  (let* ((backend (gptel--make-anthropic :name "Claude" :key "test-only"))
         (gptel--known-backends `(("Claude" . ,backend)))
         (claude-haiku-latest 'claude-haiku-99))
    (should (equal (llm-claude-chat-model
                    (gptel-extras-make-claude-provider 'claude-haiku-latest))
                   "claude-haiku-99"))
    (setq claude-haiku-latest 'claude-haiku-100)
    (should (equal (llm-claude-chat-model
                    (gptel-extras-make-claude-provider 'claude-haiku-latest))
                   "claude-haiku-100"))
    (setq claude-haiku-latest nil)
    (should-error (gptel-extras-make-claude-provider 'claude-haiku-latest)
                  :type 'user-error)
    (should-error (gptel-extras-make-claude-provider 'unknown) :type 'user-error)))

(ert-deftest gptel-extras-test-model-missing-backend-reports-failure ()
  "A missing configured backend cannot partially publish or hide an error."
  (let ((gptel-extras-model-bindings nil)
        (gptel-extras-model-backend-bindings '(("Missing" . claude-sonnet-latest)))
        (gptel--known-backends nil)
        (claude-opus-latest 'old-opus) (claude-sonnet-latest 'old-sonnet)
        (claude-haiku-latest 'old-haiku)
        (gptel-extras-model-discovery-status nil)
        warning)
    (should-error
     (gptel-extras--publish-models
      nil '((:id "claude-opus-99") (:id "claude-sonnet-99") (:id "claude-haiku-99"))))
    (should (eq claude-sonnet-latest 'old-sonnet))
    (cl-letf (((symbol-function 'display-warning)
               (lambda (_type text &rest _args) (setq warning text))))
      (gptel-extras--model-discovery-failed "Missing backend"))
    (should (string-match-p "Missing backend" warning))
    (should-not claude-sonnet-latest)))

;; Incident 2026-11-08: under host load the tlon 1Password reads timed out
;; at startup, the key function returned nil, and discovery stayed failed
;; until the next daily refresh.
(ert-deftest gptel-extras-test-model-failure-retries-with-backoff ()
  "A failure schedules retries with backoff, warns once, and success resets."
  (let ((gptel-extras-model-discovery-mode t)
        (gptel-extras--model-retry-timer nil)
        (gptel-extras--model-retry-count 0)
        (gptel-extras--model-last-failure nil)
        (gptel-extras-model-discovery-status nil)
        (gptel-extras-model-bindings nil)
        (gptel-extras-model-backend-bindings nil)
        (claude-opus-latest nil) (claude-sonnet-latest nil) (claude-haiku-latest nil)
        delays warnings cancelled)
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (time repeat function)
                 (should-not repeat)
                 (should (eq function #'gptel-extras--retry-models))
                 (push time delays)
                 (timer-create)))
              ((symbol-function 'cancel-timer)
               (lambda (timer) (push timer cancelled)))
              ((symbol-function 'display-warning)
               (lambda (_type text &rest _args) (push text warnings))))
      (dolist (_ '(1 2 3 4))
        (setq gptel-extras-model-discovery-status 'refreshing)
        (gptel-extras--model-discovery-failed "offline"))
      (should (equal (reverse delays) '(300 900 3600 3600)))
      (should (= (length warnings) 1))
      (should (string-match-p "retrying in 5 minutes" (car warnings)))
      (gptel-extras--model-discovery-failed "other")
      (should (= (length warnings) 2))
      (gptel-extras--cancel-model-retry)
      (should-not gptel-extras--model-retry-timer)
      (should (= gptel-extras--model-retry-count 0))
      (gptel-extras--model-discovery-failed "offline")
      (should (= (length warnings) 3))
      (should (= (car delays) 300)))))

(ert-deftest gptel-extras-test-model-nil-key-reported-as-missing ()
  "A key function that returns nil yields a missing-key failure."
  (let* ((backend (gptel--make-anthropic :name "Claude" :key (lambda () nil)))
         (gptel--known-backends `(("Claude" . ,backend)))
         (gptel-extras--model-process nil)
         (gptel-extras-model-discovery-mode nil)
         failure)
    (cl-letf (((symbol-function 'gptel-extras--model-discovery-failed)
               (lambda (message) (setq failure message))))
      (gptel-extras-refresh-models))
    (should (equal failure "Claude API key is unavailable or invalid"))))

;;;; Generate next heading

(ert-deftest gptel-extras-test-generate-next-heading-no-number ()
  "Append \" 2\" when heading has no numeric suffix."
  (should (equal (gptel-extras--generate-next-heading "My conversation")
                 "My conversation 2")))

(ert-deftest gptel-extras-test-generate-next-heading-increment ()
  "Increment the trailing number when present."
  (should (equal (gptel-extras--generate-next-heading "My conversation 2")
                 "My conversation 3")))

(ert-deftest gptel-extras-test-generate-next-heading-large-number ()
  "Increment a large trailing number correctly."
  (should (equal (gptel-extras--generate-next-heading "Chat 99")
                 "Chat 100")))

(ert-deftest gptel-extras-test-generate-next-heading-number-one ()
  "Increment from 1 to 2."
  (should (equal (gptel-extras--generate-next-heading "Session 1")
                 "Session 2")))

(ert-deftest gptel-extras-test-generate-next-heading-number-in-middle ()
  "A number in the middle of the heading is not treated as a suffix."
  (should (equal (gptel-extras--generate-next-heading "Chapter 3 notes")
                 "Chapter 3 notes 2")))

(ert-deftest gptel-extras-test-generate-next-heading-empty-string ()
  "Empty string gets \" 2\" appended."
  (should (equal (gptel-extras--generate-next-heading "")
                 " 2")))

;;;; Markdown repository metadata

(ert-deftest gptel-extras-test-get-markdown-repo ()
  "Read GPTEL_REPO from Markdown YAML front matter."
  (with-temp-buffer
    (insert "---\nGPTEL_REPO: /tmp/repo\n---\n\n# Chat\n")
    (should (equal (gptel-extras-get-markdown-repo) "/tmp/repo"))))

(ert-deftest gptel-extras-test-set-markdown-repo-adds-front-matter ()
  "Add Markdown YAML front matter when absent."
  (with-temp-buffer
    (insert "# Chat\n")
    (gptel-extras-set-markdown-repo "/tmp/repo")
    (should (string-prefix-p "---\nGPTEL_REPO: /tmp/repo\n---\n\n# Chat"
			     (buffer-string)))))

(ert-deftest gptel-extras-test-set-markdown-repo-updates-existing-key ()
  "Update an existing Markdown GPTEL_REPO key."
  (with-temp-buffer
    (insert "---\nGPTEL_REPO: /old\n---\n")
    (gptel-extras-set-markdown-repo "/new")
    (should (string-match-p "^GPTEL_REPO: /new$" (buffer-string)))))

;;;; Normalize whitespace

(ert-deftest gptel-extras-test-normalize-whitespace-basic ()
  "Collapse multiple spaces to a single space."
  (should (equal (gptel-extras-normalize-whitespace "hello   world")
                 "hello world")))

(ert-deftest gptel-extras-test-normalize-whitespace-tabs-newlines ()
  "Collapse tabs and newlines into a single space."
  (should (equal (gptel-extras-normalize-whitespace "hello\t\n\rworld")
                 "hello world")))

(ert-deftest gptel-extras-test-normalize-whitespace-trims ()
  "Trim leading and trailing whitespace."
  (should (equal (gptel-extras-normalize-whitespace "  hello world  ")
                 "hello world")))

(ert-deftest gptel-extras-test-normalize-whitespace-already-normal ()
  "Return string unchanged when already normalized."
  (should (equal (gptel-extras-normalize-whitespace "already normal")
                 "already normal")))

(ert-deftest gptel-extras-test-normalize-whitespace-empty ()
  "Return empty string for whitespace-only input."
  (should (equal (gptel-extras-normalize-whitespace "   ") "")))

(ert-deftest gptel-extras-test-normalize-whitespace-single-word ()
  "Return single word unchanged."
  (should (equal (gptel-extras-normalize-whitespace "word") "word")))

;;;; Create fuzzy regex

(ert-deftest gptel-extras-test-create-fuzzy-regex-simple ()
  "Fuzzy regex matches the original string literally."
  (let ((regex (gptel-extras-create-fuzzy-regex "hello world")))
    (should (string-match-p regex "hello world"))))

(ert-deftest gptel-extras-test-create-fuzzy-regex-exact-whitespace ()
  "Fuzzy regex matches the exact whitespace in the original string.
The fuzzy regex only flexes escaped whitespace from `regexp-quote',
so a plain space matches exactly one space."
  (let ((regex (gptel-extras-create-fuzzy-regex "hello world")))
    (should (string-match-p regex "hello world"))
    ;; Two spaces do not match because the regex has a single literal space.
    (should-not (string-match-p regex "hello  world"))))

(ert-deftest gptel-extras-test-create-fuzzy-regex-no-false-match ()
  "Fuzzy regex does not match unrelated strings."
  (let ((regex (gptel-extras-create-fuzzy-regex "hello world")))
    (should-not (string-match-p regex "goodbye world"))))

(ert-deftest gptel-extras-test-create-fuzzy-regex-special-chars ()
  "Fuzzy regex properly escapes regex special characters."
  (let ((regex (gptel-extras-create-fuzzy-regex "foo.bar")))
    (should (string-match-p regex "foo.bar"))
    (should-not (string-match-p regex "fooXbar"))))

(ert-deftest gptel-extras-test-create-fuzzy-regex-multiple-spaces ()
  "Fuzzy regex preserves multiple spaces literally.
`regexp-quote' does not escape spaces, so multiple spaces remain
literal in the pattern."
  (let ((regex (gptel-extras-create-fuzzy-regex "a  b")))
    (should (string-match-p regex "a  b"))
    (should-not (string-match-p regex "a b"))))

;;;; Create flexible regex

(ert-deftest gptel-extras-test-create-flexible-regex-matches-exact ()
  "Flexible regex matches the original string."
  (let ((regex (gptel-extras-create-flexible-regex "abc")))
    (should (string-match-p regex "abc"))))

(ert-deftest gptel-extras-test-create-flexible-regex-matches-with-spaces ()
  "Flexible regex matches with whitespace between characters."
  (let ((regex (gptel-extras-create-flexible-regex "abc")))
    (should (string-match-p regex "a b c"))
    (should (string-match-p regex "a  b  c"))))

(ert-deftest gptel-extras-test-create-flexible-regex-no-false-match ()
  "Flexible regex does not match when characters differ."
  (let ((regex (gptel-extras-create-flexible-regex "abc")))
    (should-not (string-match-p regex "xyz"))))

(ert-deftest gptel-extras-test-create-flexible-regex-special-chars ()
  "Flexible regex escapes regex metacharacters."
  (let ((regex (gptel-extras-create-flexible-regex "a.b")))
    (should (string-match-p regex "a.b"))
    ;; The dot is escaped, so it should not match arbitrary chars,
    ;; but flexible regex inserts optional whitespace between chars
    ;; so "aXb" should still not match since X is not whitespace or dot.
    (should-not (string-match-p regex "aXb"))))

;;;; Extract parts text

(ert-deftest gptel-extras-test-extract-parts-text-strings ()
  "Return strings from a list of plain string parts."
  (should (equal (gptel-extras--extract-parts-text '("hello" "world"))
                 '("hello" "world"))))

(ert-deftest gptel-extras-test-extract-parts-text-hash-tables ()
  "Extract text from hash-table parts."
  (let ((ht (make-hash-table :test 'equal)))
    (puthash "text" "from hash" ht)
    (should (equal (gptel-extras--extract-parts-text (list ht))
                   '("from hash")))))

(ert-deftest gptel-extras-test-extract-parts-text-mixed ()
  "Handle a mix of strings, hash-tables, and non-text items."
  (let ((ht (make-hash-table :test 'equal)))
    (puthash "text" "hash-text" ht)
    (let ((ht2 (make-hash-table :test 'equal)))
      (puthash "image" "data" ht2)
      (should (equal (gptel-extras--extract-parts-text
                      (list "plain" ht ht2 42))
                     '("plain" "hash-text" nil nil))))))

(ert-deftest gptel-extras-test-extract-parts-text-empty ()
  "Return nil for an empty parts list."
  (should (null (gptel-extras--extract-parts-text '()))))

;;;; Collect message nodes

(ert-deftest gptel-extras-test-collect-message-nodes-basic ()
  "Collect user and assistant messages from a mapping hash table."
  (let ((mapping (make-hash-table :test 'equal))
        (node1 (make-hash-table :test 'equal))
        (msg1 (make-hash-table :test 'equal))
        (author1 (make-hash-table :test 'equal))
        (content1 (make-hash-table :test 'equal))
        (node2 (make-hash-table :test 'equal))
        (msg2 (make-hash-table :test 'equal))
        (author2 (make-hash-table :test 'equal))
        (content2 (make-hash-table :test 'equal)))
    (puthash "role" "user" author1)
    (puthash "parts" '("Hello") content1)
    (puthash "author" author1 msg1)
    (puthash "content" content1 msg1)
    (puthash "message" msg1 node1)
    (puthash "role" "assistant" author2)
    (puthash "parts" '("Hi there") content2)
    (puthash "author" author2 msg2)
    (puthash "content" content2 msg2)
    (puthash "message" msg2 node2)
    (puthash "node-1" node1 mapping)
    (puthash "node-2" node2 mapping)
    (let ((result (gptel-extras--collect-message-nodes mapping)))
      (should (= 2 (length result)))
      (should (cl-every #'hash-table-p result)))))

(ert-deftest gptel-extras-test-collect-message-nodes-skips-system ()
  "Skip messages with roles other than user and assistant."
  (let ((mapping (make-hash-table :test 'equal))
        (node (make-hash-table :test 'equal))
        (msg (make-hash-table :test 'equal))
        (author (make-hash-table :test 'equal))
        (content (make-hash-table :test 'equal)))
    (puthash "role" "system" author)
    (puthash "parts" '("System prompt") content)
    (puthash "author" author msg)
    (puthash "content" content msg)
    (puthash "message" msg node)
    (puthash "sys-node" node mapping)
    (should (null (gptel-extras--collect-message-nodes mapping)))))

(ert-deftest gptel-extras-test-collect-message-nodes-skips-no-content ()
  "Skip nodes where message has no content."
  (let ((mapping (make-hash-table :test 'equal))
        (node (make-hash-table :test 'equal))
        (msg (make-hash-table :test 'equal))
        (author (make-hash-table :test 'equal)))
    (puthash "role" "user" author)
    (puthash "author" author msg)
    ;; No "content" key
    (puthash "message" msg node)
    (puthash "node-1" node mapping)
    (should (null (gptel-extras--collect-message-nodes mapping)))))

(ert-deftest gptel-extras-test-collect-message-nodes-skips-no-message ()
  "Skip nodes that have no message key at all."
  (let ((mapping (make-hash-table :test 'equal))
        (node (make-hash-table :test 'equal)))
    ;; Node with no "message" key
    (puthash "some-key" "some-value" node)
    (puthash "node-1" node mapping)
    (should (null (gptel-extras--collect-message-nodes mapping)))))

(ert-deftest gptel-extras-test-collect-message-nodes-empty-mapping ()
  "Return nil for an empty mapping hash table."
  (let ((mapping (make-hash-table :test 'equal)))
    (should (null (gptel-extras--collect-message-nodes mapping)))))

;;;; Sort messages by timestamp

(ert-deftest gptel-extras-test-sort-messages-by-timestamp-ascending ()
  "Sort messages in ascending order by create_time."
  (let ((m1 (make-hash-table :test 'equal))
        (m2 (make-hash-table :test 'equal))
        (m3 (make-hash-table :test 'equal)))
    (puthash "create_time" 300 m1)
    (puthash "create_time" 100 m2)
    (puthash "create_time" 200 m3)
    (let ((sorted (gptel-extras--sort-messages-by-timestamp (list m1 m2 m3))))
      (should (= 100 (gethash "create_time" (nth 0 sorted))))
      (should (= 200 (gethash "create_time" (nth 1 sorted))))
      (should (= 300 (gethash "create_time" (nth 2 sorted)))))))

(ert-deftest gptel-extras-test-sort-messages-by-timestamp-nil-last ()
  "Messages with nil create_time sort to the end."
  (let ((m1 (make-hash-table :test 'equal))
        (m2 (make-hash-table :test 'equal)))
    (puthash "create_time" 100 m1)
    ;; m2 has no create_time, so gethash returns nil
    (let ((sorted (gptel-extras--sort-messages-by-timestamp (list m2 m1))))
      (should (= 100 (gethash "create_time" (nth 0 sorted))))
      (should (null (gethash "create_time" (nth 1 sorted)))))))

(ert-deftest gptel-extras-test-sort-messages-by-timestamp-single ()
  "A single-element list is returned unchanged."
  (let ((m1 (make-hash-table :test 'equal)))
    (puthash "create_time" 42 m1)
    (let ((sorted (gptel-extras--sort-messages-by-timestamp (list m1))))
      (should (= 1 (length sorted)))
      (should (= 42 (gethash "create_time" (car sorted)))))))

(ert-deftest gptel-extras-test-sort-messages-by-timestamp-empty ()
  "An empty list returns nil."
  (should (null (gptel-extras--sort-messages-by-timestamp nil))))

(ert-deftest gptel-extras-test-sort-messages-by-timestamp-equal-times ()
  "Messages with equal timestamps preserve count."
  (let ((m1 (make-hash-table :test 'equal))
        (m2 (make-hash-table :test 'equal)))
    (puthash "create_time" 100 m1)
    (puthash "create_time" 100 m2)
    (let ((sorted (gptel-extras--sort-messages-by-timestamp (list m1 m2))))
      (should (= 2 (length sorted)))
      (should (= 100 (gethash "create_time" (nth 0 sorted))))
      (should (= 100 (gethash "create_time" (nth 1 sorted)))))))

;;;; Filter conversations

(ert-deftest gptel-extras-test-filter-conversations-exclude-archived ()
  "Exclude archived conversations when include-archived is nil."
  (let* ((conv1 (make-hash-table :test 'equal))
         (conv2 (make-hash-table :test 'equal))
         (json-object-type 'hash-table)
         (json-array-type 'list)
         (tmp (make-temp-file "gptel-test-" nil ".json")))
    (puthash "title" "Active" conv1)
    (puthash "title" "Archived" conv2)
    (puthash "is_archived" t conv2)
    (unwind-protect
        (progn
          (with-temp-file tmp
            (insert (json-encode (list conv1 conv2))))
          (let ((result (gptel-extras--filter-conversations tmp nil)))
            (should (= 1 (length result)))))
      (delete-file tmp))))

(ert-deftest gptel-extras-test-filter-conversations-include-archived ()
  "Include all conversations when include-archived is non-nil."
  (let* ((conv1 (make-hash-table :test 'equal))
         (conv2 (make-hash-table :test 'equal))
         (json-object-type 'hash-table)
         (json-array-type 'list)
         (tmp (make-temp-file "gptel-test-" nil ".json")))
    (puthash "title" "Active" conv1)
    (puthash "title" "Archived" conv2)
    (puthash "is_archived" t conv2)
    (unwind-protect
        (progn
          (with-temp-file tmp
            (insert (json-encode (list conv1 conv2))))
          (let ((result (gptel-extras--filter-conversations tmp t)))
            (should (= 2 (length result)))))
      (delete-file tmp))))

(ert-deftest gptel-extras-test-filter-conversations-no-archived-flag ()
  "Keep conversations that have no is_archived key."
  (let* ((conv (make-hash-table :test 'equal))
         (json-object-type 'hash-table)
         (json-array-type 'list)
         (tmp (make-temp-file "gptel-test-" nil ".json")))
    (puthash "title" "No flag" conv)
    (unwind-protect
        (progn
          (with-temp-file tmp
            (insert (json-encode (list conv))))
          (let ((result (gptel-extras--filter-conversations tmp nil)))
            (should (= 1 (length result)))))
      (delete-file tmp))))

(ert-deftest gptel-extras-test-filter-conversations-json-false ()
  "Keep conversations where is_archived is json-false."
  (let* ((json-object-type 'hash-table)
         (json-array-type 'list)
         (json-false :json-false)
         (tmp (make-temp-file "gptel-test-" nil ".json")))
    (unwind-protect
        (progn
          (with-temp-file tmp
            ;; JSON false maps to json-false in Emacs
            (insert "[{\"title\": \"Not archived\", \"is_archived\": false}]"))
          (let ((result (gptel-extras--filter-conversations tmp nil)))
            (should (= 1 (length result)))))
      (delete-file tmp))))

(ert-deftest gptel-extras-test-filter-conversations-empty ()
  "Return nil for an empty JSON array."
  (let* ((json-object-type 'hash-table)
         (json-array-type 'list)
         (tmp (make-temp-file "gptel-test-" nil ".json")))
    (unwind-protect
        (progn
          (with-temp-file tmp
            (insert "[]"))
          (let ((result (gptel-extras--filter-conversations tmp nil)))
            (should (null result))))
      (delete-file tmp))))

;;;; Fuzzy search

(ert-deftest gptel-extras-test-fuzzy-search-exact-match ()
  "Find an exact match in a buffer."
  (with-temp-buffer
    (insert "first line\nsecond line\nthird line\n")
    (should (gptel-extras-fuzzy-search "second line"))))

(ert-deftest gptel-extras-test-fuzzy-search-not-found ()
  "Return nil when target string is not in buffer."
  (with-temp-buffer
    (insert "first line\nsecond line\n")
    (should-not (gptel-extras-fuzzy-search "nonexistent"))))

(ert-deftest gptel-extras-test-fuzzy-search-whitespace-normalization ()
  "Match despite extra whitespace in the buffer."
  (with-temp-buffer
    (insert "hello   world\n")
    (should (gptel-extras-fuzzy-search "hello world"))))

(ert-deftest gptel-extras-test-fuzzy-search-case-insensitive-fallback ()
  "Fall back to case-insensitive match when exact match fails."
  (with-temp-buffer
    (insert "Hello World\n")
    (should (gptel-extras-fuzzy-search "hello world"))))

(ert-deftest gptel-extras-test-fuzzy-search-flexible-fallback ()
  "Fall back to flexible regex when other strategies fail."
  (with-temp-buffer
    ;; Insert text with whitespace between characters that the flexible
    ;; regex can match
    (insert "a b c\n")
    (should (gptel-extras-fuzzy-search "abc"))))

(ert-deftest gptel-extras-test-fuzzy-search-positions-point ()
  "Point is positioned after the match on success."
  (with-temp-buffer
    (insert "aaa target bbb\n")
    (gptel-extras-fuzzy-search "target")
    (should (> (point) (point-min)))))

(ert-deftest gptel-extras-test-fuzzy-search-empty-buffer ()
  "Return nil when searching in an empty buffer."
  (with-temp-buffer
    (should-not (gptel-extras-fuzzy-search "anything"))))

;;;; Write conversation to file

(ert-deftest gptel-extras-test-write-conversation-basic ()
  "Write a conversation with title and messages to a file."
  (let* ((msg (make-hash-table :test 'equal))
         (author (make-hash-table :test 'equal))
         (content (make-hash-table :test 'equal))
         (tmp (make-temp-file "gptel-conv-" nil ".org")))
    (puthash "role" "user" author)
    (puthash "parts" '("Hello GPT") content)
    (puthash "author" author msg)
    (puthash "content" content msg)
    (unwind-protect
        (progn
          ;; Mock org-extras-convert-markdown-to-org to identity
          (cl-letf (((symbol-function 'org-extras-convert-markdown-to-org)
                     #'identity))
            (gptel-extras--write-conversation-to-file
             "Test Chat" "conv-123" (list msg) tmp))
          (with-temp-buffer
            (insert-file-contents tmp)
            (let ((text (buffer-string)))
              (should (string-search "#+title: Test Chat" text))
              (should (string-search "* Test Chat" text))
              (should (string-search "chatgpt.com/c/conv-123" text))
              (should (string-search "** User" text))
              (should (string-search "Hello GPT" text)))))
      (delete-file tmp))))

(ert-deftest gptel-extras-test-write-conversation-no-conv-id ()
  "Omit the ChatGPT link when conv-id is nil."
  (let* ((msg (make-hash-table :test 'equal))
         (author (make-hash-table :test 'equal))
         (content (make-hash-table :test 'equal))
         (tmp (make-temp-file "gptel-conv-" nil ".org")))
    (puthash "role" "assistant" author)
    (puthash "parts" '("Hi!") content)
    (puthash "author" author msg)
    (puthash "content" content msg)
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'org-extras-convert-markdown-to-org)
                     #'identity))
            (gptel-extras--write-conversation-to-file
             "No ID" nil (list msg) tmp))
          (with-temp-buffer
            (insert-file-contents tmp)
            (let ((text (buffer-string)))
              (should (string-search "#+title: No ID" text))
              (should-not (string-search "chatgpt.com" text))
              (should (string-search "** Assistant" text)))))
      (delete-file tmp))))

(ert-deftest gptel-extras-test-write-conversation-multiple-messages ()
  "Write multiple messages in order."
  (let* ((msg1 (make-hash-table :test 'equal))
         (author1 (make-hash-table :test 'equal))
         (content1 (make-hash-table :test 'equal))
         (msg2 (make-hash-table :test 'equal))
         (author2 (make-hash-table :test 'equal))
         (content2 (make-hash-table :test 'equal))
         (tmp (make-temp-file "gptel-conv-" nil ".org")))
    (puthash "role" "user" author1)
    (puthash "parts" '("Question") content1)
    (puthash "author" author1 msg1)
    (puthash "content" content1 msg1)
    (puthash "role" "assistant" author2)
    (puthash "parts" '("Answer") content2)
    (puthash "author" author2 msg2)
    (puthash "content" content2 msg2)
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'org-extras-convert-markdown-to-org)
                     #'identity))
            (gptel-extras--write-conversation-to-file
             "Multi" "id-1" (list msg1 msg2) tmp))
          (with-temp-buffer
            (insert-file-contents tmp)
            (let ((text (buffer-string)))
              (should (string-search "** User" text))
              (should (string-search "** Assistant" text))
              (should (string-search "Question" text))
              (should (string-search "Answer" text))
              ;; User should appear before Assistant
              (should (< (string-search "User" text)
                         (string-search "Assistant" text))))))
      (delete-file tmp))))

(ert-deftest gptel-extras-test-write-conversation-empty-messages ()
  "Write file with title but no message bodies when messages list is empty."
  (let ((tmp (make-temp-file "gptel-conv-" nil ".org")))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'org-extras-convert-markdown-to-org)
                     #'identity))
            (gptel-extras--write-conversation-to-file
             "Empty" "id-0" nil tmp))
          (with-temp-buffer
            (insert-file-contents tmp)
            (let ((text (buffer-string)))
              (should (string-search "#+title: Empty" text))
              (should (string-search "* Empty" text))
              ;; No role headings
              (should-not (string-search "** User" text))
              (should-not (string-search "** Assistant" text)))))
      (delete-file tmp))))

(ert-deftest gptel-extras-test-write-conversation-skips-nil-parts ()
  "Skip messages whose parts filter to all nil."
  (let* ((msg (make-hash-table :test 'equal))
         (author (make-hash-table :test 'equal))
         (content (make-hash-table :test 'equal))
         (tmp (make-temp-file "gptel-conv-" nil ".org")))
    (puthash "role" "user" author)
    ;; Parts that are all non-text (e.g., numbers)
    (puthash "parts" '(42) content)
    (puthash "author" author msg)
    (puthash "content" content msg)
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'org-extras-convert-markdown-to-org)
                     #'identity))
            (gptel-extras--write-conversation-to-file
             "Nil Parts" nil (list msg) tmp))
          (with-temp-buffer
            (insert-file-contents tmp)
            (let ((text (buffer-string)))
              ;; Should have title but no User heading since parts are nil
              (should (string-search "#+title: Nil Parts" text))
              (should-not (string-search "** User" text)))))
      (delete-file tmp))))

;;;; Bibliography entry processing

(ert-deftest gptel-extras-test-bib-import-preflight-protects-state ()
  "Reject dirty visiting buffers, dirty Ebib databases, and pending downloads."
  (require 'ebib)
  (require 'ebib-db)
  (let* ((file (make-temp-file "bib-preflight-" nil ".bib"))
         (db (ebib-db-new-database))
         (ebib--databases (list db))
         (ebib-extras--annas-archive-pending-key nil))
    (unwind-protect
        (progn
          (ebib-db-set-filename file db)
          (gptel-extras--bib-import-preflight file)
          (with-temp-buffer
            (setq buffer-file-name file)
            (insert "unsaved")
            (should-error (gptel-extras--bib-import-preflight file)
                          :type 'user-error))
          (ebib-db-set-modified t db)
          (should-error (gptel-extras--bib-import-preflight file)
                        :type 'user-error)
          (ebib-db-set-modified nil db)
          (gptel-extras--bib-import-preflight file))
      (delete-file file))))


(ert-deftest gptel-extras-test-headless-input-functions-never-rebound ()
  "Commands, timers and advice keep their input functions during processing."
  (require 'ebib-extras)
  (let* ((db (ebib-db-new-database))
         (ebib--databases (list db))
         (key "Author2020Paper")
         (ebib--cur-db db)
         (original-read (symbol-function 'completing-read))
         (original-confirm (symbol-function 'y-or-n-p))
         timer observed)
    (ebib-db-set-entry key '(("title" . "Paper")) db)
    (cl-letf (((symbol-function 'ebib-extras-process-entry)
               (lambda (_key _db operation)
                 (should (ebib-extras-operation-noninteractive-p operation))
                 (should (eq original-read (symbol-function 'completing-read)))
                 (should (eq original-confirm (symbol-function 'y-or-n-p)))
                 (setq timer (run-at-time 0 nil
                                         (lambda ()
                                           (setq observed (eq original-read
                                                              (symbol-function 'completing-read))))))
                 (accept-process-output nil 0.05)
                 key)))
      (unwind-protect (gptel-extras--call-bib-processing key db)
        (when timer (cancel-timer timer))))
    (should observed)
    (should (eq original-read (symbol-function 'completing-read)))))

(ert-deftest gptel-extras-test-headless-quit-keeps-original-input-functions ()
  "Quitting an operation leaves all user input functions unchanged."
  (require 'ebib-extras)
  (let* ((db (ebib-db-new-database))
         (ebib--databases (list db))
         (key "Author2020Paper")
         (originals (mapcar #'symbol-function '(y-or-n-p read-string completing-read))))
    (ebib-db-set-entry key '(("title" . "Paper")) db)
    (let ((operation (ebib-extras-make-operation key db t)))
      (cl-letf (((symbol-function 'ebib-extras-process-entry)
                 (lambda (&rest _) (signal 'quit nil))))
        (condition-case nil
            (gptel-extras--process-bib-entry-headless 0 key db operation)
          (quit nil)))
      (should (zerop (ebib-extras-operation-pending operation)))
      (should (eq (ebib-extras-operation-status operation) 'blocked)))
    (should (equal originals (mapcar #'symbol-function '(y-or-n-p read-string completing-read))))))

(ert-deftest gptel-extras-test-existing-file-does-not-complete-pending-operation ()
  "An existing PDF cannot make an unfinished callback appear complete."
  (require 'ebib-extras)
  (let* ((db (ebib-db-new-database))
         (ebib--databases (list db))
         (key "Author2020Paper") operation)
    (ebib-db-set-entry key '(("title" . "Paper")) db)
    (setq operation (ebib-extras-make-operation key db t))
    (ebib-extras--operation-start operation)
    (cl-letf (((symbol-function 'gptel-extras--bib-files-for-key)
               (lambda (&rest _) '("/tmp/already-attached.pdf"))))
      (should (equal (gptel-extras--wait-for-bib-attachments key 0 db operation)
                     '("/tmp/already-attached.pdf")))
      (should (eq (ebib-extras-operation-status operation) 'pending))
      (should (= (ebib-extras-operation-pending operation) 1)))))

(ert-deftest gptel-extras-test-bib-processing-invalid-key-blocks-without-ui ()
  "Invalid keys block unattended processing without invoking manual generation."
  (require 'ebib-extras)
  (let* ((db (ebib-db-new-database))
         (ebib--databases (list db))
         (ebib--cur-db db)
         (ebib-extras--annas-archive-pending-key nil)
         (key "a1b")
         saved attached)
    (ebib-db-set-filename "/tmp/processing-test.bib" db)
    (ebib-db-set-entry key '(("title" . "Paper")) db)
    (cl-letf (((symbol-function 'ebib--get-key-at-point) (lambda () key))
              ((symbol-function 'ebib-generate-autokey)
               (lambda () (ert-fail "Interactive key generation")))
              ((symbol-function 'y-or-n-p)
               (lambda (&rest _) (ert-fail "Interactive prompt")))
              ((symbol-function 'ebib-extras-get-or-set-language) #'ignore)
              ((symbol-function 'ebib-extras-attach-files)
               (lambda (entry-key &rest _) (setq attached entry-key)))
              ((symbol-function 'ebib-extras-check-crossref) #'ignore)
              ((symbol-function 'ebib-save-current-database)
               (lambda (&rest _) (push key saved)))
              ((symbol-function 'gptel-extras--wait-for-bib-attachments)
               (lambda (&rest _) nil))
              ((symbol-function 'ebib-extras-get-field) (lambda (&rest _) nil)))
      (let ((result (gptel-extras--process-bib-entry-headless 0)))
        (should (equal (plist-get result :key) "a1b"))
        (should (eq (plist-get result :status) 'blocked))
        (should (= (plist-get result :pending) 0))
        (should-not attached)
        (should-not saved)
        (should-not (plist-get result :files))))))

(ert-deftest gptel-extras-test-bib-processing-ignores-stale-cached-key ()
  "Report the processed entry even when the database caches an unrelated key."
  (require 'ebib-extras)
  (let* ((db (ebib-db-new-database))
         (ebib--databases (list db))
         (ebib--cur-db db)
         (key "Cotton-Barratt2020StatisticalNormalizationMethods")
         (other "Gilroy2007MichaelClayton")
         (ebib-extras--annas-archive-pending-key nil)
         attached waited)
    (ebib-db-set-filename "/tmp/stale-key.bib" db)
    (ebib-db-set-entry key '(("title" . "Paper")) db)
    (ebib-db-set-entry other '(("title" . "Film")) db)
    (ebib-db-set-current-entry-key other db)
    (cl-letf (((symbol-function 'ebib--get-key-at-point) (lambda () key))
              ((symbol-function 'ebib-extras-get-or-set-language) #'ignore)
              ((symbol-function 'ebib-extras-attach-files)
               (lambda (actual &rest _) (setq attached actual)))
              ((symbol-function 'ebib-extras-check-crossref) #'ignore)
              ((symbol-function 'ebib-save-current-database) #'ignore)
              ((symbol-function 'gptel-extras--wait-for-bib-attachments)
               (lambda (actual _timeout actual-db &rest _)
                 (setq waited (list actual actual-db))
                 '("/tmp/intended.pdf")))
              ((symbol-function 'ebib-extras-get-field) (lambda (&rest _) nil)))
      (let ((result (gptel-extras--process-bib-entry-headless 0 key db)))
        (should (equal (plist-get result :key) key))
        (should (equal (plist-get result :files) '("/tmp/intended.pdf")))
        (should (equal attached key))
        (should (equal waited (list key db)))
        (should (equal (ebib-db-get-entry other db) '(("title" . "Film"))))))))

(ert-deftest gptel-extras-test-bib-processing-retains-target-on-selection-change ()
  "Continue in the explicit target after user selection changes."
  (require 'ebib-extras)
  (dolist (switch-database '(nil t))
    (let* ((db (ebib-db-new-database))
         (ebib--databases (list db))
           (other-db (ebib-db-new-database))
           (ebib--cur-db db)
           (target "Author2020Paper")
           (point-key target)
           crossref waited saved)
      (ebib-db-set-filename "/tmp/owned.bib" db)
      (ebib-db-set-entry target '(("title" . "Paper")) db)
      (ebib-db-set-entry "Other2020Paper" '(("title" . "Other")) db)
      (ebib-db-set-entry target '(("title" . "Other database")) other-db)
      (cl-letf (((symbol-function 'ebib--get-key-at-point) (lambda () point-key))
                ((symbol-function 'ebib-extras-get-or-set-language) #'ignore)
                ((symbol-function 'ebib-extras-attach-files)
                 (lambda (_key &rest _)
                   (if switch-database
                       (setq ebib--cur-db other-db)
                     (setq point-key "Other2020Paper"))))
                ((symbol-function 'ebib-extras-check-crossref)
                 (lambda (&rest _) (setq crossref (eq ebib--cur-db db))))
                ((symbol-function 'ebib-save-current-database)
                 (lambda (&rest _) (push ebib--cur-db saved)))
                ((symbol-function 'gptel-extras--wait-for-bib-attachments)
                 (lambda (&rest _) (setq waited t) (list "/tmp/owned.pdf"))))
        (should (eq (plist-get (gptel-extras--process-bib-entry-headless 0 target db)
                               :status) 'complete))
        (should crossref)
        (should waited)
        (should-not saved)))))

(ert-deftest gptel-extras-test-bib-language-rechecks-selection-before-writing ()
  "Changing selection during language input must not write another entry."
  (require 'ebib-extras)
  (let* ((db (ebib-db-new-database))
         (ebib--databases (list db))
         (ebib--cur-db db)
         (key "Author2020Paper")
         (tlon-languages-properties nil)
         written)
    (ebib-db-set-entry key '(("title" . "Paper")) db)
    (ebib-db-set-entry "Other2020Paper" '(("title" . "Other")) db)
    (with-temp-buffer
      (setq major-mode 'ebib-entry-mode)
      (cl-letf (((symbol-function 'ebib--get-key-at-point) (lambda () key))
                ((symbol-function 'ebib-extras-get-field) (lambda (&rest _) nil))
                ((symbol-function 'tlon-lookup) (lambda (&rest _) nil))
                ((symbol-function 'tlon-lookup-all) (lambda (&rest _) '("english")))
                ((symbol-function 'completing-read)
                 (lambda (&rest _) (setq key "Other2020Paper") "english"))
                ((symbol-function 'ebib-extras-set-field)
                 (lambda (&rest _) (setq written t))))
        (should-error (ebib-extras-get-or-set-language "Author2020Paper" db)
                      :type 'user-error)
        (should-not written)))))

(ert-deftest gptel-extras-test-bib-language-explicit-target-outside-ebib ()
  "An explicit target wins over an unrelated BibTeX or PDF buffer."
  (require 'ebib-extras)
  (dolist (mode '(bibtex-mode pdf-view-mode))
    (let* ((db (ebib-db-new-database))
         (ebib--databases (list db))
           (ebib--cur-db db)
           (key "Author2020Paper")
           (tlon-languages-properties nil)
           written)
      (ebib-db-set-entry key '(("title" . "Paper")) db)
      (with-temp-buffer
        (setq major-mode mode)
        (cl-letf (((symbol-function 'ebib--get-key-at-point) (lambda () key))
                  ((symbol-function 'ebib-extras-get-field)
                   (lambda (_field actual) (should (equal actual key)) nil))
                  ((symbol-function 'bibtex-extras-get-field)
                   (lambda (&rest _) (ert-fail "Read unrelated BibTeX buffer")))
                  ((symbol-function 'bibtex-set-field)
                   (lambda (&rest _) (ert-fail "Wrote unrelated BibTeX buffer")))
                  ((symbol-function 'tlon-lookup) (lambda (&rest _) nil))
                  ((symbol-function 'tlon-lookup-all) (lambda (&rest _) '("english")))
                  ((symbol-function 'completing-read) (lambda (&rest _) "english"))
                  ((symbol-function 'ebib-extras-set-field)
                   (lambda (field value) (setq written (list field value)))))
          (ebib-extras-get-or-set-language key db)
          (should (equal written '("langid" "english"))))))))

(ert-deftest gptel-extras-test-bib-processing-allows-pdf-buffer-change ()
  "Opening a PDF without changing the selected entry permits completion."
  (require 'ebib-extras)
  (let* ((db (ebib-db-new-database))
         (ebib--databases (list db))
         (ebib--cur-db db)
         (key "Author2020Paper")
         checked)
    (ebib-db-set-entry key '(("title" . "Paper")) db)
    (with-temp-buffer
      (cl-letf (((symbol-function 'ebib--get-key-at-point) (lambda () key))
                ((symbol-function 'y-or-n-p) (lambda (&rest _) nil))
                ((symbol-function 'ebib-extras-get-or-set-language) #'ignore)
                ((symbol-function 'ebib-extras-attach-files)
                 (lambda (_key &rest _) (setq major-mode 'pdf-view-mode)))
                ((symbol-function 'ebib-extras-check-crossref)
                 (lambda (actual) (setq checked actual))))
        (should (equal (ebib-extras-process-entry key db) key))
        (should (equal checked key))))))

(ert-deftest gptel-extras-test-add-bib-entry-returns-import-result ()
  "Use the importer's return value even when the global cache is stale."
  (let ((zotra-extras-most-recent-bibkey "previous"))
    (cl-letf (((symbol-function 'zotra-extras-add-entry)
               (lambda (&rest _) "new-key")))
      (should (equal (gptel-extras-add-bib-entry "10.123/example" "new.bib")
                     "new-key")))))

(ert-deftest gptel-extras-test-bib-import-does-not-use-ambient-browser-buffer ()
  "Explicit imports neither copy browser URLs nor disturb the caller's buffer."
  (require 'zotra-extras)
  (dolist (mode '(eww-mode elfeed-show-mode))
    (with-temp-buffer
      (setq major-mode mode)
      (insert "Caller text")
      (let ((caller (current-buffer)) (original-point (point))
            (kill-ring '("Unchanged")) (interprogram-cut-function nil))
        (cl-letf (((symbol-function 'eww-copy-page-url)
                   (lambda () (ert-fail "Copied ambient browser URL")))
                  ((symbol-function 'elfeed-extras-kill-link-url-of-entry)
                   (lambda () (ert-fail "Copied ambient feed URL")))
                  ((symbol-function 'zotra-extras--check-target-buffer) #'ignore)
                  ((symbol-function 'zotra-extras--add-and-maybe-open)
                   (lambda (identifier _format file do-not-open)
                     (should (equal identifier "10.123/example"))
                     (should (equal file "fixture.bib"))
                     (should do-not-open)
                     "Imported2026Entry")))
          (should (equal (gptel-extras-add-bib-entry "10.123/example" "fixture.bib")
                         "Imported2026Entry")))
        (should (eq (current-buffer) caller))
        (should (= (point) original-point))
        (should (equal kill-ring '("Unchanged")))))))

(defmacro gptel-extras-test-with-background-bib (&rest body)
  "Run BODY with a real bibliography file and isolated Ebib database state."
  (declare (indent 0))
  `(let* ((file (make-temp-file "gptel-background-" nil ".bib"))
          (other (ebib-db-new-database))
          (ebib--databases (list other))
          (ebib--cur-db other)
          (log-buffer (generate-new-buffer " *gptel-background-log*"))
          (ebib--buffer-alist (list (cons 'log log-buffer)))
          (key "Author2026Paper"))
     (unwind-protect
         (progn
           (ebib-db-set-filename "/tmp/unrelated-background.bib" other)
           (ebib-db-set-entry key (copy-tree '(("=type=" . "article") ("title" . "{Other}"))) other)
           (ebib-db-set-current-entry-key key other)
           (with-temp-file file (insert "@article{Author2026Paper, title={Original}}\n"))
           ,@body)
       (kill-buffer log-buffer)
       (delete-file file))))

(ert-deftest gptel-extras-test-background-bib-load-and-refresh-preserve-ui ()
  "Load and refresh the requested database without selecting or displaying it."
  (require 'ebib-extras)
  (gptel-extras-test-with-background-bib
    (with-temp-buffer
      (insert "Caller text")
      (let ((caller (current-buffer)) (original-point (point))
            (windows (window-state-get nil t)) db)
        (cl-letf (((symbol-function 'ebib) (lambda (&rest _) (ert-fail "Ebib UI")))
                  ((symbol-function 'switch-to-buffer) (lambda (&rest _) (ert-fail "Buffer switch")))
                  ((symbol-function 'display-buffer) (lambda (&rest _) (ert-fail "Buffer display")))
                  ((symbol-function 'ebib-extras-sort) (lambda (&rest _) (ert-fail "UI sorting"))))
          (setq db (gptel-extras--open-bib-entry-for-processing file key))
          (should-not (eq db other))
          (should (equal (ebib-db-get-field-value "title" key db) "{Original}"))
          (let ((entry (ebib-db-get-entry key db)))
            (should (eq db (gptel-extras--open-bib-entry-for-processing file key)))
            (should (eq entry (ebib-db-get-entry key db))))
          (with-temp-file file (insert "@article{Author2026Paper, title={Refreshed}}\n"))
          (ebib-db-set-modtime '(0 0) db)
          (should (eq db (gptel-extras--open-bib-entry-for-processing file key)))
          (should (equal (ebib-db-get-field-value "title" key db) "{Refreshed}")))
        (should (eq ebib--cur-db other))
        (should (equal (ebib--db-get-current-entry-key other) key))
        (should (equal (ebib-db-get-field-value "title" key other) "{Other}"))
        (should (eq (current-buffer) caller))
        (should (= (point) original-point))
        (should (equal (window-state-get nil t) windows))))))

(ert-deftest gptel-extras-test-background-bib-refuses-dirty-state ()
  "A refresh refuses unsaved database and visiting-buffer edits before mutation."
  (require 'ebib-extras)
  (gptel-extras-test-with-background-bib
    (let* ((db (gptel-extras--open-bib-entry-for-processing file key))
           (entry (ebib-db-get-entry key db)))
      (ebib-db-set-modified t db)
      (should-error (gptel-extras--open-bib-entry-for-processing file key) :type 'user-error)
      (should (eq entry (ebib-db-get-entry key db)))
      (ebib-db-set-modified nil db)
      (with-temp-buffer
        (setq buffer-file-name file)
        (insert "Unsaved")
        (should-error (gptel-extras--open-bib-entry-for-processing file key) :type 'user-error))
      (should (eq entry (ebib-db-get-entry key db))))))

(ert-deftest gptel-extras-test-add-bib-entry-and-process-orchestrates ()
  "Add-and-process imports metadata, opens the key, then processes attachments."
  (let (calls
        (old-key-bound (boundp 'zotra-extras-most-recent-bibkey))
        (old-key (and (boundp 'zotra-extras-most-recent-bibkey)
                      zotra-extras-most-recent-bibkey))
        (old-require (symbol-function 'require)))
    (unwind-protect
        (cl-letf (((symbol-function 'require)
                   (lambda (feature &optional filename noerror)
                     (if (memq feature '(zotra-extras ebib-extras))
                         t
                       (funcall old-require feature filename noerror))))
                  ((symbol-function 'zotra-extras-add-entry)
                   (lambda (identifier entry-format bibfile do-not-open)
                     (should (equal zotra-extras-most-recent-bibfile bibfile))
                     (push (list 'add identifier entry-format bibfile do-not-open) calls)
                     (setq zotra-extras-most-recent-bibkey "smith2024test")))
                  ((symbol-function 'gptel-extras--bib-import-preflight) #'ignore)
                  ((symbol-function 'gptel-extras--open-bib-entry-for-processing)
                   (lambda (bibfile key)
                     (push (list 'open bibfile key) calls)
                     'target-db))
                  ((symbol-function 'gptel-extras--process-bib-entry-headless)
                   (lambda (timeout key db)
                     (push (list 'process timeout key db) calls)
                     '(:key "smith2024test" :files ("/tmp/smith2024test.pdf")))))
          (should
           (equal (gptel-extras-add-bib-entry-and-process "10.123/example" "new.bib" 7)
                  '(:key "smith2024test" :files ("/tmp/smith2024test.pdf"))))
          (should
           (equal (nreverse calls)
                  '((add "10.123/example" nil "new.bib" t)
                    (open "new.bib" "smith2024test")
                    (process 7 "smith2024test" target-db)))))
      (if old-key-bound
          (setq zotra-extras-most-recent-bibkey old-key)
        (makunbound 'zotra-extras-most-recent-bibkey)))))

;;;; Redact credentials

(defun gptel-extras-test--fake-key (prefix body)
  "Build a credential-shaped string from PREFIX and BODY.
Assembled at runtime so no literal credential pattern appears in the source,
where secret scanners would flag it."
  (concat prefix body))

(ert-deftest gptel-extras-test-redacts-credential-from-query ()
  "A credential in the outgoing query is replaced with a placeholder."
  (with-temp-buffer
    (insert "please review this: "
            (gptel-extras-test--fake-key
             "sk-ant-" "api03-AAAAAAAAAAAAAAAAAAAAAAAAAA")
            " thanks")
    (gptel-extras-redact-secrets-in-query)
    (should (string-match-p "\\[REDACTED-CREDENTIAL\\]" (buffer-string)))
    (should-not (string-match-p "sk-ant-api03" (buffer-string)))
    (should (string-match-p "please review this" (buffer-string)))))

(ert-deftest gptel-extras-test-redacts-every-credential ()
  "Every credential in the query is replaced, not only the first."
  (with-temp-buffer
    (insert (gptel-extras-test--fake-key "sk-ant-" "api03-AAAAAAAAAAAAAAAAAAAAAAAAAA")
            "\n"
            (gptel-extras-test--fake-key "ghp" "_012345678901234567890123456789012345")
            "\n"
            (gptel-extras-test--fake-key "xox" "b-33980812345-abcdefghij"))
    (gptel-extras-redact-secrets-in-query)
    (should (= 3 (cl-count "[REDACTED-CREDENTIAL]" (split-string (buffer-string) "\n")
                           :test #'string=)))))

(ert-deftest gptel-extras-test-leaves-ordinary-text-alone ()
  "A query with no credential is passed through unchanged."
  (with-temp-buffer
    (insert "summarise risk-account-on-april-14 and the other tasks")
    (let ((before (buffer-string)))
      (gptel-extras-redact-secrets-in-query)
      (should (equal before (buffer-string))))))

(ert-deftest gptel-extras-test-redaction-can-be-disabled ()
  "Setting `gptel-extras-redact-secrets' to nil disables redaction."
  (with-temp-buffer
    (insert (gptel-extras-test--fake-key "sk-ant-" "api03-AAAAAAAAAAAAAAAAAAAAAAAAAA"))
    (let ((gptel-extras-redact-secrets nil)
          (before (buffer-string)))
      (gptel-extras-redact-secrets-in-query)
      (should (equal before (buffer-string))))))

(ert-deftest gptel-extras-test-redaction-runs-after-context ()
  "Redaction is ordered after gptel's own context insertion.
Context pulled from other buffers and files must be redacted too, so this
function has to run once that text is already in the query buffer."
  (let ((hook gptel-prompt-transform-functions))
    (should (memq 'gptel-extras-redact-secrets-in-query hook))
    (when (memq 'gptel--transform-add-context hook)
      (should (> (cl-position 'gptel-extras-redact-secrets-in-query hook)
                 (cl-position 'gptel--transform-add-context hook))))))

;;;; MCP servers

(defvar mcp-server-connections)

(ert-deftest gptel-extras-test-mcp-resolve-env-calls-functions ()
  "Function values in `:env' are called; other values and arguments stay."
  (let* ((calls 0)
         (env (list :TOKEN (lambda () (cl-incf calls) "secret") :DIR "/tmp"))
         (args (list "server" :command "npx" :env env :timeout 5))
         (resolved (gptel-extras-mcp-resolve-env args)))
    (should (equal resolved '("server" :command "npx"
                              :env (:TOKEN "secret" :DIR "/tmp") :timeout 5)))
    (should (= calls 1))
    (should (functionp (plist-get (plist-get (cdr args) :env) :TOKEN)))))

(ert-deftest gptel-extras-test-mcp-resolve-env-without-env ()
  "Arguments without `:env' are returned unchanged."
  (let ((args (list "server" :command "npx" :args '("-y" "pkg"))))
    (should (eq (gptel-extras-mcp-resolve-env args) args))))

(ert-deftest gptel-extras-test-mcp-secret-reads-on-call ()
  "The credential is read when the returned function is called."
  (let ((reads nil))
    (cl-letf (((symbol-function 'auth-source-extras-op-get)
               (lambda (item field account)
                 (push (list item field account) reads)
                 "value")))
      (let ((secret (gptel-extras-mcp-secret "item" "password" 'tlon)))
        (should (null reads))
        (should (equal (funcall secret) "value"))
        (should (equal reads '(("item" "password" tlon))))))))

(ert-deftest gptel-extras-test-mcp-secret-errors-when-unreadable ()
  "An unreadable credential stops the server instead of passing nil."
  (cl-letf (((symbol-function 'auth-source-extras-op-get) #'ignore))
    (should-error (funcall (gptel-extras-mcp-secret "item" "password"))
                  :type 'error)))

(ert-deftest gptel-extras-test-with-mcp-server-running ()
  "A running server's connection is used without starting anything."
  (let ((mcp-server-connections (make-hash-table :test #'equal))
        (started nil)
        (received nil))
    (puthash "calendar" 'connection mcp-server-connections)
    (cl-letf (((symbol-function 'require) #'ignore)
              ((symbol-function 'mcp--server-running-p) (lambda (_) t))
              ((symbol-function 'mcp-hub-start-all-server)
               (lambda (&rest _) (setq started t))))
      (gptel-extras--with-mcp-server "calendar" (lambda (c) (setq received c))))
    (should (eq received 'connection))
    (should-not started)))

(ert-deftest gptel-extras-test-with-mcp-server-starts-stopped-server ()
  "A stopped server is started alone, and FUNCTION runs once it is up."
  (let ((mcp-server-connections (make-hash-table :test #'equal))
        (running nil)
        (start-args nil)
        (received nil))
    (puthash "calendar" 'connection mcp-server-connections)
    (cl-letf (((symbol-function 'require) #'ignore)
              ((symbol-function 'mcp--server-running-p) (lambda (_) running))
              ((symbol-function 'mcp-hub-start-all-server)
               (lambda (callback servers)
                 (setq start-args servers running t)
                 (funcall callback))))
      (gptel-extras--with-mcp-server "calendar" (lambda (c) (setq received c))))
    (should (equal start-args '("calendar")))
    (should (eq received 'connection))))

(ert-deftest gptel-extras-test-with-mcp-server-reports-failed-start ()
  "When the server does not start, FUNCTION is not called."
  (let ((mcp-server-connections (make-hash-table :test #'equal))
        (received nil))
    (cl-letf (((symbol-function 'require) #'ignore)
              ((symbol-function 'mcp--server-running-p) #'ignore)
              ((symbol-function 'mcp-hub-start-all-server)
               (lambda (callback _servers) (funcall callback))))
      (gptel-extras--with-mcp-server "calendar" (lambda (c) (setq received c))))
    (should-not received)))

;;;; Starting curl from a directory that exists

(ert-deftest gptel-extras-test-start-in-existing-directory ()
  "The request starts in its own buffer, from a directory that exists.
The buffer current at the call stands for the one Emacs falls back to
once gptel has killed its prompt buffer."
  (let ((request (generate-new-buffer " request"))
        (fallback (generate-new-buffer " fallback"))
        (missing "/gptel-extras-test/no-such-directory/")
        started)
    (unwind-protect
        (progn
          (with-current-buffer fallback
            (setq default-directory missing)
            (gptel-extras-start-in-existing-directory
             (lambda (_fsm)
               (setq started (list (current-buffer) default-directory)))
             (gptel-make-fsm :info (list :buffer request)))
            (should (equal started (list request (buffer-local-value 'default-directory request))))
            (with-current-buffer request (setq default-directory missing))
            (gptel-extras-start-in-existing-directory
             (lambda (_fsm)
               (make-process :name "gptel-extras-test" :command '("true")
                             :connection-type 'pipe)
               (setq started default-directory))
             (gptel-make-fsm :info (list :buffer request)))
            (should (equal started temporary-file-directory))
            (should (equal (buffer-local-value 'default-directory request) missing))
            (kill-buffer request)
            (gptel-extras-start-in-existing-directory
             (lambda (_fsm) (setq started (list (current-buffer) default-directory)))
             (gptel-make-fsm :info (list :buffer request)))
            (should (equal started (list fallback temporary-file-directory)))))
      (mapc (lambda (b) (when (buffer-live-p b) (kill-buffer b)))
            (list request fallback)))))

(ert-deftest gptel-extras-test-existing-directory ()
  "A directory that exists and a remote one are kept; a missing one is not."
  (should (equal (gptel-extras--existing-directory temporary-file-directory)
                 temporary-file-directory))
  (should (equal (gptel-extras--existing-directory "/ssh:nowhere.invalid:/tmp/")
                 "/ssh:nowhere.invalid:/tmp/"))
  (should (equal (gptel-extras--existing-directory "/gptel-extras-test/missing/")
                 temporary-file-directory)))

(provide 'gptel-extras-test)
;;; gptel-extras-test.el ends here
