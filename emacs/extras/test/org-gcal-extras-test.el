;;; org-gcal-extras-test.el --- Tests for org-gcal-extras -*- lexical-binding: t -*-

;; Tests for calendar sync helpers in org-gcal-extras.el.

;;; Code:

(require 'ert)
(require 'cl-lib)

;; org-gcal may not be available in CI; skip all tests if so.
(defvar org-gcal-extras-test--loadable
  (condition-case nil
      (progn (require 'org-gcal-extras) t)
    (error nil))
  "Non-nil when org-gcal-extras loaded successfully.")

;;;; sync guards

(ert-deftest org-gcal-extras-test-fetch-not-guarded-twice ()
  "Fetch commands are guarded only through the sync functions they call.
Guarding `org-gcal-fetch' as well made the guards refuse its inner call
to `org-gcal-sync', so fetching never ran."
  (skip-unless org-gcal-extras-test--loadable)
  (dolist (guard '(org-gcal-extras--prevent-concurrent-sync
                   org-gcal-extras--prevent-reentrant-sync))
    (should (advice-member-p guard 'org-gcal-sync))
    (should (advice-member-p guard 'org-gcal-sync-buffer))
    (should-not (advice-member-p guard 'org-gcal-fetch))
    (should-not (advice-member-p guard 'org-gcal-fetch-buffer))))

(ert-deftest org-gcal-extras-test-scheduled-sync-chain-failure-is-reported ()
  "A sync chain that a scheduled job started reports its later failure."
  (skip-unless org-gcal-extras-test--loadable)
  (require 'simple-extras)
  (let ((org-gcal-extras--sync-chain-active nil)
        reported chain)
    (cl-letf (((symbol-function 'simple-extras-scheduled-job-failed)
               (lambda (job err &optional immediate)
                 (push (list job (error-message-string err) immediate) reported))))
      (let ((simple-extras-scheduled-job-current 'org-gcal-sync)
            (simple-extras-scheduled-job-immediate t))
        (setq chain (org-gcal-extras--prevent-concurrent-sync
                     (lambda ()
                       (deferred:nextc (deferred:succeed nil)
                         (lambda (_) (error "Got error 401")))))))
      (ignore-errors (deferred:sync! chain)))
    (should (equal reported '((org-gcal-sync "Got error 401" t))))
    (should-not org-gcal-extras--sync-chain-active)))

;;;; event filters

(ert-deftest org-gcal-extras-test-not-working-location-p ()
  "Working-location events are filtered out; ordinary events are kept."
  (skip-unless org-gcal-extras-test--loadable)
  (should-not (org-gcal-extras-not-working-location-p
               '(:eventType "workingLocation" :summary "Office")))
  (should (org-gcal-extras-not-working-location-p
           '(:eventType "default" :summary "Meeting"))))

;;;; inhibit-modification-hooks

(ert-deftest org-gcal-extras-test-inhibit-hooks-calls-orig-fun ()
  "Advice wrapper calls orig-fun with the provided args."
  (skip-unless org-gcal-extras-test--loadable)
  (let (called-with)
    (cl-letf (((symbol-function 'org-gcal-extras--reset-element-cache)
               #'ignore))
      (org-gcal-extras--inhibit-modification-hooks
       (lambda (&rest args) (setq called-with args) 'ok)
       'arg1 'arg2))
    (should (equal '(arg1 arg2) called-with))))

(ert-deftest org-gcal-extras-test-inhibit-hooks-sets-inhibit-t ()
  "Variable `inhibit-modification-hooks' is t inside the advice wrapper."
  (skip-unless org-gcal-extras-test--loadable)
  (let (hooks-value)
    (cl-letf (((symbol-function 'org-gcal-extras--reset-element-cache)
               #'ignore))
      (org-gcal-extras--inhibit-modification-hooks
       (lambda (&rest _args) (setq hooks-value inhibit-modification-hooks))))
    (should (eq t hooks-value))))

(ert-deftest org-gcal-extras-test-inhibit-hooks-passes-through-return ()
  "Return value of orig-fun is passed through by the advice wrapper."
  (skip-unless org-gcal-extras-test--loadable)
  (cl-letf (((symbol-function 'org-gcal-extras--reset-element-cache)
             #'ignore))
    (let ((result (org-gcal-extras--inhibit-modification-hooks
                   (lambda (&rest _args) 42))))
      (should (equal 42 result)))))

(ert-deftest org-gcal-extras-test-inhibit-hooks-passes-through-nil ()
  "A nil return value from orig-fun is passed through correctly."
  (skip-unless org-gcal-extras-test--loadable)
  (cl-letf (((symbol-function 'org-gcal-extras--reset-element-cache)
             #'ignore))
    (let ((result (org-gcal-extras--inhibit-modification-hooks
                   (lambda (&rest _args) nil))))
      (should (null result)))))

;;;; reset-element-cache

(ert-deftest org-gcal-extras-test-reset-cache-noop-outside-org-mode ()
  "Does nothing when not in `org-mode'."
  (skip-unless org-gcal-extras-test--loadable)
  (let (cache-reset-called)
    (cl-letf (((symbol-function 'org-element-cache-reset)
               (lambda () (setq cache-reset-called t))))
      (with-temp-buffer
        (fundamental-mode)
        (org-gcal-extras--reset-element-cache))
      (should-not cache-reset-called))))

(ert-deftest org-gcal-extras-test-reset-cache-noop-when-fboundp-missing ()
  "Does not error when `org-element--cache-active-p' is not available."
  (skip-unless org-gcal-extras-test--loadable)
  (let (cache-reset-called)
    (with-temp-buffer
      (org-mode)
      ;; Enter org-mode first, then set up mocks so org-mode init does
      ;; not interfere with our tracking flag.
      (let ((saved-fn (symbol-function 'org-element--cache-active-p)))
        (unwind-protect
            (progn
              (fmakunbound 'org-element--cache-active-p)
              (cl-letf (((symbol-function 'org-element-cache-reset)
                         (lambda () (setq cache-reset-called t))))
                (org-gcal-extras--reset-element-cache)))
          (fset 'org-element--cache-active-p saved-fn))))
    (should-not cache-reset-called)))

(ert-deftest org-gcal-extras-test-reset-cache-called-when-active ()
  "Calls `org-element-cache-reset' when cache is active in org-mode."
  (skip-unless org-gcal-extras-test--loadable)
  (let (cache-reset-called)
    (with-temp-buffer
      (org-mode)
      ;; Set up mocks after org-mode init to avoid false positives.
      (cl-letf (((symbol-function 'org-element--cache-active-p)
                 (lambda () t))
                ((symbol-function 'org-element-cache-reset)
                 (lambda () (setq cache-reset-called t))))
        (org-gcal-extras--reset-element-cache)))
    (should cache-reset-called)))

(ert-deftest org-gcal-extras-test-reset-cache-skipped-when-inactive ()
  "Does not call `org-element-cache-reset' when cache is inactive."
  (skip-unless org-gcal-extras-test--loadable)
  (let (cache-reset-called)
    (with-temp-buffer
      (org-mode)
      ;; Set up mocks after org-mode init to avoid false positives.
      (cl-letf (((symbol-function 'org-element--cache-active-p)
                 (lambda () nil))
                ((symbol-function 'org-element-cache-reset)
                 (lambda () (setq cache-reset-called t))))
        (org-gcal-extras--reset-element-cache)))
    (should-not cache-reset-called)))

;;;; entry-id scan cache reset

(ert-deftest org-gcal-extras-test-reset-open-org-buffer-caches ()
  "Resets caches in open Org buffers only."
  (skip-unless org-gcal-extras-test--loadable)
  (let (buffers)
    (with-temp-buffer
      (rename-buffer "org-gcal-extras-test-org")
      (org-mode)
      (with-temp-buffer
        (rename-buffer "org-gcal-extras-test-fundamental")
        (fundamental-mode)
        (cl-letf (((symbol-function 'org-gcal-extras--reset-element-cache)
                   (lambda ()
                     (when (derived-mode-p 'org-mode)
                       (push (buffer-name) buffers)))))
          (org-gcal-extras--reset-open-org-buffer-caches))))
    (should (member "org-gcal-extras-test-org" buffers))
    (should-not (member "org-gcal-extras-test-fundamental" buffers))))

(ert-deftest org-gcal-extras-test-entry-id-scan-resets-caches ()
  "Resets caches around org-gcal entry-id scans."
  (skip-unless org-gcal-extras-test--loadable)
  (let ((reset-count 0))
    (cl-letf (((symbol-function 'org-gcal-extras--reset-open-org-buffer-caches)
               (lambda () (cl-incf reset-count))))
      (org-gcal-extras--reset-caches-around-entry-id-scan
       (lambda (&rest args) args)
       org-gcal-entry-id-property
       'file 'silent))
    (should (= 2 reset-count))))

(ert-deftest org-gcal-extras-test-non-entry-id-scan-skips-cache-reset ()
  "Does not reset caches around unrelated generic ID scans."
  (skip-unless org-gcal-extras-test--loadable)
  (let ((reset-count 0))
    (cl-letf (((symbol-function 'org-gcal-extras--reset-open-org-buffer-caches)
               (lambda () (cl-incf reset-count))))
      (org-gcal-extras--reset-caches-around-entry-id-scan
       (lambda (&rest args) args)
       "ID"
       'file 'silent))
    (should (= 0 reset-count))))

(ert-deftest org-gcal-extras-test-not-birthday-p ()
  "Rejects Google birthday events and keeps every other event type."
  (skip-unless org-gcal-extras-test--loadable)
  (should-not (org-gcal-extras-not-birthday-p '(:eventType "birthday")))
  (should (org-gcal-extras-not-birthday-p '(:eventType "default")))
  (should (org-gcal-extras-not-birthday-p '(:summary "No type"))))

;;;; Saved sign-ins

(defun org-gcal-extras-test--save-token (file token encrypt)
  "Save TOKEN as the secret of an account in the plstore FILE.
ENCRYPT stands in for `epg-encrypt-string'."
  (cl-letf (((symbol-function 'epg-list-keys) #'ignore)
            ((symbol-function 'epg-encrypt-string) encrypt)
            ((symbol-function 'epg-decrypt-string)
             (lambda (&rest _) "((\"account\" :token \"old\"))")))
    (let ((plstore-encrypt-to '("key"))
          (plstore-select-keys 'silent)
          (inhibit-message t)
          (store (plstore-open file)))
      (unwind-protect
          (progn
            (plstore-put store "account" nil (list :token token))
            (plstore-save store))
        (plstore-close store)))))

(defun org-gcal-extras-test--contents (file)
  "Return the contents of FILE."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(ert-deftest org-gcal-extras-test-failed-encryption-keeps-the-sign-ins ()
  "A save whose encryption fails or yields nothing leaves the file as it was."
  (skip-unless org-gcal-extras-test--loadable)
  (let ((file (make-temp-file "plstore"))
        (good (lambda (&rest _) "-----BEGIN PGP MESSAGE-----\nx")))
    (unwind-protect
        (progn
          (org-gcal-extras-test--save-token file "old" good)
          (let ((before (org-gcal-extras-test--contents file)))
            (should (string-search "BEGIN PGP MESSAGE" before))
            (dolist (encrypt (list (lambda (&rest _)
                                     (save-some-buffers t)
                                     (error "Encryption failed"))
                                   (lambda (&rest _) "")
                                   #'ignore))
              (should-error (org-gcal-extras-test--save-token file "new" encrypt))
              (should (equal before (org-gcal-extras-test--contents file)))))
          (org-gcal-extras-test--save-token
           file "new" (lambda (&rest _) "-----BEGIN PGP MESSAGE-----\ny"))
          (should (string-search "MESSAGE-----\ny" (org-gcal-extras-test--contents file))))
      (delete-file file))))

(provide 'org-gcal-extras-test)
;;; org-gcal-extras-test.el ends here
