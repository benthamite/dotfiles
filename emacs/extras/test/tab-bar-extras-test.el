;;; tab-bar-extras-test.el --- Tests for tab-bar-extras -*- lexical-binding: t -*-

;; Tests for notification state management and global-mode-string
;; functions in tab-bar-extras.el.

;;; Code:

(require 'ert)
(require 'tab-bar-extras)

;;;; Get state

(ert-deftest tab-bar-extras-test-get-state-enable ()
  "Get-state returns t when action is `enable'."
  (should (eq (tab-bar-extras-get-state 'enable) t)))

(ert-deftest tab-bar-extras-test-get-state-disable ()
  "Get-state returns nil when action is `disable'."
  (should (eq (tab-bar-extras-get-state 'disable) nil)))

(ert-deftest tab-bar-extras-test-get-state-toggle-from-true ()
  "Get-state toggles to nil when var is currently t."
  (let ((tab-bar-extras-notifications-enabled t))
    (should (eq (tab-bar-extras-get-state nil 'tab-bar-extras-notifications-enabled) nil))))

(ert-deftest tab-bar-extras-test-get-state-toggle-from-false ()
  "Get-state toggles to t when var is currently nil."
  (let ((tab-bar-extras-notifications-enabled nil))
    (should (eq (tab-bar-extras-get-state nil 'tab-bar-extras-notifications-enabled) t))))

(ert-deftest tab-bar-extras-test-get-state-enable-ignores-var ()
  "Get-state returns t for `enable' regardless of var value."
  (let ((tab-bar-extras-notifications-enabled nil))
    (should (eq (tab-bar-extras-get-state 'enable 'tab-bar-extras-notifications-enabled) t))))

(ert-deftest tab-bar-extras-test-get-state-disable-ignores-var ()
  "Get-state returns nil for `disable' regardless of var value."
  (let ((tab-bar-extras-notifications-enabled t))
    (should (eq (tab-bar-extras-get-state 'disable 'tab-bar-extras-notifications-enabled) nil))))

;;;; Set global mode string

(ert-deftest tab-bar-extras-test-set-global-mode-string ()
  "Set-global-mode-string assigns the custom value."
  (let ((tab-bar-extras-global-mode-string '("test-element"))
        (global-mode-string nil))
    (tab-bar-extras-set-global-mode-string)
    (should (equal global-mode-string '("test-element")))))

(ert-deftest tab-bar-extras-test-set-global-mode-string-keeps-foreign ()
  "Set-global-mode-string keeps elements other packages added, after its own."
  (let ((tab-bar-extras-global-mode-string '("a" "b"))
        (global-mode-string '("b" wsp-indicator "a" sgn-indicator)))
    (tab-bar-extras-set-global-mode-string)
    (should (equal global-mode-string
                   '("a" "b" wsp-indicator sgn-indicator)))))

(ert-deftest tab-bar-extras-test-set-global-mode-string-drops-display-time ()
  "Set-global-mode-string drops the entry `display-time-mode' adds."
  (let ((tab-bar-extras-global-mode-string '("a"))
        (global-mode-string '(display-time-string foreign)))
    (tab-bar-extras-set-global-mode-string)
    (should (equal global-mode-string '("a" foreign)))))

(ert-deftest tab-bar-extras-test-set-global-mode-string-idempotent ()
  "Repeated resets do not duplicate elements."
  (let ((tab-bar-extras-global-mode-string '("a"))
        (global-mode-string '(foreign)))
    (tab-bar-extras-set-global-mode-string)
    (tab-bar-extras-set-global-mode-string)
    (should (equal global-mode-string '("a" foreign)))))

;;;; Toggle individual notifications

(ert-deftest tab-bar-extras-test-toggle-telega-notifications ()
  "Toggle-telega-notifications toggles the variable."
  (let ((tab-bar-extras-telega-notifications-enabled t))
    (tab-bar-extras-toggle-telega-notifications)
    (should-not tab-bar-extras-telega-notifications-enabled))
  (let ((tab-bar-extras-telega-notifications-enabled nil))
    (tab-bar-extras-toggle-telega-notifications)
    (should tab-bar-extras-telega-notifications-enabled)))

(ert-deftest tab-bar-extras-test-toggle-github-notifications ()
  "Toggle-github-notifications toggles the variable."
  (let ((tab-bar-extras-github-notifications-enabled t))
    (tab-bar-extras-toggle-github-notifications)
    (should-not tab-bar-extras-github-notifications-enabled))
  (let ((tab-bar-extras-github-notifications-enabled nil))
    (tab-bar-extras-toggle-github-notifications)
    (should tab-bar-extras-github-notifications-enabled)))

(ert-deftest tab-bar-extras-test-toggle-telega-enable ()
  "Toggle-telega-notifications with `enable' sets to t."
  (let ((tab-bar-extras-telega-notifications-enabled nil))
    (tab-bar-extras-toggle-telega-notifications 'enable)
    (should tab-bar-extras-telega-notifications-enabled)))

(ert-deftest tab-bar-extras-test-toggle-telega-disable ()
  "Toggle-telega-notifications with `disable' sets to nil."
  (let ((tab-bar-extras-telega-notifications-enabled t))
    (tab-bar-extras-toggle-telega-notifications 'disable)
    (should-not tab-bar-extras-telega-notifications-enabled)))

(ert-deftest tab-bar-extras-test-restore-skips-dead-clock ()
  "A task whose clock is not running is not shown again."
  (let ((org-clock-current-task "Dead task")
        (global-mode-string nil))
    (cl-letf (((symbol-function 'org-clocking-p) (lambda () nil))
              ((symbol-function 'org-clock-update-mode-line)
               (lambda (&rest _) (error "Should not update the mode line"))))
      (tab-bar-extras-restore-org-clock)
      (should-not global-mode-string))))

(ert-deftest tab-bar-extras-test-restore-shows-running-clock ()
  "A task whose clock is running is shown again."
  (let ((org-clock-current-task "Live task")
        (global-mode-string nil)
        updated)
    (cl-letf (((symbol-function 'org-clocking-p) (lambda () t))
              ((symbol-function 'org-clock-update-mode-line)
               (lambda (&rest _) (setq updated t))))
      (tab-bar-extras-restore-org-clock)
      (should (memq 'org-mode-line-string global-mode-string))
      (should updated))))

(provide 'tab-bar-extras-test)
;;; tab-bar-extras-test.el ends here
