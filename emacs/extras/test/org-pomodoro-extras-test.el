;;; org-pomodoro-extras-test.el --- Tests for org-pomodoro-extras -*- lexical-binding: t -*-

;; Tests for timer formatting in org-pomodoro-extras.el.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'org-pomodoro-extras)

;;;; format-timer

(ert-deftest org-pomodoro-extras-test-format-timer-zero-count ()
  "Format timer with zero pomodoro count."
  (let ((org-pomodoro-count 0)
        (org-pomodoro-format nil))
    (org-extras-pomodoro-format-timer)
    (should (string-match-p "%s" org-pomodoro-format))
    (should (string-match-p "|0" org-pomodoro-format))))

(ert-deftest org-pomodoro-extras-test-format-timer-positive-count ()
  "Format timer with a positive pomodoro count."
  (let ((org-pomodoro-count 5)
        (org-pomodoro-format nil))
    (org-extras-pomodoro-format-timer)
    (should (string-match-p "|5" org-pomodoro-format))))

(ert-deftest org-pomodoro-extras-test-format-timer-large-count ()
  "Format timer with a large pomodoro count."
  (let ((org-pomodoro-count 42)
        (org-pomodoro-format nil))
    (org-extras-pomodoro-format-timer)
    (should (string-match-p "|42" org-pomodoro-format))))

(ert-deftest org-pomodoro-extras-test-format-timer-contains-tomato ()
  "Format timer includes the tomato emoji."
  (let ((org-pomodoro-count 1)
        (org-pomodoro-format nil))
    (org-extras-pomodoro-format-timer)
    (should (string-prefix-p "\U0001F345" org-pomodoro-format))))

;;;; break lock

(defun org-pomodoro-extras-test--run-lock (script)
  "Run SCRIPT as the break lock and return the message it ends with."
  (let ((org-pomodoro-extras-break-lock-command (list "/bin/sh" "-c" script))
        (org-pomodoro-extras--break-lock-process nil)
        reported)
    (cl-letf (((symbol-function 'message)
               (lambda (format &rest args)
                 (setq reported (cons inhibit-message
                                      (apply #'format format args))))))
      (org-pomodoro-extras-start-break-lock)
      (with-timeout (10 (ert-fail "The break lock did not end"))
        (while (not reported)
          (accept-process-output nil 0.05))))
    reported))

(ert-deftest org-pomodoro-extras-test-break-lock-mode-toggles-hook ()
  "The mode adds the lock to the finished hook and removes it again."
  (let ((org-pomodoro-finished-hook nil)
        (org-pomodoro-extras-break-lock-mode nil))
    (org-pomodoro-extras-break-lock-mode 1)
    (should (memq 'org-pomodoro-extras-start-break-lock org-pomodoro-finished-hook))
    (org-pomodoro-extras-break-lock-mode -1)
    (should-not org-pomodoro-finished-hook)))

(ert-deftest org-pomodoro-extras-test-break-lock-logs-outcome-quietly ()
  "A lock that ends normally is logged without using the echo area."
  (should (equal (org-pomodoro-extras-test--run-lock "echo tapped")
                 '(t . "Break lock ended: tapped"))))

(ert-deftest org-pomodoro-extras-test-break-lock-echoes-failure ()
  "A lock that fails is reported in the echo area."
  (should (equal (org-pomodoro-extras-test--run-lock "echo broken; exit 1")
                 '(nil . "Break lock failed: broken"))))

(ert-deftest org-pomodoro-extras-test-break-lock-runs-once ()
  "A second lock is not started while one is running."
  (let ((org-pomodoro-extras-break-lock-command '("/bin/sleep" "30"))
        (org-pomodoro-extras--break-lock-process nil))
    (org-pomodoro-extras-start-break-lock)
    (let ((first org-pomodoro-extras--break-lock-process))
      (unwind-protect
          (progn
            (org-pomodoro-extras-start-break-lock)
            (should (eq first org-pomodoro-extras--break-lock-process)))
        (set-process-sentinel first #'ignore)
        (kill-buffer (process-buffer first))))))

(provide 'org-pomodoro-extras-test)
;;; org-pomodoro-extras-test.el ends here
