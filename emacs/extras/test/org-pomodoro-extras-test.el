;;; org-pomodoro-extras-test.el --- Tests for org-pomodoro-extras -*- lexical-binding: t -*-

;; Tests for org-pomodoro-extras.el.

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

(ert-deftest org-pomodoro-extras-test-break-lock-mode-toggles-hooks ()
  "The mode adds its functions to both hooks and removes them again."
  (let ((org-pomodoro-finished-hook nil)
        (org-pomodoro-break-finished-hook nil)
        (org-pomodoro-extras--auto-start-timer nil)
        (org-pomodoro-extras-break-lock-mode nil))
    (org-pomodoro-extras-break-lock-mode 1)
    (should (memq 'org-pomodoro-extras-start-break-lock org-pomodoro-finished-hook))
    (should (memq 'org-pomodoro-extras--note-finished org-pomodoro-finished-hook))
    (should (memq 'org-pomodoro-extras--await-return org-pomodoro-break-finished-hook))
    (org-pomodoro-extras-break-lock-mode -1)
    (should-not org-pomodoro-finished-hook)
    (should-not org-pomodoro-break-finished-hook)))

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

;;;; automatic start

(defmacro org-pomodoro-extras-test--with-auto-start (&rest body)
  "Run BODY with the mode on and the default options.
No pomodoro is running, and the last one has just finished."
  (declare (indent 0) (debug t))
  `(let ((org-pomodoro-finished-hook nil)
         (org-pomodoro-break-finished-hook nil)
         (org-pomodoro-started-hook nil)
         (org-pomodoro-extras-break-lock-mode nil)
         (org-pomodoro-extras--break-lock-process nil)
         (org-pomodoro-extras--auto-start-timer nil)
         (org-pomodoro-extras-auto-start-delay 4)
         (org-pomodoro-extras-auto-start-limit 120)
         (org-pomodoro-extras--last-finished (current-time))
         (org-pomodoro-state :none)
         (org-pomodoro-end-time nil)
         (org-pomodoro-timer nil)
         (org-pomodoro-last-clock-in nil)
         (org-pomodoro-count 0)
         (org-pomodoro-play-sounds nil))
     (org-pomodoro-extras-break-lock-mode 1)
     (unwind-protect
         (progn ,@body)
       (org-pomodoro-reset)
       (org-pomodoro-extras-break-lock-mode -1))))

(defun org-pomodoro-extras-test--rest-started ()
  "Return the break that ending the lock starts, as (STATE SHORT LONG).
SHORT and LONG are the break lengths in force.  Return nil if none starts."
  (let (started)
    (cl-letf (((symbol-function 'org-pomodoro-start)
               (lambda (state)
                 (setq started (list state org-pomodoro-short-break-length
                                     org-pomodoro-long-break-length)))))
      (org-pomodoro-extras--start-rest))
    started))

(defun org-pomodoro-extras-test--run-break (state seconds)
  "Pretend that a break in STATE has SECONDS left."
  (setq org-pomodoro-state state
        org-pomodoro-end-time (time-add nil seconds)))

(ert-deftest org-pomodoro-extras-test-lock-end-starts-rest ()
  "The end of the lock starts a break as long as the delay."
  (org-pomodoro-extras-test--with-auto-start
    (let (started)
      (cl-letf (((symbol-function 'org-pomodoro-start)
                 (lambda (state)
                   (setq started (list state org-pomodoro-short-break-length)))))
        (org-pomodoro-extras-test--run-lock "echo tapped"))
      (should (equal started '(:short-break 4))))))

(ert-deftest org-pomodoro-extras-test-rest-replaces-shorter-break ()
  "A running break with less time left than the delay is replaced."
  (org-pomodoro-extras-test--with-auto-start
    (org-pomodoro-extras-test--run-break :short-break 60)
    (should (equal (org-pomodoro-extras-test--rest-started) '(:short-break 4 4)))
    (org-pomodoro-extras-test--run-break :long-break 60)
    (should (equal (org-pomodoro-extras-test--rest-started) '(:long-break 4 4)))))

(ert-deftest org-pomodoro-extras-test-rest-keeps-longer-break ()
  "A running break with more time left than the delay is left alone."
  (org-pomodoro-extras-test--with-auto-start
    (org-pomodoro-extras-test--run-break :long-break 900)
    (should-not (org-pomodoro-extras-test--rest-started))))

(ert-deftest org-pomodoro-extras-test-rest-keeps-running-pomodoro ()
  "A pomodoro that is already running is not interrupted by a break."
  (org-pomodoro-extras-test--with-auto-start
    (org-pomodoro-extras-test--run-break :pomodoro 900)
    (should-not (org-pomodoro-extras-test--rest-started))))

(ert-deftest org-pomodoro-extras-test-no-rest-without-delay-or-mode ()
  "No break starts when the delay is nil or the mode is off."
  (org-pomodoro-extras-test--with-auto-start
    (let ((org-pomodoro-extras-auto-start-delay nil))
      (should-not (org-pomodoro-extras-test--rest-started)))
    (org-pomodoro-extras-break-lock-mode -1)
    (should-not (org-pomodoro-extras-test--rest-started))))

(ert-deftest org-pomodoro-extras-test-no-rest-long-after-pomodoro ()
  "No break starts when no pomodoro finished, or one did too long ago."
  (org-pomodoro-extras-test--with-auto-start
    (cl-letf (((symbol-function 'message) #'ignore))
      (let ((org-pomodoro-extras--last-finished nil))
        (should-not (org-pomodoro-extras-test--rest-started)))
      (let ((org-pomodoro-extras--last-finished (time-subtract nil 7260)))
        (should-not (org-pomodoro-extras-test--rest-started))
        (let ((org-pomodoro-extras-auto-start-limit nil))
          (should (org-pomodoro-extras-test--rest-started)))))))

(ert-deftest org-pomodoro-extras-test-finished-pomodoro-is-noted ()
  "A finished pomodoro records when it finished."
  (org-pomodoro-extras-test--with-auto-start
    (setq org-pomodoro-extras--last-finished nil)
    (cl-letf (((symbol-function 'org-pomodoro-extras-start-break-lock) #'ignore))
      (run-hooks 'org-pomodoro-finished-hook))
    (should (< (float-time (time-since org-pomodoro-extras--last-finished)) 5))))

(ert-deftest org-pomodoro-extras-test-break-end-waits-for-you ()
  "A finished break starts the wait for your return."
  (org-pomodoro-extras-test--with-auto-start
    (run-hooks 'org-pomodoro-break-finished-hook)
    (should (eq (timer--function org-pomodoro-extras--auto-start-timer)
                'org-pomodoro-extras--start-if-present))
    (org-pomodoro-extras--cancel-auto-start)
    (should-not org-pomodoro-extras--auto-start-timer)))

(ert-deftest org-pomodoro-extras-test-break-end-ignored-while-locked ()
  "A break that finishes while the lock is running starts no wait."
  (org-pomodoro-extras-test--with-auto-start
    (let ((org-pomodoro-extras-break-lock-command '("/bin/sleep" "30")))
      (org-pomodoro-extras-start-break-lock)
      (unwind-protect
          (progn
            (run-hooks 'org-pomodoro-break-finished-hook)
            (should-not org-pomodoro-extras--auto-start-timer))
        (set-process-sentinel org-pomodoro-extras--break-lock-process #'ignore)
        (kill-buffer (process-buffer org-pomodoro-extras--break-lock-process))))))

(ert-deftest org-pomodoro-extras-test-break-end-ignored-without-delay ()
  "A finished break starts no wait when the delay is nil."
  (org-pomodoro-extras-test--with-auto-start
    (let ((org-pomodoro-extras-auto-start-delay nil))
      (run-hooks 'org-pomodoro-break-finished-hook)
      (should-not org-pomodoro-extras--auto-start-timer))))

(defun org-pomodoro-extras-test--check-presence (idle)
  "Run one presence check and return what it did.
IDLE is the number of seconds without input.  Return a cons of whether a
pomodoro was started and whether the wait goes on."
  (let (started)
    (setq org-pomodoro-extras--auto-start-timer (run-at-time 3600 nil #'ignore))
    (cl-letf (((symbol-function 'org-user-idle-seconds) (lambda () idle))
              ((symbol-function 'org-pomodoro-extras--start-next)
               (lambda () (setq started t)))
              ((symbol-function 'message) #'ignore))
      (org-pomodoro-extras--start-if-present))
    (prog1 (cons started (and org-pomodoro-extras--auto-start-timer t))
      (org-pomodoro-extras--cancel-auto-start))))

(ert-deftest org-pomodoro-extras-test-presence-starts-pomodoro ()
  "The pomodoro starts when the computer was used in the last minute."
  (org-pomodoro-extras-test--with-auto-start
    (should (equal (org-pomodoro-extras-test--check-presence 3) '(t . nil)))))

(ert-deftest org-pomodoro-extras-test-absence-keeps-waiting ()
  "The pomodoro does not start while you are away, and the wait goes on."
  (org-pomodoro-extras-test--with-auto-start
    (should (equal (org-pomodoro-extras-test--check-presence 600) '(nil . t)))))

(ert-deftest org-pomodoro-extras-test-limit-ends-wait ()
  "Past the limit the wait ends without a pomodoro, even if you are here."
  (org-pomodoro-extras-test--with-auto-start
    (setq org-pomodoro-extras--last-finished (time-subtract nil 7260))
    (should (equal (org-pomodoro-extras-test--check-presence 3) '(nil . nil)))
    (let ((org-pomodoro-extras-auto-start-limit nil))
      (should (equal (org-pomodoro-extras-test--check-presence 3) '(t . nil))))))

(ert-deftest org-pomodoro-extras-test-own-start-ends-wait ()
  "The wait ends without a second start once a pomodoro or break is running."
  (org-pomodoro-extras-test--with-auto-start
    (org-pomodoro-extras-test--run-break :pomodoro 900)
    (should (equal (org-pomodoro-extras-test--check-presence 3) '(nil . nil)))))

(defun org-pomodoro-extras-test--call-with-task (keyword function)
  "Call FUNCTION in an Org buffer whose second task was the last one clocked.
KEYWORD is that task's TODO keyword.  The buffer is narrowed to its first task,
and point is there."
  (let ((org-clock-history nil)
        (org-clock-persist nil)
        (org-todo-keywords '((sequence "TODO" "|" "DONE"))))
    (with-temp-buffer
      (org-mode)
      (insert "* TODO Other\n* " keyword " Task\n")
      (forward-line -1)
      (let ((inhibit-message t))
        (org-clock-in)
        (org-clock-out))
      (narrow-to-region (point-min) (line-beginning-position))
      (unwind-protect
          (funcall function)
        (when (org-clocking-p)
          (let ((inhibit-message t))
            (org-clock-cancel)))))))

(defun org-pomodoro-extras-test--start-next ()
  "Start the next pomodoro from another buffer and return what happened.
Return a plist: :started is (STATE BUFFER HEADING) as the pomodoro started,
:notice is the notification's title and body, and :message is the echo."
  (let (started notice echo)
    (cl-letf (((symbol-function 'org-pomodoro-start)
               (lambda (state)
                 (setq started
                       (list state (current-buffer) (org-get-heading t t t t)))))
              ((symbol-function 'org-pomodoro-notify)
               (lambda (title body) (setq notice (list title body))))
              ((symbol-function 'message)
               (lambda (format &rest args)
                 (unless inhibit-message
                   (setq echo (apply #'format format args))))))
      (with-temp-buffer
        (org-pomodoro-extras--start-next)))
    (list :started started :notice notice :message echo)))

(ert-deftest org-pomodoro-extras-test-start-next-resumes-last-task ()
  "The next pomodoro clocks in the last task and starts on its heading."
  (org-pomodoro-extras-test--with-auto-start
    (org-pomodoro-extras-test--call-with-task
     "TODO"
     (lambda ()
       (let ((buffer (current-buffer))
             (result (org-pomodoro-extras-test--start-next)))
         (should (equal (plist-get result :started)
                        (list :pomodoro buffer "Task")))
         (should (equal (plist-get result :notice) '("Pomodoro started" "Task")))
         (should-not (plist-get result :message))
         (should (eq (marker-buffer org-clock-marker) buffer))
         (should (equal org-clock-heading "Task"))
         (should org-pomodoro-last-clock-in))))))

(ert-deftest org-pomodoro-extras-test-start-next-skips-done-task ()
  "No pomodoro starts on a task that is done, and the user is told."
  (org-pomodoro-extras-test--with-auto-start
    (org-pomodoro-extras-test--call-with-task
     "DONE"
     (lambda ()
       (let ((result (org-pomodoro-extras-test--start-next)))
         (should-not (plist-get result :started))
         (should-not (org-clocking-p))
         (should (equal (plist-get result :message)
                        "Pomodoro not started: the task clocked last is done"))
         (should (equal (plist-get result :notice)
                        '("Pomodoro not started"
                          "The task clocked last is done."))))))))

(ert-deftest org-pomodoro-extras-test-start-next-needs-a-task ()
  "No pomodoro starts when no task was clocked before, and the user is told."
  (org-pomodoro-extras-test--with-auto-start
    (let* ((org-clock-history nil)
           (result (org-pomodoro-extras-test--start-next)))
      (should-not (plist-get result :started))
      (should (equal (plist-get result :message)
                     "Pomodoro not started: there is no task to clock in")))))

(ert-deftest org-pomodoro-extras-test-chain-starts-next-pomodoro ()
  "A finished pomodoro, a tap and the rest lead to a pomodoro on the same task.
Nothing in `org-pomodoro' is replaced except its notifications, so the timers,
the hooks and the clock are the real ones.  The lock outlasts the first break."
  (org-pomodoro-extras-test--with-auto-start
    (let ((org-pomodoro-length 0.01)
          (org-pomodoro-short-break-length 0.01)
          (org-pomodoro-long-break-length 0.01)
          (org-pomodoro-extras-auto-start-delay 0.01)
          (org-pomodoro-extras-break-lock-command
           '("/bin/sh" "-c" "sleep 2; echo tapped"))
          (starts 0))
      (setq org-pomodoro-extras--last-finished nil)
      (add-hook 'org-pomodoro-started-hook (lambda () (setq starts (1+ starts))))
      (cl-letf (((symbol-function 'org-pomodoro-notify) #'ignore)
                ((symbol-function 'org-user-idle-seconds) (lambda () 0)))
        (org-pomodoro-extras-test--call-with-task
         "TODO"
         (lambda ()
           (let ((buffer (current-buffer))
                 (inhibit-message t))
             (org-with-wide-buffer
              (goto-char (point-max))
              (forward-line -1)
              (org-clock-in))
             (org-pomodoro-start :pomodoro)
             (unwind-protect
                 (progn
                   (with-timeout (20 (ert-fail "No second pomodoro started"))
                     (while (< starts 2)
                       (accept-process-output nil 0.05)))
                   (should (eq org-pomodoro-state :pomodoro))
                   (should (eq (marker-buffer org-clock-marker) buffer))
                   (should (equal org-clock-heading "Task")))
               (org-pomodoro-reset)
               (org-pomodoro-extras--cancel-auto-start)
               (when (process-live-p org-pomodoro-extras--break-lock-process)
                 (set-process-sentinel org-pomodoro-extras--break-lock-process
                                       #'ignore)
                 (kill-buffer
                  (process-buffer org-pomodoro-extras--break-lock-process)))))))))))

(provide 'org-pomodoro-extras-test)
;;; org-pomodoro-extras-test.el ends here
