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
  "The mode adds its functions to the hooks and removes them again."
  (let ((org-pomodoro-finished-hook nil)
        (org-pomodoro-break-finished-hook nil)
        (org-pomodoro-started-hook nil)
        (org-pomodoro-killed-hook nil)
        (org-pomodoro-extras--ask-process nil)
        (org-pomodoro-extras--answer nil)
        (org-pomodoro-extras--auto-start-timer nil)
        (org-pomodoro-extras-break-lock-mode nil))
    (org-pomodoro-extras-break-lock-mode 1)
    (should (memq 'org-pomodoro-extras-start-break-lock org-pomodoro-finished-hook))
    (should (memq 'org-pomodoro-extras--note-finished org-pomodoro-finished-hook))
    (should (memq 'org-pomodoro-extras--await-return org-pomodoro-break-finished-hook))
    (should (memq 'org-pomodoro-extras--cancel-auto-start org-pomodoro-started-hook))
    (should (memq 'org-pomodoro-extras--cancel-auto-start org-pomodoro-killed-hook))
    (org-pomodoro-extras-break-lock-mode -1)
    (should-not org-pomodoro-finished-hook)
    (should-not org-pomodoro-break-finished-hook)
    (should-not org-pomodoro-started-hook)
    (should-not org-pomodoro-killed-hook)))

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
  "Run BODY with the mode on, the default options and no question asked.
No pomodoro is running, and the last one has just finished."
  (declare (indent 0) (debug t))
  `(let ((org-pomodoro-finished-hook nil)
         (org-pomodoro-break-finished-hook nil)
         (org-pomodoro-started-hook nil)
         (org-pomodoro-killed-hook nil)
         (org-pomodoro-extras-break-lock-mode nil)
         (org-pomodoro-extras--break-lock-process nil)
         (org-pomodoro-extras--ask-process nil)
         (org-pomodoro-extras--answer nil)
         (org-pomodoro-extras--auto-start-timer nil)
         (org-pomodoro-extras-auto-start t)
         (org-pomodoro-extras-ask-command nil)
         (org-pomodoro-extras-auto-start-limit 120)
         (org-pomodoro-extras--last-finished (current-time))
         (org-pomodoro-short-break-length 5)
         (org-pomodoro-long-break-length 20)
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
       (org-pomodoro-extras-test--discard org-pomodoro-extras--ask-process)
       (org-pomodoro-extras-break-lock-mode -1))))

(defun org-pomodoro-extras-test--discard (process)
  "Kill PROCESS and its buffer without running its sentinel."
  (when (processp process)
    (set-process-sentinel process #'ignore)
    (when (buffer-live-p (process-buffer process))
      (kill-buffer (process-buffer process)))
    (when (process-live-p process)
      (delete-process process))))

(defun org-pomodoro-extras-test--rest-started ()
  "Return the state of the break that ending the lock starts, or nil."
  (let (started)
    (cl-letf (((symbol-function 'org-pomodoro-start)
               (lambda (state) (setq started state))))
      (org-pomodoro-extras--start-rest))
    started))

(defun org-pomodoro-extras-test--run-break (state seconds)
  "Pretend that a break in STATE has SECONDS left."
  (setq org-pomodoro-state state
        org-pomodoro-end-time (time-add nil seconds)))

(defun org-pomodoro-extras-test--ask (script)
  "Run SCRIPT as the question and return the echo once it has ended."
  (let ((org-pomodoro-extras-ask-command (list "/bin/sh" "-c" script))
        echo)
    (cl-letf (((symbol-function 'org-pomodoro-notify) #'ignore)
              ((symbol-function 'message)
               (lambda (format &rest args)
                 (unless inhibit-message
                   (setq echo (apply #'format format args))))))
      (org-pomodoro-extras--ask)
      (with-timeout (10 (ert-fail "The question did not end"))
        (while org-pomodoro-extras--ask-process
          (accept-process-output nil 0.05))))
    echo))

(ert-deftest org-pomodoro-extras-test-lock-end-starts-break ()
  "The end of the lock starts a break of the usual length from the beginning."
  (org-pomodoro-extras-test--with-auto-start
    (cl-letf (((symbol-function 'org-pomodoro-notify) #'ignore))
      (org-pomodoro-extras-test--run-lock "echo tapped"))
    (should (eq org-pomodoro-state :short-break))
    (should (< 290 (org-pomodoro-remaining-seconds) 301))
    (should (eq org-pomodoro-extras--answer 'yes))))

(ert-deftest org-pomodoro-extras-test-rest-replaces-running-break ()
  "A running break is replaced, whatever time it has left."
  (org-pomodoro-extras-test--with-auto-start
    (org-pomodoro-extras-test--run-break :short-break 60)
    (should (eq (org-pomodoro-extras-test--rest-started) :short-break))
    (org-pomodoro-extras-test--run-break :long-break 900)
    (should (eq (org-pomodoro-extras-test--rest-started) :long-break))))

(ert-deftest org-pomodoro-extras-test-rest-keeps-running-pomodoro ()
  "A pomodoro that is already running is not interrupted by a break."
  (org-pomodoro-extras-test--with-auto-start
    (org-pomodoro-extras-test--run-break :pomodoro 900)
    (should-not (org-pomodoro-extras-test--rest-started))))

(ert-deftest org-pomodoro-extras-test-no-rest-when-off ()
  "No break starts when the option or the mode is off."
  (org-pomodoro-extras-test--with-auto-start
    (let ((org-pomodoro-extras-auto-start nil))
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

(ert-deftest org-pomodoro-extras-test-question-records-answer ()
  "The last line the question prints becomes the answer, quietly."
  (org-pomodoro-extras-test--with-auto-start
    (org-pomodoro-extras-test--run-break :short-break 60)
    (should-not (org-pomodoro-extras-test--ask "echo yes"))
    (should (eq org-pomodoro-extras--answer 'yes))
    (should-not (org-pomodoro-extras-test--ask "echo no"))
    (should (eq org-pomodoro-extras--answer 'no))
    (should-not (org-pomodoro-extras-test--ask "echo unanswered"))
    (should (eq org-pomodoro-extras--answer 'no))))

(ert-deftest org-pomodoro-extras-test-question-failure-is-reported ()
  "A question that could not be asked starts nothing, and the user is told."
  (org-pomodoro-extras-test--with-auto-start
    (should (equal (org-pomodoro-extras-test--ask "echo no phone; exit 1")
                   (concat "Pomodoro not started: "
                           "your phone could not be asked (no phone)")))
    (should (eq org-pomodoro-extras--answer 'failed))
    (run-hooks 'org-pomodoro-break-finished-hook)
    (should-not org-pomodoro-extras--auto-start-timer)))

(ert-deftest org-pomodoro-extras-test-question-ends-at-the-limit ()
  "The question is given the time left until the limit, if there is a limit."
  (org-pomodoro-extras-test--with-auto-start
    (should (equal (org-pomodoro-extras--ask-timeout-arguments)
                   '("--timeout" "7200")))
    (let ((org-pomodoro-extras-auto-start-limit nil))
      (should-not (org-pomodoro-extras--ask-timeout-arguments)))))

(ert-deftest org-pomodoro-extras-test-break-end-waits-for-you ()
  "A finished break starts the wait for your return once you said yes."
  (org-pomodoro-extras-test--with-auto-start
    (setq org-pomodoro-extras--answer 'yes)
    (run-hooks 'org-pomodoro-break-finished-hook)
    (should (eq (timer--function org-pomodoro-extras--auto-start-timer)
                'org-pomodoro-extras--start-if-present))
    (org-pomodoro-extras--cancel-auto-start)
    (should-not org-pomodoro-extras--auto-start-timer)))

(ert-deftest org-pomodoro-extras-test-break-end-needs-yes ()
  "A finished break starts no wait after a no, or when nothing was asked."
  (org-pomodoro-extras-test--with-auto-start
    (dolist (answer '(no nil))
      (setq org-pomodoro-extras--answer answer)
      (run-hooks 'org-pomodoro-break-finished-hook)
      (should-not org-pomodoro-extras--auto-start-timer))))

(ert-deftest org-pomodoro-extras-test-break-end-reminds-of-open-question ()
  "A break that finishes before the answer says that the answer is awaited."
  (org-pomodoro-extras-test--with-auto-start
    (let ((org-pomodoro-extras-ask-command '("/bin/sleep" "30"))
          echo)
      (cl-letf (((symbol-function 'org-pomodoro-notify) #'ignore)
                ((symbol-function 'message)
                 (lambda (format &rest args)
                   (setq echo (apply #'format format args)))))
        (org-pomodoro-extras--ask)
        (run-hooks 'org-pomodoro-break-finished-hook))
      (should-not org-pomodoro-extras--auto-start-timer)
      (should (equal echo
                     "The next pomodoro starts when you answer on your phone")))))

(ert-deftest org-pomodoro-extras-test-late-yes-starts-wait ()
  "A yes that comes after the break starts the wait; one during it does not."
  (org-pomodoro-extras-test--with-auto-start
    (org-pomodoro-extras-test--run-break :short-break 60)
    (org-pomodoro-extras--note-answer "yes")
    (should-not org-pomodoro-extras--auto-start-timer)
    (setq org-pomodoro-state :none)
    (org-pomodoro-extras--note-answer "yes")
    (should org-pomodoro-extras--auto-start-timer)
    (org-pomodoro-extras--cancel-auto-start)))

(ert-deftest org-pomodoro-extras-test-break-end-ignored-while-locked ()
  "A break that finishes while the lock is running starts no wait."
  (org-pomodoro-extras-test--with-auto-start
    (let ((org-pomodoro-extras-break-lock-command '("/bin/sleep" "30")))
      (setq org-pomodoro-extras--answer 'yes)
      (org-pomodoro-extras-start-break-lock)
      (unwind-protect
          (progn
            (run-hooks 'org-pomodoro-break-finished-hook)
            (should-not org-pomodoro-extras--auto-start-timer))
        (org-pomodoro-extras-test--discard
         org-pomodoro-extras--break-lock-process)))))

(ert-deftest org-pomodoro-extras-test-break-end-ignored-when-off ()
  "A finished break starts no wait when the option is off."
  (org-pomodoro-extras-test--with-auto-start
    (let ((org-pomodoro-extras-auto-start nil))
      (setq org-pomodoro-extras--answer 'yes)
      (run-hooks 'org-pomodoro-break-finished-hook)
      (should-not org-pomodoro-extras--auto-start-timer))))

(ert-deftest org-pomodoro-extras-test-own-pomodoro-withdraws-question ()
  "Starting or killing a pomodoro yourself ends the question and the wait.
An answer that the withdrawn question prints afterwards is ignored."
  (org-pomodoro-extras-test--with-auto-start
    (dolist (hook '(org-pomodoro-started-hook org-pomodoro-killed-hook))
      (let ((org-pomodoro-extras-ask-command
             '("/bin/sh" "-c" "trap 'echo yes; exit 0' INT; sleep 30 & wait")))
        (org-pomodoro-extras--ask))
      (let ((process org-pomodoro-extras--ask-process))
        (accept-process-output nil 0.3)
        (setq org-pomodoro-extras--auto-start-timer
              (run-at-time 3600 nil #'ignore))
        (run-hooks hook)
        (should-not org-pomodoro-extras--ask-process)
        (should-not org-pomodoro-extras--auto-start-timer)
        (with-timeout (10 (ert-fail "The question was not interrupted"))
          (while (process-live-p process)
            (accept-process-output nil 0.05)))
        (should-not org-pomodoro-extras--answer)))))

(defun org-pomodoro-extras-test--check-presence (idle &optional minibuffer)
  "Run one presence check and return what it did.
IDLE is the number of seconds without input.  If MINIBUFFER is non-nil, the
minibuffer is in use.  Return a cons of whether a pomodoro was started and
whether the wait goes on."
  (let (started)
    (setq org-pomodoro-extras--auto-start-timer (run-at-time 3600 nil #'ignore))
    (cl-letf (((symbol-function 'org-user-idle-seconds) (lambda () idle))
              ((symbol-function 'active-minibuffer-window)
               (lambda () minibuffer))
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

(ert-deftest org-pomodoro-extras-test-minibuffer-keeps-waiting ()
  "The pomodoro does not start while the minibuffer is in use."
  (org-pomodoro-extras-test--with-auto-start
    (should (equal (org-pomodoro-extras-test--check-presence 3 t) '(nil . t)))))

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

(defun org-pomodoro-extras-test--start-next (&optional chosen)
  "Start the next pomodoro from another buffer and return what happened.
CHOSEN is what the prompt for a task returns: a marker, or nil for a prompt
that is quit.  Return a plist: :started is (STATE BUFFER HEADING) as the
pomodoro started, :notice is the notification's title and body, :message is
the echo, and :asked is whether there was a prompt for a task."
  (let (started notice echo asked)
    (cl-letf (((symbol-function 'org-pomodoro-start)
               (lambda (state)
                 (setq started
                       (list state (current-buffer) (org-get-heading t t t t)))))
              ((symbol-function 'org-pomodoro-notify)
               (lambda (title body) (setq notice (list title body))))
              ((symbol-function 'org-pomodoro-extras--read-task)
               (lambda () (setq asked t) chosen))
              ((symbol-function 'message)
               (lambda (format &rest args)
                 (unless inhibit-message
                   (setq echo (apply #'format format args))))))
      (with-temp-buffer
        (org-pomodoro-extras--start-next)))
    (list :started started :notice notice :message echo :asked asked)))

(ert-deftest org-pomodoro-extras-test-start-next-resumes-last-task ()
  "The next pomodoro clocks in the last task and starts on its heading."
  (org-pomodoro-extras-test--with-auto-start
    (org-pomodoro-extras-test--call-with-task
     "TODO"
     (lambda ()
       (let ((buffer (current-buffer))
             (result (org-pomodoro-extras-test--start-next)))
         (should-not (plist-get result :asked))
         (should (equal (plist-get result :started)
                        (list :pomodoro buffer "Task")))
         (should (equal (plist-get result :notice) '("Pomodoro started" "Task")))
         (should-not (plist-get result :message))
         (should (eq (marker-buffer org-clock-marker) buffer))
         (should (equal org-clock-heading "Task"))
         (should org-pomodoro-last-clock-in))))))

(ert-deftest org-pomodoro-extras-test-start-next-asks-when-task-is-done ()
  "When the last task is done, the pomodoro starts on the task you choose."
  (org-pomodoro-extras-test--with-auto-start
    (org-pomodoro-extras-test--call-with-task
     "DONE"
     (lambda ()
       (let* ((buffer (current-buffer))
              (result (org-pomodoro-extras-test--start-next
                       (copy-marker (point-min)))))
         (should (plist-get result :asked))
         (should (equal (plist-get result :started)
                        (list :pomodoro buffer "Other")))
         (should (equal org-clock-heading "Other")))))))

(ert-deftest org-pomodoro-extras-test-start-next-needs-a-chosen-task ()
  "When the prompt for a task is quit, nothing starts and the user is told."
  (org-pomodoro-extras-test--with-auto-start
    (org-pomodoro-extras-test--call-with-task
     "DONE"
     (lambda ()
       (let ((result (org-pomodoro-extras-test--start-next)))
         (should (plist-get result :asked))
         (should-not (plist-get result :started))
         (should-not (org-clocking-p))
         (should (equal (plist-get result :message)
                        "Pomodoro not started: no task was chosen"))
         (should (equal (plist-get result :notice)
                        '("Pomodoro not started" "No task was chosen."))))))))

(ert-deftest org-pomodoro-extras-test-start-next-asks-without-history ()
  "When no task was clocked before, there is a prompt for one."
  (org-pomodoro-extras-test--with-auto-start
    (let* ((org-clock-history nil)
           (result (org-pomodoro-extras-test--start-next)))
      (should (plist-get result :asked))
      (should-not (plist-get result :started)))))

(ert-deftest org-pomodoro-extras-test-read-task-returns-chosen-heading ()
  "The prompt offers no default and returns a marker at the chosen heading."
  (let ((file (make-temp-file "org-pomodoro-extras-test" nil ".org"
                              "* TODO One\n* TODO Two\n"))
        (org-refile-history '("Stale"))
        default)
    (unwind-protect
        (cl-letf (((symbol-function 'org-refile-get-location)
                   (lambda (&rest _)
                     (setq default (car org-refile-history))
                     (list "Two" file nil 12))))
          (let ((task (org-pomodoro-extras--read-task)))
            (should-not default)
            (should (equal (org-with-point-at task (org-get-heading t t t t))
                           "Two"))
            (kill-buffer (marker-buffer task))))
      (delete-file file))))

(ert-deftest org-pomodoro-extras-test-read-task-quit-returns-nil ()
  "A prompt that is quit, or that fails, returns nil."
  (cl-letf (((symbol-function 'org-refile-get-location)
             (lambda (&rest _) (signal 'quit nil))))
    (should-not (org-pomodoro-extras--read-task)))
  (cl-letf (((symbol-function 'org-refile-get-location)
             (lambda (&rest _) (user-error "No refile targets")))
            ((symbol-function 'message) #'ignore))
    (should-not (org-pomodoro-extras--read-task))))

(ert-deftest org-pomodoro-extras-test-chain-starts-next-pomodoro ()
  "A finished pomodoro, a tap, a yes and a break lead to the next pomodoro.
Nothing in `org-pomodoro' is replaced except its notifications, so the timers,
the hooks and the clock are the real ones.  The lock outlasts the first break,
and the break after the tap has the usual length."
  (org-pomodoro-extras-test--with-auto-start
    (let ((org-pomodoro-length 0.01)
          (org-pomodoro-short-break-length 0.02)
          (org-pomodoro-long-break-length 0.02)
          (org-pomodoro-extras-ask-command '("/bin/sh" "-c" "echo yes"))
          (org-pomodoro-extras-break-lock-command
           '("/bin/sh" "-c" "sleep 2; echo tapped"))
          (starts 0)
          tapped)
      (setq org-pomodoro-extras--last-finished nil)
      (add-hook 'org-pomodoro-started-hook (lambda () (setq starts (1+ starts))) t)
      (advice-add 'org-pomodoro-extras--start-rest :before
                  (lambda () (setq tapped (current-time)))
                  '((name . org-pomodoro-extras-test)))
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
                   (should (>= (float-time (time-since tapped)) 1))
                   (should (eq (marker-buffer org-clock-marker) buffer))
                   (should (equal org-clock-heading "Task")))
               (advice-remove 'org-pomodoro-extras--start-rest
                              'org-pomodoro-extras-test)
               (org-pomodoro-reset)
               (org-pomodoro-extras--cancel-auto-start)
               (org-pomodoro-extras-test--discard
                org-pomodoro-extras--break-lock-process)))))))))

(provide 'org-pomodoro-extras-test)
