;;; org-roam-extras-test.el --- Tests for org-roam-extras -*- lexical-binding: t -*-

;; Tests for org-roam node management, filtering, and statistics in org-roam-extras.el.

;;; Code:

(require 'ert)
(require 'cl-lib)

;; org-roam-extras requires org-roam, which may not be available everywhere.
;; Guard the require and skip tests when the dependency is missing.
(require 'org-roam-extras nil t)

;; Declare dynamic variables used in tests to suppress byte-compiler warnings.
(defvar org-roam-directory)
(defvar org-roam-file-exclude-regexp)
(defvar paths-dir-journal)
(defvar paths-dir-dropbox)
(defvar paths-dir-notes)

;;;; node-include-function

(ert-deftest org-roam-extras-test-node-include-function-plain-heading ()
  "Return t for a normal heading with no exclusion criteria."
  (skip-unless (featurep 'org-roam))
  (with-temp-buffer
    (org-mode)
    (insert "* Normal heading\n")
    (goto-char (point-min))
    (cl-letf (((symbol-function 'buffer-file-name)
               (lambda (&rest _) "/tmp/notes/test.org")))
      (should (eq t (org-roam-extras-node-include-function))))))

(ert-deftest org-roam-extras-test-node-include-function-noid-tag ()
  "Return nil when the heading has the \"noid\" tag."
  (skip-unless (featurep 'org-roam))
  (with-temp-buffer
    (org-mode)
    (insert "* Tagged heading  :noid:\n")
    (goto-char (point-min))
    (cl-letf (((symbol-function 'buffer-file-name)
               (lambda (&rest _) "/tmp/notes/test.org")))
      (should-not (org-roam-extras-node-include-function)))))

(ert-deftest org-roam-extras-test-node-include-function-archive-tag ()
  "Return nil when the heading has the \"ARCHIVE\" tag."
  (skip-unless (featurep 'org-roam))
  (with-temp-buffer
    (org-mode)
    (insert "* Archived heading  :ARCHIVE:\n")
    (goto-char (point-min))
    (cl-letf (((symbol-function 'buffer-file-name)
               (lambda (&rest _) "/tmp/notes/test.org")))
      (should-not (org-roam-extras-node-include-function)))))

(ert-deftest org-roam-extras-test-node-include-function-local-variables ()
  "Return nil for the \"Local variables\" heading."
  (skip-unless (featurep 'org-roam))
  (with-temp-buffer
    (org-mode)
    (insert "* Local variables\n")
    (goto-char (point-min))
    (cl-letf (((symbol-function 'buffer-file-name)
               (lambda (&rest _) "/tmp/notes/test.org")))
      (should-not (org-roam-extras-node-include-function)))))

(ert-deftest org-roam-extras-test-node-include-function-evaluation ()
  "Return nil for the \"Evaluation\" heading."
  (skip-unless (featurep 'org-roam))
  (with-temp-buffer
    (org-mode)
    (insert "* Evaluation\n")
    (goto-char (point-min))
    (cl-letf (((symbol-function 'buffer-file-name)
               (lambda (&rest _) "/tmp/notes/test.org")))
      (should-not (org-roam-extras-node-include-function)))))

(ert-deftest org-roam-extras-test-node-include-function-history ()
  "Return nil for the \"History\" heading."
  (skip-unless (featurep 'org-roam))
  (with-temp-buffer
    (org-mode)
    (insert "* History\n")
    (goto-char (point-min))
    (cl-letf (((symbol-function 'buffer-file-name)
               (lambda (&rest _) "/tmp/notes/test.org")))
      (should-not (org-roam-extras-node-include-function)))))

(ert-deftest org-roam-extras-test-node-include-function-further-reading ()
  "Return nil for the \"Further reading\" heading."
  (skip-unless (featurep 'org-roam))
  (with-temp-buffer
    (org-mode)
    (insert "* Further reading\n")
    (goto-char (point-min))
    (cl-letf (((symbol-function 'buffer-file-name)
               (lambda (&rest _) "/tmp/notes/test.org")))
      (should-not (org-roam-extras-node-include-function)))))

(ert-deftest org-roam-extras-test-node-include-function-external-links ()
  "Return nil for the \"External links\" heading."
  (skip-unless (featurep 'org-roam))
  (with-temp-buffer
    (org-mode)
    (insert "* External links\n")
    (goto-char (point-min))
    (cl-letf (((symbol-function 'buffer-file-name)
               (lambda (&rest _) "/tmp/notes/test.org")))
      (should-not (org-roam-extras-node-include-function)))))

(ert-deftest org-roam-extras-test-node-include-function-related-entries ()
  "Return nil for the \"Related entries\" heading."
  (skip-unless (featurep 'org-roam))
  (with-temp-buffer
    (org-mode)
    (insert "* Related entries\n")
    (goto-char (point-min))
    (cl-letf (((symbol-function 'buffer-file-name)
               (lambda (&rest _) "/tmp/notes/test.org")))
      (should-not (org-roam-extras-node-include-function)))))

(ert-deftest org-roam-extras-test-node-include-function-archive-heading ()
  "Return nil for the \"Archive :ARCHIVE:\" heading."
  (skip-unless (featurep 'org-roam))
  (with-temp-buffer
    (org-mode)
    (insert "* Archive :ARCHIVE:\n")
    (goto-char (point-min))
    (cl-letf (((symbol-function 'buffer-file-name)
               (lambda (&rest _) "/tmp/notes/test.org"))
              ((symbol-function 'org-get-heading)
               (lambda (&rest _) "Archive :ARCHIVE:")))
      (should-not (org-roam-extras-node-include-function)))))

(ert-deftest org-roam-extras-test-node-include-function-comment-local-variables ()
  "Return nil for the \"COMMENT Local variables\" heading."
  (skip-unless (featurep 'org-roam))
  (with-temp-buffer
    (org-mode)
    (insert "* COMMENT Local variables\n")
    (goto-char (point-min))
    (cl-letf (((symbol-function 'buffer-file-name)
               (lambda (&rest _) "/tmp/notes/test.org")))
      (should-not (org-roam-extras-node-include-function)))))

(ert-deftest org-roam-extras-test-node-include-function-todo-local-variables ()
  "Return nil for the \"TODO Local variables\" heading."
  (skip-unless (featurep 'org-roam))
  (with-temp-buffer
    (org-mode)
    (insert "* TODO Local variables\n")
    (goto-char (point-min))
    (cl-letf (((symbol-function 'buffer-file-name)
               (lambda (&rest _) "/tmp/notes/test.org")))
      (should-not (org-roam-extras-node-include-function)))))

(ert-deftest org-roam-extras-test-node-include-function-special-dir-level-2 ()
  "Return nil for level-2 headings in a special directory."
  (skip-unless (featurep 'org-roam))
  (with-temp-buffer
    (org-mode)
    (insert "* Top heading\n** Sub heading\n")
    (goto-char (point-min))
    (forward-line 1)
    (cl-letf (((symbol-function 'buffer-file-name)
               (lambda (&rest _) "/tmp/journal/entry.org"))
              ((symbol-value 'paths-dir-journal) "/tmp/journal")
              ((symbol-value 'paths-dir-dropbox) "/tmp/dropbox")
              ((symbol-value 'paths-dir-notes) "/tmp/notes"))
      (should-not (org-roam-extras-node-include-function)))))

(ert-deftest org-roam-extras-test-node-include-function-special-dir-level-1 ()
  "Return t for level-1 headings even in a special directory."
  (skip-unless (featurep 'org-roam))
  (with-temp-buffer
    (org-mode)
    (insert "* Top heading\n")
    (goto-char (point-min))
    (cl-letf (((symbol-function 'buffer-file-name)
               (lambda (&rest _) "/tmp/journal/entry.org"))
              ((symbol-value 'paths-dir-journal) "/tmp/journal")
              ((symbol-value 'paths-dir-dropbox) "/tmp/dropbox")
              ((symbol-value 'paths-dir-notes) "/tmp/notes"))
      (should (eq t (org-roam-extras-node-include-function))))))

(ert-deftest org-roam-extras-test-node-include-function-non-special-dir-level-2 ()
  "Return t for level-2 headings in a non-special directory."
  (skip-unless (featurep 'org-roam))
  (with-temp-buffer
    (org-mode)
    (insert "* Top heading\n** Sub heading\n")
    (goto-char (point-min))
    (forward-line 1)
    (cl-letf (((symbol-function 'buffer-file-name)
               (lambda (&rest _) "/tmp/notes/test.org"))
              ((symbol-value 'paths-dir-journal) "/tmp/journal")
              ((symbol-value 'paths-dir-dropbox) "/tmp/dropbox")
              ((symbol-value 'paths-dir-notes) "/tmp/notes"))
      (should (eq t (org-roam-extras-node-include-function))))))

;;;; recent

(ert-deftest org-roam-extras-test-recent-filters-excluded ()
  "Filter out files matching `org-roam-file-exclude-regexp'."
  (skip-unless (featurep 'org-roam))
  (let ((org-roam-file-exclude-regexp "excluded")
        (rows `(("/tmp/roam/good.org" ,(current-time))
                ("/tmp/roam/excluded-file.org" ,(current-time))
                ("/tmp/roam/another.org" ,(current-time)))))
    (cl-letf (((symbol-function 'org-roam-db-query)
               (lambda (_query) rows)))
      (let ((result (org-roam-extras-recent 7)))
        (should (= (length result) 2))
        (should (member "/tmp/roam/good.org" result))
        (should (member "/tmp/roam/another.org" result))
        (should-not (member "/tmp/roam/excluded-file.org" result))))))

(ert-deftest org-roam-extras-test-recent-keeps-directory-with-spaces-intact ()
  "Return DB file paths with spaces intact."
  (skip-unless (featurep 'org-roam))
  (let ((org-roam-file-exclude-regexp "NOMATCH")
        (rows `(("/tmp/My Drive/roam/a.org" ,(current-time)))))
    (cl-letf (((symbol-function 'org-roam-db-query)
               (lambda (_query) rows)))
      (should (equal (org-roam-extras-recent 2)
                     '("/tmp/My Drive/roam/a.org"))))))

(ert-deftest org-roam-extras-test-recent-limit-under ()
  "Return the list when its length is under LIMIT."
  (skip-unless (featurep 'org-roam))
  (let ((org-roam-file-exclude-regexp "NOMATCH")
        (rows `(("/tmp/roam/a.org" ,(current-time))
                ("/tmp/roam/b.org" ,(current-time)))))
    (cl-letf (((symbol-function 'org-roam-db-query)
               (lambda (_query) rows)))
      (let ((result (org-roam-extras-recent 7 10)))
        (should (= (length result) 2))))))

(ert-deftest org-roam-extras-test-recent-limit-over ()
  "Return nil when the file count meets or exceeds LIMIT."
  (skip-unless (featurep 'org-roam))
  (let ((org-roam-file-exclude-regexp "NOMATCH")
        (rows `(("/tmp/roam/a.org" ,(current-time))
                ("/tmp/roam/b.org" ,(current-time))
                ("/tmp/roam/c.org" ,(current-time)))))
    (cl-letf (((symbol-function 'org-roam-db-query)
               (lambda (_query) rows)))
      (let ((result (org-roam-extras-recent 7 2)))
        (should-not result)))))

(ert-deftest org-roam-extras-test-recent-no-limit ()
  "Return all files when no LIMIT is given."
  (skip-unless (featurep 'org-roam))
  (let ((org-roam-file-exclude-regexp "NOMATCH")
        (rows `(("/tmp/roam/a.org" ,(current-time))
                ("/tmp/roam/b.org" ,(current-time))
                ("/tmp/roam/c.org" ,(current-time)))))
    (cl-letf (((symbol-function 'org-roam-db-query)
               (lambda (_query) rows)))
      (let ((result (org-roam-extras-recent 7)))
        (should (= (length result) 3))))))

(ert-deftest org-roam-extras-test-recent-stops-at-old-files ()
  "Ignore files older than DAYS."
  (skip-unless (featurep 'org-roam))
  (let ((org-roam-file-exclude-regexp "NOMATCH")
        (rows `(("recent.org" ,(current-time))
                ("old.org" ,(time-subtract (current-time) (days-to-time 3))))))
    (cl-letf (((symbol-function 'org-roam-db-query)
               (lambda (_query) rows)))
      (should (equal (org-roam-extras-recent 2) '("recent.org"))))))

;;;; count-todos-and-efforts

(ert-deftest org-roam-extras-test-count-todos-and-efforts-basic ()
  "Count open TODOs and sum their effort estimates."
  (skip-unless (featurep 'org-roam))
  (cl-letf (((symbol-function 'org-roam-db-query)
             (lambda (_query)
               ;; Two open TODOs with effort, one DONE (should be excluded)
               '(("TODO" (("EFFORT" . "1:30")))
                 ("TODO" (("EFFORT" . "0:30")))
                 ("DONE" (("EFFORT" . "3:00")))))))
    (let ((msg (org-roam-extras-count-todos-and-efforts)))
      (should (stringp msg))
      (should (string-match-p "2 open TODOs" msg))
      (should (string-match-p "2:00" msg)))))

(ert-deftest org-roam-extras-test-count-todos-and-efforts-no-effort ()
  "Count TODOs correctly when no effort is set."
  (skip-unless (featurep 'org-roam))
  (cl-letf (((symbol-function 'org-roam-db-query)
             (lambda (_query)
               '(("TODO" nil)
                 ("TODO" nil)))))
    (let ((msg (org-roam-extras-count-todos-and-efforts)))
      (should (string-match-p "2 open TODOs" msg))
      (should (string-match-p "0:00" msg)))))

(ert-deftest org-roam-extras-test-count-todos-and-efforts-single-todo ()
  "Use singular \"TODO\" in message for exactly one open TODO."
  (skip-unless (featurep 'org-roam))
  (cl-letf (((symbol-function 'org-roam-db-query)
             (lambda (_query)
               '(("TODO" (("EFFORT" . "0:45")))))))
    (let ((msg (org-roam-extras-count-todos-and-efforts)))
      (should (string-match-p "1 open TODO " msg))
      (should-not (string-match-p "1 open TODOs" msg))
      (should (string-match-p "0:45" msg)))))

(ert-deftest org-roam-extras-test-count-todos-and-efforts-excludes-done ()
  "Exclude DONE states from counting."
  (skip-unless (featurep 'org-roam))
  (cl-letf (((symbol-function 'org-roam-db-query)
             (lambda (_query)
               '(("DONE" (("EFFORT" . "1:00")))
                 ("DONE" (("EFFORT" . "2:00")))))))
    (let ((msg (org-roam-extras-count-todos-and-efforts)))
      (should (string-match-p "0 open TODOs" msg))
      (should (string-match-p "0:00" msg)))))

(ert-deftest org-roam-extras-test-count-todos-and-efforts-mixed-effort ()
  "Sum efforts from rows where only some have EFFORT set."
  (skip-unless (featurep 'org-roam))
  (cl-letf (((symbol-function 'org-roam-db-query)
             (lambda (_query)
               '(("TODO" (("EFFORT" . "1:00")))
                 ("TODO" nil)
                 ("TODO" (("EFFORT" . "0:15")))))))
    (let ((msg (org-roam-extras-count-todos-and-efforts)))
      (should (string-match-p "3 open TODOs" msg))
      (should (string-match-p "1:15" msg)))))

;;;; DB sync

(ert-deftest org-roam-extras-test-db-sync-timer-reports-errors ()
  "Scheduled DB sync reports its errors without entering the debugger."
  (skip-unless (featurep 'org-roam))
  (require 'simple-extras)
  (let (timer-function timer-args debug-on-error-seen reported)
    (cl-letf (((symbol-function 'org-roam-db-autosync-mode)
               #'ignore)
              ((symbol-function 'run-with-idle-timer)
               (lambda (_seconds _repeat function &rest args)
                 (setq timer-function function
                       timer-args args)))
              ((symbol-function 'org-roam-db-sync)
               (lambda ()
                 (setq debug-on-error-seen debug-on-error)
                 (error "db boom")))
              ((symbol-function 'simple-extras-scheduled-job-failed)
               (lambda (job err)
                 (push (cons job (error-message-string err)) reported))))
      (org-roam-extras-setup-db-sync)
      (let ((debug-on-error t))
        (should-not (apply timer-function timer-args)))
      (should-not debug-on-error-seen)
      (should (equal reported '((org-roam-db-sync . "db boom")))))))

(ert-deftest org-roam-extras-test-db-sync-setup-keeps-one-timer ()
  "Setting up the DB sync again replaces its timer instead of adding one."
  (skip-unless (featurep 'org-roam))
  (let ((timer-idle-list timer-idle-list))
    (cl-letf (((symbol-function 'org-roam-db-autosync-mode) #'ignore))
      (unwind-protect
          (progn
            (org-roam-extras-setup-db-sync)
            (org-roam-extras-setup-db-sync)
            (should (= 1 (seq-count (lambda (timer)
                                      (equal (timer--args timer) '(org-roam-db-sync)))
                                    timer-idle-list))))
        (cancel-function-timers #'simple-extras-run-scheduled-job)))))

;;;; get-id-of-title

(ert-deftest org-roam-extras-test-get-id-of-title-single-match ()
  "Return the ID when exactly one node matches the title."
  (skip-unless (featurep 'org-roam))
  (cl-letf (((symbol-function 'org-roam-db-query)
             (lambda (_query _title)
               '(("abc-123" "/tmp/notes/foo.org")))))
    (should (equal (org-roam-extras-get-id-of-title "Foo") "abc-123"))))

(ert-deftest org-roam-extras-test-get-id-of-title-no-match ()
  "Signal an error when no node matches the title."
  (skip-unless (featurep 'org-roam))
  (cl-letf (((symbol-function 'org-roam-db-query)
             (lambda (_query _title) nil)))
    (should-error (org-roam-extras-get-id-of-title "Nonexistent")
                  :type 'user-error)))

(ert-deftest org-roam-extras-test-get-id-of-title-multiple-matches ()
  "Signal an error when multiple nodes share the title."
  (skip-unless (featurep 'org-roam))
  (cl-letf (((symbol-function 'org-roam-db-query)
             (lambda (_query _title)
               '(("id-1" "/tmp/notes/a.org")
                 ("id-2" "/tmp/notes/b.org")))))
    (should-error (org-roam-extras-get-id-of-title "Duplicate")
                  :type 'user-error)))

(ert-deftest org-roam-extras-test-get-id-of-title-dir-filter ()
  "Filter results by directory when DIRS is provided."
  (skip-unless (featurep 'org-roam))
  (cl-letf (((symbol-function 'org-roam-db-query)
             (lambda (_query _title)
               '(("id-1" "/tmp/notes/a.org")
                 ("id-2" "/tmp/other/b.org")))))
    ;; Only the entry in /tmp/notes/ should remain
    (should (equal (org-roam-extras-get-id-of-title "Title" nil '("/tmp/notes"))
                   "id-1"))))

(ert-deftest org-roam-extras-test-get-id-of-title-dir-filter-no-match ()
  "Signal an error when directory filter excludes all matches."
  (skip-unless (featurep 'org-roam))
  (cl-letf (((symbol-function 'org-roam-db-query)
             (lambda (_query _title)
               '(("id-1" "/tmp/other/a.org")))))
    (should-error (org-roam-extras-get-id-of-title "Title" nil '("/tmp/notes"))
                  :type 'user-error)))

(ert-deftest org-roam-extras-test-get-id-of-title-dir-filter-multiple-dirs ()
  "Accept matches from any directory in the DIRS list."
  (skip-unless (featurep 'org-roam))
  (cl-letf (((symbol-function 'org-roam-db-query)
             (lambda (_query _title)
               '(("id-1" "/tmp/notes/a.org")
                 ("id-2" "/tmp/other/b.org")
                 ("id-3" "/tmp/archive/c.org")))))
    ;; Two dirs: /tmp/notes and /tmp/archive; both matches should survive,
    ;; but that gives two results, so an error is signalled.
    (should-error (org-roam-extras-get-id-of-title "Title" nil '("/tmp/notes" "/tmp/archive"))
                  :type 'user-error)))

(ert-deftest org-roam-extras-test-get-id-of-title-dir-single-string ()
  "Accept a single directory string (not a list) for DIRS."
  (skip-unless (featurep 'org-roam))
  (cl-letf (((symbol-function 'org-roam-db-query)
             (lambda (_query _title)
               '(("id-1" "/tmp/notes/a.org")
                 ("id-2" "/tmp/other/b.org")))))
    (should (equal (org-roam-extras-get-id-of-title "Title" nil "/tmp/notes")
                   "id-1"))))

(ert-deftest org-roam-extras-test-priority-format ()
  "Preserve numeric and alphabetic priority values."
  (dolist (priority (number-sequence 1 9))
    (should (equal (org-roam-extras--priority-to-string priority)
                   (number-to-string priority))))
  (should (equal (org-roam-extras--priority-to-string ?A) "A"))
  (should-not (org-roam-extras--priority-to-string nil)))

(ert-deftest org-roam-extras-test-special-numeric-priorities ()
  "Pass readable numeric priorities in database order to completion."
  (let (seen jumped)
    (cl-letf (((symbol-function 'org-roam-db-query)
               (lambda (&rest _)
                 '(("one" "/tmp/a.org" "First" 1)
                   ("six" "/tmp/b.org" "Sixth" 6)
                   ("nine" "/tmp/c.org" "Last" 9))))
              ((symbol-function 'consult--read)
               (lambda (candidates &rest _)
                 (setq seen (mapcar #'car candidates))
                 (cadr seen)))
              ((symbol-function 'org-id-goto)
               (lambda (id) (setq jumped id))))
      (org-roam-extras-node-find-special)
      (should (equal seen '("[#1] First" "[#6] Sixth" "[#9] Last")))
      (should (equal jumped "six")))))

;;;; File check

;; Plain fd skips ignored and hidden files, which would drop indexed notes.
(ert-deftest org-roam-extras-test-fd-org-roam-lists-ignored-files ()
  "The `fd-org-roam' method lists gitignored and hidden notes too."
  (skip-unless (executable-find "fd"))
  (let* ((dir (file-name-as-directory (make-temp-file "roam" t)))
         (org-roam-directory dir)
         (org-roam-file-exclude-regexp nil)
         (org-roam-list-files-commands '(fd-org-roam))
         (exec-path (cons (expand-file-name "../../../bin"
                                            (file-name-directory
                                             (locate-library "org-roam-extras")))
                          exec-path)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "ignored" dir))
          (dolist (file '(".gitignore" "a.org" "ignored/b.org" ".c.org" "d.txt"))
            (write-region (if (equal file ".gitignore") "ignored/\n" "")
                          nil (expand-file-name file dir)))
          (call-process "git" nil nil nil "-C" dir "init" "-q")
          (should (executable-find "fd-org-roam"))
          (should (equal (sort (mapcar (lambda (f) (file-relative-name f dir))
                                       (org-roam-list-files))
                               #'string<)
                         '(".c.org" "a.org" "ignored/b.org"))))
      (delete-directory dir t))))

(ert-deftest org-roam-extras-test-plainly-descendant-p ()
  "Answer only for names that plainly extend the directory's."
  (should (org-roam-extras-plainly-descendant-p "/a/b/c.org" "/a/b"))
  (should (org-roam-extras-plainly-descendant-p "/a/b/c.org" "/a/b/"))
  (should-not (org-roam-extras-plainly-descendant-p "/a/b" "/a/b"))
  (should-not (org-roam-extras-plainly-descendant-p "/a/b/" "/a/b"))
  (should-not (org-roam-extras-plainly-descendant-p "/a/bc/d.org" "/a/b"))
  (should-not (org-roam-extras-plainly-descendant-p "/x/c.org" "/a/b"))
  (should-not (org-roam-extras-plainly-descendant-p nil "/a/b")))

(ert-deftest org-roam-extras-test-plainly-descendant-keeps-file-p ()
  "With the advice, `org-roam-file-p' gives the same answers."
  (let* ((dir (file-name-as-directory (make-temp-file "roam" t)))
         (org-roam-directory dir)
         (org-roam-file-exclude-regexp nil)
         (files (list (expand-file-name "a.org" dir)
                      (expand-file-name "sub/b.org" dir)
                      (expand-file-name "c.txt" dir)
                      (expand-file-name "../outside.org" dir)
                      dir))
         (plain (mapcar #'org-roam-file-p files)))
    (unwind-protect
        (progn
          (advice-add 'org-roam-descendant-of-p :before-until
                      #'org-roam-extras-plainly-descendant-p)
          (should (equal (mapcar #'org-roam-file-p files) plain))
          (should (equal plain '(t t nil nil nil))))
      (advice-remove 'org-roam-descendant-of-p
                     #'org-roam-extras-plainly-descendant-p)
      (delete-directory dir t))))

;;;; additional roots

(defmacro org-roam-extras-test--with-roots (bindings &rest body)
  "Run BODY with a main and an extra Org-roam root bound per BINDINGS.
BINDINGS is (MAIN EXTRA); both name fresh directories, and the advice
on `org-roam-list-files' and `org-roam-file-p' is installed meanwhile."
  (declare (indent 1))
  `(let* ((,(car bindings) (file-name-as-directory
                            (file-truename (make-temp-file "roam-main-" t))))
          (,(cadr bindings) (file-name-as-directory
                             (file-truename (make-temp-file "roam-extra-" t))))
          (org-roam-directory ,(car bindings))
          (paths-dirs-org-additional (list ,(cadr bindings)))
          (org-roam-list-files-commands nil)
          (org-roam-file-exclude-regexp "excluded")
          (org-roam-file-extensions '("org")))
     (advice-add 'org-roam-list-files :around
                 #'org-roam-extras-list-files-in-all-roots)
     (advice-add 'org-roam-file-p :around #'org-roam-extras-file-in-any-root-p)
     (unwind-protect
         (progn ,@body)
       (advice-remove 'org-roam-list-files
                      #'org-roam-extras-list-files-in-all-roots)
       (advice-remove 'org-roam-file-p #'org-roam-extras-file-in-any-root-p)
       (delete-directory ,(car bindings) t)
       (delete-directory ,(cadr bindings) t))))

(ert-deftest org-roam-extras-test-list-files-includes-additional-roots ()
  "List Org-roam files from `org-roam-directory' and the additional roots."
  (skip-unless (featurep 'org-roam))
  (org-roam-extras-test--with-roots (main extra)
    (let ((a (expand-file-name "a.org" main))
          (b (expand-file-name "sub/b.org" extra))
          (skipped (expand-file-name "excluded.org" extra)))
      (make-directory (file-name-directory b) t)
      (dolist (f (list a b skipped)) (write-region "" nil f))
      (let ((files (org-roam-list-files)))
        (should (member a files))
        (should (member b files))
        (should-not (member skipped files))))))

(ert-deftest org-roam-extras-test-file-p-accepts-additional-roots ()
  "Accept a file under an additional root and reject one under neither."
  (skip-unless (featurep 'org-roam))
  (org-roam-extras-test--with-roots (main extra)
    (should (org-roam-file-p (expand-file-name "note.org" extra)))
    (should (org-roam-file-p (expand-file-name "note.org" main)))
    (should-not (org-roam-file-p (expand-file-name "excluded.org" extra)))
    (should-not (org-roam-file-p (expand-file-name "note.txt" extra)))
    (should-not (org-roam-file-p "/nonexistent-root/note.org"))))

(provide 'org-roam-extras-test)
;;; org-roam-extras-test.el ends here
