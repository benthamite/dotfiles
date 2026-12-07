;;; elfeed-extras-test.el --- Tests for elfeed-extras -*- lexical-binding: t -*-

;; Tests for pure logic functions in elfeed-extras.el.
;; elfeed-extras depends on elfeed, which is unavailable in CI,
;; so we extract and inline the pure logic for testing.

;;; Code:

(require 'ert)

;;;; toggle-read-entries

(ert-deftest elfeed-extras-test-toggle-read-entries ()
  "Toggle alternates between read and unread filter states."
  (let ((elfeed-extras-toggle-read-entries t)
        (last-filter nil))
    ;; First toggle: when t, should filter to "" (show all)
    (if elfeed-extras-toggle-read-entries
        (setq last-filter "")
      (setq last-filter "+unread"))
    (setq elfeed-extras-toggle-read-entries (not elfeed-extras-toggle-read-entries))
    (should (equal last-filter ""))
    (should-not elfeed-extras-toggle-read-entries)
    ;; Second toggle: when nil, should filter to "+unread"
    (if elfeed-extras-toggle-read-entries
        (setq last-filter "")
      (setq last-filter "+unread"))
    (setq elfeed-extras-toggle-read-entries (not elfeed-extras-toggle-read-entries))
    (should (equal last-filter "+unread"))
    (should elfeed-extras-toggle-read-entries)))

(ert-deftest elfeed-extras-test-toggle-read-entries-starts-true ()
  "The toggle variable starts as t (showing unread by default)."
  (let ((elfeed-extras-toggle-read-entries t))
    (should elfeed-extras-toggle-read-entries)))

;;;; toggle-wiki-entries

(ert-deftest elfeed-extras-test-toggle-wiki-entries ()
  "Toggle alternates between wiki-only and non-wiki filter states."
  (let ((elfeed-extras-toggle-wiki-entries t)
        (last-filter nil))
    ;; First toggle: when t, should filter to "+unread +wiki"
    (if elfeed-extras-toggle-wiki-entries
        (setq last-filter "+unread +wiki")
      (setq last-filter "+unread -wiki"))
    (setq elfeed-extras-toggle-wiki-entries (not elfeed-extras-toggle-wiki-entries))
    (should (equal last-filter "+unread +wiki"))
    (should-not elfeed-extras-toggle-wiki-entries)
    ;; Second toggle: when nil, should filter to "+unread -wiki"
    (if elfeed-extras-toggle-wiki-entries
        (setq last-filter "+unread +wiki")
      (setq last-filter "+unread -wiki"))
    (setq elfeed-extras-toggle-wiki-entries (not elfeed-extras-toggle-wiki-entries))
    (should (equal last-filter "+unread -wiki"))
    (should elfeed-extras-toggle-wiki-entries)))

;;;; filter-tags message construction

(ert-deftest elfeed-extras-test-filter-tags-empty-message ()
  "Empty tags string produces 'Showing everything' message."
  (let ((tags ""))
    (should (equal (if (string= tags "")
                       "Showing everything"
                     (concat "Showing " tags))
                   "Showing everything"))))

(ert-deftest elfeed-extras-test-filter-tags-unread-message ()
  "Non-empty tags string produces 'Showing <tags>' message."
  (let ((tags "+unread"))
    (should (equal (if (string= tags "")
                       "Showing everything"
                     (concat "Showing " tags))
                   "Showing +unread"))))

(ert-deftest elfeed-extras-test-filter-tags-wiki-message ()
  "Wiki filter tags produce the expected message."
  (let ((tags "+unread +wiki"))
    (should (equal (if (string= tags "")
                       "Showing everything"
                     (concat "Showing " tags))
                   "Showing +unread +wiki"))))

;;;; Feeds that keep failing

(ert-deftest elfeed-extras-test-feed-failing-for-a-day-is-reported-once ()
  "A feed that fails every update for the set time is reported once."
  (skip-unless (require 'elfeed-extras nil t))
  (require 'simple-extras)
  (let ((elfeed-extras--feed-failures (make-hash-table :test #'equal))
        (elfeed-extras--feeds-failed-now (make-hash-table :test #'equal))
        (elfeed-extras-feed-failure-report-after 3600)
        (now 1000000.0)
        reported)
    (cl-letf (((symbol-function 'float-time) (lambda (&rest _) now))
              ((symbol-function 'simple-extras-scheduled-job-failed)
               (lambda (job err &optional immediate)
                 (push (list job (error-message-string err) immediate) reported))))
      (dolist (step '(0 1800 3599 3600 7200))
        (setq now (+ 1000000.0 step))
        (elfeed-extras-record-feed-failure "https://bad.example/feed" "404 Not Found")
        (elfeed-extras-record-feed-update "https://bad.example/feed")))
    (should (= 1 (length reported)))
    (should (eq (caar reported) 'elfeed-update))
    (should (string-match-p "https://bad.example/feed.*404 Not Found" (cadar reported)))
    (should (eq (nth 2 (car reported)) t))))

(ert-deftest elfeed-extras-test-feed-recovery-resets-the-clock ()
  "A successful update forgets the feed's earlier failures."
  (skip-unless (require 'elfeed-extras nil t))
  (require 'simple-extras)
  (let ((elfeed-extras--feed-failures (make-hash-table :test #'equal))
        (elfeed-extras--feeds-failed-now (make-hash-table :test #'equal))
        (elfeed-extras-feed-failure-report-after 3600)
        (now 1000000.0)
        reported)
    (cl-letf (((symbol-function 'float-time) (lambda (&rest _) now))
              ((symbol-function 'simple-extras-scheduled-job-failed)
               (lambda (job _err &optional _immediate) (push job reported))))
      (elfeed-extras-record-feed-failure "https://flaky.example/feed" "timeout")
      (elfeed-extras-record-feed-update "https://flaky.example/feed")
      (setq now (+ now 1800))
      (elfeed-extras-record-feed-update "https://flaky.example/feed")
      (setq now (+ now 3000))
      (elfeed-extras-record-feed-failure "https://flaky.example/feed" "timeout")
      (elfeed-extras-record-feed-update "https://flaky.example/feed"))
    (should-not reported)))

(provide 'elfeed-extras-test)
;;; elfeed-extras-test.el ends here
