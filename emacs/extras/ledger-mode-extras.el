;;; ledger-mode-extras.el --- Extensions for ledger-mode -*- lexical-binding: t -*-

;; Copyright (C) 2026

;; Author: Pablo Stafforini
;; URL: https://github.com/benthamite/dotfiles/tree/master/emacs/extras/ledger-mode-extras.el
;; Version: 0.2
;; Package-Requires: ((ledger-mode) (paths "0.1"))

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

;; Extensions for `ledger-mode'.

;;; Code:

(require 'ledger-mode)
(require 'paths)
(require 'seq)

;;;; Variables

(defgroup ledger-mode-extras ()
  "Extensions for `ledger-mode'."
  :group 'ledger-mode)

(defcustom ledger-mode-extras-currencies '()
  "List of currencies to get prices for."
  :group 'ledger-mode-extras
  :type '(repeat string))

;;;; Functions

;;;;; Import

;; TODO: handle "redeem", "merge" transactions
;;;###autoload
(defun ledger-extras-import-polymarket (file)
  "Import Polymarket CSV FILE into the current ledger file.
To download the CSV file, go to <https://polymarket.com/portfolio?tab=history>,
click on \"Filter\", set a range from one day after the most recent Polymarket
transaction on Ledger to today. Remove the first row of the CSV file and the
`Reward' lines before importing it. Note that if you held a contract until
expiration, you must set its resolution value manually.

NOTE: The Polymarket export functionality seems broken, so as of 2025-01-20 I am
not using this function; instead, I record the changes in the balance as capital
gains."
  (interactive (list (read-file-name "Polymarket CSV file: " paths-dir-downloads)))
  (let (token-alist)
    (with-temp-buffer
      (insert-file-contents file)
      (dolist (raw (cdr (split-string (buffer-string) "\n" t)))
	(let* ((clean (ledger-mode-extras-parse-polymarket-row raw))
	       (type (nth 1 clean)))
	  (unless (string= type "Reward")
	    (let* ((payee "Polymarket")
		   (date (format-time-string "%Y-%m-%d" (seconds-to-time (string-to-number (nth 5 clean)))))
		   (account "Assets:Polymarket")
		   (sign (pcase type ("Buy" 1) ("Sell" -1)
			   (_ (user-error "Unknown transaction type `%s'" type))))
		   (quantity (float (* sign (string-to-number (nth 3 clean)))))
		   (token-name (string-trim (nth 0 clean)))
		   (token-symbol
		    (if-let* ((match (alist-get token-name token-alist nil nil #'string=)))
			match
		      (read-string (format "Token symbol for `%s': " token-name))))
		   (proceeds (float (string-to-number (nth 2 clean))))
		   (price (abs (/ proceeds quantity))))
	      (push (cons token-name token-symbol) token-alist)
	      (ledger-mode-extras-insert-transaction (list payee date account quantity token-symbol price nil)))))))))

(defun ledger-mode-extras-parse-polymarket-row (row)
  "Parse Polymarket CSV ROW into a list of fields."
  (let ((start 0)
	(fields nil))
    (while (string-match "\\(?:\\`\\|,\\)\\(\"\\([^\"]*\\(?:\"\"[^\"]*\\)*\\)\"\\|[^,]*\\)" row start)
      (push (replace-regexp-in-string "\"\"" "\"" (or (match-string 2 row)
						      (match-string 1 row)))
	    fields)
      (setq start (match-end 0)))
    (nreverse fields)))

;;;###autoload
(defun ledger-extras-import-interactive-brokers (file)
  "Import Interactive Brokers CSV FILE into the current ledger file.
To download the CSV file, go to the IBKR site, click on \"performance & reports
> flex queries > trade history > run >\", then select your desired period. Note
that IBKR sometimes adds an extra line with the total amount of a transaction
broken down into multiple trades. You must remove these lines manually."
  (interactive (list (read-file-name "IBKR CSV file: " paths-dir-downloads)))
  (with-temp-buffer
    (insert-file-contents file)
    (dolist (raw (split-string (buffer-string) "\n" t))
      (let* ((clean (split-string (replace-regexp-in-string "\"" "" raw) "," t))
             (payee "Interactive Brokers")
             (date (ledger-extras-convert-interactive-brokers-date (nth 0 clean)))
             (account "Assets:Interactive Brokers")
             (quantity (format "%.2f" (string-to-number (nth 2 clean))))
             (token-symbol (nth 1 clean))
             (price (nth 3 clean))
             (fees (float (* -1 (string-to-number (nth 5 clean))))))
        (ledger-mode-extras-insert-transaction (list payee date account quantity token-symbol price fees))))))

(defun ledger-extras-convert-interactive-brokers-date (string)
  "Convert an Interactive Brokers date STRING to the YYYY-MM-DD date format."
  (let ((year (substring string 0 4))
        (month (substring string 4 6))
        (day (substring string 6 8)))
    (concat year "-" month "-" day)))

(defun ledger-mode-extras-insert-transaction (fields &optional file)
  "Insert a new transaction with FIELDS at the end of FILE.
If FILE is nil, use `paths-file-ledger'."
  (let ((file (or file paths-file-ledger)))
    (cl-destructuring-bind (payee date account quantity token-symbol price fees) fields
      (let ((first-line (format "%s %s" date payee))
	    (second-line (format "     %s  %s %s @ %s USD" account quantity token-symbol price))
	    (third-line (when fees (format "    Expenses:Fees  %s USD" fees)))
	    (last-line (format "     %s" account)))
	(with-current-buffer (find-file-noselect file)
	  (goto-char (point-max))
	  (insert (mapconcat 'identity (delq nil (list first-line second-line third-line last-line)) "\n"))
	  (ledger-mode-extras-align-and-next)
	  (insert "\n\n"))))))

;;;;; Navigation

(declare-function crux-smart-open-line-above "crux")
(defun ledger-mode-extras-new-entry-below ()
  "Create new entry below one at point."
  (interactive)
  (indent-for-tab-command)
  (ledger-navigate-next-xact-or-directive)
  (crux-smart-open-line-above))

;;;###autoload
(defun ledger-mode-extras-align-and-next ()
  "Align transaction at point and move point to next entry."
  (interactive)
  (ledger-post-align-xact (point))
  (ledger-navigate-next-xact-or-directive))

;;;;; Report

(defun ledger-mode-extras-report-account ()
  "Run an `account' report from `ledger-reports'."
  (interactive)
  (ledger-report "account" nil))

(defun ledger-mode-extras-report-net-worth ()
  "Run an `net worth' report from `ledger-reports'."
  (interactive)
  (ledger-report "net worth" nil))

(defun ledger-mode-extras-report-net-worth-USD ()
  "Run an `net worth (USD)' report from `ledger-reports'."
  (interactive)
  (ledger-report "net worth (USD)" nil))

(defun ledger-mode-extras-report-payee ()
  "Run a `payee' report from `ledger-reports'."
  (interactive)
  (ledger-report "payee" nil))

;;;;; Fetch prices

(defvar simple-extras-scheduled-job-current)
(defvar simple-extras-scheduled-job-immediate)
(declare-function simple-extras-scheduled-job-failed "simple-extras")

;;;###autoload
(defun ledger-mode-extras-update-commodities ()
  "Update `commodities.py'.
Run it in the background, showing its output when called as a command."
  (interactive)
  (ledger-mode-extras--run-update
   "ledger-update-commodities"
   (ledger-mode-extras--price-command "commodities.py")
   (called-interactively-p 'any)))

;;;###autoload
(defun ledger-mode-extras-update-coin-prices ()
  "Update `coinprices.py'.
Run it in the background, showing its output when called as a command."
  (interactive)
  (ledger-mode-extras--run-update
   "ledger-update-coin-prices"
   (format "%s >> %s"
	   (ledger-mode-extras--price-command "coinprices/coinprices.py")
	   (shell-quote-argument (expand-file-name paths-file-ledger-db)))
   (called-interactively-p 'any)))

(defun ledger-mode-extras--price-command (script)
  "Return the shell command that runs the price SCRIPT with its API keys.
SCRIPT is relative to `paths-dir-ledger', whose file \".env.op\" names the
keys in 1Password.  They are read at each run and only SCRIPT sees them."
  (mapconcat (lambda (arg) (shell-quote-argument arg))
	     (list (expand-file-name "bin/op-automations" paths-dir-dotfiles)
		   "@personal" "run" "--env-file"
		   (expand-file-name ".env.op" paths-dir-ledger)
		   "--" "python3" (expand-file-name script paths-dir-ledger))
	     " "))

(defun ledger-mode-extras--run-update (name command &optional show)
  "Run the shell COMMAND in the background as process NAME and return it.
Its output goes to the buffer *NAME*, displayed when SHOW is non-nil.  If
a scheduled job started it (`simple-extras-scheduled-job-current') and it
exits unsuccessfully, report that under the job: the process ends after the
job's run has returned, without the grace period if the job's failures
skip it (`simple-extras-scheduled-job-immediate')."
  (let ((job (bound-and-true-p simple-extras-scheduled-job-current))
        (immediate (bound-and-true-p simple-extras-scheduled-job-immediate))
        (buffer (get-buffer-create (format "*%s*" name)))
        (default-directory (expand-file-name "~/")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)))
    (when show
      (display-buffer buffer))
    (make-process :name name
                  :buffer buffer
                  :command (list shell-file-name shell-command-switch command)
                  :noquery t
                  :sentinel (lambda (process _event)
                              (unless (process-live-p process)
                                (ledger-mode-extras--update-finished
                                 process job immediate))))))

(defun ledger-mode-extras--update-finished (process job &optional immediate)
  "Report how the price update PROCESS ended, under scheduled JOB if it failed.
IMMEDIATE is passed to `simple-extras-scheduled-job-failed'."
  (let ((status (process-exit-status process)))
    (if (and (eq (process-status process) 'exit) (zerop status))
        (let ((inhibit-message t))
          (message "%s finished" (process-name process)))
      (let ((text (format "%s ended with status %d: %s"
                          (process-name process) status
                          (with-current-buffer (process-buffer process)
                            (string-trim (buffer-substring-no-properties
                                          (max (point-min) (- (point-max) 300))
                                          (point-max)))))))
        (if job
            (simple-extras-scheduled-job-failed job (list 'error text) immediate)
          (message "%s" text))))))

;;;;; Sort

(defun ledger-mode-extras-sort-region-reversed (beg end)
  "Sort the region from BEG to END in reverse chronological order."
  (interactive "r")
  (let* ((new-beg beg)
	 (new-end end)
	 (bounds (ledger-navigate-find-xact-extents (point)))
	 (point-delta (- (point) (car bounds)))
	 (target-xact (buffer-substring (car bounds) (cadr bounds)))
	 (inhibit-modification-hooks t))
    (save-excursion
      (save-restriction
	(goto-char beg)
	;; make sure beg of region is at the beginning of a line
	(beginning-of-line)
	;; make sure point is at the beginning of a xact
	(unless (looking-at ledger-payee-any-status-regex)
	  (ledger-navigate-next-xact))
	(setq new-beg (point))
	(goto-char end)
	(ledger-navigate-next-xact)
	;; make sure end of region is at the beginning of next record
	;; after the region
	(setq new-end (point))
	(narrow-to-region new-beg new-end)
	(goto-char new-beg)
	(let ((inhibit-field-text-motion t))
	  (sort-subr
	   t
	   'ledger-navigate-next-xact
	   'ledger-navigate-end-of-xact
	   'ledger-sort-startkey))))
    (goto-char (point-min))
    (re-search-forward (regexp-quote target-xact))
    (goto-char (+ (match-beginning 0) point-delta))))

(defun ledger-mode-extras-sort-buffer-reversed ()
  "Sort the entire buffer in reverse chronological order."
  (interactive)
  (let (sort-start
	sort-end)
    (save-excursion
      (goto-char (point-min))
      (setq sort-start (ledger-sort-find-start)
	    sort-end (ledger-sort-find-end)))
    (ledger-mode-extras-sort-region-reversed (or sort-start (point-min))
					     (or sort-end (point-max)))))

(defun ledger-mode-extras-sort-region-or-buffer ()
  "Sort a region if selected, otherwise the whole buffer."
  (interactive)
  (if (region-active-p)
      (call-interactively #'ledger-sort-region)
    (ledger-sort-buffer)))

(defun ledger-mode-extras-sort-region-or-buffer-reversed ()
  "Sort in reverse chronological order a region if selected, else whole buffer."
  (interactive)
  (if (region-active-p)
      (call-interactively #'ledger-mode-extras-sort-region-reversed)
    (ledger-mode-extras-sort-buffer-reversed)))

;;;;; Kill

(defun ledger-mode-extras-copy-or-kill-transaction-at-point (action)
  "Copy or kill transaction at point, depending on ACTION."
  (save-excursion
    (ledger-navigate-next-xact-or-directive)
    (let ((end (point))
	  (fun (pcase action
		 ('copy #'copy-region-as-kill)
		 ('kill #'kill-region))))
      (ledger-navigate-prev-xact-or-directive)
      (funcall fun (point) end))))

(defun ledger-mode-extras-kill-transaction-at-point ()
  "Kill transaction at point."
  (interactive)
  (ledger-mode-extras-copy-or-kill-transaction-at-point 'kill))

(defun ledger-mode-extras-copy-transaction-at-point ()
  "Copy transaction at point."
  (interactive)
  (ledger-mode-extras-copy-or-kill-transaction-at-point 'copy))

;;;###autoload
(defun ledger-mode-extras-narrow-to-xact ()
  "Narrow to the current transaction."
  (interactive)
  (let ((xact-begins (ledger-navigate-beginning-of-xact))
	(xact-ends (ledger-navigate-end-of-xact)))
    (narrow-to-region xact-begins xact-ends)))

;;;;; Change date

(defun ledger-mode-extras-increase-date (days)
  "Increase the date of transaction at point by DAYS.
DAYS can be positive or negative."
  (save-excursion
    (ledger-mode-extras-narrow-to-xact)
    (let* ((date (ledger-xact-date))
	   (timestamp (date-to-time date))
	   (date-minus-days (format-time-string "%Y-%m-%d" (time-add timestamp (days-to-time days)))))
      (goto-char (point-min))
      (re-search-forward ledger-iso-date-regexp nil t)
      (replace-match date-minus-days)
      (widen))))

;;;###autoload
(defun ledger-mode-extras-increase-date-by-one-day ()
  "Increase the date of transaction at point by one day."
  (interactive)
  (ledger-mode-extras-increase-date 1))

;;;###autoload
(defun ledger-mode-extras-decrease-date-by-one-day ()
  "Decrease the date of transaction at point by one day."
  (interactive)
  (ledger-mode-extras-increase-date -1))


;;;;; Import Wise Airbnb payouts

;;;###autoload
(defun ledger-mode-extras-import-wise-clipboard-airbnb ()
  "Import Airbnb payouts from the clipboard into `paths-file-ledger'.
The clipboard text is meant to be copied from selecting the relevant
transactions on the Wise website, and its format is expected to contain repeated
blocks like:

  16 January
  Completed
  16 January 2026
  AIRBNB 4977
  + 200.79 USD

Sometimes the first \"16 January\" line is missing.  Also, some transactions
contain repeated date lines (e.g., a group header date and a transaction date).
To avoid duplicates, this command anchors parsing on amount lines and finds the
nearest preceding full date line (\"DD Month YYYY\") for each amount.

Only blocks with a positive amount are imported. Blocks with a negative
amount are ignored."
  (interactive)
  (let* ((text (current-kill 0 t))
         (lines (split-string text "\n" t "[ \t\r]+"))
         (count 0)
         (skipped 0)
         (i 0))
    (unless (seq-some (lambda (s) (ledger-mode-extras--wise-amount-line-p s)) lines)
      (user-error "Clipboard does not look like a Wise export"))
    (while (< i (length lines))
      (let ((line (nth i lines)))
        (if (not (ledger-mode-extras--wise-amount-line-p line))
            (setq i (1+ i))
          (let* ((date-line (ledger-mode-extras--find-prev-wise-date-line lines i))
                 (amount (ledger-mode-extras--parse-wise-positive-amount line)))
            (cond
             ((null date-line)
              (setq i (1+ i)))
             ((null amount)
              (setq skipped (1+ skipped))
              (setq i (1+ i)))
             (t
              (ledger-mode-extras--insert-airbnb-wise-payout
               (ledger-mode-extras--parse-wise-date date-line)
               amount)
              (setq count (1+ count))
              (setq i (1+ i))))))))
    (message "Inserted %d Airbnb transaction(s)%s"
             count
             (if (> skipped 0) (format ", skipped %d negative amount(s)" skipped) ""))))

(defun ledger-mode-extras--parse-wise-date (string)
  "Parse STRING like \"16 January 2026\" into YYYY-MM-DD."
  (let ((time (date-to-time string)))
    (format-time-string "%Y-%m-%d" time)))

(defun ledger-mode-extras--parse-wise-positive-amount (string)
  "Parse STRING like \"+ 200.79 USD\" and return the amount as a number.
Return nil if STRING represents a negative amount."
  (let ((trimmed (string-trim string)))
    (when (string-match "\\`\\+\\s-*\\([0-9]+\\(?:\\.[0-9]+\\)?\\)\\s-+USD\\'" trimmed)
      (string-to-number (match-string 1 trimmed)))))

(defun ledger-mode-extras--wise-date-line-p (string)
  "Return non-nil if STRING seems like a Wise date line with a year."
  (string-match-p "\\`[0-9]\\{1,2\\}\\s-+\\(?:January\\|February\\|March\\|April\\|May\\|June\\|July\\|August\\|September\\|October\\|November\\|December\\)\\s-+[0-9]\\{4\\}\\'" (string-trim string)))

(defun ledger-mode-extras--wise-amount-line-p (string)
  "Return non-nil if STRING seems like a Wise amount line."
  (string-match-p "\\`[+-]\\s-*[0-9]+\\(?:\\.[0-9]+\\)?\\s-+USD\\'" (string-trim string)))

(defun ledger-mode-extras--find-prev-wise-date-line (lines index)
  "Find the previous full date line in LINES before INDEX.
Return the date string, or nil if not found."
  (let ((i (1- index)))
    (while (and (>= i 0)
                (not (ledger-mode-extras--wise-date-line-p (nth i lines))))
      (setq i (1- i)))
    (when (>= i 0)
      (nth i lines))))

(defun ledger-mode-extras--find-next-wise-amount-line (lines start)
  "Return the next Wise amount line in LINES starting at START, or nil."
  (let ((i start)
        (re "\\`[+-]\\s-*[0-9]+\\(?:\\.[0-9]+\\)?\\s-+USD\\'"))
    (while (and (< i (length lines))
                (not (string-match-p re (string-trim (nth i lines)))))
      (setq i (1+ i)))
    (when (< i (length lines))
      (nth i lines))))

(defun ledger-mode-extras--insert-airbnb-wise-payout (date amount)
  "Insert an Airbnb Wise payout transaction for DATE and AMOUNT.
AMOUNT is a positive number in USD."
  (with-current-buffer (find-file-noselect paths-file-ledger)
    (goto-char (point-max))
    (insert (format "%s Airbnb\n" date))
    (insert (format "    Income:Rent                              -%.2f USD\n" amount))
    (insert "    Assets:Wise\n\n")
    (save-excursion
      (forward-line -3)
      (ledger-post-align-xact (point)))))

(provide 'ledger-mode-extras)
;;; ledger-mode-extras.el ends here
