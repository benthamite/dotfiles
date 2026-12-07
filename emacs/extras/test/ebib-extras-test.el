;;; ebib-extras-test.el --- Tests for ebib-extras -*- lexical-binding: t -*-

;; Tests for pure helper functions in ebib-extras.el.

;;; Code:

(require 'ert)

;; Stub tlon variables that ebib-extras references at load time.
(defvar tlon-file-fluid "/tmp/test-fluid.bib")
(defvar tlon-file-stable "/tmp/test-stable.bib")
(defvar tlon-file-db "/tmp/test-db.bib")

(require 'ebib-extras)
(require 'simple-extras)
(require 'tlon-core)

(defconst ebib-extras-test--directory
  (file-name-directory (or load-file-name buffer-file-name)))

;;;; Database save synchronization

(defun ebib-extras-test--with-save-database (function)
  "Call FUNCTION with an isolated real database and its file."
  (let* ((file (make-temp-file "ebib-save-test-" nil ".bib"))
         (db (ebib-db-new-database))
         (ebib--cur-db db)
         (ebib--databases (list db)))
    (unwind-protect
        (with-temp-buffer
          (let ((ebib--buffer-alist `((index . ,(current-buffer)))))
            (ebib-db-set-filename file db)
            (ebib-db-set-backup nil db)
            (ebib-db-set-entry "Author2020Paper"
                               (copy-tree '(("=type=" . "article") ("title" . "Paper"))) db)
            (set-file-times file (time-subtract (current-time) 60))
            (ebib-db-set-modtime (ebib--get-file-modtime file) db)
            (funcall function db file)))
      (delete-file file))))

(ert-deftest ebib-extras-test-own-saves-refresh-modtime ()
  "Attachment and timer saves must permit a subsequent save without prompts."
  (dolist (operation '(attachment autosave))
    (ebib-extras-test--with-save-database
     (lambda (db file)
       (let ((other-db (ebib-db-new-database))
             (ebib--needs-update nil))
         (cl-letf (((symbol-function 'yes-or-no-p)
                    (lambda (&rest _) (ert-fail "Spurious overwrite prompt")))
                   ((symbol-function 'run-with-timer) #'ignore))
           (let ((ebib--cur-db other-db))
             (if (eq operation 'attachment)
                 (ebib-extras--update-file-field-contents
                  "Author2020Paper" "/tmp/author-paper.pdf" db)
               (ebib-db-set-modified t db)
               (ebib-extras-auto-save-databases))
             (should (eq ebib--cur-db other-db)))
           (should (equal (ebib-db-get-modtime db) (ebib--get-file-modtime file)))
           (ebib-save-current-database t)
           (should-not (ebib-db-modified-p db))
           (with-temp-buffer
             (insert-file-contents file)
             (should (search-forward "Author2020Paper" nil t))
             (when (eq operation 'attachment)
               (should (search-forward "/tmp/author-paper.pdf" nil t))))))))))

(ert-deftest ebib-extras-test-update-file-field-without-existing-field ()
  "A first attachment must not fail when the entry has no file field yet."
  (ebib-extras-test--with-save-database
   (lambda (db _file)
     (cl-letf (((symbol-function 'run-with-timer) #'ignore))
       (should-not (ebib-db-get-field-value "file" "Author2020Paper" db 'noerror))
       (ebib-extras--update-file-field-contents
        "Author2020Paper" "~/library/Author2020Paper.pdf" db)
       (should (equal (ebib-unbrace
                       (ebib-db-get-field-value "file" "Author2020Paper" db))
                      "~/library/Author2020Paper.pdf"))))))

(ert-deftest ebib-extras-test-save-database-without-ebib-buffers ()
  "Saving must work headlessly, before Ebib has created its index buffer."
  (let* ((file (make-temp-file "ebib-headless-save-" nil ".bib"))
         (db (ebib-db-new-database))
         (ebib--buffer-alist nil)
         (ebib--cur-db nil)
         (ebib--databases (list db)))
    (unwind-protect
        (progn
          (ebib-db-set-filename file db)
          (ebib-db-set-backup nil db)
          (ebib-db-set-entry "Author2020Paper"
                             '(("=type=" . "article") ("title" . "Paper")) db)
          (ebib-db-set-modtime (ebib--get-file-modtime file) db)
          (ebib-db-set-modified t db)
          (ebib-extras--save-database db)
          (should-not (ebib-db-modified-p db))
          (should (equal (ebib-db-get-modtime db) (ebib--get-file-modtime file)))
          (with-temp-buffer
            (insert-file-contents file)
            (should (search-forward "Author2020Paper" nil t))))
      (delete-file file))))

(ert-deftest ebib-extras-test-own-saves-preserve-external-edits ()
  "Refusing an external-file conflict preserves disk and unsaved database edits."
  (dolist (operation '(attachment autosave))
    (ebib-extras-test--with-save-database
     (lambda (db file)
       (let ((external "@Misc{External2026Entry, title = {External change}}\n")
             (ebib--needs-update nil)
             prompted)
         (with-temp-file file (insert external))
         (cl-letf (((symbol-function 'yes-or-no-p)
                    (lambda (_prompt) (setq prompted t) nil))
                   ((symbol-function 'run-with-timer) #'ignore))
           (should-error
            (if (eq operation 'attachment)
                (ebib-extras--update-file-field-contents
                 "Author2020Paper" "/tmp/author-paper.pdf" db)
              (ebib-db-set-modified t db)
              (ebib-extras-auto-save-databases)))
           (should prompted)
           (should (ebib-db-modified-p db))
           (with-temp-buffer
             (insert-file-contents file)
             (should (equal (buffer-string) external)))))))))

;;;; File notification reloads

(defun ebib-extras-test--with-watched-database (function)
  "Call FUNCTION with an isolated saved database and its watched file."
  (let* ((file (make-temp-file "ebib-watch-test-" nil ".bib"))
         (db (ebib-db-new-database))
         (index (generate-new-buffer " *ebib-watch-index*"))
         (log (generate-new-buffer " *ebib-watch-log*"))
         (ebib--cur-db db)
         (ebib--databases (list db))
         (ebib--buffer-alist `((index . ,index) (log . ,log)))
         (ebib-extras-last-reload-times (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (ebib-db-set-filename file db)
          (ebib-db-set-buffer index db)
          (ebib-db-set-backup nil db)
          (ebib-db-set-entry "Says2010OnKeepingLogbook"
                             (copy-tree '(("=type=" . "online")
                                          ("title" . "{On keeping a logbook}"))) db)
          (with-current-buffer index
            (insert (propertize "Says2010OnKeepingLogbook" 'ebib-key
                                "Says2010OnKeepingLogbook"))
            (goto-char (point-min)))
          (ebib-db-set-modtime (ebib--get-file-modtime file) db)
          (ebib-db-set-modified t db)
          (ebib-extras--save-database db)
          (funcall function db file))
      (when-let ((buffer (find-buffer-visiting file)))
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (kill-buffer index)
      (kill-buffer log)
      (delete-file file))))

(defun ebib-extras-test--write-external-change (file)
  "Write a distinguishable external bibliography change to FILE."
  (with-temp-file file
    (insert "@online{Says2010OnKeepingLogbook, title = {External title}}\n"))
  (set-file-times file (time-add (current-time) 2)))

(ert-deftest ebib-extras-test-own-save-notification-preserves-operation ()
  "A renamed entry's own save must not invalidate its pending attachment."
  (ebib-extras-test--with-watched-database
   (lambda (db file)
     (let ((key "Kleon2010OnKeepingLogbook"))
       (ebib-db-change-key "Says2010OnKeepingLogbook" key db)
       (ebib-db-set-modified t db)
       (ebib-extras--save-database db)
       (let* ((entry (ebib-db-get-entry key db))
              (operation (ebib-extras-make-operation key db t)))
         (ebib-extras--operation-start operation)
         (ebib-extras--auto-reload-callback (list nil 'changed file) 0 db file)
         (should (eq entry (ebib-db-get-entry key db)))
         (ebib-extras--operation-check operation)
         (ebib-extras--operation-finish operation 'complete)
         (should (eq (ebib-extras-operation-status operation) 'complete))
         (should (zerop (ebib-extras-operation-pending operation)))
         (should-not (gethash file ebib-extras-last-reload-times)))))))

(ert-deftest ebib-extras-test-external-notification-reloads-current-file ()
  "An external change refreshes the visiting buffer before reparsing it."
  (ebib-extras-test--with-watched-database
   (lambda (db file)
     (let ((other (ebib-db-new-database)))
       (ebib-extras-test--write-external-change file)
       (let ((ebib--cur-db other))
         (ebib-extras--auto-reload-callback (list nil 'changed file) 0 db file)
         (should (eq ebib--cur-db other)))
       (should (equal (ebib-unbrace
                       (ebib-db-get-field-value "title"
                                                "Says2010OnKeepingLogbook" db))
                      "External title"))
       (should (equal (ebib-db-get-modtime db) (ebib--get-file-modtime file)))
       (should (gethash file ebib-extras-last-reload-times))))))

(ert-deftest ebib-extras-test-external-notification-preserves-dirty-state ()
  "Background notifications never discard or prompt about unsaved edits."
  (dolist (dirty '(database buffer))
    (ebib-extras-test--with-watched-database
     (lambda (db file)
       (let ((entry (ebib-db-get-entry "Says2010OnKeepingLogbook" db))
             (saved-modtime (ebib-db-get-modtime db)))
         (if (eq dirty 'database)
             (progn
               (ebib-db-set-field-value "title" "Local title"
                                        "Says2010OnKeepingLogbook" db t)
               (ebib-db-set-modified t db))
           (with-current-buffer (find-buffer-visiting file)
             (let ((inhibit-read-only t))
               (goto-char (point-max))
               (insert "\n% Unsaved local edit\n"))))
         (ebib-extras-test--write-external-change file)
         (cl-letf (((symbol-function 'yes-or-no-p)
                    (lambda (&rest _) (ert-fail "Background reload prompted"))))
           (ebib-extras--auto-reload-callback (list nil 'changed file) 0 db file))
         (should (eq entry (ebib-db-get-entry "Says2010OnKeepingLogbook" db)))
         (should (equal saved-modtime (ebib-db-get-modtime db)))
         (should-not (gethash file ebib-extras-last-reload-times))
         (if (eq dirty 'database)
             (progn
               (should (ebib-db-modified-p db))
               (should (equal (ebib-db-get-field-value "title"
                                                      "Says2010OnKeepingLogbook" db)
                              "Local title")))
           (with-current-buffer (find-buffer-visiting file)
             (should (buffer-modified-p))
             (should (string-match-p "Unsaved local edit" (buffer-string))))))))))

(ert-deftest ebib-extras-test-external-notification-retains-cooldown ()
  "A recent successful reload still suppresses rapid repeated notifications."
  (ebib-extras-test--with-watched-database
   (lambda (db file)
     (let ((entry (ebib-db-get-entry "Says2010OnKeepingLogbook" db))
           (last-reload (current-time)))
       (puthash file last-reload ebib-extras-last-reload-times)
       (ebib-extras-test--write-external-change file)
       (ebib-extras--auto-reload-callback (list nil 'changed file) 0 db file)
       (should (eq entry (ebib-db-get-entry "Says2010OnKeepingLogbook" db)))
       (should (equal last-reload (gethash file ebib-extras-last-reload-times)))))))

;;;; Ebib return bindings

(ert-deftest ebib-extras-test-return-edits-current-field ()
  "Bind RET to edit the current field in an Ebib entry buffer."
  (should (eq (lookup-key ebib-entry-mode-map (kbd "RET"))
              #'ebib-edit-current-field)))

(ert-deftest ebib-extras-test-return-edits-selected-entry ()
  "Bind RET to edit the selected entry in an Ebib index buffer."
  (should (eq (lookup-key ebib-index-mode-map (kbd "RET"))
              #'ebib-edit-entry)))

;;;; ebib-extras-isbn-p

(ert-deftest ebib-extras-test-isbn-p-isbn13-no-hyphens ()
  "Matches a plain 13-digit ISBN."
  (should (ebib-extras-isbn-p "9780262045841")))

(ert-deftest ebib-extras-test-isbn-p-isbn13-with-hyphens ()
  "Matches a 13-digit ISBN with hyphens."
  (should (ebib-extras-isbn-p "978-0-262-04584-1")))

(ert-deftest ebib-extras-test-isbn-p-isbn10-no-hyphens ()
  "Matches a plain 10-digit ISBN."
  (should (ebib-extras-isbn-p "0262045842")))

(ert-deftest ebib-extras-test-isbn-p-isbn10-with-hyphens ()
  "Matches a 10-digit ISBN with hyphens."
  (should (ebib-extras-isbn-p "0-262-04584-2")))

(ert-deftest ebib-extras-test-isbn-p-isbn10-with-x-check ()
  "Matches a 10-digit ISBN ending in X."
  (should (ebib-extras-isbn-p "0-306-40615-X")))

(ert-deftest ebib-extras-test-isbn-p-with-prefix ()
  "Matches a string with ISBN-13 prefix label."
  (should (ebib-extras-isbn-p "ISBN-13 978-0-262-04584-1")))

(ert-deftest ebib-extras-test-isbn-p-with-isbn-prefix ()
  "Matches a string with ISBN prefix and colon."
  (should (ebib-extras-isbn-p "ISBN: 9780262045841")))

(ert-deftest ebib-extras-test-isbn-p-too-short ()
  "Rejects a string that is too short to be an ISBN."
  (should-not (ebib-extras-isbn-p "12345")))

(ert-deftest ebib-extras-test-isbn-p-empty-string ()
  "Rejects an empty string."
  (should-not (ebib-extras-isbn-p "")))

(ert-deftest ebib-extras-test-isbn-p-alphabetic ()
  "Rejects a purely alphabetic string."
  (should-not (ebib-extras-isbn-p "notanisbn")))

;;;; ebib-extras-key-is-valid-p

(ert-deftest ebib-extras-test-key-is-valid-p-standard ()
  "Accepts a standard BibTeX key like `author2023keyword'."
  (should (ebib-extras-key-is-valid-p "smith2023cognition")))

(ert-deftest ebib-extras-test-key-is-valid-p-with-hyphens ()
  "Accepts a key with hyphens."
  (should (ebib-extras-key-is-valid-p "van-der-berg2021ethics")))

(ert-deftest ebib-extras-test-key-is-valid-p-with-underscores ()
  "Accepts a key with underscores."
  (should (ebib-extras-key-is-valid-p "smith_jones2020results")))

(ert-deftest ebib-extras-test-key-is-valid-p-too-short-prefix ()
  "Rejects a key with fewer than 2 chars before the year."
  (should-not (ebib-extras-key-is-valid-p "s2023x")))

(ert-deftest ebib-extras-test-key-is-valid-p-no-year ()
  "Rejects a key that lacks a 4-digit year component."
  (should-not (ebib-extras-key-is-valid-p "smithcognition")))

(ert-deftest ebib-extras-test-key-is-valid-p-too-short-suffix ()
  "Rejects a key with fewer than 2 chars after the year."
  (should-not (ebib-extras-key-is-valid-p "smith2023x")))

(ert-deftest ebib-extras-test-key-is-valid-p-special-chars ()
  "Rejects a key with characters outside [_[:alnum:]-]."
  (should-not (ebib-extras-key-is-valid-p "smith@2023!cognition")))

;;;; ebib-extras-get-file-in-string

(ert-deftest ebib-extras-test-get-file-in-string-single-pdf ()
  "Returns the file when a single PDF is present."
  (let ((result (ebib-extras-get-file-in-string "/library/smith2023.pdf" "pdf")))
    (should (string-suffix-p "smith2023.pdf" result))))

(ert-deftest ebib-extras-test-get-file-in-string-multiple-files ()
  "Returns the correct file from a semicolon-separated list."
  (let ((result (ebib-extras-get-file-in-string
                 "/lib/smith2023.pdf; /lib/smith2023.html" "html")))
    (should (string-suffix-p "smith2023.html" result))))

(ert-deftest ebib-extras-test-get-file-in-string-no-match ()
  "Returns nil when no file has the requested extension."
  (should-not (ebib-extras-get-file-in-string "/lib/smith2023.pdf" "html")))

(ert-deftest ebib-extras-test-get-file-in-string-nil-input ()
  "Returns nil when FILES is nil."
  (should-not (ebib-extras-get-file-in-string nil "pdf")))

(ert-deftest ebib-extras-test-get-file-in-string-first-match-wins ()
  "Returns the first file matching the extension."
  (let ((result (ebib-extras-get-file-in-string
                 "/a/first.pdf; /b/second.pdf" "pdf")))
    (should (string-suffix-p "first.pdf" result))))

;;;; ebib-extras--rename-and-abbreviate-file

(ert-deftest ebib-extras-test-rename-and-abbreviate-with-extension ()
  "Constructs path with extension appended to key."
  (let ((result (ebib-extras--rename-and-abbreviate-file "/tmp/library" "smith2023" "pdf")))
    (should (string-suffix-p "smith2023.pdf" result))
    (should (string-prefix-p "/tmp/library" result))))

(ert-deftest ebib-extras-test-rename-and-abbreviate-without-extension ()
  "Constructs path using the key alone when extension is nil."
  (let ((result (ebib-extras--rename-and-abbreviate-file "/tmp/library" "smith2023" nil)))
    (should (string-suffix-p "smith2023" result))
    (should-not (string-match-p "\\." (file-name-nondirectory result)))))

(ert-deftest ebib-extras-test-rename-and-abbreviate-abbreviates-home ()
  "Abbreviates the home directory in the result."
  (let ((result (ebib-extras--rename-and-abbreviate-file
                 (expand-file-name "~/some/path") "key2023word" "pdf")))
    (should (string-prefix-p "~/" result))))

;;;; ebib-extras-get-authors-list

(ert-deftest ebib-extras-test-get-authors-list-single ()
  "Parses a single author in `Last, First' format."
  (let ((result (ebib-extras-get-authors-list "Smith, John")))
    (should (equal result '("John Smith")))))

(ert-deftest ebib-extras-test-get-authors-list-multiple ()
  "Parses multiple authors separated by ` and '."
  (let ((result (ebib-extras-get-authors-list "Smith, John and Doe, Jane")))
    (should (equal result '("John Smith" "Jane Doe")))))

(ert-deftest ebib-extras-test-get-authors-list-braced ()
  "Preserves braced author names without reversal."
  (let ((result (ebib-extras-get-authors-list "{World Health Organization}")))
    (should (equal result '("World Health Organization")))))

(ert-deftest ebib-extras-test-get-authors-list-single-name ()
  "Handles a single-name author without comma."
  (let ((result (ebib-extras-get-authors-list "Aristotle")))
    (should (equal result '("Aristotle")))))

(ert-deftest ebib-extras-test-get-authors-list-mixed ()
  "Handles a mix of braced and normal authors."
  (let ((result (ebib-extras-get-authors-list "Smith, John and {WHO}")))
    (should (equal result '("John Smith" "WHO")))))

;;;; ebib-extras-format-authors

(ert-deftest ebib-extras-test-format-authors-single ()
  "Formats a single author."
  (should (equal (ebib-extras-format-authors '("John Smith")) "John Smith")))

(ert-deftest ebib-extras-test-format-authors-two ()
  "Formats two authors with default separator."
  (should (equal (ebib-extras-format-authors '("John Smith" "Jane Doe"))
                 "John Smith & Jane Doe")))

(ert-deftest ebib-extras-test-format-authors-three ()
  "Formats three authors (at the default max)."
  (should (equal (ebib-extras-format-authors '("A" "B" "C"))
                 "A & B & C")))

(ert-deftest ebib-extras-test-format-authors-exceeds-max ()
  "Uses `et al' when authors exceed the max."
  (should (equal (ebib-extras-format-authors '("A" "B" "C" "D"))
                 "A et al")))

(ert-deftest ebib-extras-test-format-authors-custom-separator ()
  "Uses a custom separator."
  (should (equal (ebib-extras-format-authors '("A" "B") ", ")
                 "A, B")))

(ert-deftest ebib-extras-test-format-authors-custom-max ()
  "Respects a custom max."
  (should (equal (ebib-extras-format-authors '("A" "B" "C") nil 2)
                 "A et al")))

;;;; ebib-extras-unbrace

(ert-deftest ebib-extras-test-unbrace-simple ()
  "Removes outermost braces."
  (should (equal (ebib-extras-unbrace "{Hello}") "Hello")))

(ert-deftest ebib-extras-test-unbrace-nested ()
  "Removes all braces, including nested ones."
  (should (equal (ebib-extras-unbrace "{The {GNU} Project}") "The GNU Project")))

(ert-deftest ebib-extras-test-unbrace-no-braces ()
  "Returns string unchanged when no braces are present."
  (should (equal (ebib-extras-unbrace "Hello World") "Hello World")))

(ert-deftest ebib-extras-test-unbrace-empty ()
  "Returns empty string for empty input."
  (should (equal (ebib-extras-unbrace "") "")))

;;;; ebib-extras-valid-key-regexp (constant)

(ert-deftest ebib-extras-test-valid-key-regexp-basic-match ()
  "The regexp matches a typical valid key."
  (should (string-match-p ebib-extras-valid-key-regexp "smith2023cognition")))

(ert-deftest ebib-extras-test-valid-key-regexp-rejects-spaces ()
  "The regexp rejects keys with spaces."
  (should-not (string-match-p ebib-extras-valid-key-regexp "smith 2023cognition")))

;;;; ebib-extras-book-like-entry-types (constant)

(ert-deftest ebib-extras-test-book-like-entry-types-contains-both-cases ()
  "The list includes both lowercase and capitalized forms."
  (should (member "book" ebib-extras-book-like-entry-types))
  (should (member "Book" ebib-extras-book-like-entry-types))
  (should (member "incollection" ebib-extras-book-like-entry-types))
  (should (member "Incollection" ebib-extras-book-like-entry-types)))

;;;; ebib-extras-attach-files

(ert-deftest ebib-extras-test-headless-books-require-reviewed-attachments ()
  "Unattached books and ISBN entries cannot acquire unreviewed downloads."
  (dolist (fields '(("book" nil nil) ("Book" nil "10.1234/book")
                    ("misc" "9780262045841" nil)))
    (let* ((db (apply #'ebib-extras-test--book-database fields))
           (ebib--databases (list db))
           (key "Author2020Book")
           (operation (ebib-extras-make-operation key db t))
           (tlon-languages-properties '((:name "english" :standard "english")))
           downloaded)
      (cl-letf (((symbol-function 'annas-archive-download)
                 (lambda (&rest _) (setq downloaded t)))
                ((symbol-function 'read-string)
                 (lambda (&rest _) (ert-fail "Headless book prompted"))))
        (should (equal (ebib-extras-process-entry key db operation) key)))
      (should-not downloaded)
      (should (eq (ebib-extras-operation-status operation) 'blocked))
      (should (zerop (ebib-extras-operation-pending operation)))
      (should (equal (ebib-extras-operation-errors operation)
                     '("Book attachment requires a reviewed local PDF")))
      (should-not (ebib-db-get-field-value "file" key db 'noerror)))))

(ert-deftest ebib-extras-test-direct-headless-book-download-is-blocked ()
  "Calling the legacy book command directly cannot bypass the review guard."
  (let* ((db (ebib-extras-test--book-database "book"))
         (ebib--databases (list db))
         (operation (ebib-extras-make-operation "Author2020Book" db t))
         downloaded)
    (cl-letf (((symbol-function 'annas-archive-download)
               (lambda (&rest _) (setq downloaded t))))
      (ebib-extras-book-attach "Author2020Book" db operation))
    (should-not downloaded)
    (should (eq (ebib-extras-operation-status operation) 'blocked))
    (should (zerop (ebib-extras-operation-pending operation)))))

(ert-deftest ebib-extras-test-attached-headless-book-still-processes ()
  "An existing reviewed attachment follows ordinary metadata processing."
  (let* ((db (ebib-extras-test--book-database "book" nil "10.1234/book"))
         (ebib--databases (list db))
         (key "Author2020Book")
         (operation (ebib-extras-make-operation key db t))
         (tlon-languages-properties '((:name "english" :standard "english")))
         (file (make-temp-file "ebib-reviewed-book-" nil ".pdf" "%PDF-1.4\n")))
    (unwind-protect
        (progn
          (ebib-db-set-field-value "file" file key db t)
          (cl-letf (((symbol-function 'annas-archive-download)
                     (lambda (&rest _) (ert-fail "Existing book downloaded again"))))
            (should (equal (ebib-extras-process-entry key db operation) key)))
          (should (eq (ebib-extras-operation-status operation) 'complete))
          (should (zerop (ebib-extras-operation-pending operation)))
          (should (equal (ebib-db-get-field-value "file" key db) file))
          (should (equal (ebib-db-get-field-value "abstract" key db)
                         "Original abstract")))
      (delete-file file))))

(ert-deftest ebib-extras-test-blocked-book-still-checks-crossref ()
  "Blocking acquisition does not skip the final metadata checks."
  (let* ((db (ebib-extras-test--book-database "incollection"))
         (ebib--databases (list db))
         (key "Author2020Book")
         (operation (ebib-extras-make-operation key db t))
         (tlon-languages-properties '((:name "english" :standard "english"))))
    (ebib-db-set-field-value "publisher" "Hardcoded parent publisher" key db t)
    (cl-letf (((symbol-function 'annas-archive-download) #'ignore))
      (let ((error (should-error (ebib-extras-process-entry key db operation)
                                 :type 'user-error)))
        (should (string-match-p "should use.*crossref" (error-message-string error)))))
    (should (eq (ebib-extras-operation-status operation) 'blocked))
    (should (zerop (ebib-extras-operation-pending operation)))))

(ert-deftest ebib-extras-test-manual-book-download-and-doi-precedence ()
  "Manual books retain their search prompt and existing DOI preference."
  (let* ((db (ebib-extras-test--book-database "book" "9780262045841"))
         (ebib--databases (list db))
         (key "Author2020Book")
         prompted downloaded doi-requested)
    (cl-letf (((symbol-function 'read-string)
               (lambda (_prompt initial &rest _)
                 (setq prompted initial) "Chosen search"))
              ((symbol-function 'ebib-extras--annas-archive-download)
               (lambda (id &rest _) (setq downloaded id)))
              ((symbol-function 'ebib-extras-doi-attach)
               (lambda (&rest _) (setq doi-requested t))))
      (ebib-extras-attach-files key db)
      (should (equal prompted "9780262045841"))
      (should (equal downloaded "Chosen search"))
      (setq prompted nil downloaded nil)
      (ebib-db-set-field-value "doi" "10.1234/book" key db t)
      (ebib-extras-attach-files key db)
      (should doi-requested)
      (should-not prompted)
      (should-not downloaded))))

(defun ebib-extras-test--book-database (type &optional isbn doi)
  "Return a book fixture with TYPE and optional ISBN and DOI."
  (let ((db (ebib-db-new-database)))
    (ebib-db-set-entry "Author2020Book"
                       (list (cons "=type=" type) '("title" . "Book")
                             '("langid" . "english") '("abstract" . "Original abstract")) db)
    (when isbn (ebib-db-set-field-value "isbn" isbn "Author2020Book" db t))
    (when doi (ebib-db-set-field-value "doi" doi "Author2020Book" db t))
    db))

(ert-deftest ebib-extras-test-attach-files-capitalized-online-type ()
  "Generate both attachments for a capitalized Online entry type."
  (let (attached)
    (cl-letf (((symbol-function 'ebib-extras-get-field)
               (lambda (field &optional _key)
                 (pcase field
                   ("url" "https://example.com/article")
                   ("=type=" "Online")
                   (_ nil))))
              ((symbol-function 'ebib-extras-url-to-pdf-attach)
               (lambda (key &rest _) (push (list "pdf" key) attached)))
              ((symbol-function 'ebib-extras-url-to-html-attach)
               (lambda (key &rest _) (push (list "html" key) attached))))
      (ebib-extras-attach-files "Ngo2026WhatJustHappened"))
    (should (equal (nreverse attached)
                   '(("pdf" "Ngo2026WhatJustHappened")
                     ("html" "Ngo2026WhatJustHappened"))))))

;;;; ebib-extras--extension-directories

(ert-deftest ebib-extras-test-extension-directories-pdf ()
  "Return the PDF library directory for the \"pdf\" extension."
  (let ((paths-dir-pdf-library "/test/pdf-library/"))
    (should (equal (ebib-extras--extension-directories "pdf")
                   "/test/pdf-library/"))))

(ert-deftest ebib-extras-test-extension-directories-html ()
  "Return the HTML library directory for the \"html\" extension."
  (let ((paths-dir-html-library "/test/html-library/"))
    (should (equal (ebib-extras--extension-directories "html")
                   "/test/html-library/"))))

(ert-deftest ebib-extras-test-extension-directories-valid-media-extension ()
  "Return the media library directory for extensions in valid-file-extensions."
  (let ((paths-dir-media-library "/test/media-library/"))
    (should (equal (ebib-extras--extension-directories "mp3")
                   "/test/media-library/"))
    (should (equal (ebib-extras--extension-directories "webm")
                   "/test/media-library/"))))

(ert-deftest ebib-extras-test-extension-directories-unknown-extension ()
  "Signal a user-error for an unknown file extension."
  (should-error (ebib-extras--extension-directories "xyz")
                :type 'user-error))

;;;; ebib-extras-check-valid-key

(ert-deftest ebib-extras-test-check-valid-key-valid ()
  "Do not signal an error for a valid BibTeX key."
  (should-not (ebib-extras-check-valid-key "smith2023cognition")))

(ert-deftest ebib-extras-test-check-valid-key-invalid ()
  "Signal user-error for an invalid BibTeX key."
  (should-error (ebib-extras-check-valid-key "bad")
                :type 'user-error))

;;;; ebib-extras-set-rating

(ert-deftest ebib-extras-test-set-rating-searches-letterboxd-without-slug ()
  "Search Letterboxd directly when the film has no stored slug."
  (let ((ebib--cur-db 'test-db)
	opened-url searched-title set-fields)
    (cl-letf (((symbol-function 'ebib-extras-choose-rating)
	       (lambda () "7"))
	      ((symbol-function 'ebib-extras-get-supertype)
	       (lambda () "film"))
	      ((symbol-function 'ebib-extras-get-field)
	       (lambda (field &optional _key)
		 (pcase field
		   ("title" "Blue Moon")
		   ("url" "https://www.imdb.com/title/tt32536228/")
		   ("letterboxd" nil))))
	      ((symbol-function 'ebib--get-key-at-point)
	       (lambda () "linklater2025bluemoon"))
	      ((symbol-function 'ebib-set-field-value)
	       (lambda (field value _key _db &optional _action)
		 (push (cons field value) set-fields)))
	      ((symbol-function 'ebib-extras-update-entry-buffer) #'ignore)
	      ((symbol-function 'browse-url)
	       (lambda (url &rest _args)
		 (setq opened-url url)))
	      ((symbol-function 'ebib-extras-search-letterboxd)
	       (lambda (title)
		 (setq searched-title title)))
	      ((symbol-function 'bib-search-letterboxd)
	       (lambda (&rest _args)
		 (error "Private Letterboxd lookup should not run"))))
      (ebib-extras-set-rating))
    (should (equal searched-title "Blue Moon"))
    (should (equal opened-url "https://www.imdb.com/title/tt32536228/"))
    (should (equal set-fields '(("rating" . "7"))))))

;;;; arXiv identifiers

(ert-deftest ebib-extras-test-arxiv-id-p-new-style ()
  "Recognize modern arXiv identifiers."
  (should (ebib-extras-arxiv-id-p "2401.01234"))
  (should (ebib-extras-arxiv-id-p "2401.01234v2")))

(ert-deftest ebib-extras-test-arxiv-id-p-old-style ()
  "Recognize legacy arXiv identifiers."
  (should (ebib-extras-arxiv-id-p "math/0309136"))
  (should (ebib-extras-arxiv-id-p "hep-th/9901001v1")))

(ert-deftest ebib-extras-test-arxiv-id-p-rejects-doi ()
  "Do not treat DOI strings as arXiv identifiers."
  (should-not (ebib-extras-arxiv-id-p "10.1000/example")))

;;;; PDF postprocessing

(require 'cl-lib)
(require 'ebib-extras)
(require 'simple-extras)
(require 'files-extras)
(defvar tlon-languages-properties)
(defvar pdf-view-mode-hook)

(ert-deftest ebib-extras-pdf-keeps-target-across-buffer-switch ()
  "Postprocessing uses the entry PDF and language across metadata yields."
  (dolist (mode '(ebib-entry-mode ebib-index-mode fundamental-mode))
    (let* ((db (ebib-db-new-database))
           (ebib--cur-db db)
           (key "Author2020Paper")
           (tlon-languages-properties nil)
           (pdf-view-mode-hook nil)
           (pdf "/tmp/verified-paper.pdf")
           command opened)
      (ebib-db-set-entry key `(("file" . ,pdf)) db)
      (should-not (ebib-get-field-value "langid" key db 'noerror))
      ;; The agent verifies the PDF's language before starting attachment.
      (ebib-set-field-value "langid" "english" key db 'overwrite)
      (with-temp-buffer
        (setq major-mode mode)
        (cl-letf (((symbol-function 'ebib-extras-set-pdf-metadata)
                   (lambda (&rest _)
                     (setq major-mode 'pdf-view-mode)
                     (setq buffer-file-name "/tmp/unrelated-paper.pdf")
                     (setq ebib--cur-db (ebib-db-new-database))))
                  ((symbol-function 'executable-find) (lambda (_) "/usr/bin/ocrmypdf"))
                  ((symbol-function 'tlon-lookup)
                   (lambda (_table result _property language)
                     (should (equal language "english"))
                     (if (eq result :standard) "english" "eng")))
                  ((symbol-function 'completing-read)
                   (lambda (&rest _) (ert-fail "Unexpected language prompt")))
                  ((symbol-function 'tlon-select-language)
                   (lambda (&rest _) (ert-fail "Unexpected language prompt")))
                  ((symbol-function 'start-process-shell-command)
                   (lambda (_name _buffer text) (setq command text) :process))
                  ((symbol-function 'set-process-filter) #'ignore)
                  ((symbol-function 'find-file) (lambda (file) (setq opened file))))
          (ebib-extras--af-postprocess-pdf key)
          (should (string-match-p "-l eng" command))
          (should (string-match-p (regexp-quote pdf) command))
          (should (equal opened pdf)))))))

(ert-deftest ebib-extras-pdf-refuses-multiple-pdfs-before-prompting ()
  "Multiple attached PDFs must not select an arbitrary OCR target."
  (let ((ebib--cur-db (ebib-db-new-database)))
    (cl-letf (((symbol-function 'ebib-extras-get-field)
               (lambda (&rest _) "first.pdf;second.pdf"))
              ((symbol-function 'ebib--split-files)
               (lambda (_) '("first.pdf" "second.pdf")))
              ((symbol-function 'ebib-extras-get-or-set-language)
               (lambda (&rest _) (ert-fail "Language requested before PDF validation"))))
      (should-error (ebib-extras--af-postprocess-pdf "Author2020Paper")
                    :type 'user-error))))

(ert-deftest ebib-extras-test-crossref-allows-inherited-parent-fields ()
  "Crossref validation rejects local duplication, not inherited values."
  (let* ((db (ebib-db-new-database))
         (ebib--cur-db db)
         (ebib--databases (list db))
         (key "Author2021Paper"))
    (ebib-db-set-entry "Editor2021Proceedings"
                       '(("=type=" . "proceedings")
                         ("publisher" . "{PMLR}") ("date" . "{2021}")) db)
    (ebib-db-set-entry key '(("=type=" . "inproceedings")
                             ("crossref" . "{Editor2021Proceedings}")) db)
    (should (equal (ebib-extras-get-field "publisher" key) "PMLR"))
    (should-not (ebib-db-get-field-value "publisher" key db 'noerror))
    (should-not (ebib-extras-check-crossref key))
    (ebib-set-field-value "publisher" "PMLR" key db 'overwrite)
    (should-error (ebib-extras-check-crossref key) :type 'user-error)
    (ebib-set-field-value "crossref" nil key db 'overwrite)
    (should-error (ebib-extras-check-crossref key) :type 'user-error)))

(ert-deftest ebib-extras-test-new-language-is-passed-to-pdf-processing ()
  "An intentional language selection returns its value, not setter status."
  (let* ((db (ebib-db-new-database))
         (ebib--cur-db db)
         (key "Author2020Paper")
         (tlon-languages-properties nil)
         (pdf-view-mode-hook nil)
         prompted command)
    (ebib-db-set-entry key '(("file" . "/tmp/verified-paper.pdf")) db)
    (cl-letf (((symbol-function 'ebib--get-key-at-point) (lambda () key))
              ((symbol-function 'tlon-lookup)
               (lambda (_table result _property language)
                 (when language
                   (should (equal language "english"))
                   (if (eq result :standard) "english" "eng"))))
              ((symbol-function 'tlon-lookup-all) (lambda (&rest _) '("english")))
              ((symbol-function 'completing-read)
               (lambda (&rest _) (setq prompted t) "english"))
              ((symbol-function 'ebib-extras-set-field)
               (lambda (field value)
                 (ebib-set-field-value field value key db 'overwrite) t))
              ((symbol-function 'ebib-extras-set-pdf-metadata) #'ignore)
              ((symbol-function 'executable-find) (lambda (_) "/usr/bin/ocrmypdf"))
              ((symbol-function 'start-process-shell-command)
               (lambda (_name _buffer text) (setq command text) :process))
              ((symbol-function 'set-process-filter) #'ignore)
              ((symbol-function 'find-file) #'ignore))
      (ebib-extras--af-postprocess-pdf key db)
      (should prompted)
      (should (equal (ebib-extras-get-field "langid" key) "english"))
      (should (string-match-p "-l eng" command)))))

(ert-deftest ebib-extras-test-abstract-uses-selected-database ()
  "Preserve the selected entry's abstract without searching BibTeX buffers."
  (let* ((db (ebib-db-new-database))
         (ebib--cur-db db)
         fetched)
    (ebib-db-set-entry "Author2020Paper"
                       '(("=type=" . "article") ("abstract" . "Existing")) db)
    (cl-letf (((symbol-function 'ebib-extras-open-key) #'ignore)
              ((symbol-function 'bibtex-extras-get-entry-as-string)
               (lambda (&rest _) (ert-fail "Wrong BibTeX-buffer lookup")))
              ((symbol-function 'tlon-get-abstract-with-or-without-ai)
               (lambda (&rest args) (setq fetched args))))
      (ebib-extras-set-abstract "Author2020Paper")
      (should-not fetched)
      (dolist (empty '("" "{}" "\"\"" "{  }"))
        (setq fetched nil)
        (ebib-db-set-field-value "abstract" empty "Author2020Paper" db 'overwrite)
        (ebib-extras-set-abstract "Author2020Paper")
        (should (equal fetched '(nil t)))))))


;;;; Explicit asynchronous attachment ownership

(defun ebib-extras-test--operation-databases ()
  "Return two real databases with distinct entries sharing one key."
  (let ((a (ebib-db-new-database)) (b (ebib-db-new-database)))
    (dolist (db (list a b))
      (ebib-db-set-entry "Author2020Paper"
                         (copy-tree '(("=type=" . "article") ("title" . "Paper")
                                      ("doi" . "10.1234/paper")
                                      ("langid" . "english")
                                      ("abstract" . "Existing abstract"))) db))
    (list a b)))

(ert-deftest ebib-extras-test-delayed-attachment-retains-database-and-policy ()
  "A late download updates only its original DB after navigation."
  (pcase-let* ((`(,a ,b) (ebib-extras-test--operation-databases))
               (key "Author2020Paper")
               (operation (ebib-extras-make-operation key a t))
               (dir (make-temp-file "ebib-owned-attachment-" t))
               (src (expand-file-name "source.pdf" dir))
               (dest (expand-file-name (concat key ".pdf") dir))
               (paths-dir-pdf-library dir)
               (ebib--cur-db a)
               (ebib--databases (list b a))
               (tlon-languages-properties '((:name "english" :standard "english")))
               (callback nil) (saved nil))
    (unwind-protect
        (progn
          (with-temp-file src (insert "%PDF-1.4 test"))
          (cl-letf (((symbol-function 'annas-archive-download)
                     (lambda (_id complete noninteractive-p)
                       (should noninteractive-p) (setq callback complete)))
                    ((symbol-function 'ebib-extras--save-database)
                     (lambda (db) (push db saved)))
                    ((symbol-function 'ebib-extras--af-postprocess-pdf) #'ignore)
                    ((symbol-function 'y-or-n-p) (lambda (&rest _) (ert-fail "Prompt")))
                    ((symbol-function 'completing-read) (lambda (&rest _) (ert-fail "Prompt"))))
            (ebib-extras--annas-archive-download "10.1234/paper" key a operation)
            (should (= (ebib-extras-operation-pending operation) 1))
            (setq ebib--cur-db b)
            (funcall callback 'complete src nil)
            (funcall callback 'complete src nil)
            (should (eq ebib--cur-db b))
            (should (file-exists-p dest))
            (should-not (file-exists-p src))
            (should (equal (expand-file-name
                            (ebib-unbrace (ebib-db-get-field-value "file" key a))) dest))
            (should-not (ebib-db-get-field-value "file" key b 'noerror))
            (should (equal (ebib-db-get-field-value "abstract" key a) "Existing abstract"))
            (should (equal saved (list a)))
            (should (eq (ebib-extras-operation-status operation) 'complete))
            (should (zerop (ebib-extras-operation-pending operation)))))
      (delete-directory dir t))))

(ert-deftest ebib-extras-test-delayed-attachment-blocks-replaced-entry ()
  "A late result cannot attach to a replacement using the original key."
  (let* ((db (car (ebib-extras-test--operation-databases)))
         (ebib--databases (list db))
         (operation (ebib-extras-make-operation "Author2020Paper" db t))
         (callback (ebib-extras--attachment-callback operation)))
    (ebib-db-set-entry "Author2020Paper" '(("title" . "Replacement")) db 'overwrite)
    (cl-letf (((symbol-function 'ebib-extras-attach-file)
               (lambda (&rest _) (ert-fail "Wrong entry attached"))))
      (funcall callback 'complete "/tmp/nonexistent-owned.pdf" nil))
    (should (eq (ebib-extras-operation-status operation) 'blocked))
    (should (string-match-p "replaced" (car (ebib-extras-operation-errors operation))))))

(ert-deftest ebib-extras-test-headless-collision-and-language-never-prompt ()
  "Unknown language and existing destinations fail before moving a file."
  (let* ((db (car (ebib-extras-test--operation-databases)))
         (key "Author2020Paper")
         (ebib--databases (list db))
         (operation (ebib-extras-make-operation key db t))
         (dir (make-temp-file "ebib-collision-" t))
         (paths-dir-pdf-library dir)
         (src (expand-file-name "source.pdf" dir))
         (dest (expand-file-name (concat key ".pdf") dir))
         (tlon-languages-properties '((:name "english" :standard "english"))))
    (unwind-protect
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) (ert-fail "Prompt")))
                  ((symbol-function 'completing-read) (lambda (&rest _) (ert-fail "Prompt"))))
          (with-temp-file src (insert "source"))
          (with-temp-file dest (insert "existing"))
          (should-error (ebib-extras-attach-file src key t db operation) :type 'user-error)
          (should (file-exists-p src))
          (with-temp-buffer (insert-file-contents dest) (should (equal (buffer-string) "existing")))
          (ebib-db-set-field-value "langid" nil key db t)
          (should-error (ebib-extras-get-or-set-language key db operation) :type 'user-error))
      (delete-directory dir t))))

(ert-deftest ebib-extras-test-url-callback-has-independent-operation ()
  "URL rendering carries DB identity and reports failure without another prompt."
  (pcase-let* ((`(,a ,b) (ebib-extras-test--operation-databases))
               (key "Author2020Paper")
               (operation (ebib-extras-make-operation key a t))
               (ebib--cur-db a)
               (ebib--databases (list a b))
               (paths-dir-downloads temporary-file-directory)
               (stages nil)
               (complete nil) (failed nil))
    (ebib-db-set-field-value "url" "https://example.com/paper" key a t)
    (cl-letf (((symbol-function 'eww-extras-url-to-file)
               (lambda (_type _url callback _key failure stage)
                 (push stage stages)
                 (setq complete callback failed failure))))
      (ebib-extras-url-to-file-attach "pdf" key a operation))
    (setq ebib--cur-db b)
    (funcall failed "Renderer exited with status 1")
    (funcall complete "/tmp/late.pdf" key)
    (should (eq (ebib-extras-operation-status operation) 'blocked))
    (should (zerop (ebib-extras-operation-pending operation)))
    (should-not (ebib-db-get-field-value "file" key b 'noerror))
    (mapc #'delete-file stages)))

(ert-deftest ebib-extras-test-failed-url-render-discards-stage-and-reports ()
  "A failed render removes its empty staging file and tells an interactive user."
  (dolist (noninteractive-p '(nil t))
    (let* ((db (car (ebib-extras-test--operation-databases)))
           (key "Author2020Paper")
           (operation (ebib-extras-make-operation key db noninteractive-p))
           (ebib--cur-db db)
           (ebib--databases (list db))
           (paths-dir-downloads temporary-file-directory)
           (stage nil) (failed nil) (messages nil))
      (ebib-db-set-field-value "url" "https://example.com/paper" key db t)
      (cl-letf (((symbol-function 'eww-extras-url-to-file)
                 (lambda (_type _url _callback _key failure path)
                   (setq stage path failed failure)))
                ((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (push (apply #'format format-string args) messages))))
        (ebib-extras-url-to-file-attach "html" key db operation)
        (should (file-regular-p stage))
        (funcall failed "verification: unresolved consent blocker"))
      (should-not (file-exists-p stage))
      (should (equal (ebib-extras-operation-errors operation)
                     '("verification: unresolved consent blocker")))
      (if noninteractive-p
          (should-not messages)
        (should (equal messages
                       '("Author2020Paper: verification: unresolved consent blocker")))))))

(ert-deftest ebib-extras-test-operation-rejects-closed-and-dirty-database ()
  "Callbacks cannot write closed databases or save unrelated user edits."
  (let* ((db (car (ebib-extras-test--operation-databases)))
         (key "Author2020Paper")
         (ebib--databases (list db))
         (operation (ebib-extras-make-operation key db t)))
    (ebib-db-set-modified t db)
    (should-error (ebib-extras--operation-check operation) :type 'user-error)
    (should (ebib-db-modified-p db))
    (ebib-db-set-modified nil db)
    (setq ebib--databases nil)
    (should-error (ebib-extras--operation-check operation) :type 'user-error)))

(ert-deftest ebib-extras-test-replaced-target-never-reaches-pdf-metadata ()
  "Postprocessing validates identity before looking up or changing a PDF."
  (let* ((db (car (ebib-extras-test--operation-databases)))
         (key "Author2020Paper")
         (ebib--databases (list db))
         (operation (ebib-extras-make-operation key db t)))
    (ebib-db-set-entry key '(("title" . "Replacement")) db 'overwrite)
    (cl-letf (((symbol-function 'ebib-extras-set-pdf-metadata)
               (lambda (&rest _) (ert-fail "Metadata reached replacement"))))
      (should-error (ebib-extras--af-postprocess-pdf key db operation) :type 'user-error))))

(ert-deftest ebib-extras-test-url-stages-distinguish-same-key-databases ()
  "Two render requests cannot overwrite each other's temporary output."
  (let* ((dbs (ebib-extras-test--operation-databases))
         (ebib--databases dbs)
         (paths-dir-downloads temporary-file-directory)
         stages callbacks)
    (unwind-protect
        (cl-letf (((symbol-function 'eww-extras-url-to-file)
                   (lambda (_type _url _callback _key failure stage)
                     (push stage stages) (push failure callbacks))))
          (dolist (db dbs)
            (ebib-db-set-field-value "url" "https://example.com/paper" "Author2020Paper" db t)
            (ebib-extras-url-to-file-attach
             "pdf" "Author2020Paper" db (ebib-extras-make-operation "Author2020Paper" db t)))
          (should (= (length (delete-dups (copy-sequence stages))) 2))
          (dolist (callback callbacks) (funcall callback "Controlled failure")))
      (mapc #'delete-file stages))))

(ert-deftest ebib-extras-test-ocr-completion-tracks-terminal-status-once ()
  "OCR remains pending until exit, including nonfatal already-OCR exit 6."
  (dolist (code '(0 6 2))
    (let* ((db (car (ebib-extras-test--operation-databases)))
           (ebib--databases (list db))
           (operation (ebib-extras-make-operation "Author2020Paper" db t))
           (status 'run) sentinel)
      (cl-letf (((symbol-function 'process-sentinel) (lambda (_) nil))
                ((symbol-function 'set-process-sentinel) (lambda (_ callback) (setq sentinel callback)))
                ((symbol-function 'process-status) (lambda (_) status))
                ((symbol-function 'process-exit-status) (lambda (_) code)))
        (ebib-extras--track-ocr-process 'owned-process operation)
        (funcall sentinel 'owned-process "continued")
        (should (= (ebib-extras-operation-pending operation) 1))
        (setq status 'exit)
        (funcall sentinel 'owned-process "finished")
        (funcall sentinel 'owned-process "duplicate")
        (should (zerop (ebib-extras-operation-pending operation)))
        (should (eq (ebib-extras-operation-status operation)
                    (if (memq code '(0 6)) 'complete 'blocked)))))))

(defmacro ebib-extras-test-with-ocr-attachment (&rest body)
  "Run BODY with an owned PDF, saved database and attachment operation."
  (declare (indent 0))
  `(let* ((directory (make-temp-file "ebib-ocr-order-" t))
          (source (expand-file-name "source.pdf" directory))
          (bibfile (expand-file-name "fixture.bib" directory))
          (databases (ebib-extras-test--operation-databases))
          (db (car databases)) (other (cadr databases))
          (key "Author2020Paper")
          (ebib--databases databases) (ebib--cur-db db)
          (ebib--buffer-alist nil) (ebib--needs-update nil)
          (paths-dir-pdf-library directory) (paths-dir-html-library directory)
          (ebib-extras--operations (make-hash-table :test #'equal))
          (tlon-languages-properties '((:name "english" :standard "english"
                                        :iso-639-2 "eng")))
          (ocr-buffer (generate-new-buffer " *ebib-ocr-order*"))
          ocr-process operation)
     (unwind-protect
         (progn
           (copy-file (expand-file-name "fixtures/files-extras-ocr-mixed.pdf"
                                       ebib-extras-test--directory) source)
           (write-region "" nil bibfile nil 'silent)
           (ebib-db-set-filename bibfile db)
           (ebib-db-set-backup nil db)
           (ebib-db-set-field-value "abstract" nil key db t)
           (ebib-db-set-field-value "author" "{Author, Example}" key db t)
           (ebib-db-set-modtime (ebib--get-file-modtime bibfile) db)
           (ebib-db-set-modified t db)
           (ebib-extras--save-database db)
           (setq operation (ebib-extras-make-operation key db t))
           ,@body)
       (when (processp ocr-process)
         (set-process-sentinel ocr-process #'ignore)
         (when (process-live-p ocr-process) (delete-process ocr-process)))
       (kill-buffer ocr-buffer)
       (when-let ((buffer (find-buffer-visiting bibfile)))
         (with-current-buffer buffer (set-buffer-modified-p nil))
         (kill-buffer buffer))
       (delete-directory directory t))))

(ert-deftest ebib-extras-test-image-only-abstract-waits-for-owned-ocr ()
  "Extract real OCR text only after completion, despite intervening processing."
  (dolist (command '("qpdf" "pdftotext" "ocrmypdf" "pdftk"))
    (skip-unless (executable-find command)))
  (ebib-extras-test-with-ocr-attachment
    (let ((image-only (expand-file-name "image-only.pdf" directory))
          (start (symbol-function 'start-process-shell-command))
          target text pending-at-request)
      (should (zerop (process-file "qpdf" nil nil nil source "--pages" "." "2"
                                   "--" image-only)))
      (setq source image-only)
      (with-temp-buffer
        (should (zerop (process-file "pdftotext" nil t nil source "-")))
        (should (equal (buffer-string) "\f")))
      (cl-letf (((symbol-function 'start-process-shell-command)
                 (lambda (name _buffer command)
                   (let ((process-connection-type nil))
                     (setq ocr-process
                           (funcall start name ocr-buffer
                                    (concat "read task_ready; " command))))))
                ((symbol-function 'tlon-get-abstract-with-or-without-ai)
                 (lambda (_interactive _preserve captured)
                   (should-not target)
                   (setq target captured
                         pending-at-request (ebib-extras-operation-pending operation)
                         text (with-temp-buffer
                                (should (zerop (process-file
                                                 "pdftotext" nil t nil
                                                 (plist-get captured :file) "-")))
                                (buffer-string))))))
        (ebib-extras-attach-file source key t db operation)
        (should-not target)
        (should (= (ebib-extras-operation-pending operation) 1))
        (ebib-extras-process-entry key db operation)
        (should-not target)
        (setq ebib--cur-db other)
        (process-send-string ocr-process "ready\n")
        (ebib-extras-test--wait-for-ocr ocr-process)
        (should (zerop (process-exit-status ocr-process)))
        (should (string-match-p "SCANNED ONLY PAGE" text))
        (should (eq (plist-get target :db) db))
        (should (equal (plist-get target :key) key))
        (should (= pending-at-request 2))
        (should (= (ebib-extras-operation-pending operation) 1))
        (ebib-db-set-field-value "abstract" "{Fixture abstract}" key db t)
        (ebib-db-set-modified t db)
        (funcall (plist-get target :callback) 'complete)
        (funcall (plist-get target :callback) 'complete)
        (should (zerop (ebib-extras-operation-pending operation)))
        (should (eq (ebib-extras-operation-status operation) 'complete))
        (should (equal (ebib-db-get-field-value "abstract" key other)
                       "Existing abstract"))))))

(defun ebib-extras-test--wait-for-ocr (process)
  "Drain owned PROCESS until exit, bounded to 20 seconds."
  (let ((deadline (+ (float-time) 20)))
    (while (and (process-live-p process) (< (float-time) deadline))
      (accept-process-output process 0.1)))
  (accept-process-output process 0.01)
  (should-not (process-live-p process)))

(ert-deftest ebib-extras-test-ocr-failure-never-starts-dependent-abstract ()
  "OCR startup, exit and retained-target failures cannot leak abstract work."
  (dolist (failure '(metadata no-process startup exit replaced closed dirty sentinel))
    (ebib-extras-test-with-ocr-attachment
      (let (requested)
        (cl-letf (((symbol-function 'ebib-extras-set-pdf-metadata)
                   (lambda (&rest _) (when (eq failure 'metadata) (error "Metadata failed"))))
                  ((symbol-function 'files-extras-ocr-pdf)
                   (lambda (&rest _)
                     (pcase failure
                       ('no-process nil)
                       ('startup (error "OCR startup failed"))
                       (_ (setq ocr-process
                                (make-process :name "owned-ocr-failure" :buffer ocr-buffer
                                  :command (list "sh" "-c"
                                    (format "read task_ready; exit %d"
                                            (if (eq failure 'exit) 2 0)))
                                  :connection-type 'pipe :noquery t))
                          (when (eq failure 'sentinel)
                            (set-process-sentinel ocr-process
                              (lambda (&rest _) (error "Original sentinel failed"))))
                          ocr-process))))
                  ((symbol-function 'tlon-get-abstract-with-or-without-ai)
                   (lambda (&rest _) (setq requested t))))
          (if (memq failure '(metadata no-process startup))
              (should-error (ebib-extras-attach-file source key t db operation))
            (ebib-extras-attach-file source key t db operation)
            (should-not requested)
            (pcase failure
              ('replaced (ebib-db-set-entry key '(("title" . "Replacement")) db 'overwrite))
              ('closed (setq ebib--databases (list other)))
              ('dirty (ebib-db-set-modified t db)))
            (process-send-string ocr-process "ready\n")
            (ebib-extras-test--wait-for-ocr ocr-process))
          (should-not requested)
          (should (zerop (ebib-extras-operation-pending operation)))
          (should (eq (ebib-extras-operation-status operation) 'blocked))
          (when (memq failure '(metadata no-process startup exit sentinel))
            (ebib-extras-process-entry key db operation)
            (should-not requested)))))))

(ert-deftest ebib-extras-test-existing-or-late-abstract-survives-ocr ()
  "Existing abstracts and fields filled during OCR suppress generation."
  (dolist (late '(nil t))
    (ebib-extras-test-with-ocr-attachment
      (unless late
        (ebib-db-set-field-value "abstract" "{Keep this abstract}" key db t)
        (ebib-db-set-modified t db)
        (ebib-extras--save-database db))
      (cl-letf (((symbol-function 'ebib-extras-set-pdf-metadata) #'ignore)
                ((symbol-function 'files-extras-ocr-pdf)
                 (lambda (&rest _)
                   (setq ocr-process (make-process :name "owned-ocr-preserve"
                     :buffer ocr-buffer :command '("cat") :connection-type 'pipe :noquery t))))
                ((symbol-function 'tlon-get-abstract-with-or-without-ai)
                 (lambda (&rest _) (ert-fail "An existing abstract was ignored"))))
        (ebib-extras-attach-file source key t db operation)
        (when late
          (ebib-db-set-field-value "abstract" "{Keep this abstract}" key db t)
          (ebib-db-set-modified t db)
          (ebib-extras--save-database db))
        (process-send-eof ocr-process)
        (ebib-extras-test--wait-for-ocr ocr-process)
        (should (equal (ebib-unbrace (ebib-db-get-field-value "abstract" key db))
                       "Keep this abstract"))
        (should (eq (ebib-extras-operation-status operation) 'complete))
        (should (zerop (ebib-extras-operation-pending operation)))))))

(ert-deftest ebib-extras-test-attachments-without-ocr-process-abstract-immediately ()
  "PDF opt-out and non-PDF attachments keep immediate abstract processing."
  (dolist (type '(pdf html))
    (ebib-extras-test-with-ocr-attachment
      (when (eq type 'html)
        (setq source (expand-file-name "source.html" directory))
        (with-temp-file source (insert "<html><body>Source text</body></html>")))
      (let (requested)
        (cl-letf (((symbol-function 'files-extras-ocr-pdf)
                   (lambda (&rest _) (ert-fail "Unexpected OCR")))
                  ((symbol-function 'tlon-get-abstract-with-or-without-ai)
                   (lambda (_interactive _preserve target)
                     (setq requested t)
                     (funcall (plist-get target :callback) 'complete))))
          (ebib-extras-attach-file source key (eq type 'html) db operation)
          (should requested)
          (should (eq (ebib-extras-operation-status operation) 'complete))
          (should (zerop (ebib-extras-operation-pending operation))))))))

(ert-deftest ebib-extras-test-pdf-ocr-preserves-pending-html-abstract ()
  "Completing PDF OCR cannot replace an earlier HTML abstract request."
  (ebib-extras-test-with-ocr-attachment
    (let ((html (expand-file-name "source.html" directory))
          (requests 0) target)
      (with-temp-file html (insert "<html><body>Source text</body></html>"))
      (cl-letf (((symbol-function 'ebib-extras-set-pdf-metadata) #'ignore)
                ((symbol-function 'files-extras-ocr-pdf)
                 (lambda (&rest _)
                   (setq ocr-process (make-process :name "owned-ocr-html-first"
                     :buffer ocr-buffer :command '("cat") :connection-type 'pipe :noquery t))))
                ((symbol-function 'tlon-get-abstract-with-or-without-ai)
                 (lambda (_interactive _preserve captured)
                   (cl-incf requests)
                   (setq target captured))))
        (ebib-extras-attach-file html key t db operation)
        (should (= requests 1))
        (should (= (ebib-extras-operation-pending operation) 1))
        (ebib-extras-attach-file source key t db operation)
        (should (eq (ebib-extras-operation-abstract-started operation) t))
        (should (= (ebib-extras-operation-pending operation) 2))
        (process-send-eof ocr-process)
        (ebib-extras-test--wait-for-ocr ocr-process)
        (should (= requests 1))
        (should (= (ebib-extras-operation-pending operation) 1))
        (ebib-db-set-field-value "abstract" "{HTML abstract}" key db t)
        (ebib-db-set-modified t db)
        (funcall (plist-get target :callback) 'complete)
        (should (eq (ebib-extras-operation-status operation) 'complete))
        (should (zerop (ebib-extras-operation-pending operation)))))))

(ert-deftest ebib-extras-test-ocr-continuation-finishes-once ()
  "Terminal OCR and continuation errors finish once without replaying sentinels."
  (dolist (scenario '((exit 0 nil) (exit 6 nil) (exit 2 nil) (signal 6 nil)
                      (exit 0 error) (exit 0 quit)))
    (pcase-let* ((`(,status ,code ,failure) scenario)
                 (db (car (ebib-extras-test--operation-databases)))
                 (ebib--databases (list db))
                 (operation (ebib-extras-make-operation "Author2020Paper" db t))
                 (calls 0) (original-calls 0) (sentinel nil))
      (cl-letf (((symbol-function 'process-sentinel)
                 (lambda (_) (lambda (&rest _) (cl-incf original-calls))))
                ((symbol-function 'set-process-sentinel)
                 (lambda (_ callback) (setq sentinel callback)))
                ((symbol-function 'process-status) (lambda (_) status))
                ((symbol-function 'process-exit-status) (lambda (_) code)))
        (condition-case nil
            (ebib-extras--track-ocr-process
             'finished-process operation
             (lambda ()
               (cl-incf calls)
               (when failure (signal failure '("Continuation failed")))))
          (quit nil))
        (funcall sentinel 'finished-process "duplicate")
        (should (zerop original-calls))
        (should (= calls (if (and (eq status 'exit) (memq code '(0 6))) 1 0)))
      (should (zerop (ebib-extras-operation-pending operation)))
      (should (eq (ebib-extras-operation-status operation)
                  (if (and (eq status 'exit) (memq code '(0 6)) (not failure))
                      'complete 'blocked)))))))

(ert-deftest ebib-extras-test-abstract-cancellation-finishes-owned-task ()
  "Cancellation during fetch or callback save leaves no pending abstract task."
  (dolist (phase '(fetch save))
    (let* ((db (car (ebib-extras-test--operation-databases)))
           (ebib--databases (list db))
           (key "Author2020Paper")
           (operation (ebib-extras-make-operation key db t)))
      (ebib-db-set-field-value "abstract" nil key db t)
      (cl-letf (((symbol-function 'tlon-get-abstract-with-or-without-ai)
                 (lambda (_key _preserve target)
                   (if (eq phase 'fetch) (signal 'quit nil)
                     (funcall (plist-get target :callback) 'complete))))
                ((symbol-function 'ebib-extras--save-database)
                 (lambda (_) (signal 'quit nil))))
        (condition-case nil
            (ebib-extras-set-abstract key db operation "/tmp/verified.pdf")
          (quit nil)))
      (should (zerop (ebib-extras-operation-pending operation)))
      (should (eq (ebib-extras-operation-status operation) 'blocked)))))

(ert-deftest ebib-extras-test-postprocessing-displays-only-manual-operations ()
  "Headless attachment retains metadata and OCR without entering PDF view."
  (dolist (headless '(nil t))
    (let* ((db (car (ebib-extras-test--operation-databases)))
           (ebib--databases (list db))
           (key "Author2020Paper")
           (file "/tmp/Author2020Paper.pdf")
           (pdf-view-mode-hook nil)
           (operation (ebib-extras-make-operation key db headless))
           metadata ocr opened)
      (ebib-set-field-value "file" file key db 'overwrite)
      (cl-letf (((symbol-function 'ebib-extras-set-pdf-metadata)
                 (lambda (actual-key actual-db)
                   (setq metadata (list actual-key actual-db))))
                ((symbol-function 'files-extras-ocr-pdf)
                 (lambda (_force actual-file _parameters language)
                   (setq ocr (list actual-file language)) nil))
                ((symbol-function 'find-file)
                 (lambda (actual-file) (setq opened actual-file))))
        (ebib-extras--af-postprocess-pdf key db operation))
      (should (equal metadata (list key db)))
      (should (equal ocr (list file "english")))
      (should (equal opened (unless headless file))))))

(ert-deftest ebib-extras-test-pdf-metadata-private-process-and-cleanup ()
  "Metadata runs the shared program privately and reports its failure."
  (dolist (exit-status '(0 7))
    (let* ((db (car (ebib-extras-test--operation-databases)))
           (key "Author2020Paper")
           (file "/tmp/quoted ' paper.pdf")
           (ebib-extras-pdf-metadata-program "/opt/pdf-metadata-sync")
           call diagnostics)
      (ebib-set-field-value "file" file key db 'overwrite)
      (ebib-set-field-value "author" "Author, Alice" key db 'overwrite)
      (cl-letf (((symbol-function 'shell-command)
                 (lambda (&rest _) (ert-fail "Interactive shell path reached")))
                ((symbol-function 'process-file)
                 (lambda (program input destination display &rest arguments)
                   (should-not input)
                   (should-not display)
                   (setq diagnostics (car destination)
                         call (cons program arguments))
                   (with-current-buffer diagnostics (insert "Controlled failure"))
                   exit-status)))
        (if (zerop exit-status)
            (ebib-extras-set-pdf-metadata key db)
          (should (string-match-p "Controlled failure"
                                  (cadr (should-error (ebib-extras-set-pdf-metadata key db)))))))
      (should (equal (seq-take call 3) (list "/opt/pdf-metadata-sync" "write" file)))
      (should (equal (cadr (member "--author" call)) "Author, Alice"))
      (should-not (buffer-live-p diagnostics)))))

;;;; Staged PDF queue

;; `json-serialize' returns UTF-8 bytes.  Inserted into a multibyte buffer
;; they became raw bytes no coding system could write, and Emacs asked for
;; one in the minibuffer from the queue's idle timer (2026-12-06).
(ert-deftest ebib-extras-test-pdf-queue-write-json-writes-utf-8-bytes ()
  "Text outside ASCII is written as UTF-8 whatever coding is in effect."
  (let* ((dir (make-temp-file "ebib-extras-json" t))
         (file (expand-file-name "attach-result.json" dir))
         (object '((status . "failed") (error . "Invalid ‘x’ in café"))))
    (unwind-protect
        (cl-letf (((symbol-function 'select-safe-coding-system-interactively)
                   (lambda (&rest _) (error "Asked for a coding system"))))
          (with-temp-buffer
            (setq buffer-file-coding-system 'iso-latin-1)
            (ebib-extras--pdf-queue-write-json file object))
          (should (equal (ebib-extras--pdf-queue-read-json file) object))
          (should (equal (with-temp-buffer
                           (set-buffer-multibyte nil)
                           (insert-file-contents-literally file)
                           (buffer-string))
                         (encode-coding-string
                          "{\"status\":\"failed\",\"error\":\"Invalid ‘x’ in café\"}\n"
                          'utf-8-unix)))
          (should-error (ebib-extras--pdf-queue-write-json file object t)
                        :type 'file-already-exists))
      (delete-directory dir t))))

(defconst ebib-extras-test--pdf-queue-key "Author1960Book")

(defconst ebib-extras-test--pdf-queue-open (symbol-function 'ebib-extras--pdf-queue-open)
  "The real entry opener, which the queue fixture stubs.")

(defun ebib-extras-test--pdf-queue-json (file)
  "Return the JSON object in FILE."
  (ebib-extras--pdf-queue-read-json file))

(defun ebib-extras-test--pdf-queue-record (queue)
  "Return the fixture book's ledger record in QUEUE."
  (alist-get (intern ebib-extras-test--pdf-queue-key)
             (alist-get 'books (ebib-extras-test--pdf-queue-json
                                (expand-file-name "state.json" queue)))))

(defun ebib-extras-test--with-pdf-queue (function)
  "Call FUNCTION with a staged attempt, its ledger and a real Ebib database.
FUNCTION receives a plist with :queue, :attempt, :db, :bib, :library,
:staged and :attached (a list the attachment stub fills).  Attachment and
processing are stubbed: they move the staged copy into the library and
save the file field, as the real operation does, without OCR or network."
  (let* ((root (make-temp-file "ebib-pdf-queue-" t))
         (queue (expand-file-name "queue/" root))
         (attempt (expand-file-name "attempt-1/" queue))
         (library (expand-file-name "library/" root))
         (bib (expand-file-name "fixture.bib" root))
         (staged (expand-file-name "staged.pdf" attempt))
         (key ebib-extras-test--pdf-queue-key)
         (db (ebib-db-new-database))
         (ebib--databases (list db))
         (ebib-extras-pdf-queue-directory queue)
         (ebib-extras-pdf-queue-lock-program
          (expand-file-name "../../../bin/pdf-queue-lock" ebib-extras-test--directory))
         (ebib-extras-pdf-queue-operation-timeout 60)
         (ebib-extras--pdf-queue-current nil)
         (ebib-extras--pdf-queue-tried nil)
         (tlon-languages-properties '((:name "english" :standard "english")
                                      (:name "german" :standard "german")))
         (attached (list 'attached))
         (warnings nil))
    (unwind-protect
        (progn
          (make-directory attempt t)
          (make-directory library t)
          (with-temp-file staged (set-buffer-multibyte nil) (insert "%PDF-1.7 staged fixture"))
          (ebib-db-set-filename bib db)
          (ebib-db-set-backup nil db)
          (ebib-db-set-entry key (copy-tree '(("=type=" . "book")
                                             ("title" . "{Synthetic   Book}")
                                             ("date" . "{1960}")))
                             db)
          (ebib-extras--save-database-headless db)
          (let ((sha (ebib-extras--pdf-queue-sha256 staged)))
            (ebib-extras--pdf-queue-write-json
             (expand-file-name "input.json" attempt) `((bibliography . ,bib)))
            (ebib-extras--pdf-queue-write-json
             (expand-file-name "result.json" attempt)
             `((status . "staged") (file . ,staged) (sha256 . ,sha)))
            (ebib-extras--pdf-queue-write-json
             (expand-file-name "selection.json" attempt)
             `((identity . ((key . ,key) (type . "book") (title . "Synthetic Book")
                            (edition . "") (date . "1960") (isbn . "") (language . "")))
               (language . "english")))
            (ebib-extras--pdf-queue-write-json
             (expand-file-name "state.json" queue)
             `((version . 1)
               (books . ((,(intern key) . ((last_attempt . 1) (status . "staged")
                                           (attempt . ,attempt))))))))
          (cl-letf (((symbol-function 'ebib-extras--pdf-queue-open)
                     (lambda (_bibfile _key) db))
                    ((symbol-function 'gptel-extras--process-bib-entry-headless) #'ignore)
                    ((symbol-function 'run-with-timer) #'ignore)
                    ((symbol-function 'display-warning)
                     (lambda (_type message &rest _) (push message warnings)))
                    ((symbol-function 'ebib-extras-attach-file)
                     (lambda (file key _postprocess db operation)
                       (ebib-extras--operation-start operation)
                       (let ((dest (expand-file-name (concat key ".pdf") library)))
                         (rename-file file dest)
                         (ebib-extras--update-file-field-contents key dest db)
                         (nconc attached (list dest))
                         (ebib-extras--operation-finish operation 'complete)
                         dest))))
            (funcall function (list :queue queue :attempt attempt :db db :bib bib
                                    :library library :staged staged :attached attached
                                    :warnings (lambda () warnings)))))
      (delete-directory root t))))

(ert-deftest ebib-extras-test-pdf-queue-attaches-a-staged-pdf ()
  "A staged attempt is claimed, attached, read back and recorded."
  (ebib-extras-test--with-pdf-queue
   (lambda (fixture)
     (ebib-extras-pdf-queue-drain)
     (let* ((attempt (plist-get fixture :attempt))
            (record (ebib-extras-test--pdf-queue-record (plist-get fixture :queue)))
            (dest (cadr (plist-get fixture :attached)))
            (result (ebib-extras-test--pdf-queue-json
                     (expand-file-name "attach-result.json" attempt))))
       (should (equal (alist-get 'status record) "attached"))
       (should (equal (alist-get 'file record) dest))
       (should (alist-get 'operation_id record))
       (should (equal (alist-get 'status result) "attached"))
       (should (equal (alist-get 'bytes_changed_by_processing result) "no"))
       (should (file-exists-p (expand-file-name "claim.json" attempt)))
       (should (equal (alist-get 'dest (ebib-extras-test--pdf-queue-json
                                        (expand-file-name "operation.json" attempt)))
                      dest))
       (should (equal (ebib-extras--pdf-queue-disk-files (plist-get fixture :bib)
                                                         ebib-extras-test--pdf-queue-key)
                      (list dest)))
       ;; The empty language was set from the review before the operation.
       (should (equal (ebib-unbrace (ebib-db-get-field-value
                                     "langid" ebib-extras-test--pdf-queue-key
                                     (plist-get fixture :db)))
                      "english"))
       (should-not ebib-extras--pdf-queue-current)))))

(ert-deftest ebib-extras-test-pdf-queue-idle-drain-reports-failure ()
  "A drain that fails from the idle timer is reported as a scheduled job."
  (let ((ebib-extras--pdf-queue-current nil)
        reported)
    (cl-letf (((symbol-function 'ebib-extras--pdf-queue-records)
               (lambda (_states) '(record)))
              ((symbol-function 'ebib-extras-pdf-queue-drain)
               (lambda () (error "queue boom")))
              ((symbol-function 'display-warning) #'ignore)
              ((symbol-function 'simple-extras-scheduled-job-failed)
               (lambda (job err &optional _immediate)
                 (push (cons job (error-message-string err)) reported))))
      (ebib-extras--pdf-queue-idle-drain))
    (should (equal reported '((ebib-extras-pdf-queue-drain . "queue boom"))))))

(ert-deftest ebib-extras-test-pdf-queue-attach-error-is-reported ()
  "A book that could not be attached is reported; an attached one is not."
  (let ((ebib-extras--pdf-queue-current nil)
        (inhibit-message t)
        reported)
    (cl-letf (((symbol-function 'ebib-extras--pdf-queue-write-json) #'ignore)
              ((symbol-function 'ebib-extras--pdf-queue-ledger) #'ignore)
              ((symbol-function 'simple-extras-scheduled-job-failed)
               (lambda (job err &optional immediate)
                 (push (list job (error-message-string err) immediate) reported))))
      (ebib-extras--pdf-queue-finish "Key2020" "/tmp/attempt" "attach-error" "OCR failed")
      (ebib-extras--pdf-queue-finish "Other2021" "/tmp/attempt" "attached" "ok"))
    (should (equal (mapcar #'car reported) '(ebib-extras-pdf-queue-drain)))
    (should (string-match-p "Key2020.*OCR failed" (cadar reported)))
    (should (eq (nth 2 (car reported)) t))))

;; An operation that finished with ERRORS, as a failed step leaves it.
(defun ebib-extras-test--pdf-queue-drain-with-errors (errors)
  "Drain once with the attachment operation reporting ERRORS and `blocked'."
  (let ((real (symbol-function 'ebib-extras-operation-status-for-id)))
    (cl-letf (((symbol-function 'ebib-extras-operation-status-for-id)
               (lambda (id)
                 (let ((status (copy-sequence (funcall real id))))
                   (setq status (plist-put status :status 'blocked))
                   (plist-put status :errors errors)))))
      (ebib-extras-pdf-queue-drain))))

(ert-deftest ebib-extras-test-pdf-queue-failed-abstract-lookup-still-attaches ()
  "A PDF that is installed and linked is attached even if no abstract was set."
  (ebib-extras-test--with-pdf-queue
   (lambda (fixture)
     (ebib-extras-test--pdf-queue-drain-with-errors
      '("Abstract metadata lookup failed (error)"))
     (let ((record (ebib-extras-test--pdf-queue-record (plist-get fixture :queue)))
           (result (ebib-extras-test--pdf-queue-json
                    (expand-file-name "attach-result.json" (plist-get fixture :attempt)))))
       (should (equal (alist-get 'status record) "attached"))
       (should (string-match-p "no abstract was set" (alist-get 'reason record)))
       (should (equal (alist-get 'abstract_error result)
                      "Abstract metadata lookup failed (error)"))))))

(ert-deftest ebib-extras-test-pdf-queue-other-operation-error-needs-review ()
  "Any error besides an abstract failure still makes the attempt attach-error."
  (ebib-extras-test--with-pdf-queue
   (lambda (fixture)
     (ebib-extras-test--pdf-queue-drain-with-errors
      '("Abstract metadata lookup failed (error)" "No OCR language code configured"))
     (should (equal (alist-get 'status (ebib-extras-test--pdf-queue-record
                                        (plist-get fixture :queue)))
                    "attach-error")))))

(ert-deftest ebib-extras-test-pdf-queue-changed-identity-is-not-attached ()
  "An entry edited since review becomes attach-error without an operation."
  (ebib-extras-test--with-pdf-queue
   (lambda (fixture)
     (ebib-set-field-value "edition" "2" ebib-extras-test--pdf-queue-key
                           (plist-get fixture :db) 'overwrite)
     (ebib-extras-pdf-queue-drain)
     (let ((record (ebib-extras-test--pdf-queue-record (plist-get fixture :queue))))
       (should (equal (alist-get 'status record) "attach-error"))
       (should (string-match-p "edition" (alist-get 'reason record)))
       (should (equal (plist-get fixture :attached) '(attached)))
       (should (file-exists-p (plist-get fixture :staged)))
       (should-not (file-exists-p (expand-file-name "operation.json" (plist-get fixture :attempt))))
       ;; A book's failure is in the ledger, not a `*Warnings*' popup.
       (should-not (funcall (plist-get fixture :warnings)))))))

(ert-deftest ebib-extras-test-pdf-queue-crossref-leftover-is-not-attached ()
  "A child entry repeating inherited fields fails before anything is installed."
  (ebib-extras-test--with-pdf-queue
   (lambda (fixture)
     (let ((db (plist-get fixture :db))
           (key ebib-extras-test--pdf-queue-key)
           (selection (expand-file-name "selection.json" (plist-get fixture :attempt))))
       (ebib-db-set-entry key (copy-tree '(("=type=" . "incollection")
                                          ("title" . "{Synthetic   Book}")
                                          ("crossref" . "{Editor1960Collection}")
                                          ("date" . "{1960}")))
                          db 'overwrite)
       (ebib-extras--pdf-queue-write-json
        selection
        (let ((saved (ebib-extras--pdf-queue-read-json selection)))
          (setf (alist-get 'type (alist-get 'identity saved)) "incollection")
          saved))
       (ebib-extras-pdf-queue-drain)
       (let ((record (ebib-extras-test--pdf-queue-record (plist-get fixture :queue))))
         (should (equal (alist-get 'status record) "attach-error"))
         (should (string-match-p "inherited fields: date" (alist-get 'reason record))))
       (should (equal (plist-get fixture :attached) '(attached)))
       (should (file-exists-p (plist-get fixture :staged)))
       (should-not (file-exists-p (expand-file-name "operation.json"
                                                    (plist-get fixture :attempt))))))))

(ert-deftest ebib-extras-test-pdf-queue-unsaved-bibliography-defers ()
  "Unsaved bibliography edits return the attempt to the queue untouched."
  (ebib-extras-test--with-pdf-queue
   (lambda (fixture)
     (progn
       (cl-letf (((symbol-function 'ebib-extras--pdf-queue-open)
                  ebib-extras-test--pdf-queue-open)
                 ((symbol-function 'gptel-extras--bib-import-preflight)
                  (lambda (bibfile)
                    (user-error "Bibliography buffer has unsaved changes: %s" bibfile)))
                 ((symbol-function 'gptel-extras--open-bib-entry-for-processing)
                  (lambda (&rest _) (ert-fail "Entry opened despite failed preflight"))))
         (ebib-extras-pdf-queue-drain)))
     (should (equal (alist-get 'status (ebib-extras-test--pdf-queue-record
                                        (plist-get fixture :queue)))
                    "staged"))
     (should-not (file-exists-p (expand-file-name "claim.json" (plist-get fixture :attempt))))
     (should (equal (plist-get fixture :attached) '(attached))))))

(ert-deftest ebib-extras-test-pdf-queue-respects-a-live-claim ()
  "An attempt claimed by another running Emacs is left alone."
  (ebib-extras-test--with-pdf-queue
   (lambda (fixture)
     (let* ((process (start-process "claim-owner" nil "sleep" "30"))
            (pid (process-id process))
            (claim (expand-file-name "claim.json" (plist-get fixture :attempt))))
       (unwind-protect
           (progn
             (ebib-extras--pdf-queue-write-json
              claim `((owner . "emacs-drain") (pid . ,pid)
                      (emacs_start . ,(ebib-extras--pdf-queue-process-start pid))))
             (ebib-extras-pdf-queue-drain)
             (should (file-exists-p claim))
             (should (equal (alist-get 'pid (ebib-extras-test--pdf-queue-json claim)) pid))
             (should (equal (alist-get 'status (ebib-extras-test--pdf-queue-record
                                                (plist-get fixture :queue)))
                            "staged"))
             (should (equal (plist-get fixture :attached) '(attached))))
         (delete-process process))))))

(defun ebib-extras-test--pdf-queue-interrupt (fixture claim operation)
  "Mark FIXTURE's attempt as claimed by CLAIM, with OPERATION alist or nil."
  (let ((attempt (plist-get fixture :attempt)))
    (ebib-extras--pdf-queue-write-json (expand-file-name "claim.json" attempt) claim)
    (when operation
      (ebib-extras--pdf-queue-write-json (expand-file-name "operation.json" attempt) operation))
    (should (ebib-extras--pdf-queue-ledger "merge" ebib-extras-test--pdf-queue-key
                                           '((status . "attaching")) "staged"))))

(ert-deftest ebib-extras-test-pdf-queue-interrupted-install-of-gone-owner-needs-review ()
  "An operation whose Emacs exited after installation is never retried."
  (ebib-extras-test--with-pdf-queue
   (lambda (fixture)
     (ebib-extras-test--pdf-queue-interrupt
      fixture '((owner . "emacs-drain") (pid . 999999999) (emacs_start . 1))
      '((operation_id . "bib-operation-from-exited-emacs") (dest . "/library/x.pdf")))
     (ebib-extras-pdf-queue-drain)
     (let ((record (ebib-extras-test--pdf-queue-record (plist-get fixture :queue))))
       (should (equal (alist-get 'status record) "attach-error"))
       (should (string-match-p "bib-operation-from-exited-emacs" (alist-get 'reason record))))
     (should (equal (plist-get fixture :attached) '(attached)))
     (should (file-exists-p (plist-get fixture :staged))))))

(ert-deftest ebib-extras-test-pdf-queue-claim-without-operation-is-released ()
  "A gone owner's claim that started no operation is released and retried."
  (ebib-extras-test--with-pdf-queue
   (lambda (fixture)
     (ebib-extras-test--pdf-queue-interrupt
      fixture '((owner . "emacs-drain") (pid . 999999999) (emacs_start . 1)) nil)
     (ebib-extras-pdf-queue-drain)
     (should (equal (alist-get 'status (ebib-extras-test--pdf-queue-record
                                        (plist-get fixture :queue)))
                    "attached"))
     (should (= (length (plist-get fixture :attached)) 2)))))

(ert-deftest ebib-extras-test-pdf-queue-interrupted-drain-resumes-known-operation ()
  "This Emacs's own interrupted operation is verified instead of rerun."
  (ebib-extras-test--with-pdf-queue
   (lambda (fixture)
     (let* ((db (plist-get fixture :db))
            (key ebib-extras-test--pdf-queue-key)
            (operation (ebib-extras-make-operation key db t))
            (dest (ebib-extras-attach-file (plist-get fixture :staged) key t db operation)))
       (ebib-extras-test--pdf-queue-interrupt
        fixture (ebib-extras--pdf-queue-owner)
        `((operation_id . ,(ebib-extras-operation-id operation)) (dest . ,dest)
          (staged_sha256 . "unused")))
       (ebib-extras-pdf-queue-drain)
       (should (equal (alist-get 'status (ebib-extras-test--pdf-queue-record
                                          (plist-get fixture :queue)))
                      "attached"))
       ;; Only the setup's installation ran; the drain did not attach again.
       (should (= (length (plist-get fixture :attached)) 2))))))

(ert-deftest ebib-extras-test-pdf-queue-pending-operation-times-out-for-review ()
  "An operation still pending at the deadline becomes attach-error."
  (ebib-extras-test--with-pdf-queue
   (lambda (fixture)
     (let ((ebib-extras-pdf-queue-operation-timeout -1)
           (attach (symbol-function 'ebib-extras-attach-file)))
       (cl-letf (((symbol-function 'ebib-extras-attach-file)
                  (lambda (file key postprocess db operation)
                    (prog1 (funcall attach file key postprocess db operation)
                      ;; An OCR callback that never returns.
                      (ebib-extras--operation-start operation)))))
         (ebib-extras-pdf-queue-drain)))
     (let ((record (ebib-extras-test--pdf-queue-record (plist-get fixture :queue))))
       (should (equal (alist-get 'status record) "attach-error"))
       (should (string-match-p "still pending" (alist-get 'reason record)))))))

(ert-deftest ebib-extras-test-pdf-queue-clear-makes-a-book-eligible-again ()
  "Clearing an attach-error record deletes it; other statuses are refused."
  (ebib-extras-test--with-pdf-queue
   (lambda (fixture)
     (should-error (ebib-extras-pdf-queue-clear ebib-extras-test--pdf-queue-key)
                   :type 'user-error)
     (should (ebib-extras--pdf-queue-ledger "merge" ebib-extras-test--pdf-queue-key
                                            '((status . "attach-error")) "staged"))
     (ebib-extras-pdf-queue-clear ebib-extras-test--pdf-queue-key)
     (should-not (ebib-extras-test--pdf-queue-record (plist-get fixture :queue))))))

(provide 'ebib-extras-test)
;;; ebib-extras-test.el ends here
