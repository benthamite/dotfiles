;;; simple-extras-test.el --- Tests for simple-extras -*- lexical-binding: t -*-

;; Tests for string manipulation, text editing operations, and utility
;; functions in simple-extras.el.

;;; Code:

(require 'ert)
(require 'simple-extras)

;;;; Slugify

(ert-deftest simple-extras-test-slugify-basic-ascii ()
  "Slugify converts ASCII text to lowercase hyphenated form."
  (should (equal (simple-extras-slugify "Hello World") "hello-world"))
  (should (equal (simple-extras-slugify "foo bar baz") "foo-bar-baz")))

(ert-deftest simple-extras-test-slugify-removes-accents ()
  "Slugify converts accented characters to ASCII equivalents."
  (should (equal (simple-extras-slugify "Cafe") "cafe"))
  (should (equal (simple-extras-slugify "naive") "naive"))
  (should (equal (simple-extras-slugify "Zurich") "zurich")))

(ert-deftest simple-extras-test-slugify-handles-unicode-punctuation ()
  "Slugify removes Unicode punctuation and symbols."
  (should (equal (simple-extras-slugify
                  (concat "\u3010" "Test" "\u3011" "4" "\uff1a" "End"))
                 "test-4-end"))
  (should (equal (simple-extras-slugify
                  (concat "Caf" "\u00e9" " & croissants: a " "\u201c" "guide" "\u201d"))
                 "cafe-croissants-a-guide")))

(ert-deftest simple-extras-test-slugify-empty-string ()
  "Slugify handles empty string."
  (should (equal (simple-extras-slugify "") "")))

(ert-deftest simple-extras-test-slugify-already-a-slug ()
  "Slugify is idempotent on valid slugs."
  (should (equal (simple-extras-slugify "already-a-slug") "already-a-slug")))

(ert-deftest simple-extras-test-slugify-multiple-spaces ()
  "Slugify collapses multiple spaces into single hyphens."
  (should (equal (simple-extras-slugify "too   many    spaces") "too-many-spaces")))

(ert-deftest simple-extras-test-slugify-leading-trailing-punctuation ()
  "Slugify strips leading and trailing hyphens from punctuation."
  (should (equal (simple-extras-slugify "...hello...") "hello"))
  (should (equal (simple-extras-slugify "(test)") "test")))

;;;; Asciify

(ert-deftest simple-extras-test-asciify-string-accented-vowels ()
  "Asciify converts accented vowels to plain ASCII."
  (should (equal (simple-extras-asciify-string "\u00e1\u00e9\u00ed\u00f3\u00fa") "aeiou"))
  (should (equal (simple-extras-asciify-string "\u00e0\u00e8\u00ec\u00f2\u00f9") "aeiou"))
  (should (equal (simple-extras-asciify-string "\u00e2\u00ea\u00ee\u00f4\u00fb") "aeiou"))
  (should (equal (simple-extras-asciify-string "\u00e4\u00eb\u00ef\u00f6\u00fc") "aeiou")))

(ert-deftest simple-extras-test-asciify-string-special-chars ()
  "Asciify converts special European characters."
  (should (equal (simple-extras-asciify-string "\u00df") "ss"))
  (should (equal (simple-extras-asciify-string "\u00e6") "ae"))
  (should (equal (simple-extras-asciify-string "\u00f1") "n"))
  (should (equal (simple-extras-asciify-string "\u00e7") "c"))
  (should (equal (simple-extras-asciify-string "\u00fe") "th")))

(ert-deftest simple-extras-test-asciify-string-dashes ()
  "Asciify converts various dash types."
  (should (equal (simple-extras-asciify-string "\u2013") "-"))   ; en dash
  (should (equal (simple-extras-asciify-string "\u2014") "--"))) ; em dash

(ert-deftest simple-extras-test-asciify-string-plain-ascii-unchanged ()
  "Asciify leaves plain ASCII unchanged."
  (should (equal (simple-extras-asciify-string "hello world") "hello world"))
  (should (equal (simple-extras-asciify-string "123") "123")))

(ert-deftest simple-extras-test-asciify-string-mixed ()
  "Asciify handles mixed ASCII and accented text."
  (should (equal (simple-extras-asciify-string "caf\u00e9") "cafe"))
  (should (equal (simple-extras-asciify-string "na\u00efve") "naive"))
  (should (equal (simple-extras-asciify-string "Z\u00fcrich") "Zurich")))

;;;; Slug hyphenate

(ert-deftest simple-extras-test-slug-hyphenate-spaces ()
  "Slug-hyphenate converts spaces to hyphens."
  (should (equal (simple-extras-slug-hyphenate "hello world") "hello-world")))

(ert-deftest simple-extras-test-slug-hyphenate-underscores ()
  "Slug-hyphenate converts underscores to hyphens."
  (should (equal (simple-extras-slug-hyphenate "hello_world") "hello-world")))

(ert-deftest simple-extras-test-slug-hyphenate-dots ()
  "Slug-hyphenate converts dots to hyphens."
  (should (equal (simple-extras-slug-hyphenate "hello.world") "hello-world")))

(ert-deftest simple-extras-test-slug-hyphenate-multiple-hyphens ()
  "Slug-hyphenate collapses multiple hyphens into one."
  (should (equal (simple-extras-slug-hyphenate "hello---world") "hello-world")))

(ert-deftest simple-extras-test-slug-hyphenate-leading-trailing ()
  "Slug-hyphenate removes leading and trailing hyphens."
  (should (equal (simple-extras-slug-hyphenate "-hello-") "hello"))
  (should (equal (simple-extras-slug-hyphenate "--hello--") "hello")))

(ert-deftest simple-extras-test-slug-hyphenate-multiple-spaces ()
  "Slug-hyphenate collapses multiple spaces into one hyphen."
  (should (equal (simple-extras-slug-hyphenate "hello   world") "hello-world")))

;;;; Strip unicode punctuation

(ert-deftest simple-extras-test-strip-unicode-punctuation-brackets ()
  "Strip-unicode-punctuation replaces CJK brackets with spaces."
  (should (equal (simple-extras--strip-unicode-punctuation
                  (concat "\u3010" "hello" "\u3011"))
                 " hello ")))

(ert-deftest simple-extras-test-strip-unicode-punctuation-curly-quotes ()
  "Strip-unicode-punctuation replaces curly quotes with spaces."
  (should (equal (simple-extras--strip-unicode-punctuation
                  (concat "\u201c" "hello" "\u201d"))
                 " hello ")))

(ert-deftest simple-extras-test-strip-unicode-punctuation-preserves-letters ()
  "Strip-unicode-punctuation leaves letters and digits unchanged."
  (should (equal (simple-extras--strip-unicode-punctuation "hello123") "hello123"))
  (should (equal (simple-extras--strip-unicode-punctuation
                  (concat "\u30ad\u30e3\u30ea\u30a2"))
                 (concat "\u30ad\u30e3\u30ea\u30a2"))))

(ert-deftest simple-extras-test-strip-unicode-punctuation-ascii-punct ()
  "Strip-unicode-punctuation replaces ASCII punctuation."
  (should (equal (simple-extras--strip-unicode-punctuation "a,b.c!d") "a b c d"))
  (should (equal (simple-extras--strip-unicode-punctuation "a:b;c") "a b c")))

;;;; URL functions

(ert-deftest simple-extras-test-remove-trailing-slash ()
  "Remove-trailing-slash strips trailing / from strings."
  (should (equal (simple-extras-remove-trailing-slash "https://example.com/")
                 "https://example.com"))
  (should (equal (simple-extras-remove-trailing-slash "https://example.com")
                 "https://example.com"))
  (should (equal (simple-extras-remove-trailing-slash "/") ""))
  (should (equal (simple-extras-remove-trailing-slash "") "")))

(ert-deftest simple-extras-test-simplify-url ()
  "Simplify-url strips protocol and www prefix."
  (should (equal (simple-extras-simplify-url "https://www.example.com/path/")
                 "example.com/path"))
  (should (equal (simple-extras-simplify-url "http://example.com")
                 "example.com"))
  (should (equal (simple-extras-simplify-url "https://example.com/")
                 "example.com"))
  (should (equal (simple-extras-simplify-url "http://www.example.com/")
                 "example.com")))

(ert-deftest simple-extras-test-simplify-url-no-protocol ()
  "Simplify-url handles URLs without protocol."
  (should (equal (simple-extras-simplify-url "www.example.com")
                 "example.com"))
  (should (equal (simple-extras-simplify-url "example.com")
                 "example.com")))

(ert-deftest simple-extras-test-string-is-url-p ()
  "String-is-url-p detects valid URLs."
  (should (simple-extras-string-is-url-p "https://example.com"))
  (should (simple-extras-string-is-url-p "http://example.com/path"))
  (should-not (simple-extras-string-is-url-p "not a url"))
  (should-not (simple-extras-string-is-url-p "")))

;;;; Get next element

(ert-deftest simple-extras-test-get-next-element-basic ()
  "Get-next-element returns the element after the given one."
  (should (equal (simple-extras-get-next-element 'b '(a b c)) 'c))
  (should (equal (simple-extras-get-next-element 'a '(a b c)) 'b)))

(ert-deftest simple-extras-test-get-next-element-wraps ()
  "Get-next-element wraps around to the first element."
  (should (equal (simple-extras-get-next-element 'c '(a b c)) 'a)))

(ert-deftest simple-extras-test-get-next-element-strings ()
  "Get-next-element works with string lists."
  (should (equal (simple-extras-get-next-element "foo" '("foo" "bar" "baz")) "bar"))
  (should (equal (simple-extras-get-next-element "baz" '("foo" "bar" "baz")) "foo")))

(ert-deftest simple-extras-test-get-next-element-single ()
  "Get-next-element returns the single element when list has one item."
  (should (equal (simple-extras-get-next-element 'a '(a)) 'a)))

;;;; Verbose calls

(defmacro simple-extras-test--with-scheduled-jobs (spec &rest body)
  "Run BODY with scheduled-job failures and heartbeats going to temporary files.
SPEC is (LOG EXIT): LOG is bound to the file where the stub heartbeat
program appends its arguments, and EXIT to the file whose contents are its
exit status."
  (declare (indent 1))
  (let ((dir (make-symbol "dir")))
    `(let* ((,dir (make-temp-file "simple-extras-jobs" t))
            (,(car spec) (expand-file-name "log" ,dir))
            (,(cadr spec) (expand-file-name "exit" ,dir))
            (simple-extras-scheduled-job-alert-program
             (expand-file-name "alert" ,dir))
            (simple-extras-scheduled-job-failures-file
             (expand-file-name "state/failures.jsonl" ,dir))
            (simple-extras--scheduled-job-streaks (make-hash-table :test #'equal))
            (simple-extras--scheduled-job-unrecorded nil)
            (inhibit-message t))
       (unwind-protect
           (progn
             (with-temp-file simple-extras-scheduled-job-alert-program
               (insert "#!/bin/sh\n"
                       "printf 'ARGS %s\\n' \"$*\" >> "
                       (shell-quote-argument ,(car spec)) "\n"
                       "exit $(cat " (shell-quote-argument ,(cadr spec))
                       " 2>/dev/null || echo 0)\n"))
             (set-file-modes simple-extras-scheduled-job-alert-program #o700)
             ,@body)
         (delete-directory ,dir t)))))

(defun simple-extras-test--recorded ()
  "Return the recorded scheduled-job failures, oldest first, as (JOB TEXT)."
  (when (file-exists-p simple-extras-scheduled-job-failures-file)
    (with-temp-buffer
      (insert-file-contents simple-extras-scheduled-job-failures-file)
      (mapcar (lambda (line)
                (let ((record (json-parse-string line :object-type 'plist)))
                  (should (numberp (plist-get record :at)))
                  (list (plist-get record :job) (plist-get record :text))))
              (split-string (buffer-string) "\n" t)))))

(defun simple-extras-test--log-contents (log)
  "Return the contents of LOG, or the empty string if it does not exist."
  (if (file-exists-p log)
      (with-temp-buffer (insert-file-contents log) (buffer-string))
    ""))

(defun simple-extras-test--await (function &rest args)
  "Call FUNCTION with ARGS and a callback, and return what the callback got."
  (let ((result 'pending))
    (apply function (append args (list (lambda (ok) (setq result ok)))))
    (with-timeout (10 (error "Timed out waiting for the callback"))
      (while (eq result 'pending) (accept-process-output nil 0.05)))
    result))

(ert-deftest simple-extras-test-call-verbosely-in-background-skips-unsafe-locals ()
  "Background calls visit files without asking about unsafe local variables."
  (let* ((dir (make-temp-file "simple-extras-test" t))
         (file (expand-file-name "unsafe.txt" dir))
         (enable-local-variables t)
         asked unsafe-set)
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "text\n\nLocal Variables:\n"
                    "simple-extras-test--unsafe-var: 42\n"
                    "eval: (setq simple-extras-test--evaluated t)\n"
                    "End:\n"))
          (cl-letf (((symbol-function 'hack-local-variables-confirm)
                     (lambda (&rest _) (setq asked t) nil))
                    ((symbol-function 'message) #'ignore)
                    ((symbol-function 'simple-extras-test--visit)
                     (lambda ()
                       (let ((buf (find-file-noselect file)))
                         (setq unsafe-set
                               (local-variable-p
                                'simple-extras-test--unsafe-var buf))
                         (kill-buffer buf)))))
            (simple-extras-call-verbosely-in-background
             'simple-extras-test--visit))
          (should-not unsafe-set)
          (should-not asked)
          (should-not (bound-and-true-p simple-extras-test--evaluated))
          (should (eq enable-local-variables t)))
      (delete-directory dir t))))

(ert-deftest simple-extras-test-call-verbosely-in-background-catches-quit ()
  "Background verbose calls survive the quit of an abandoned question."
  (simple-extras-test--with-scheduled-jobs (_log _exit)
    (cl-letf (((symbol-function 'simple-extras-test--background-quit)
               (lambda () (signal 'minibuffer-quit nil))))
      (should-not
       (simple-extras-call-verbosely-in-background
        'simple-extras-test--background-quit)))))

(ert-deftest simple-extras-test-call-verbosely-in-background-catches-errors ()
  "Background verbose calls report errors without entering the debugger."
  (simple-extras-test--with-scheduled-jobs (_log _exit)
					   (let (called debug-on-error-seen messages)
					     (cl-letf (((symbol-function 'simple-extras-test--background-error)
							(lambda ()
							  (setq called t
								debug-on-error-seen debug-on-error)
							  (error "boom")))
						       ((symbol-function 'message)
							(lambda (format-string &rest args)
							  (push (apply #'format-message format-string args) messages))))
					       (let ((debug-on-error t))
						 (should-not
						  (simple-extras-call-verbosely-in-background
						   'simple-extras-test--background-error
						   "Midnight hook now calling `%s'...")))
					       (should called)
					       (should-not debug-on-error-seen)
					       (should (cl-some
							(lambda (message)
							  (and (string-match-p "Midnight hook now calling" message)
							       (string-match-p
								"simple-extras-test--background-error"
								message)))
							messages))
					       (should (cl-some
							(lambda (message)
							  (string-match-p
							   "simple-extras-test--background-error failed: boom"
							   message))
							messages))))))

;;;; Buffer text operations

(ert-deftest simple-extras-test-delete-word-removes-text ()
  "Delete-word removes the word without adding to kill ring."
  (with-temp-buffer
    (insert "hello world")
    (goto-char (point-min))
    (let ((kill-ring-before (copy-sequence kill-ring)))
      (simple-extras-delete-word 1)
      (should (equal (buffer-string) " world"))
      (should (equal kill-ring kill-ring-before)))))

(ert-deftest simple-extras-test-backward-delete-word ()
  "Backward-delete-word removes the previous word without killing."
  (with-temp-buffer
    (insert "hello world")
    (let ((kill-ring-before (copy-sequence kill-ring)))
      (simple-extras-backward-delete-word 1)
      (should (equal (buffer-string) "hello "))
      (should (equal kill-ring kill-ring-before)))))

(ert-deftest simple-extras-test-copy-word-preserves-text ()
  "Copy-word copies the word to kill ring without removing text."
  (with-temp-buffer
    (insert "hello world")
    (goto-char (point-min))
    (simple-extras-copy-word 1)
    (should (equal (buffer-string) "hello world"))
    (should (equal (car kill-ring) "hello"))))

(ert-deftest simple-extras-test-delete-line ()
  "Delete-line removes the full line including newline without killing."
  (with-temp-buffer
    (insert "first line\nsecond line")
    (goto-char (point-min))
    (let ((kill-ring-before (copy-sequence kill-ring)))
      (simple-extras-delete-line 1)
      (should (equal (buffer-string) "second line"))
      (should (equal kill-ring kill-ring-before)))))

(ert-deftest simple-extras-test-copy-line ()
  "Copy-line copies the full line including newline without removing text."
  (with-temp-buffer
    (insert "first line\nsecond line")
    (goto-char (point-min))
    (simple-extras-copy-line 1)
    (should (equal (buffer-string) "first line\nsecond line"))
    (should (equal (car kill-ring) "first line\n"))))

(ert-deftest simple-extras-test-kill-whole-word ()
  "Kill-whole-word kills the entire word at point."
  (with-temp-buffer
    (insert "hello world")
    (goto-char 3) ; inside "hello"
    (simple-extras-kill-whole-word)
    (should (equal (buffer-string) " world"))
    (should (equal (car kill-ring) "hello"))))

(ert-deftest simple-extras-test-delete-whole-line ()
  "Delete-whole-line removes the entire line."
  (with-temp-buffer
    (insert "first\nsecond\nthird")
    (goto-char (point-min))
    (forward-line 1)
    (let ((kill-ring-before (copy-sequence kill-ring)))
      (simple-extras-delete-whole-line)
      (should (string-match-p "first" (buffer-string)))
      (should (string-match-p "third" (buffer-string)))
      (should (equal kill-ring kill-ring-before)))))

(ert-deftest simple-extras-test-smart-kill-region-with-region ()
  "Smart-kill-region kills region when active."
  (with-temp-buffer
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil)
          (last-command nil))
      (insert "hello world")
      (set-mark 1)
      (goto-char 6)
      (activate-mark)
      (simple-extras-smart-kill-region)
      (should (equal (buffer-string) " world"))
      (should (equal (car kill-ring) "hello")))))

(ert-deftest simple-extras-test-smart-kill-region-with-mark-active ()
  "Smart-kill-region kills the region when Transient Mark mode is off."
  (with-temp-buffer
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil)
          (last-command nil))
      (transient-mark-mode -1)
      (insert "hello world")
      (set-mark 1)
      (goto-char 6)
      (simple-extras-smart-kill-region)
      (should (equal (buffer-string) " world"))
      (should (equal (car kill-ring) "hello")))))

(ert-deftest simple-extras-test-smart-kill-region-with-inactive-mark ()
  "Smart-kill-region kills the current line when the mark is inactive."
  (with-temp-buffer
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil)
          (last-command nil))
      (insert "hello world")
      (set-marker (mark-marker) 1)
      (goto-char 6)
      (setq mark-active nil)
      (simple-extras-smart-kill-region)
      (should (equal (buffer-string) ""))
      (should (equal (car kill-ring) "hello world")))))

(ert-deftest simple-extras-test-smart-delete-region-with-mark-active ()
  "Smart-delete-region deletes the region when Transient Mark mode is off."
  (with-temp-buffer
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil)
          (last-command nil))
      (transient-mark-mode -1)
      (insert "hello world")
      (set-mark 1)
      (goto-char 6)
      (let ((kill-ring-before (copy-sequence kill-ring)))
        (simple-extras-smart-delete-region)
        (should (equal (buffer-string) " world"))
        (should (equal kill-ring kill-ring-before))))))

(ert-deftest simple-extras-test-smart-delete-region-with-inactive-mark ()
  "Smart-delete-region deletes the current line when the mark is inactive."
  (with-temp-buffer
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil)
          (last-command nil))
      (insert "hello world")
      (set-marker (mark-marker) 1)
      (goto-char 6)
      (setq mark-active nil)
      (let ((kill-ring-before (copy-sequence kill-ring)))
        (simple-extras-smart-delete-region)
        (should (equal (buffer-string) ""))
        (should (equal kill-ring kill-ring-before))))))

(ert-deftest simple-extras-test-smart-copy-region-with-mark-active ()
  "Smart-copy-region copies the region when Transient Mark mode is off."
  (with-temp-buffer
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil)
          (last-command nil))
      (transient-mark-mode -1)
      (insert "hello world")
      (set-mark 1)
      (goto-char 6)
      (simple-extras-smart-copy-region)
      (should (equal (buffer-string) "hello world"))
      (should (equal (car kill-ring) "hello")))))

(ert-deftest simple-extras-test-smart-copy-region-with-inactive-mark ()
  "Smart-copy-region copies usable inactive mark bounds."
  (with-temp-buffer
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil)
          (last-command nil))
      (insert "hello world")
      (set-marker (mark-marker) 1)
      (goto-char 6)
      (setq mark-active nil)
      (simple-extras-smart-copy-region)
      (should (equal (buffer-string) "hello world"))
      (should (equal (car kill-ring) "hello")))))

(ert-deftest simple-extras-test-smart-copy-region-delegates-active-region ()
  "Smart-copy-region delegates active regions to copy-region-as-kill."
  (with-temp-buffer
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil)
          (last-command nil)
          copied-bounds
          line-copy-called)
      (insert "hello world")
      (set-mark 1)
      (goto-char 6)
      (activate-mark)
      (cl-letf (((symbol-function 'copy-region-as-kill)
                 (lambda (beg end)
                   (interactive "r")
                   (setq copied-bounds (list beg end))))
                ((symbol-function 'simple-extras-copy-whole-line)
                 (lambda ()
                   (interactive)
                   (setq line-copy-called t))))
        (simple-extras-smart-copy-region))
      (should (equal copied-bounds '(1 6)))
      (should-not line-copy-called))))

;;;; New buffer detection

(ert-deftest simple-extras-test-is-new-buffer-p-untitled ()
  "Is-new-buffer-p returns t for untitled buffers."
  (with-temp-buffer
    (rename-buffer "untitled<1>" t)
    (should (simple-extras-is-new-buffer-p))))

(ert-deftest simple-extras-test-is-new-buffer-p-named ()
  "Is-new-buffer-p returns nil for named buffers."
  (with-temp-buffer
    (rename-buffer "my-file.el" t)
    (should-not (simple-extras-is-new-buffer-p))))

(ert-deftest simple-extras-test-is-new-buffer-p-file-visiting ()
  "Is-new-buffer-p returns nil for file-visiting buffers."
  (with-temp-buffer
    (setq buffer-file-name "/tmp/test.txt")
    (should-not (simple-extras-is-new-buffer-p))))

;;;; Fill or unfill

(ert-deftest simple-extras-test-fill-or-unfill-paragraph ()
  "Fill-or-unfill fills a long line."
  (with-temp-buffer
    (let ((fill-column 20))
      (insert "This is a rather long sentence that should be filled.")
      (simple-extras-fill-or-unfill-paragraph)
      (should (string-match-p "\n" (buffer-string))))))

;;;; Sexp operations

(ert-deftest simple-extras-test-delete-sexp ()
  "Delete-sexp removes the sexp at point without killing."
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(foo) (bar)")
    (goto-char (point-min))
    (let ((kill-ring-before (copy-sequence kill-ring)))
      (simple-extras-delete-sexp 1)
      (should (equal (buffer-string) " (bar)"))
      (should (equal kill-ring kill-ring-before)))))

(ert-deftest simple-extras-test-copy-sexp ()
  "Copy-sexp copies the sexp at point without removing it."
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(foo) (bar)")
    (goto-char (point-min))
    (simple-extras-copy-sexp 1)
    (should (equal (buffer-string) "(foo) (bar)"))
    (should (equal (car kill-ring) "(foo)"))))

;;;; Zap operations

(ert-deftest simple-extras-test-zap-copy-to-char ()
  "Zap-copy-to-char copies up to and including the target char."
  (with-temp-buffer
    (insert "hello, world!")
    (goto-char (point-min))
    (simple-extras-zap-copy-to-char 1 ?,)
    (should (equal (buffer-string) "hello, world!"))
    (should (equal (car kill-ring) "hello,"))))

(ert-deftest simple-extras-test-zap-delete-to-char ()
  "Zap-delete-to-char deletes up to and including the target char."
  (with-temp-buffer
    (insert "hello, world!")
    (goto-char (point-min))
    (let ((kill-ring-before (copy-sequence kill-ring)))
      (simple-extras-zap-delete-to-char 1 ?,)
      (should (equal (buffer-string) " world!"))
      (should (equal kill-ring kill-ring-before)))))

;;;; Transpose operations

(ert-deftest simple-extras-test-transpose-words-backward ()
  "Transpose-words-backward swaps the current word with the previous one."
  (with-temp-buffer
    (insert "hello world")
    (simple-extras-transpose-words-backward)
    (should (equal (buffer-string) "world hello"))))

(ert-deftest simple-extras-test-transpose-chars-backward ()
  "Transpose-chars-backward swaps adjacent characters."
  (with-temp-buffer
    (insert "abc")
    (goto-char 3) ; between 'b' and 'c'
    (simple-extras-transpose-chars-backward)
    (should (equal (buffer-string) "bac"))))

;;;; String at point

(ert-deftest simple-extras-test-string-at-point ()
  "String-at-point extracts the string between quote delimiters."
  (with-temp-buffer
    (insert "some \"quoted text\" here")
    (goto-char 10) ; inside "quoted text"
    (should (equal (simple-extras-string-at-point) "quoted text"))))

;;;; Yank and pop

(ert-deftest simple-extras-test-yank-and-pop ()
  "Yank-and-pop inserts text and removes it from kill ring."
  (with-temp-buffer
    (kill-new "test-kill")
    (let ((ring-length (length kill-ring)))
      (simple-extras-yank-and-pop)
      (should (equal (buffer-string) "test-kill"))
      (should (= (length kill-ring) (1- ring-length))))))

;;;; Sort sexps

(ert-deftest simple-extras-test-sort-sexps-alphabetical ()
  "Sort-sexps sorts top-level sexps alphabetically by their printed form."
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(charlie)\n(alpha)\n(bravo)\n")
    (simple-extras-sort-sexps (point-min) (point-max))
    (should (equal (buffer-string) "(alpha)\n(bravo)\n(charlie)\n"))))

(ert-deftest simple-extras-test-sort-sexps-already-sorted ()
  "Sort-sexps is a no-op when sexps are already in order."
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(aaa)\n(bbb)\n(ccc)\n")
    (let ((original (buffer-string)))
      (simple-extras-sort-sexps (point-min) (point-max))
      (should (equal (buffer-string) original)))))

(ert-deftest simple-extras-test-sort-sexps-defuns ()
  "Sort-sexps sorts defun forms by name."
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(defun zebra () nil)\n\n(defun alpha () nil)\n\n(defun middle () nil)\n")
    (simple-extras-sort-sexps (point-min) (point-max))
    (should (string-match-p
             (rx "(defun alpha" (* anything) "(defun middle" (* anything) "(defun zebra")
             (buffer-string)))))

;;;; Keyboard quit DWIM

(ert-deftest simple-extras-test-keyboard-quit-dwim-deactivates-region ()
  "Keyboard-quit-dwim deactivates the region when it is active."
  (with-temp-buffer
    (insert "hello world")
    (set-mark 1)
    (goto-char 6)
    (activate-mark)
    (should (region-active-p))
    (simple-extras-keyboard-quit-dwim)
    (should-not (region-active-p))))

;;;; Save excursion

(ert-deftest simple-extras-test-save-excursion-restores-point ()
  "Save-excursion restores point after forms that move it."
  (with-temp-buffer
    (insert "hello world")
    (goto-char 3)
    (simple-extras-save-excursion
     (goto-char (point-max)))
    (should (= (point) 3))))

(ert-deftest simple-extras-test-save-excursion-restores-buffer ()
  "Save-excursion restores the original buffer when forms switch buffers."
  (with-temp-buffer
    (let ((original-buffer (current-buffer)))
      (insert "original")
      (goto-char 4)
      (simple-extras-save-excursion
       (switch-to-buffer (get-buffer-create "*simple-extras-test-tmp*")))
      (should (eq (current-buffer) original-buffer))
      (should (= (point) 4))
      (when (get-buffer "*simple-extras-test-tmp*")
        (kill-buffer "*simple-extras-test-tmp*")))))

(ert-deftest simple-extras-test-save-excursion-returns-value ()
  "Save-excursion returns the value of the last form."
  (with-temp-buffer
    (insert "hello")
    (goto-char 1)
    (let ((result (simple-extras-save-excursion
                   (goto-char (point-max))
                   42)))
      (should (= result 42)))))

;;;; Get Emacs distro

(ert-deftest simple-extras-test-get-emacs-distro-emacs-mac ()
  "Get-emacs-distro returns emacs-mac when mac hook is bound."
  (let ((result (cl-letf (((symbol-function 'boundp)
                            (lambda (sym)
                              (eq sym 'mac-effective-appearance-change-hook))))
                  (simple-extras-get-emacs-distro))))
    (should (eq result 'emacs-mac))))

(ert-deftest simple-extras-test-get-emacs-distro-emacs-plus ()
  "Get-emacs-distro returns emacs-plus when ns functions variable is bound."
  ;; Temporarily make the mac hook unbound and ns variable bound
  (let ((had-mac (boundp 'mac-effective-appearance-change-hook))
        (had-ns (boundp 'ns-system-appearance-change-functions)))
    (unwind-protect
        (progn
          (when (boundp 'mac-effective-appearance-change-hook)
            (makunbound 'mac-effective-appearance-change-hook))
          (unless (boundp 'ns-system-appearance-change-functions)
            (set 'ns-system-appearance-change-functions nil))
          (should (eq (simple-extras-get-emacs-distro) 'emacs-plus)))
      ;; Restore original state
      (if had-mac
          (unless (boundp 'mac-effective-appearance-change-hook)
            (set 'mac-effective-appearance-change-hook nil))
        (when (boundp 'mac-effective-appearance-change-hook)
          (makunbound 'mac-effective-appearance-change-hook)))
      (if had-ns
          (unless (boundp 'ns-system-appearance-change-functions)
            (set 'ns-system-appearance-change-functions nil))
        (when (boundp 'ns-system-appearance-change-functions)
          (makunbound 'ns-system-appearance-change-functions))))))

(ert-deftest simple-extras-test-get-emacs-distro-nil ()
  "Get-emacs-distro returns nil when neither variable is bound."
  ;; Emacs 31 refuses to unbind a built-in variable, and Emacs+ defines
  ;; `ns-system-appearance-change-functions' in C.
  ;; `skip-when' is Emacs 30+; CI runs Emacs 29.
  (skip-unless (not (seq-some (lambda (var)
                                (eq (find-lisp-object-file-name var 'defvar)
                                    'C-source))
                              '(mac-effective-appearance-change-hook
                                ns-system-appearance-change-functions))))
  (let ((had-mac (boundp 'mac-effective-appearance-change-hook))
        (had-ns (boundp 'ns-system-appearance-change-functions)))
    (unwind-protect
        (progn
          (when (boundp 'mac-effective-appearance-change-hook)
            (makunbound 'mac-effective-appearance-change-hook))
          (when (boundp 'ns-system-appearance-change-functions)
            (makunbound 'ns-system-appearance-change-functions))
          (should (eq (simple-extras-get-emacs-distro) nil)))
      ;; Restore original state
      (if had-mac
          (unless (boundp 'mac-effective-appearance-change-hook)
            (set 'mac-effective-appearance-change-hook nil)))
      (if had-ns
          (unless (boundp 'ns-system-appearance-change-functions)
            (set 'ns-system-appearance-change-functions nil))))))

;;;; Pandoc convert

(ert-deftest simple-extras-test-pandoc-convert-content-html-to-plain ()
  "Pandoc-convert converts HTML content to plain text."
  (skip-unless (executable-find "pandoc"))
  (let ((result (simple-extras-pandoc-convert "plain" "html" "<p>Hello <em>world</em></p>")))
    (should (string-match-p "Hello" result))
    (should (string-match-p "world" result))))

(ert-deftest simple-extras-test-pandoc-convert-content-markdown-to-html ()
  "Pandoc-convert converts Markdown content to HTML."
  (skip-unless (executable-find "pandoc"))
  (let ((result (simple-extras-pandoc-convert "html" "markdown" "**bold** text")))
    (should (string-match-p "<strong>bold</strong>" result))
    (should (string-match-p "text" result))))

(ert-deftest simple-extras-test-pandoc-convert-content-preserves-structure ()
  "Pandoc-convert preserves list structure when converting."
  (skip-unless (executable-find "pandoc"))
  (let ((result (simple-extras-pandoc-convert "markdown" "html"
                                              "<ul><li>one</li><li>two</li></ul>")))
    (should (string-match-p "one" result))
    (should (string-match-p "two" result))))

;;;; Count words DWIM

(ert-deftest simple-extras-test-count-words-dwim-region ()
  "Count-words-dwim counts words in active region and saves count to kill ring."
  (with-temp-buffer
    (insert "one two three four five")
    (set-mark 1)
    (goto-char (point-max))
    (activate-mark)
    (simple-extras-count-words-dwim)
    (should (equal (car kill-ring) "5"))))

(ert-deftest simple-extras-test-count-words-dwim-partial-region ()
  "Count-words-dwim counts words in a partial region."
  (with-temp-buffer
    (insert "one two three four five")
    (set-mark 1)
    (goto-char 8) ; after "one two"
    (activate-mark)
    (simple-extras-count-words-dwim)
    (should (equal (car kill-ring) "2"))))

;;;; Get URL at point

(ert-deftest simple-extras-test-get-url-at-point-http ()
  "Get-url-at-point extracts HTTP URL from buffer text."
  (with-temp-buffer
    (require 'url-parse)
    (insert "Visit http://example.com/path for info")
    (goto-char 10) ; inside the URL
    (should (equal (simple-extras-get-url-at-point) "http://example.com/path"))))

(ert-deftest simple-extras-test-get-url-at-point-https ()
  "Get-url-at-point extracts HTTPS URL from buffer text."
  (with-temp-buffer
    (require 'url-parse)
    (insert "See https://example.com for details")
    (goto-char 8) ; inside the URL
    (should (equal (simple-extras-get-url-at-point) "https://example.com"))))

(ert-deftest simple-extras-test-get-url-at-point-no-url ()
  "Get-url-at-point returns nil when no URL is at point."
  (with-temp-buffer
    (require 'url-parse)
    (insert "just some plain text here")
    (goto-char 10)
    (should (null (simple-extras-get-url-at-point)))))

(ert-deftest simple-extras-test-get-url-at-point-www-prefix ()
  "Get-url-at-point adds http:// to www-prefixed URLs."
  (with-temp-buffer
    (require 'url-parse)
    (insert "Go to www.example.com now")
    (goto-char 10) ; inside the URL
    (should (equal (simple-extras-get-url-at-point) "http://www.example.com"))))

;;;; Strip thing at point

(ert-deftest simple-extras-test-strip-url-replaces-only-url ()
  "Strip-url replaces the URL at point without searching the line."
  (with-temp-buffer
    (insert "See https://www.example.com/ and https://www.other.com/")
    (goto-char 15)
    (simple-extras-strip-url)
    (should (equal (buffer-string)
		   "See example.com and https://www.other.com/"))))

(ert-deftest simple-extras-test-strip-thing-at-point-filename ()
  "Strip-thing-at-point shortens file names."
  (with-temp-buffer
    (insert "/tmp/example.txt")
    (goto-char 6)
    (simple-extras-strip-thing-at-point)
    (should (equal (buffer-string) "example.txt"))))

;;;; Narrow or widen DWIM

(ert-deftest simple-extras-test-narrow-or-widen-dwim-widens-when-narrowed ()
  "Narrow-or-widen-dwim widens a narrowed buffer."
  (with-temp-buffer
    (insert "line one\nline two\nline three\n")
    (narrow-to-region 1 9)
    (should (buffer-narrowed-p))
    (simple-extras-narrow-or-widen-dwim)
    (should-not (buffer-narrowed-p))))

(ert-deftest simple-extras-test-narrow-or-widen-dwim-narrows-to-region ()
  "Narrow-or-widen-dwim narrows to active region."
  (with-temp-buffer
    (insert "line one\nline two\nline three\n")
    (set-mark 1)
    (goto-char 9)
    (activate-mark)
    (simple-extras-narrow-or-widen-dwim)
    (should (buffer-narrowed-p))
    (should (equal (buffer-string) "line one"))))

(ert-deftest simple-extras-test-narrow-or-widen-dwim-narrows-to-defun ()
  "Narrow-or-widen-dwim narrows to defun in emacs-lisp-mode."
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(defun foo ()\n  nil)\n\n(defun bar ()\n  t)\n")
    (goto-char 5) ; inside first defun
    (simple-extras-narrow-or-widen-dwim)
    (should (buffer-narrowed-p))
    (should (string-match-p "defun foo" (buffer-string)))
    (should-not (string-match-p "defun bar" (buffer-string)))))

;;;; Auto-save secret detection

(defun simple-extras-test--fake-key (prefix body)
  "Build a credential-shaped string from PREFIX and BODY.
Assembled at runtime so that no literal credential pattern appears in the test
source, where secret scanners would flag it."
  (concat prefix body))

(ert-deftest simple-extras-test-detects-anthropic-key ()
  "Buffer containing an Anthropic key is reported as holding a secret."
  (with-temp-buffer
    (insert "notes " (simple-extras-test--fake-key
                      "sk-ant-" "api03-AAAAAAAAAAAAAAAAAAAAAAAAAA")
            " more notes")
    (should (simple-extras-buffer-contains-secret-p))))

(ert-deftest simple-extras-test-detects-github-pat ()
  "Buffer containing a GitHub personal access token is reported as a secret."
  (with-temp-buffer
    (insert (simple-extras-test--fake-key
             "ghp" "_012345678901234567890123456789012345"))
    (should (simple-extras-buffer-contains-secret-p))))

(ert-deftest simple-extras-test-detects-slack-token ()
  "Buffer containing a Slack token is reported as holding a secret."
  (with-temp-buffer
    (insert (simple-extras-test--fake-key "xox" "c-33980812345-abcdefghij"))
    (should (simple-extras-buffer-contains-secret-p))))

(ert-deftest simple-extras-test-detects-aws-key ()
  "Buffer containing an AWS access key is reported as holding a secret."
  (with-temp-buffer
    (insert (simple-extras-test--fake-key "AK" "IAIOSFODNN7EXAMPLE"))
    (should (simple-extras-buffer-contains-secret-p))))

(ert-deftest simple-extras-test-detects-private-key-block ()
  "Buffer containing a PEM private key header is reported as holding a secret."
  (with-temp-buffer
    (insert "-----BEGIN OPENSSH PRIVATE KEY-----\nabc\n")
    (should (simple-extras-buffer-contains-secret-p))))

(ert-deftest simple-extras-test-ignores-ordinary-prose ()
  "Prose resembling a key prefix is not reported as holding a secret.
Note slugs such as `risk-account-on-april-14' end in a `sk-' sequence."
  (with-temp-buffer
    (insert "ordinary prose about risk-account-on-april-14 and other tasks")
    (should-not (simple-extras-buffer-contains-secret-p))))

(ert-deftest simple-extras-test-secret-scan-cache-invalidates ()
  "Scan result is recomputed after the buffer's text changes."
  (with-temp-buffer
    (insert (simple-extras-test--fake-key
             "sk-ant-" "api03-AAAAAAAAAAAAAAAAAAAAAAAAAA"))
    (should (simple-extras-buffer-contains-secret-p))
    (erase-buffer)
    (insert "clean now")
    (should-not (simple-extras-buffer-contains-secret-p))))

(ert-deftest simple-extras-test-disable-auto-save-deletes-file ()
  "Disabling auto-save clears the file name and removes the file on disk."
  (let ((file (make-temp-file "simple-extras-test-auto-save")))
    (with-temp-buffer
      (setq buffer-auto-save-file-name file)
      (simple-extras-disable-auto-save)
      (should-not buffer-auto-save-file-name))
    (should-not (file-exists-p file))))

(ert-deftest simple-extras-test-enable-auto-save-is-idempotent ()
  "Repeated calls keep one auto-save file name instead of generating new ones.
`auto-save-mode' recomputes a randomised name for buffers visiting no file, so
without a guard each call would orphan the previous auto-save file."
  (with-temp-buffer
    (rename-buffer "untitled-idempotence-test" t)
    (simple-extras-new-buffer-enable-auto-save)
    (let ((first buffer-auto-save-file-name))
      (should first)
      (dotimes (_ 5) (simple-extras-new-buffer-enable-auto-save))
      (should (equal first buffer-auto-save-file-name)))))

(ert-deftest simple-extras-test-detects-decrypted-temp-file ()
  "A buffer visiting a file in the temporary directory counts as holding a secret.
This is the password-manager edit case: the file is a decrypted entry whatever
it holds."
  (let ((file (make-temp-file "secret.XXXXXXXXXXXXX-example.com-" nil ".txt")))
    (unwind-protect
        (with-temp-buffer
          (setq buffer-file-name file)
          (insert "an ordinary passphrase with no recognisable format\n")
          (should (simple-extras-visiting-decrypted-file-p))
          (should-not (simple-extras-buffer-contains-secret-p)))
      (delete-file file))))

(ert-deftest simple-extras-test-ordinary-file-is-not-decrypted-temp ()
  "A buffer visiting a file outside the temporary directory is not flagged."
  (with-temp-buffer
    (setq buffer-file-name (expand-file-name "notes.org" "~"))
    (should-not (simple-extras-visiting-decrypted-file-p))))

(ert-deftest simple-extras-test-backup-refused-for-temp-file ()
  "Emacs may not back up a file in the temporary directory."
  (let ((file (make-temp-file "pass.XXXXXXXXXXXXX-example-" nil ".txt")))
    (unwind-protect
        (should-not (simple-extras-backup-enable-predicate file))
      (delete-file file))))

(ert-deftest simple-extras-test-backup-allowed-for-ordinary-file ()
  "Emacs may still back up a file outside the temporary directory."
  (should (simple-extras-backup-enable-predicate (expand-file-name "notes.org" "~"))))

(ert-deftest simple-extras-test-killed-buffer-keeps-auto-save-file ()
  "A killed untitled buffer keeps its auto-save file, so it can be recovered.
Killing a buffer that visits no file does not prompt, so this file is the only
way back to the contents of one killed by accident."
  (let* ((dir simple-extras-new-buffer-auto-save-dir)
         (buf (generate-new-buffer "untitled-recovery-test"))
         file)
    (make-directory dir t)
    (unwind-protect
        (progn
          (with-current-buffer buf
            (simple-extras-new-buffer-enable-auto-save)
            (insert "a draft worth recovering")
            (do-auto-save)
            (setq file buffer-auto-save-file-name))
          (should (file-exists-p file))
          (kill-buffer buf)
          (should (file-exists-p file)))
      (when (and file (file-exists-p file)) (delete-file file)))))

(ert-deftest simple-extras-test-new-buffer-auto-save-skips-secrets ()
  "Auto-save is not re-enabled for a new buffer holding a credential."
  (with-temp-buffer
    (rename-buffer "untitled-secret-test" t)
    (insert (simple-extras-test--fake-key
             "sk-ant-" "api03-AAAAAAAAAAAAAAAAAAAAAAAAAA"))
    (simple-extras-new-buffer-enable-auto-save)
    (should-not buffer-auto-save-file-name)))

;;;; Server revert guard

(defmacro simple-extras-test--with-file-buffer (modified &rest body)
  "Run BODY in a buffer visiting a temporary file, MODIFIED if non-nil."
  (declare (indent 1))
  `(let* ((file (make-temp-file "sx-revert" nil ".txt" "on disk\n"))
          (buf (find-file-noselect file)))
     (unwind-protect
         (with-current-buffer buf
           (when ,modified
             (goto-char (point-max))
             (insert "unsaved\n"))
           ,@body)
       (with-current-buffer buf (set-buffer-modified-p nil))
       (kill-buffer buf)
       (delete-file file))))

(ert-deftest simple-extras-test-server-revert-refused-over-unsaved-changes ()
  "An emacsclient revert of a modified file buffer errors and keeps the edits."
  (simple-extras-test--with-file-buffer t
    (let ((simple-extras--in-server-eval t))
      (should-error (simple-extras-refuse-server-revert-over-changes
                     #'revert-buffer t t t)
                    :type 'user-error))
    (should (string-match-p "unsaved" (buffer-string)))))

(ert-deftest simple-extras-test-server-revert-allowed-when-saved ()
  "An emacsclient revert of an unmodified buffer goes ahead."
  (simple-extras-test--with-file-buffer nil
    (let ((simple-extras--in-server-eval t))
      (simple-extras-refuse-server-revert-over-changes #'revert-buffer t t t))
    (should (equal (buffer-string) "on disk\n"))))

(ert-deftest simple-extras-test-own-revert-unaffected ()
  "Outside an emacsclient evaluation a modified buffer still reverts."
  (simple-extras-test--with-file-buffer t
    (simple-extras-refuse-server-revert-over-changes #'revert-buffer t t t)
    (should (equal (buffer-string) "on disk\n"))))

(ert-deftest simple-extras-test-server-mark-eval-binds-flag ()
  "The flag is set only while the wrapped evaluation runs."
  (should (simple-extras-server-mark-eval
           (lambda () simple-extras--in-server-eval)))
  (should-not simple-extras--in-server-eval))

;;;; Server connection queue

(ert-deftest simple-extras-test-server-raise-backlog-filters-only-server-socket ()
  "Only the `server-start' socket gets the longer connection queue."
  (require 'server)
  (let ((server-name "server"))
    (should (equal (simple-extras-server-raise-backlog
                    '(:name "server" :server t :family local))
                   `(:name "server" :server ,simple-extras-server-backlog
                           :family local)))
    (should (equal (simple-extras-server-raise-backlog
                    '(:name "other" :server t))
                   '(:name "other" :server t)))
    (should (equal (simple-extras-server-raise-backlog
                    '(:name "server" :host "localhost" :service 80))
                   '(:name "server" :host "localhost" :service 80)))))

(ert-deftest simple-extras-test-server-backlog-survives-busy-emacs ()
  "Concurrent clients of a busy server wait instead of being refused."
  (require 'server)
  (let* ((server-socket-dir (make-temp-file "sx" t))
         (server-name "t")
         (server-process nil)
         (server-clients nil)
         (clients nil))
    (advice-add 'make-network-process :filter-args
                #'simple-extras-server-raise-backlog)
    (unwind-protect
        (progn
          (server-start nil t)
          (dotimes (i 12)
            (push (make-process
                   :name (format "sx-client-%d" i)
                   :command (list (executable-find "emacsclient")
                                  "-s" (expand-file-name "t" server-socket-dir)
                                  "--eval" "1")
                   :buffer nil :noquery t)
                  clients))
          ;; Stay busy, as a long synchronous command would, so no
          ;; connection is accepted until every client has queued.
          (let ((end (+ (float-time) 2)))
            (while (< (float-time) end)))
          (let ((deadline (+ (float-time) 20)))
            (while (and (seq-some #'process-live-p clients)
                        (< (float-time) deadline))
              (accept-process-output nil 0.1)))
          (should (equal (mapcar #'process-exit-status clients)
                         (make-list 12 0))))
      (advice-remove 'make-network-process #'simple-extras-server-raise-backlog)
      (server-stop)
      (delete-directory server-socket-dir t))))

(ert-deftest simple-extras-test-server-send-drops-reply-to-disconnected-client ()
  "A reply to a client that has disconnected is dropped without an error."
  (require 'server)
  (let ((proc (make-pipe-process :name "sx-gone" :noquery t)))
    (delete-process proc)
    (should-error (server-send-string proc "-emacs-pid 1\n"))
    (should-not (simple-extras-server-send-unless-disconnected
                 #'server-send-string proc "-emacs-pid 1\n"))))

(ert-deftest simple-extras-test-server-send-keeps-errors-for-live-client ()
  "An error sending to a connected client still propagates."
  (let ((proc (make-pipe-process :name "sx-live" :noquery t)))
    (unwind-protect
        (should-error (simple-extras-server-send-unless-disconnected
                       (lambda (_proc _string) (error "Send failed"))
                       proc "x"))
      (delete-process proc))))

;;;; Server state file

(ert-deftest simple-extras-test-server-write-state-records-state ()
  "Write the time, process ID and depths as JSON."
  (let* ((dir (make-temp-file "sx-state" t))
         (simple-extras-server-state-file (expand-file-name "state.json" dir)))
    (unwind-protect
        (progn
          (simple-extras-server-write-state)
          (let ((state (with-temp-buffer
                         (insert-file-contents simple-extras-server-state-file)
                         (json-parse-buffer :object-type 'plist
                                            :null-object nil))))
            (should (< (abs (- (plist-get state :time) (float-time))) 5))
            (should (equal (plist-get state :pid) (emacs-pid)))
            (should (equal (plist-get state :recursion_depth) 0))
            (should (equal (plist-get state :minibuffer_depth) 0))
            (should-not (plist-get state :prompt))
            (should-not (plist-get state :debugger))))
      (delete-directory dir t))))

(ert-deftest simple-extras-test-server-write-state-records-gc ()
  "Write the garbage-collection count, time and threshold."
  (let* ((dir (make-temp-file "sx-state" t))
         (simple-extras-server-state-file (expand-file-name "state.json" dir))
         (gc-cons-threshold 800000))
    (unwind-protect
        (progn
          (simple-extras-server-write-state)
          (let ((state (with-temp-buffer
                         (insert-file-contents simple-extras-server-state-file)
                         (json-parse-buffer :object-type 'plist))))
            (should (equal (plist-get state :gcs_done) gcs-done))
            (should (floatp (plist-get state :gc_elapsed)))
            (should (equal (plist-get state :gc_cons_threshold) 800000))))
      (delete-directory dir t))))

(ert-deftest simple-extras-test-server-state-records-heap ()
  "Record the object counts a collection returned and the largest buffers."
  (let ((simple-extras--server-state-heap nil))
    (should-not (plist-member (simple-extras--server-state-heap) :conses))
    (should (equal (simple-extras--server-state-note-heap
                    '((conses 16 1200 30) (strings 32 400 5) (string-bytes 1 9000)
                      (vector-slots 8 700 10) (intervals 56 50 2)))
                   '((conses 16 1200 30) (strings 32 400 5) (string-bytes 1 9000)
                     (vector-slots 8 700 10) (intervals 56 50 2))))
    (with-temp-buffer
      (rename-buffer "sx-heap-largest" t)
      (insert (make-string (+ 1000 (apply #'max (mapcar #'buffer-size (buffer-list))))
                           ?x))
      (let* ((heap (simple-extras--server-state-heap))
             (parsed (json-parse-string (json-serialize heap)
                                        :object-type 'plist)))
        (should (equal (plist-get heap :conses) 1200))
        (should (equal (plist-get heap :string_bytes) 9000))
        (should (eq (plist-get heap :symbols) :null))
        (should (<= 0 (plist-get heap :counts_age) 2))
        (should (equal (plist-get heap :buffers) (length (buffer-list))))
        (should (equal (aref (plist-get heap :largest_buffers) 0)
                       (vector (buffer-name) (buffer-size))))
        (should (equal (plist-get parsed :vector_slots) 700))))))

(ert-deftest simple-extras-test-server-state-mode-watches-collections ()
  "The mode remembers what `garbage-collect' returns, only while it is on."
  (let ((simple-extras--server-state-heap nil)
        (simple-extras--server-state-timer nil)
        (simple-extras-server-state-file
         (expand-file-name "state.json" (make-temp-file "sx-state" t))))
    (unwind-protect
        (progn
          (simple-extras-server-state-mode 1)
          (funcall #'garbage-collect)
          (should (assq 'conses (cdr simple-extras--server-state-heap))))
      (simple-extras-server-state-mode -1)
      (delete-directory (file-name-directory simple-extras-server-state-file) t))
    (setq simple-extras--server-state-heap nil)
    (funcall #'garbage-collect)
    (should-not simple-extras--server-state-heap)))

;; `write-region' encodes a string with the current buffer's coding system,
;; and the timer runs in whatever buffer is current.
(ert-deftest simple-extras-test-server-write-state-writes-utf-8-bytes ()
  "A prompt outside ASCII is written as UTF-8 whatever the buffer's coding."
  (let* ((dir (make-temp-file "sx-state" t))
         (simple-extras-server-state-file (expand-file-name "state.json" dir)))
    (unwind-protect
        (cl-letf (((symbol-function 'minibuffer-prompt)
                   (lambda () "Select ‘café’: ")))
          (with-temp-buffer
            (setq buffer-file-coding-system 'iso-latin-1)
            (simple-extras-server-write-state))
          (let ((state (with-temp-buffer
                         (let ((coding-system-for-read 'utf-8))
                           (insert-file-contents simple-extras-server-state-file))
                         (json-parse-buffer :object-type 'plist))))
            (should (equal (plist-get state :prompt) "Select ‘café’: "))))
      (delete-directory dir t))))

;; With `debug-on-error' set, an error in the timer would enter the
;; debugger and park the server whose state the file is meant to explain.
(ert-deftest simple-extras-test-server-write-state-swallows-errors ()
  "A failed write signals nothing, even with `debug-on-error' set."
  (let ((simple-extras-server-state-file "/nonexistent-root/x/state.json")
        (debug-on-error t))
    (should-not (simple-extras-server-write-state))))

(ert-deftest simple-extras-test-server-state-survives-non-local-exit ()
  "A write that exits non-locally still leaves the next write scheduled."
  (let ((simple-extras--server-state-timer nil))
    (unwind-protect
        (cl-letf (((symbol-function 'simple-extras-server-write-state)
                   (lambda () (throw 'simple-extras-test-abort nil))))
          (catch 'simple-extras-test-abort
            (simple-extras--server-state-tick))
          (should (memq simple-extras--server-state-timer timer-list))
          (should-not (timer--triggered simple-extras--server-state-timer)))
      (when simple-extras--server-state-timer
        (cancel-timer simple-extras--server-state-timer)))))

;;;; Stranded timers

;; Reproduces the Emacs defect of 2026-12-06 08:19: a timer that comes due
;; while Lisp is nested close to `max-lisp-eval-depth' is marked as
;; triggered, its handler cannot be called, and it stays in `timer-list'
;; without ever running again.

(defvar simple-extras-test--timer-runs 0
  "Times `simple-extras-test--timer-run' was called.")

(defun simple-extras-test--timer-run (&rest _)
  "Count a run of a test timer."
  (cl-incf simple-extras-test--timer-runs))

(defun simple-extras-test--nest (depth wait)
  "Nest DEPTH calls deep, then wait for timers if WAIT is non-nil."
  (if (> depth 0)
      (simple-extras-test--nest (1- depth) wait)
    (when wait
      (accept-process-output nil 0.02))))

(defun simple-extras-test--depth-limit ()
  "Return the smallest nesting depth that exceeds `max-lisp-eval-depth'."
  (let ((low 0) (high max-lisp-eval-depth))
    (while (< low high)
      (let ((mid (/ (+ low high) 2)))
        (if (condition-case nil
                (progn (simple-extras-test--nest mid nil) nil)
              (error t))
            (setq high mid)
          (setq low (1+ mid)))))
    low))

(defun simple-extras-test--strand (repeat)
  "Return a timer with REPEAT stranded by nesting, as the defect leaves one.
The nesting function is byte-compiled, so that each call adds one level and
the scan cannot step over the few levels at which a timer is stranded.
`debug-on-error' is nil during the scan: ERT before Emacs 30 sets it, and
then a one-shot timer's nesting error at a shallower level, which
`timer-event-handler' would catch, reaches ERT's debugger and fails the test
before the scan reaches the stranding level.
Signal an error if no nesting depth strands it."
  (unless (compiled-function-p (symbol-function 'simple-extras-test--nest))
    (byte-compile 'simple-extras-test--nest))
  (let* ((debug-on-error nil)
         (max-lisp-eval-depth (+ 600 (length (backtrace-frames))))
         (limit (simple-extras-test--depth-limit))
         (depth nil)
         (stranded nil))
    (setq depth (max 0 (- limit 30)))
    (while (and (not stranded) (< depth (+ limit 5)))
      (let ((timer (run-with-timer 0.005 repeat
                                   #'simple-extras-test--timer-run)))
        (setq simple-extras-test--timer-runs 0)
        (ignore-errors (simple-extras-test--nest depth t))
        (if (and (memq timer timer-list)
                 (timer--triggered timer)
                 (zerop simple-extras-test--timer-runs))
            (setq stranded timer)
          (cancel-timer timer)))
      (setq depth (1+ depth)))
    (or stranded (error "No nesting depth stranded the timer"))))

(defmacro simple-extras-test--with-stranded (spec &rest body)
  "Bind (VAR REPEAT) of SPEC to a stranded timer, run BODY, then cancel it."
  (declare (indent 1))
  `(let ((,(car spec) (simple-extras-test--strand ,(cadr spec)))
         (simple-extras-timer-stranded-after 0))
     (unwind-protect
         (progn ,@body)
       (cancel-timer ,(car spec)))))

(ert-deftest simple-extras-test-timer-sweep-reproduces-stranding ()
  "A timer stranded by nesting never runs again by itself."
  (simple-extras-test--with-stranded (timer 1)
    (accept-process-output nil 0.05)
    (should (zerop simple-extras-test--timer-runs))
    (should (timer--triggered timer))))

(ert-deftest simple-extras-test-timer-sweep-reschedules-repeating ()
  "A stranded repeating timer is rescheduled once and runs again."
  (simple-extras-test--with-stranded (timer 0.01)
    (should (= 1 (length (simple-extras-timer-sweep))))
    (should (= 1 (cl-count timer timer-list)))
    (should-not (timer--triggered timer))
    (accept-process-output nil 0.05)
    (should (> simple-extras-test--timer-runs 0))))

(ert-deftest simple-extras-test-timer-sweep-restarts-registered-one-shot ()
  "A stranded one-shot whose function is registered is restarted."
  (let* ((restarted nil)
         (simple-extras-timer-restarters
          `((simple-extras-test--timer-run
             . ,(lambda (&rest args) (setq restarted (list args)))))))
    (simple-extras-test--with-stranded (timer nil)
      (simple-extras-timer-sweep)
      (should (equal restarted '(nil)))
      (should-not (memq timer timer-list)))))

(ert-deftest simple-extras-test-timer-sweep-cancels-unregistered-one-shot ()
  "A stranded one-shot whose function is not registered is cancelled unrun."
  (let ((simple-extras-timer-restarters nil))
    (simple-extras-test--with-stranded (timer nil)
      (should (string-prefix-p "cancelled one-shot"
                               (car (simple-extras-timer-sweep))))
      (should-not (memq timer timer-list))
      (should (zerop simple-extras-test--timer-runs)))))

(ert-deftest simple-extras-test-timer-sweep-spares-running-handler ()
  "A triggered timer whose handler is on the stack is left alone."
  (let* ((timer (run-with-timer 3600 60 #'ignore))
         (simple-extras-timer-stranded-after 0)
         (swept 'unset))
    (unwind-protect
        (progn
          (timer-set-time timer (time-subtract nil 120) 60)
          (setf (timer--triggered timer) t)
          (setf (timer--function timer)
                (lambda () (setq swept (simple-extras-timer-sweep))))
          (timer-event-handler timer)
          (should-not swept))
      (cancel-timer timer))))

(ert-deftest simple-extras-test-timer-sweep-ignores-healthy-timers ()
  "A timer that is not marked as triggered is not touched."
  (let ((timer (run-with-timer 3600 nil #'ignore))
        (simple-extras-timer-stranded-after 0))
    (unwind-protect
        (progn
          (should-not (simple-extras-timer-sweep))
          (should (memq timer timer-list)))
      (cancel-timer timer))))

(ert-deftest simple-extras-test-server-state-reports-debugger ()
  "Report the head of the backtrace while the debugger is active."
  (let ((buffer (get-buffer-create "*Backtrace*")))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (insert "Debugger entered--entering a function:\n"
                    "* clear-minibuffer-message()\n"
                    "  shell-command(\"find\")\n"
                    "  org-roam-db-sync()\n"))
          (cl-letf (((symbol-function 'recursion-depth) (lambda () 3)))
            (should (equal (plist-get (simple-extras--server-state) :debugger)
                           (concat "Debugger entered--entering a function:\n"
                                   "* clear-minibuffer-message()\n"
                                   "  shell-command(\"find\")\n"
                                   "  org-roam-db-sync()"))))
          (should-not (simple-extras--server-state-backtrace)))
      (kill-buffer buffer))))

(ert-deftest simple-extras-test-server-state-backtrace-redacts-and-caps ()
  "Keep 30 lines of the backtrace, each capped, with credentials redacted."
  (let ((buffer (get-buffer-create "*Backtrace*")))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (insert "Debugger entered--Lisp error: (error \"Boom\")\n"
                    "  gptel-request(\"sk-ant-" (make-string 30 ?a) "\")\n"
                    "  " (make-string 400 ?x) "\n")
            (dotimes (i 40) (insert (format "  frame-%d()\n" i))))
          (cl-letf (((symbol-function 'recursion-depth) (lambda () 1)))
            (let ((lines (split-string (simple-extras--server-state-backtrace) "\n")))
              (should (= (length lines) 30))
              (should (equal (nth 1 lines) "  gptel-request(\"[redacted]\")"))
              (should (= (length (nth 2 lines)) 300))
              (should-not (string-match-p "sk-ant-" (string-join lines "\n"))))))
      (kill-buffer buffer))))

;;;; Network reachability

(defun simple-extras-test--server (reply)
  "Start a local server that sends REPLY to each client, or nothing if nil.
Return the server process."
  (make-network-process
   :name "simple-extras-test-server" :server t :host 'local :service t
   :noquery t
   :filter (lambda (process _string)
             (when reply
               (process-send-string process reply)
               (delete-process process)))))

(defun simple-extras-test--server-url (server)
  "Return the URL of local SERVER."
  (format "http://127.0.0.1:%d/" (process-contact server :service)))

(defun simple-extras-test--probe (url &optional key)
  "Probe URL under KEY and return what the callback got, or `timeout'."
  (let ((result 'pending))
    (simple-extras-probe-url url (or key url) (lambda (ok) (setq result ok)))
    (with-timeout (10 'timeout)
      (while (eq result 'pending)
        (accept-process-output nil 0.05))
      result)))

(ert-deftest simple-extras-test-probe-url-reachable ()
  "Report t when the host answers."
  (let ((server (simple-extras-test--server
                 "HTTP/1.1 200 OK\r\nContent-Length: 0\r\n\r\n")))
    (unwind-protect
        (should (eq (simple-extras-test--probe
                     (simple-extras-test--server-url server))
                    t))
      (delete-process server))))

(ert-deftest simple-extras-test-probe-url-refused ()
  "Report nil when nothing listens."
  (let* ((server (simple-extras-test--server nil))
         (url (simple-extras-test--server-url server)))
    (delete-process server)
    (should (null (simple-extras-test--probe url)))))

(ert-deftest simple-extras-test-probe-url-silent-host-keeps-emacs-running ()
  "Report nil after the timeout while Emacs keeps running timers."
  (let ((server (simple-extras-test--server nil))
        (simple-extras-reachability-timeout 1)
        (ticks 0)
        timer)
    (unwind-protect
        (progn
          (setq timer (run-at-time 0.1 0.1 (lambda () (cl-incf ticks))))
          (should (null (simple-extras-test--probe
                         (simple-extras-test--server-url server))))
          (should (>= ticks 5)))
      (cancel-timer timer)
      (delete-process server))))

(ert-deftest simple-extras-test-probe-url-one-probe-per-key ()
  "Start no second probe while one with the same key runs."
  (let ((server (simple-extras-test--server nil))
        (simple-extras-reachability-timeout 1)
        (calls 0))
    (unwind-protect
        (let ((url (simple-extras-test--server-url server)))
          (should (simple-extras-probe-url url 'key (lambda (_) (cl-incf calls))))
          (should-not (simple-extras-probe-url url 'key (lambda (_) (cl-incf calls))))
          (should (null (simple-extras-test--probe url 'key-2)))
          (with-timeout (5) (while (zerop calls) (accept-process-output nil 0.05)))
          (should (= calls 1))
          (should (simple-extras-probe-url url 'key #'ignore)))
      (delete-process server))))

(ert-deftest simple-extras-test-probe-url-callback-survives-deleted-directory ()
  "Call the callback from an existing directory when the current one is gone."
  (let* ((server (simple-extras-test--server
                  "HTTP/1.1 200 OK\r\nContent-Length: 0\r\n\r\n"))
         (gone (make-temp-file "simple-extras-test-" t))
         (result 'pending))
    (unwind-protect
        (progn
          (simple-extras-probe-url
           (simple-extras-test--server-url server) 'deleted-dir
           (lambda (_)
             (setq result (condition-case err
                              (progn (call-process "true") default-directory)
                            (file-missing err)))))
          (delete-directory gone)
          (with-temp-buffer
            (setq default-directory (file-name-as-directory gone))
            (with-timeout (10) (while (eq result 'pending)
                                 (accept-process-output nil 0.05))))
          (should (equal result (expand-file-name "~/"))))
      (delete-process server)
      (when (file-directory-p gone) (delete-directory gone)))))

(ert-deftest simple-extras-test-call-when-reachable ()
  "Call the function with its arguments only when the host answers."
  (let* ((server (simple-extras-test--server
                  "HTTP/1.1 401 Unauthorized\r\nContent-Length: 0\r\n\r\n"))
         (url (simple-extras-test--server-url server))
         (got 'none))
    (unwind-protect
        (progn
          (simple-extras-call-when-reachable url (lambda (&rest args) (setq got args)) 1 2)
          (with-timeout (10) (while (eq got 'none) (accept-process-output nil 0.05)))
          (should (equal got '(1 2)))
          (delete-process server)
          (setq got 'none)
          (let ((probe (simple-extras-call-when-reachable
                        url (lambda (&rest _) (setq got 'called)))))
            (with-timeout (10) (while (process-live-p probe) (accept-process-output nil 0.05)))
            (accept-process-output nil 0.1))
          (should (eq got 'none)))
      (delete-process server))))

;;;; Stuck process-filter flag

(defvar simple-extras-test--filter-flag-directory nil
  "Temporary directory that holds the module built for these tests.")

(defmacro simple-extras-test--with-filter-flag (&rest body)
  "Run BODY with the process-filter flag module loaded, and clear the flag after.
Skip the test where the module cannot be built."
  (declare (indent 0) (debug t))
  `(progn
     (skip-unless (and (eq system-type 'darwin)
                       (fboundp 'module-load)
                       (executable-find "cc")))
     (let ((simple-extras-filter-flag-directory
            (or simple-extras-test--filter-flag-directory
                (setq simple-extras-test--filter-flag-directory
                      (make-temp-file "filter-flag-test" t))))
           (simple-extras-filter-flag-resets 0))
       (should (simple-extras-filter-flag-load))
       (unwind-protect
           (progn ,@body)
         (simple-extras-filter-flag-reset)))))

(defun simple-extras-test--leave-filter-by-throw ()
  "Leave a process filter by a throw, which is what leaves the flag stuck."
  (string-match "x" "x")
  (let (process)
    (catch 'simple-extras-test--escape
      (setq process (make-process
                     :name "escape" :command '("echo" "hi")
                     :connection-type 'pipe :sentinel #'ignore
                     :filter (lambda (&rest _)
                               (throw 'simple-extras-test--escape nil))))
      (with-timeout (10) (while (accept-process-output process 1))))
    (with-timeout (10)
      (while (process-live-p process) (accept-process-output nil 0.05)))))

(defun simple-extras-test--in-filter (function)
  "Return the value of FUNCTION called from inside a process filter."
  (let* ((value 'pending)
         (process (make-process
                   :name "inside" :command '("echo" "hi")
                   :connection-type 'pipe :sentinel #'ignore
                   :filter (lambda (&rest _) (setq value (funcall function))))))
    (with-timeout (10)
      (while (eq value 'pending) (accept-process-output process 0.05)))
    (with-timeout (10)
      (while (process-live-p process) (accept-process-output nil 0.05)))
    value))

(defun simple-extras-test--match-data-survives-sentinel-p ()
  "Return non-nil if match data set now is intact after a sentinel has run.
The sentinel only records that it ran, and no other process or timer is
served meanwhile, so only Emacs itself can have replaced the match data."
  (string-match "\\(m\\)\\(a\\)\\(t\\)\\(c\\)\\(h\\)" "--match")
  (let* ((before (match-data))
         (ran nil)
         (process (make-process
                   :name "idle" :command '("true")
                   :connection-type 'pipe :filter #'ignore
                   :sentinel (lambda (&rest _) (setq ran t)))))
    (with-timeout (10)
      (while (not ran) (accept-process-output process 0.05 nil t)))
    (equal before (match-data))))

(ert-deftest simple-extras-test-filter-flag-is-read-from-c ()
  "The module reports the flag clear at top level and set inside a filter."
  (simple-extras-test--with-filter-flag
    (should-not (simple-extras-filter-flag-set-p))
    (should (eq t (simple-extras-test--in-filter
                   #'simple-extras-filter-flag-set-p)))
    (should-not (simple-extras-filter-flag-set-p))))

(ert-deftest simple-extras-test-filter-flag-sticks-after-a-throw ()
  "A filter left by a throw leaves the flag set and match data unprotected."
  (simple-extras-test--with-filter-flag
    (should (simple-extras-test--match-data-survives-sentinel-p))
    (simple-extras-test--leave-filter-by-throw)
    (should (simple-extras-filter-flag-set-p))
    (should-not (simple-extras-test--match-data-survives-sentinel-p))))

(ert-deftest simple-extras-test-filter-flag-clear-repairs-at-top-level ()
  "At top level, clearing removes the stuck flag once and protects match data."
  (simple-extras-test--with-filter-flag
    (simple-extras-test--leave-filter-by-throw)
    (cl-letf (((symbol-function 'simple-extras--filter-flag-at-top-level-p)
               #'always))
      (should (simple-extras-filter-flag-clear))
      (should-not (simple-extras-filter-flag-set-p))
      (should (= simple-extras-filter-flag-resets 1))
      (should (simple-extras-test--match-data-survives-sentinel-p))
      (should-not (simple-extras-filter-flag-clear))
      (should (= simple-extras-filter-flag-resets 1)))))

(ert-deftest simple-extras-test-filter-flag-clear-leaves-a-running-filter-alone ()
  "Inside a filter the flag is rightly set, and clearing does nothing."
  (simple-extras-test--with-filter-flag
    (should (equal '(nil t)
                   (simple-extras-test--in-filter
                    (lambda ()
                      (list (simple-extras-filter-flag-clear)
                            (simple-extras-filter-flag-set-p))))))
    (should (= simple-extras-filter-flag-resets 0))))

(ert-deftest simple-extras-test-filter-flag-clear-waits-for-top-level ()
  "Beneath any other Lisp frame, a stuck flag is left for the next check."
  (simple-extras-test--with-filter-flag
    (should-not (simple-extras--filter-flag-at-top-level-p))
    (simple-extras-test--leave-filter-by-throw)
    (should-not (simple-extras-filter-flag-clear))
    (should (simple-extras-filter-flag-set-p))))

(ert-deftest simple-extras-test-filter-flag-module-is-built-once ()
  "The module is compiled into the directory once and then reused."
  (simple-extras-test--with-filter-flag
    (let ((file (simple-extras--filter-flag-module)))
      (should (file-exists-p file))
      (should (file-in-directory-p file simple-extras-filter-flag-directory))
      (cl-letf (((symbol-function 'simple-extras--filter-flag-compile)
                 (lambda (&rest _) (error "Compiled twice"))))
        (should (equal file (simple-extras--filter-flag-module)))))))

(ert-deftest simple-extras-test-filter-flag-failed-load-warns ()
  "A module that cannot be built gives a warning and nil, not an error."
  (let ((warnings nil))
    (cl-letf (((symbol-function 'simple-extras--filter-flag-module)
               (lambda () (error "No compiler")))
              ((symbol-function 'display-warning)
               (lambda (_type message &rest _) (push message warnings))))
      (should-not (simple-extras--filter-flag-try-load))
      (should (equal (length warnings) 1))
      (should (string-match-p "No compiler" (car warnings))))))

(ert-deftest simple-extras-test-filter-flag-mode-installs-and-removes-its-checks ()
  "The mode adds the hook and one timer, and removes both when turned off.
The timer repeats without waiting for Emacs to be idle."
  (simple-extras-test--with-filter-flag
    (let ((pre-command-hook nil)
          (timer-list nil)
          (timer-idle-list nil)
          (simple-extras--filter-flag-timer nil)
          (simple-extras-filter-flag-mode nil))
      (simple-extras-filter-flag-mode 1)
      (simple-extras-filter-flag-mode 1)
      (should simple-extras-filter-flag-mode)
      (should (equal pre-command-hook '(simple-extras-filter-flag-clear)))
      (should (equal timer-list (list simple-extras--filter-flag-timer)))
      (should-not timer-idle-list)
      (should (equal (timer--repeat-delay simple-extras--filter-flag-timer)
                     simple-extras-filter-flag-interval))
      (simple-extras-filter-flag-mode -1)
      (should-not pre-command-hook)
      (should-not timer-list)
      (should-not simple-extras--filter-flag-timer))))

(ert-deftest simple-extras-test-filter-flag-mode-stays-off-without-the-module ()
  "When the module cannot be loaded the mode installs nothing and is off."
  (let ((pre-command-hook nil)
        (timer-list nil)
        (simple-extras--filter-flag-timer nil)
        (simple-extras-filter-flag-mode nil))
    (cl-letf (((symbol-function 'simple-extras-filter-flag-load) #'ignore))
      (simple-extras-filter-flag-mode 1)
      (should-not simple-extras-filter-flag-mode)
      (should-not pre-command-hook)
      (should-not timer-list))))

;;;; Scheduled jobs

(ert-deftest simple-extras-test-run-scheduled-job-returns-value ()
  "A scheduled job that succeeds returns its value and records nothing."
  (simple-extras-test--with-scheduled-jobs (_log _exit)
    (should (equal (simple-extras-run-scheduled-job #'+ 1 2) 3))
    (should-not (simple-extras-test--recorded))))

(ert-deftest simple-extras-test-run-scheduled-job-records-failures ()
  "Errors and quits are recorded, one line each, readable only by the user."
  (simple-extras-test--with-scheduled-jobs (log _exit)
    (cl-letf (((symbol-function 'simple-extras-test--failing-job)
               (lambda () (error "Remote «rejected»\nthe push \x3fff80")))
              ((symbol-function 'simple-extras-test--quitting-job)
               (lambda () (signal 'quit nil))))
      (let ((debug-on-error t)
            (simple-extras-scheduled-job-immediate t))
        (should-not (simple-extras-run-scheduled-job 'simple-extras-test--failing-job))
        (should-not (simple-extras-run-scheduled-job 'simple-extras-test--quitting-job))))
    (should (equal (simple-extras-test--recorded)
                   '(("simple-extras-test--failing-job" "Remote «rejected»\nthe push ?")
                     ("simple-extras-test--quitting-job" "Quit"))))
    (should (= #o600 (file-modes simple-extras-scheduled-job-failures-file)))
    (should-not simple-extras--scheduled-job-unrecorded)
    (should (equal (simple-extras-test--log-contents log) ""))))

(ert-deftest simple-extras-test-scheduled-jobs-heartbeat ()
  "The heartbeat is sent although a failure was recorded."
  (simple-extras-test--with-scheduled-jobs (log exit)
    (simple-extras-scheduled-job-failed 'some-job '(error "boom") t)
    (should (simple-extras-test--await #'simple-extras-scheduled-jobs-heartbeat))
    (should (equal (simple-extras-test--log-contents log)
                   "ARGS send emacs-scheduled-jobs\n"))
    (with-temp-file exit (insert "1"))
    (should-not (simple-extras-test--await #'simple-extras-scheduled-jobs-heartbeat))))

(ert-deftest simple-extras-test-scheduled-jobs-heartbeat-missing-program ()
  "A missing alert program is a heartbeat not sent, not an error."
  (simple-extras-test--with-scheduled-jobs (_log _exit)
    (let ((simple-extras-scheduled-job-alert-program "/nonexistent/alert"))
      (should-not (simple-extras-test--await #'simple-extras-scheduled-jobs-heartbeat)))))

(ert-deftest simple-extras-test-scheduled-jobs-heartbeat-withheld-after-lost-failure ()
  "A failure that could not be recorded withholds the next heartbeat only."
  (simple-extras-test--with-scheduled-jobs (log _exit)
    (let ((simple-extras-scheduled-job-failures-file "/dev/null/failures.jsonl"))
      (simple-extras-scheduled-job-failed 'some-job '(error "boom") t))
    (should simple-extras--scheduled-job-unrecorded)
    (should-not (simple-extras-test--await #'simple-extras-scheduled-jobs-heartbeat))
    (should (equal (simple-extras-test--log-contents log) ""))
    (should (simple-extras-test--await #'simple-extras-scheduled-jobs-heartbeat))))

(ert-deftest simple-extras-test-call-verbosely-in-background-reports-failure ()
  "A failed midnight step is reported through the scheduled-job route."
  (simple-extras-test--with-scheduled-jobs (_log _exit)
    (cl-letf (((symbol-function 'simple-extras-test--midnight-step)
               (lambda () (error "boom"))))
      (simple-extras-call-verbosely-in-background 'simple-extras-test--midnight-step))
    (should (equal (simple-extras-test--recorded)
                   '(("simple-extras-test--midnight-step" "boom"))))))

(defun simple-extras-test--fail-at (time job &optional text)
  "Report that JOB failed with TEXT, or \"boom\", at TIME in seconds."
  (cl-letf (((symbol-function 'float-time) (lambda (&optional _) time)))
    (simple-extras-scheduled-job-failed job (list 'error (or text "boom")))))

(defun simple-extras-test--streak-text (count first last text)
  "Return the record of COUNT failures from FIRST to LAST, ending with TEXT."
  (format "failed %d times from %s to %s; last error: %s" count
          (format-time-string "%F %R" first) (format-time-string "%F %R" last) text))

(ert-deftest simple-extras-test-scheduled-job-single-failure-not-reported ()
  "A scheduled job that fails once and not again is echoed, not recorded."
  (simple-extras-test--with-scheduled-jobs (_log _exit)
    (let (messages)
      (cl-letf (((symbol-function 'simple-extras-test--blip)
                 (lambda () (error "Connection reset by peer")))
                ((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (push (apply #'format-message format-string args) messages))))
        (should-not (simple-extras-run-scheduled-job 'simple-extras-test--blip)))
      (should (member "simple-extras-test--blip failed: Connection reset by peer"
                      messages)))
    (should-not (simple-extras-test--recorded))))

(ert-deftest simple-extras-test-scheduled-job-streak-reported-after-an-hour ()
  "A failure streak is recorded once it spans an hour, with its count."
  (simple-extras-test--with-scheduled-jobs (_log _exit)
    (let ((start 1800000000.0))
      (simple-extras-test--fail-at start 'sync)
      (simple-extras-test--fail-at (+ start 1800) 'sync)
      (simple-extras-test--fail-at (+ start 3599) 'sync)
      (should-not (simple-extras-test--recorded))
      (simple-extras-test--fail-at (+ start 3600) 'sync "SSL_ERROR_SYSCALL")
      (should (equal (simple-extras-test--recorded)
                     `(("sync" ,(simple-extras-test--streak-text
                                 4 start (+ start 3600) "SSL_ERROR_SYSCALL"))))))))

(ert-deftest simple-extras-test-scheduled-job-streak-reminder-after-a-day ()
  "A recorded streak is recorded again only after another day of failures."
  (simple-extras-test--with-scheduled-jobs (_log _exit)
    (let* ((start 1800000000.0)
           (reported (+ start 3600)))
      (dotimes (i 3)
        (simple-extras-test--fail-at (+ start (* i 1800)) 'sync))
      (cl-loop for time from (+ reported 1800) below (+ reported 86400) by 1800
               do (simple-extras-test--fail-at time 'sync))
      (should (= 1 (length (simple-extras-test--recorded))))
      (simple-extras-test--fail-at (+ reported 86400) 'sync)
      (should (equal (cdr (simple-extras-test--recorded))
                     `(("sync" ,(simple-extras-test--streak-text
                                 51 start (+ reported 86400) "boom"))))))))

(ert-deftest simple-extras-test-scheduled-job-gap-starts-new-streak ()
  "A failure more than two hours after the previous one starts a new streak."
  (simple-extras-test--with-scheduled-jobs (_log _exit)
    (let* ((start 1800000000.0)
           (restart (+ start 3000 7201)))
      (simple-extras-test--fail-at start 'sync)
      (simple-extras-test--fail-at (+ start 3000) 'sync)
      (simple-extras-test--fail-at restart 'sync)
      (simple-extras-test--fail-at (+ restart 3599) 'sync)
      (should-not (simple-extras-test--recorded))
      (simple-extras-test--fail-at (+ restart 3600) 'sync)
      (should (equal (simple-extras-test--recorded)
                     `(("sync" ,(simple-extras-test--streak-text
                                 3 restart (+ restart 3600) "boom"))))))))

(ert-deftest simple-extras-test-scheduled-job-immediate-saved-for-later-failure ()
  "A failure reported later under a midnight step skips the grace period."
  (simple-extras-test--with-scheduled-jobs (_log _exit)
    (let (job immediate)
      (cl-letf (((symbol-function 'simple-extras-test--async-step)
                 (lambda ()
                   (setq job simple-extras-scheduled-job-current
                         immediate simple-extras-scheduled-job-immediate))))
        (simple-extras-call-verbosely-in-background 'simple-extras-test--async-step))
      (should-not simple-extras-scheduled-job-immediate)
      (simple-extras-scheduled-job-failed job '(error "exit 1") immediate)
      (should (equal (simple-extras-test--recorded)
                     '(("simple-extras-test--async-step" "exit 1")))))))

(ert-deftest simple-extras-test-scheduled-job-immediate-jobs-skip-grace ()
  "A job in `simple-extras-scheduled-job-immediate-jobs' is recorded at once."
  (simple-extras-test--with-scheduled-jobs (_log _exit)
    (let ((simple-extras-scheduled-job-immediate-jobs '(hourly-pull)))
      (simple-extras-test--fail-at 1800000000.0 'hourly-pull)
      (simple-extras-test--fail-at 1800000000.0 'other-job))
    (should (equal (simple-extras-test--recorded) '(("hourly-pull" "boom"))))))

(ert-deftest simple-extras-test-scheduled-job-failed-at-once ()
  "A failure hook connected through the at-once variant skips the grace period."
  (simple-extras-test--with-scheduled-jobs (_log _exit)
    (simple-extras-scheduled-job-failed-at-once 'protean-doctor '(error "stuck"))
    (should (equal (simple-extras-test--recorded) '(("protean-doctor" "stuck"))))))

(ert-deftest simple-extras-test-scheduled-job-current-names-the-running-job ()
  "While a scheduled job runs, `simple-extras-scheduled-job-current' names it."
  (simple-extras-test--with-scheduled-jobs (_log _exit)
    (let (seen)
      (cl-letf (((symbol-function 'simple-extras-test--job)
                 (lambda () (push simple-extras-scheduled-job-current seen))))
        (simple-extras-run-scheduled-job 'simple-extras-test--job)
        (simple-extras-call-verbosely-in-background 'simple-extras-test--job))
      (should (equal seen '(simple-extras-test--job simple-extras-test--job)))
      (should-not simple-extras-scheduled-job-current))))

(ert-deftest simple-extras-test-call-when-reachable-keys-on-arguments ()
  "Calls that differ only in their arguments each get their own probe."
  (let* ((server (simple-extras-test--server
                  "HTTP/1.1 204 No Content\r\nContent-Length: 0\r\n\r\n"))
         (url (simple-extras-test--server-url server))
         (got nil))
    (unwind-protect
        (let ((fn (lambda (arg) (push arg got))))
          (should (simple-extras-call-when-reachable url fn 'a))
          (should (simple-extras-call-when-reachable url fn 'b))
          (with-timeout (10) (while (< (length got) 2) (accept-process-output nil 0.05)))
          (should (equal (sort got #'string<) '(a b))))
      (delete-process server))))

(provide 'simple-extras-test)
;;; simple-extras-test.el ends here
