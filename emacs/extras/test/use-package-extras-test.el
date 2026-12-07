;;; use-package-extras-test.el --- Tests for use-package-extras -*- lexical-binding: t -*-

;; Tests for use-feature and lambda! macros
;; in use-package-extras.el.

;;; Code:

(require 'ert)
(require 'use-package-extras)

(defvar init-file-user-init)

;;;; use-feature macro

(ert-deftest use-package-extras-test-use-feature-expands-with-ensure-nil ()
  "Use-feature expands to use-package with :ensure nil."
  (let ((expansion (macroexpand-1 '(use-feature test-pkg :init (message "hi")))))
    (should (eq (car expansion) 'use-package))
    (should (eq (cadr expansion) 'test-pkg))
    (should (memq :ensure (cddr expansion)))
    (let ((ensure-pos (cl-position :ensure (cddr expansion))))
      (should (eq (nth (1+ ensure-pos) (cddr expansion)) nil)))))

(ert-deftest use-package-extras-test-use-feature-passes-args ()
  "Use-feature passes additional arguments to use-package."
  (let ((expansion (macroexpand-1 '(use-feature test-pkg :defer t))))
    (should (memq :defer (cddr expansion)))))

(ert-deftest use-package-extras-test-use-feature-no-extra-args ()
  "Use-feature works with no extra arguments."
  (let ((expansion (macroexpand-1 '(use-feature test-pkg))))
    (should (eq (car expansion) 'use-package))
    (should (eq (cadr expansion) 'test-pkg))
    (should (memq :ensure (cddr expansion)))))

;;;; lambda! macro

(ert-deftest use-package-extras-test-lambda-bang-creates-interactive-lambda ()
  "Lambda! expands to an interactive lambda."
  (let ((expansion (macroexpand-1 '(lambda! (message "hi")))))
    (should (eq (car expansion) 'lambda))
    (should (equal (cadr expansion) '()))
    (should (equal (caddr expansion) '(interactive)))
    (should (equal (cadddr expansion) '(message "hi")))))

(ert-deftest use-package-extras-test-lambda-bang-callable ()
  "Lambda! produces a callable function."
  (let ((fn (lambda! (+ 1 2))))
    (should (functionp fn))
    (should (= (funcall fn) 3))))

(ert-deftest use-package-extras-test-lambda-bang-multiple-body-forms ()
  "Lambda! handles multiple body forms."
  (let ((fn (lambda! (setq test-var-1 1) (setq test-var-2 2) (+ test-var-1 test-var-2))))
    (should (functionp fn))
    (should (= (funcall fn) 3))))

;;;; Options whose configuration changed since it was applied

(defmacro use-package-extras-test--with-init (source &rest body)
  "Run BODY with `init-file' bound to a temporary file holding SOURCE.
The options the tests use are cleared afterwards."
  (declare (indent 1))
  `(let ((init-file (make-temp-file "use-package-extras-init" nil ".el" ,source)))
     (unwind-protect (progn ,@body)
       (delete-file init-file)
       (dolist (option '(upe-test-a upe-test-b upe-test-c))
         (setplist option nil)))))

(ert-deftest use-package-extras-test-configured-forms-reads-custom-and-setopt ()
  "Read `:custom' items, `setopt' pairs and `customize-set-variable' forms.\nAn option configured twice keeps its later form, in its later place."
  (use-package-extras-test--with-init
      "(use-package foo :after bar :custom (upe-test-a (list \"x\") \"Doc.\") (upe-test-b 1) :config (setopt upe-test-c 'z))
(use-feature baz :custom (upe-test-b 2))
(customize-set-variable 'upe-test-d \"d\")"
    (should (equal (use-package-extras-configured-forms init-file)
                   '(((upe-test-a . :custom) . (list "x"))
                     ((upe-test-c . setopt) . 'z)
                     ((upe-test-b . :custom) . 2)
                     ((upe-test-d . setopt) . "d"))))))

(ert-deftest use-package-extras-test-stale-options-names-changed-custom ()
  "Name an option whose `:custom' form changed since use-package applied it.
The form use-package applied is the one in its `use-package' theme."
  (use-package-extras-test--with-init
      "(use-package foo :custom (upe-test-a (list \"new\")) (upe-test-b 'same))"
    (put 'upe-test-a 'theme-value '((use-package (list "old"))))
    (put 'upe-test-b 'theme-value '((use-package 'same)))
    (should (equal (use-package-extras-stale-options init-file nil)
                   '(upe-test-a)))
    (put 'upe-test-a 'theme-value '((use-package (list "new"))))
    (should-not (use-package-extras-stale-options init-file nil))))

(ert-deftest use-package-extras-test-stale-options-uses-startup-forms ()
  "Compare a `setopt' form, which leaves no record, with the startup one.
An option configured only since startup is named too."
  (use-package-extras-test--with-init
      "(setopt upe-test-a 2 upe-test-b 'same upe-test-c 3)"
    (let ((startup '(((upe-test-a . setopt) . 1)
                     ((upe-test-b . setopt) . 'same))))
      (should (equal (use-package-extras-stale-options init-file startup)
                     '(upe-test-a upe-test-c))))))

(ert-deftest use-package-extras-test-stale-options-ignores-unchanged-forms ()
  "Leave out an option whose form has not changed since startup.
That holds even when its `use-package' theme records another form, as when
a later block configuring it has not run yet, and a `setopt' of an option
does not stand for its `:custom' form."
  (use-package-extras-test--with-init
      "(use-package foo :custom (upe-test-a 'first))
(use-package bar :after baz :custom (upe-test-a 'second) :config (setopt upe-test-a 'third))"
    (put 'upe-test-a 'theme-value '((use-package 'first)))
    (let ((startup (use-package-extras-configured-forms init-file)))
      (should-not (use-package-extras-stale-options init-file startup)))))

(ert-deftest use-package-extras-test-stale-options-accepts-a-value-set-by-hand ()
  "Leave out an option that already has the constant its changed form gives.
That holds although its `use-package' theme still records the old form.  A
form that is no constant is not evaluated, so its option is still named."
  (use-package-extras-test--with-init
      "(use-package foo :custom (upe-test-a \"new\") (upe-test-b '(1 2)) (upe-test-c (list 1)))"
    (put 'upe-test-a 'theme-value '((use-package "old")))
    (unwind-protect
        (progn
          (set-default 'upe-test-a "old")
          (set-default 'upe-test-b '(1 2))
          (set-default 'upe-test-c '(1))
          (should (equal (use-package-extras-stale-options init-file nil)
                         '(upe-test-a upe-test-c)))
          (set-default 'upe-test-a "new")
          (should (equal (use-package-extras-stale-options init-file nil)
                         '(upe-test-c))))
      (mapc #'makunbound '(upe-test-a upe-test-b upe-test-c)))))

(ert-deftest use-package-extras-test-report-stale-options-warns-once-per-change ()
  "Warn once about a stale form, however many builds follow.
Another change to the option, or another stale option, warns again."
  (use-package-extras-test--with-init
      "(use-package foo :custom (upe-test-a (list 1)))"
    (let ((warnings nil)
          (user-init-file init-file)
          (init-file-user-init init-file)
          (use-package-extras--startup-forms nil)
          (use-package-extras--reported-forms nil))
      (cl-letf (((symbol-function 'display-warning)
                 (lambda (_type message &rest _) (push message warnings)))
                ((symbol-function 'message) #'ignore))
        (dotimes (_ 3) (use-package-extras-report-stale-options))
        (should (= (length warnings) 1))
        (write-region "(use-package foo :custom (upe-test-a (list 1)) (upe-test-b (list 2)))"
                      nil init-file nil 'silent)
        (dotimes (_ 2) (use-package-extras-report-stale-options))
        (should (= (length warnings) 2))
        (should (string-match-p "upe-test-b" (car warnings)))
        (should-not (string-match-p "upe-test-a" (car warnings)))
        (write-region "(use-package foo :custom (upe-test-a (list 3)) (upe-test-b (list 2)))"
                      nil init-file nil 'silent)
        (use-package-extras-report-stale-options)
        (should (= (length warnings) 3))
        (should (string-match-p "upe-test-a" (car warnings)))))))

(ert-deftest use-package-extras-test-report-stale-options-after-build ()
  "After a build of the running profile, warn about each stale option.
A build of another profile reports nothing."
  (use-package-extras-test--with-init
      "(use-package foo :custom (upe-test-a \"new\"))"
    (put 'upe-test-a 'theme-value '((use-package "old")))
    (let ((warnings nil)
          (use-package-extras--startup-forms nil)
          (use-package-extras--reported-forms nil))
      (cl-letf (((symbol-function 'display-warning)
                 (lambda (_type message &rest _) (push message warnings)))
                ((symbol-function 'message) #'ignore))
        (let ((user-init-file init-file)
              (init-file-user-init init-file))
          (use-package-extras-report-stale-options))
        (should (string-match-p "upe-test-a" (car warnings)))
        (setq warnings nil)
        (let ((user-init-file "/elsewhere/init.el")
              (init-file-user-init init-file))
          (use-package-extras-report-stale-options))
        (should-not warnings)))))

(provide 'use-package-extras-test)
;;; use-package-extras-test.el ends here
