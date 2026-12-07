;;; use-package-extras.el --- Extensions for use-package -*- lexical-binding: t -*-

;; Copyright (C) 2026

;; Author: Pablo Stafforini
;; URL: https://github.com/benthamite/dotfiles/tree/master/emacs/extras/use-package-extras.el
;; Version: 0.3
;; Package-Requires: ((use-package))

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

;; Extensions for `use-package'.

;;; Code:

(require 'use-package)
(require 'cl-lib)

(defvar init-file-user-init)

;;;; User options

(defcustom use-package-extras-custom-macros
  '(use-package use-feature use-personal-package)
  "Macros whose `:custom' items configure user options in the init file."
  :type '(repeat symbol)
  :group 'use-package)

;;;; Variables

(defvar use-package-extras--startup-forms nil
  "The option forms of the init file Emacs started with.
An alist as `use-package-extras-configured-forms' returns.
Recorded by `use-package-extras-record-startup-forms'.")

(defvar use-package-extras--reported-forms nil
  "The stale option forms found by the last report.
An alist as `use-package-extras-configured-forms' returns.  A form in it
has had its warning, so it gets no other one while it stays stale.")

;;;; Functions

;; github.com/raxod502/radian/blob/develop/emacs/radian.el
(defmacro use-feature (name &rest args)
  "Like `use-package' but accounting for asynchronous installation.
NAME and ARGS as in `use-package'."
  (declare (indent defun))
  `(use-package ,name
     :ensure nil
     ,@args))

;; From Gonçalo Santos (github.com/weirdNox/dotfiles/blob/master/config/.config/emacs/config.org#helpers)
(defmacro lambda! (&rest body)
  "Return a lambda function with BODY."
  (declare (doc-string 1))
  `(lambda () (interactive) ,@body))

;; systemcrafters.net/emacs-from-scratch/cut-start-up-time-in-half/#letrsquos-find-out-how-long-itrsquos-taking
(defun use-package-extras-display-startup-time ()
  "Display the time it took to load Emacs and the number of garbage collections."
  (message "Emacs loaded in %s with %d garbage collections."
           (format "%.2f seconds"
                   (float-time
                    (time-subtract after-init-time before-init-time)))
           gcs-done))

;;;;; Options whose configuration changed since it was applied

(defun use-package-extras-record-startup-forms ()
  "Record the option forms of the init file Emacs is starting with.
Call this while the init file loads, before it is tangled again."
  (when user-init-file
    (setq use-package-extras--startup-forms
          (use-package-extras-configured-forms user-init-file))))

(defun use-package-extras-report-stale-options ()
  "Warn about options whose configuration changed but was not reapplied.
Meant for `init-post-build-hook'.  Act only when the profile just built is
the running one, whose tangled init file is `init-file-user-init'.  Each
option is named in *Messages* after every build, and in a warning only the
first time its changed form is found: its form in the freshly tangled init
file differs from the one the running Emacs applied, so its value is the old
one until the form is evaluated again or Emacs restarts."
  (when (and (bound-and-true-p init-file-user-init) user-init-file
             (file-equal-p init-file-user-init user-init-file))
    (let* ((stale (use-package-extras--stale-forms
                   init-file-user-init use-package-extras--startup-forms))
           (new (cl-set-difference stale use-package-extras--reported-forms
                                   :test #'equal)))
      (setq use-package-extras--reported-forms stale)
      (when stale
        (let ((inhibit-message t))
          (message "use-package-extras: %s"
                   (use-package-extras--stale-text stale))))
      (when new
        (display-warning 'use-package-extras
                         (use-package-extras--stale-text new) :warning)))))

(defun use-package-extras--stale-text (forms)
  "Return the text that reports the options of the stale FORMS."
  (format "Configuration changed but not applied in this Emacs: %s.  Evaluate their forms again or restart Emacs"
          (mapconcat #'symbol-name (use-package-extras--form-options forms)
                     ", ")))

(defun use-package-extras-stale-options (file startup-forms)
  "Return the options whose configuration in FILE changed but was not applied.
STARTUP-FORMS is what `use-package-extras-configured-forms' returned for the
init file Emacs started with.  A form in FILE has changed when it differs from
the form STARTUP-FORMS has for the same option and kind, or STARTUP-FORMS has
none.  A changed form was applied if it is a constant and the option has that
value, however it was set.  A changed `:custom' form was also applied if it
equals the form recorded in the option's `use-package' theme, which evaluating
its block again updates.  Any other changed `setopt' or
`customize-set-variable' form leaves no record, so it counts as not applied.
Nothing is evaluated."
  (use-package-extras--form-options
   (use-package-extras--stale-forms file startup-forms)))

(defun use-package-extras--form-options (forms)
  "Return the options FORMS configure, each once, in order.
FORMS is an alist as `use-package-extras-configured-forms' returns."
  (seq-uniq (mapcar #'caar forms)))

(defun use-package-extras--stale-forms (file startup-forms)
  "Return the entries of FILE whose form changed but was not applied.
STARTUP-FORMS and the test are those of `use-package-extras-stale-options'."
  (let (stale)
    (pcase-dolist (`(,key . ,form) (use-package-extras-configured-forms file))
      (let ((startup (assoc key startup-forms))
            (theme (and (eq (cdr key) :custom)
                        (assq 'use-package (get (car key) 'theme-value)))))
        (unless (or (and startup (equal (cdr startup) form))
                    (and theme (equal (cadr theme) form))
                    (use-package-extras--constant-applied-p (car key) form))
          (push (cons key form) stale))))
    (nreverse stale)))

(defun use-package-extras--constant-applied-p (option form)
  "Return non-nil if FORM is a constant and OPTION's default value equals it."
  (and (default-boundp option)
       (pcase form
         (`(quote ,value) (equal (default-value option) value))
         ((or 'nil 't (pred keywordp) (and (pred atom) (pred (not symbolp))))
          (equal (default-value option) form)))))

(defun use-package-extras-configured-forms (file)
  "Return an alist of ((OPTION . KIND) . FORM) for the options FILE configures.
KIND is `:custom' for the `:custom' items of `use-package-extras-custom-macros'
and `setopt' for the pairs of `setopt' and the forms of
`customize-set-variable', read at any depth.  When FILE configures an option
twice the same way, the later form wins, in the later place, as when it is
loaded."
  (let (forms)
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (condition-case nil
          (while t
            (dolist (item (use-package-extras--option-forms
                           (read (current-buffer))))
              (setq forms (cons item (cl-remove (car item) forms
                                                :key #'car :test #'equal)))))
        (end-of-file nil)))
    (nreverse forms)))

(defun use-package-extras--option-forms (form)
  "Return the ((OPTION . KIND) . FORM) entries configured in FORM, in order."
  (when (and (consp form) (proper-list-p form))
    (append
     (pcase form
       (`(,(pred (lambda (head) (memq head use-package-extras-custom-macros)))
          . ,_)
        (use-package-extras--tag :custom (use-package-extras--custom-items form)))
       (`(setopt . ,pairs)
        (use-package-extras--tag 'setopt (use-package-extras--setopt-pairs pairs)))
       (`(customize-set-variable (quote ,(and option (pred symbolp))) ,value . ,_)
        (use-package-extras--tag 'setopt (list (cons option value)))))
     (mapcan #'use-package-extras--option-forms form))))

(defun use-package-extras--tag (kind items)
  "Return ITEMS, pairs of (OPTION . FORM), with KIND added to each key."
  (mapcar (lambda (item) (cons (cons (car item) kind) (cdr item))) items))

(defun use-package-extras--custom-items (form)
  "Return the (OPTION . FORM) pairs in the `:custom' sections of FORM."
  (let ((rest form)
        items)
    (while (setq rest (cdr (memq :custom rest)))
      (while (and rest (not (keywordp (car rest))))
        (let ((item (car rest)))
          (when (and (consp item) (symbolp (car item)) (consp (cdr item)))
            (push (cons (car item) (cadr item)) items)))
        (setq rest (cdr rest))))
    (nreverse items)))

(defun use-package-extras--setopt-pairs (pairs)
  "Return the (OPTION . FORM) pairs of the `setopt' arguments PAIRS."
  (let (items)
    (while (and (consp pairs) (consp (cdr pairs)))
      (when (symbolp (car pairs))
        (push (cons (car pairs) (cadr pairs)) items))
      (setq pairs (cddr pairs)))
    (nreverse items)))

(provide 'use-package-extras)
;;; use-package-extras.el ends here

