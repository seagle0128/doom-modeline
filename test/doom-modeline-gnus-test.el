;;; doom-modeline-gnus-test.el --- Tests for the gnus exclusion option -*- lexical-binding: t; -*-

;; Copyright (C) 2018-2026 Vincent Zhang

;; Author: Vincent Zhang <seagle0128@gmail.com>
;; Homepage: https://github.com/seagle0128/doom-modeline

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;;  Tests for `doom-modeline-gnus-excluded-groups', which accepts either a
;;  list of group names or a predicate.  gnus is not a test dependency, so
;;  `gnus-newsrc-alist' and `gnus-group-unread' are stubbed with `cl-letf'.
;;
;;  Run with:
;;    emacs -Q --batch -L . -l test/doom-modeline-gnus-test.el \
;;      -f ert-run-tests-batch-and-exit
;;
;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'seq)
(require 'doom-modeline-core)
(require 'doom-modeline-segments)

;; gnus is not a dependency; declare the variables we bind so `let' is dynamic.
(defvar gnus-newsrc-alist)

(defun doom-modeline-gnus-test--exclude-all (_group) t)


;;; The exclusion helper in isolation

(ert-deftest doom-modeline-gnus/excluded-nil-default ()
  "With the default nil, no group is excluded."
  (let ((doom-modeline-gnus-excluded-groups nil))
    (should-not (doom-modeline--gnus-group-excluded-p "any.group"))))

(ert-deftest doom-modeline-gnus/excluded-by-list ()
  "A list excludes exactly its members, compared with `equal'."
  (let ((doom-modeline-gnus-excluded-groups '("a.group" "b.group")))
    (should (doom-modeline--gnus-group-excluded-p "a.group"))
    (should (doom-modeline--gnus-group-excluded-p "b.group"))
    (should-not (doom-modeline--gnus-group-excluded-p "c.group"))))

(ert-deftest doom-modeline-gnus/excluded-by-predicate ()
  "A predicate's non-nil return excludes the group."
  (let ((doom-modeline-gnus-excluded-groups
         (lambda (group) (string-prefix-p "nntp" group))))
    (should (doom-modeline--gnus-group-excluded-p "nntp+gmane.emacs.help"))
    (should-not (doom-modeline--gnus-group-excluded-p "nnimap+mail:personal"))))

(ert-deftest doom-modeline-gnus/predicate-receives-group-name ()
  "The predicate is called with exactly one argument: the group string."
  (let* ((seen (list nil))
         (doom-modeline-gnus-excluded-groups
          (lambda (group) (setcar seen group) nil)))
    (doom-modeline--gnus-group-excluded-p "the.group")
    (should (equal (car seen) "the.group"))))

(ert-deftest doom-modeline-gnus/whitelist-predicate ()
  "A whitelist expressed as a predicate keeps only the named groups."
  (let* ((keep '("important.group" "nnimap+mail:personal"))
         (doom-modeline-gnus-excluded-groups
          (lambda (group) (not (member group keep)))))
    (should-not (doom-modeline--gnus-group-excluded-p "important.group"))
    (should (doom-modeline--gnus-group-excluded-p "nntp+gmane.emacs.help"))))

(ert-deftest doom-modeline-gnus/regex-predicate ()
  "A regex predicate excludes matching groups."
  (let ((doom-modeline-gnus-excluded-groups
         (lambda (group) (string-match-p "^nntp" group))))
    (should (doom-modeline--gnus-group-excluded-p "nntp+gmane.emacs.bugs"))
    (should-not (doom-modeline--gnus-group-excluded-p "nnimap+mail:inbox"))))

(ert-deftest doom-modeline-gnus/function-symbol ()
  "A named function works as well as an anonymous lambda."
  (let ((doom-modeline-gnus-excluded-groups 'doom-modeline-gnus-test--exclude-all))
    (should (doom-modeline--gnus-group-excluded-p "whatever"))))


;;; The full update path (cache value)

(defmacro doom-modeline-gnus-test--with-groups (groups unread-alist &rest body)
  "Evaluate BODY with GROUPS as `gnus-newsrc-alist' and UNREAD-ALIST
mapping group names to their unread counts.  gnus functions are stubbed."
  (declare (indent 2))
  `(let ((doom-modeline-gnus t)
         (doom-modeline--gnus-started t)
         (doom-modeline--gnus-unread-mail 0)
         (gnus-newsrc-alist ,groups))
     (cl-letf (((symbol-function 'gnus-group-unread)
                (lambda (group) (alist-get group ,unread-alist 0 nil #'equal))))
       ,@body)))

(ert-deftest doom-modeline-gnus/count-all-by-default ()
  "With no exclusion, all positive unread counts are summed."
  (doom-modeline-gnus-test--with-groups
      '(("a.group") ("b.group") ("c.group"))
      '(("a.group" . 2) ("b.group" . 3) ("c.group" . 5))
    (let ((doom-modeline-gnus-excluded-groups nil))
      (doom-modeline-update-gnus-status)
      (should (= doom-modeline--gnus-unread-mail 10)))))

(ert-deftest doom-modeline-gnus/count-list-exclusion ()
  "A list exclusion removes its groups from the total."
  (doom-modeline-gnus-test--with-groups
      '(("a.group") ("b.group") ("c.group"))
      '(("a.group" . 2) ("b.group" . 3) ("c.group" . 5))
    (let ((doom-modeline-gnus-excluded-groups '("b.group")))
      (doom-modeline-update-gnus-status)
      (should (= doom-modeline--gnus-unread-mail 7)))))

(ert-deftest doom-modeline-gnus/count-predicate-exclusion ()
  "A predicate exclusion removes matching groups from the total."
  (doom-modeline-gnus-test--with-groups
      '(("important.group") ("nntp+gmane.emacs.help") ("nntp+gmane.emacs.bugs"))
      '(("important.group" . 4)
        ("nntp+gmane.emacs.help" . 6)
        ("nntp+gmane.emacs.bugs" . 9))
    (let ((doom-modeline-gnus-excluded-groups
           (lambda (group) (string-prefix-p "nntp" group))))
      (doom-modeline-update-gnus-status)
      (should (= doom-modeline--gnus-unread-mail 4)))))

(ert-deftest doom-modeline-gnus/count-whitelist-predicate ()
  "A whitelist predicate yields only the kept groups' counts."
  (doom-modeline-gnus-test--with-groups
      '(("important.group") ("noisy.group") ("other.group"))
      '(("important.group" . 4) ("noisy.group" . 6) ("other.group" . 9))
    (let ((doom-modeline-gnus-excluded-groups
           (lambda (group) (not (equal group "important.group")))))
      (doom-modeline-update-gnus-status)
      (should (= doom-modeline--gnus-unread-mail 4)))))

(ert-deftest doom-modeline-gnus/skips-nonpositive-and-nonnumeric ()
  "Non-numeric and zero/negative unread values are skipped regardless of option form."
  (doom-modeline-gnus-test--with-groups
      '(("a.group") ("b.group") ("c.group") ("d.group"))
      '(("a.group" . 3) ("b.group" . 0) ("c.group" . -2) ("d.group" . "12"))
    (let ((doom-modeline-gnus-excluded-groups
           (lambda (_group) nil)))
      (doom-modeline-update-gnus-status)
      (should (= doom-modeline--gnus-unread-mail 3)))))

(ert-deftest doom-modeline-gnus/runtime-switch-list-to-predicate ()
  "Changing the option from a list to a predicate takes effect on next update."
  (doom-modeline-gnus-test--with-groups
      '(("a.group") ("b.group"))
      '(("a.group" . 2) ("b.group" . 3))
    (let ((doom-modeline-gnus-excluded-groups '("a.group")))
      (doom-modeline-update-gnus-status)
      (should (= doom-modeline--gnus-unread-mail 3))
      (setq doom-modeline-gnus-excluded-groups
            (lambda (group) (equal group "b.group")))
      (doom-modeline-update-gnus-status)
      (should (= doom-modeline--gnus-unread-mail 2)))))

(provide 'doom-modeline-gnus-test)
;;; doom-modeline-gnus-test.el ends here
