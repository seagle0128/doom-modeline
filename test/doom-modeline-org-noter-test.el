;;; doom-modeline-org-noter-test.el --- Tests for the org-noter notes segment -*- lexical-binding: t; -*-

;; Copyright (C) 2018-2026 Vincent Zhang

;; Author: Vincent Zhang <seagle0128@gmail.com>
;; Homepage: https://github.com/seagle0128/doom-modeline

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;;  Tests for the `org-noter-notes' segment.  org-noter is not a test
;;  dependency, so its session accessor is stubbed with `cl-letf'.
;;
;;  Run with:
;;    emacs -Q --batch -L . -l test/doom-modeline-org-noter-test.el \
;;      -f ert-run-tests-batch-and-exit
;;
;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'doom-modeline-core)
(require 'doom-modeline-segments)


(defmacro doom-modeline-org-noter-test--with-notes (count &rest body)
  "Evaluate BODY in a buffer with an org-noter session holding COUNT notes.
The org-noter session accessor is stubbed; org-noter does not need to be
installed.  The segment cache and relevant options are reset."
  (declare (indent 1))
  `(with-temp-buffer
     (setq doom-modeline--org-noter-notes nil
           doom-modeline-org-noter-notes t
           doom-modeline--limited-width-p nil)
     (let ((org-noter--session 'dummy-session))
       (cl-letf (((symbol-function 'org-noter--session-num-notes-in-view)
                  (lambda (_session) ,count)))
         ,@body))))

(ert-deftest doom-modeline-org-noter/no-org-noter ()
  "No text when org-noter's accessor is unavailable or no session exists."
  (with-temp-buffer
    (setq doom-modeline--org-noter-notes nil
          doom-modeline-org-noter-notes t)
    ;; No accessor, no session.
    (should-not (doom-modeline-segment--org-noter-notes))
    (should-not (doom-modeline--org-noter-notes-text))))

(ert-deftest doom-modeline-org-noter/zero-notes ()
  "Render the singular-free zero form with the no-notes face."
  (doom-modeline-org-noter-test--with-notes 0
    (let ((text (doom-modeline-segment--org-noter-notes)))
      (should (stringp text))
      (should (string= text " 0 notes "))
      (should (eq (get-text-property 0 'face text)
                  'doom-modeline-org-noter-no-notes))
      (should (stringp (get-text-property 0 'help-echo text))))))

(ert-deftest doom-modeline-org-noter/one-note ()
  "Render the singular form when there is one note."
  (doom-modeline-org-noter-test--with-notes 1
    (let ((text (doom-modeline-segment--org-noter-notes)))
      (should (string= text " 1 note "))
      (should (eq (get-text-property 0 'face text)
                  'doom-modeline-org-noter-notes-exist)))))

(ert-deftest doom-modeline-org-noter/multiple-notes ()
  "Render the plural form when there are several notes."
  (doom-modeline-org-noter-test--with-notes 7
    (should (string= (doom-modeline-segment--org-noter-notes)
                     " 7 notes "))))

(ert-deftest doom-modeline-org-noter/nil-count-means-zero ()
  "A nil note count from org-noter is treated as zero."
  (doom-modeline-org-noter-test--with-notes nil
    (should (string= (doom-modeline-segment--org-noter-notes)
                     " 0 notes "))))

(ert-deftest doom-modeline-org-noter/cached-until-count-changes ()
  "The formatted text object is reused until the note count changes."
  (doom-modeline-org-noter-test--with-notes 3
    (let ((first (doom-modeline-segment--org-noter-notes)))
      (should (string= first " 3 notes "))
      ;; Repeated redisplay with an unchanged count reuses the cached text.
      (should (eq first (doom-modeline-segment--org-noter-notes)))
      (should (eq (car doom-modeline--org-noter-notes) 3))))
  ;; A different count rebuilds the text.
  (doom-modeline-org-noter-test--with-notes 4
    (should (string= (doom-modeline-segment--org-noter-notes)
                     " 4 notes "))
    (should (eq (car doom-modeline--org-noter-notes) 4))))

(ert-deftest doom-modeline-org-noter/disabled-by-option ()
  "The `doom-modeline-org-noter-notes' option suppresses the segment."
  (doom-modeline-org-noter-test--with-notes 5
    (let ((doom-modeline-org-noter-notes nil))
      (should-not (doom-modeline-segment--org-noter-notes)))))

(ert-deftest doom-modeline-org-noter/inactive-window ()
  "The segment honours the active-window visibility gate."
  (doom-modeline-org-noter-test--with-notes 2
    (let ((doom-modeline-current-window nil))
      (should-not (doom-modeline-segment--org-noter-notes)))))

(ert-deftest doom-modeline-org-noter/native-segment-dedup ()
  "The segment suppresses itself when org-noter's native segment is present."
  (doom-modeline-org-noter-test--with-notes 6
    (let ((mode-line-format '((:eval (org-noter--mode-line-text)) "%e")))
      (should-not (doom-modeline-segment--org-noter-notes))
      (should-not (doom-modeline--org-noter-notes-text)))))

(provide 'doom-modeline-org-noter-test)
;;; doom-modeline-org-noter-test.el ends here
