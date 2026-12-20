;;; doom-modeline-code-point-test.el --- Tests for the code point display -*- lexical-binding: t; -*-

;; Copyright (C) 2018-2026 Vincent Zhang

;; Author: Vincent Zhang <seagle0128@gmail.com>
;; Homepage: https://github.com/seagle0128/doom-modeline

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;;  Tests for the "U+XXXX" token of the `buffer-position' segment.
;;
;;  Run with:
;;    emacs -Q --batch -L . -l test/doom-modeline-code-point-test.el \
;;      -f ert-run-tests-batch-and-exit
;;
;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'doom-modeline-core)
(require 'doom-modeline-segments)

(defun doom-modeline-code-point-test--rendered ()
  "Return a printable representation of the `buffer-position' segment."
  (format "%S" (doom-modeline-segment--buffer-position)))

(defmacro doom-modeline-code-point-test--with-text (text &rest body)
  "Insert TEXT in a temp buffer, put point at its start and evaluate BODY."
  (declare (indent 1))
  `(with-temp-buffer
     (insert ,text)
     (goto-char (point-min))
     (setq doom-modeline--code-point-cache-point nil
           doom-modeline--code-point-cache-tick nil
           doom-modeline--code-point-cache-text nil)
     (let ((doom-modeline-enable-buffer-position t)
           (doom-modeline-enable-code-point t)
           (line-number-mode t)
           (column-number-mode t))
       ,@body)))

(ert-deftest doom-modeline-code-point/disabled ()
  "No token is shown while the option is nil."
  (with-temp-buffer
    (insert "$")
    (goto-char (point-min))
    (let ((doom-modeline-enable-buffer-position t)
          (doom-modeline-enable-code-point nil))
      (should-not (string-match-p
                   (regexp-quote "U+")
                   (doom-modeline-code-point-test--rendered))))))

(ert-deftest doom-modeline-code-point/ascii ()
  "An ASCII character is shown as a four-digit code point."
  (doom-modeline-code-point-test--with-text "$"
    (should (string-match-p
             (regexp-quote "U+0024")
             (doom-modeline-code-point-test--rendered)))))

(ert-deftest doom-modeline-code-point/look-alike-symbols ()
  "Visually similar symbols get distinct code points."
  (doom-modeline-code-point-test--with-text "⍴ρ⋅∙♦◆"
    (dolist (expected '("U+2374" "U+03C1" "U+22C5" "U+2219" "U+2666" "U+25C6"))
      (should (string-match-p (regexp-quote expected)
                              (doom-modeline-code-point-test--rendered)))
      (forward-char))))

(ert-deftest doom-modeline-code-point/supplementary-plane ()
  "Characters outside the BMP use more than four hex digits."
  (doom-modeline-code-point-test--with-text "😀"
    (should (string-match-p
             (regexp-quote "U+1F600")
             (doom-modeline-code-point-test--rendered)))))

(ert-deftest doom-modeline-code-point/eol-and-eof ()
  "Line breaks and end of buffer show no token."
  (doom-modeline-code-point-test--with-text "abc\n"
    (goto-char (1- (point-max)))
    (should-not (doom-modeline--code-point-text))
    (goto-char (point-max))
    (should-not (doom-modeline--code-point-text))))

(ert-deftest doom-modeline-code-point/whitespace ()
  "Space, tab, newline and carriage return are ignored by default."
  (doom-modeline-code-point-test--with-text "a b\tc\nd\re"
    (goto-char 2)
    (should-not (doom-modeline--code-point-text))
    (goto-char 4)
    (should-not (doom-modeline--code-point-text))
    (goto-char 6)
    (should-not (doom-modeline--code-point-text))
    (goto-char 8)
    (should-not (doom-modeline--code-point-text))))

(ert-deftest doom-modeline-code-point/cached-until-change ()
  "The cache key follows point and the buffer modification tick."
  (doom-modeline-code-point-test--with-text "ab"
    (should (equal (doom-modeline--code-point-text) " U+0061"))
    (let ((point doom-modeline--code-point-cache-point)
          (tick doom-modeline--code-point-cache-tick))
      (should (equal (doom-modeline--code-point-text) " U+0061"))
      (should (= doom-modeline--code-point-cache-point point))
      (should (= doom-modeline--code-point-cache-tick tick))
      ;; Moving point invalidates the cached text.
      (goto-char 2)
      (should (equal (doom-modeline--code-point-text) " U+0062"))
      (should (= doom-modeline--code-point-cache-point (point)))
      ;; Editing the buffer invalidates it as well.
      (goto-char (point-min))
      (delete-char 1)
      (insert "z")
      (goto-char (point-min))
      (should (> (buffer-modified-tick) tick))
      (should (equal (doom-modeline--code-point-text) " U+007A")))))

(ert-deftest doom-modeline-code-point/two-windows ()
  "Two windows on one buffer each show their own character."
  (doom-modeline-code-point-test--with-text "$€"
    (let ((win1 (selected-window))
          (win2 (split-window)))
      (unwind-protect
          (progn
            (set-window-buffer win1 (current-buffer))
            (set-window-buffer win2 (current-buffer))
            (with-selected-window win1
              (goto-char (point-min))
              (should (equal (doom-modeline--code-point-text) " U+0024")))
            (with-selected-window win2
              (goto-char 2)
              (should (equal (doom-modeline--code-point-text) " U+20AC"))))
        (delete-window win2)))))

(ert-deftest doom-modeline-code-point/option-toggle-invalidates ()
  "Turning the option off clears the cached text."
  (doom-modeline-code-point-test--with-text "$"
    (should (equal (doom-modeline--code-point-text) " U+0024"))
    (let ((doom-modeline-enable-code-point nil))
      (should-not (doom-modeline--code-point-text)))))

(provide 'doom-modeline-code-point-test)
;;; doom-modeline-code-point-test.el ends here
