;;; doom-modeline-reader-pages-test.el --- Tests for merged document page segment -*- lexical-binding: t; -*-

;; Copyright (C) 2018-2026 Vincent Zhang

;; Author: Vincent Zhang <seagle0128@gmail.com>

;; This file is not part of GNU Emacs.

;;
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
;;
;;  Tests for the merged `reader-pages' segment, which renders document
;;  page numbers for PDF (`pdf-view-mode'), Emacs Reader (`reader-mode')
;;  and EMuReader (`emureader-mode').  Backend packages are not
;;  dependencies, so their functions/variables are stubbed.  EMuReader
;;  tracks the page number per window and updates it on its own command
;;  queue, triggering redisplay itself; that branch must read current
;;  state on every redisplay and render per window.

;;; Code:

(require 'cl-lib)
(require 'doom-modeline-core)
(require 'doom-modeline-segments)

;; Forward declarations; the real definitions come from backend packages.
(defvar emureader-current-doc-pagecount)
(defvar reader-current-doc-pagecount)

(defun doom-modeline-reader-pages-test--render (window)
  "Render the `reader-pages' segment for WINDOW.
Emacs temporarily selects WINDOW while evaluating mode-line `:eval'
forms; reproduce that context here.  `format-mode-line' cannot be
used in batch Emacs, which renders nothing."
  (with-selected-window window
    (if (fboundp 'doom-modeline-segment--reader-pages)
        (doom-modeline-segment--reader-pages)
      ;; Variable-style segments read the cached value directly.
      (symbol-value (cdr (assq 'reader-pages doom-modeline--var-alist))))))

;;
;; EMuReader backend
;;

(ert-deftest doom-modeline-reader-pages/emureader-reflects-page-change-without-update-hook ()
  "EMuReader page follows on every redisplay; no update hook needed.

EMuReader applies page changes on its own asynchronous queue and
forces redisplay itself; `post-command-hook' ordering can leave a
cached value stale.  The segment must read EMuReader's current
per-window state at render time."
  (let ((emureader-current-doc-pagecount 100))
    (with-temp-buffer
      (let* ((buf (current-buffer))
             (win (selected-window))
             (page 2))
        (setq major-mode 'emureader-mode)
        (set-window-buffer win buf)
        (cl-letf (((symbol-function 'emureader-current-doc-pagenumber)
                   (lambda (&optional _window) page)))
          ;; Exact format, spaces included: "  P<current>/P<total> ".
          (should (string= "  P2/P100 " (doom-modeline-reader-pages-test--render win)))
          ;; EMuReader updates its own page state and forces redisplay,
          ;; with no `post-command-hook' and no `doom-modeline-update-*' call.
          (setq page 5)
          (should (string= "  P5/P100 " (doom-modeline-reader-pages-test--render win)))
          (should-not (string-match-p "P2/P100" (doom-modeline-reader-pages-test--render win))))))))

(ert-deftest doom-modeline-reader-pages/emureader-per-window-page ()
  "Windows showing the same EMuReader buffer render their own page number.

EMuReader caches the page number per window; each window's mode line
must reflect that window's page, not a single shared value."
  (let ((emureader-current-doc-pagecount 100))
    (with-temp-buffer
      (let* ((buf (current-buffer))
             (w1 (selected-window))
             (w2 (split-window w1))
             (pages (list (cons w1 2) (cons w2 3))))
        (setq major-mode 'emureader-mode)
        (set-window-buffer w1 buf)
        (set-window-buffer w2 buf)
        (cl-letf (((symbol-function 'emureader-current-doc-pagenumber)
                   (lambda (&optional window)
                     (cdr (assq (or window (selected-window)) pages)))))
          (should (string-match-p "P2/P100" (doom-modeline-reader-pages-test--render w1)))
          (should (string-match-p "P3/P100" (doom-modeline-reader-pages-test--render w2))))))))

;;
;; Emacs Reader backend
;;

(ert-deftest doom-modeline-reader-pages/reader-mode ()
  "`reader-mode' buffers render `reader-current-doc-pagenumber'/`-pagecount'."
  (with-temp-buffer
    (let ((buf (current-buffer))
          (win (selected-window))
          (reader-current-doc-pagecount 42))
      (setq major-mode 'reader-mode)
      (set-window-buffer win buf)
      (cl-letf (((symbol-function 'reader-current-doc-pagenumber)
                 (lambda () 7)))
        (doom-modeline-update-reader-pages)
        (should (string-match-p "P7/P42" (doom-modeline-reader-pages-test--render win)))))))

;;
;; PDF backend
;;

(ert-deftest doom-modeline-reader-pages/pdf-view-mode ()
  "`pdf-view-mode' buffers render `pdf-view-current-page'/`pdf-cache-number-of-pages'."
  (with-temp-buffer
    (let ((buf (current-buffer))
          (win (selected-window)))
      (setq major-mode 'pdf-view-mode)
      (set-window-buffer win buf)
      (cl-letf (((symbol-function 'pdf-view-current-page) (lambda () 4))
                ((symbol-function 'pdf-cache-number-of-pages) (lambda () 20)))
        (doom-modeline-update-pdf-pages)
        (should (string-match-p "P4/P20" (doom-modeline-reader-pages-test--render win)))))))

;;
;; Dispatch fallbacks
;;

(ert-deftest doom-modeline-reader-pages/no-backend ()
  "Nothing is rendered outside PDF/Reader/EMuReader buffers."
  (with-temp-buffer
    (let ((emureader-current-doc-pagecount nil)
          (reader-current-doc-pagecount nil)
          (win (selected-window)))
      (setq major-mode 'fundamental-mode)
      (set-window-buffer win (current-buffer))
      (should (let ((rendered (doom-modeline-reader-pages-test--render win)))
                (or (null rendered) (equal rendered "")))))))

(ert-deftest doom-modeline-reader-pages/emureader-inactive-without-pagecount ()
  "EMuReader buffer renders nothing when page count is absent."
  (with-temp-buffer
    (let ((emureader-current-doc-pagecount nil)
          (win (selected-window)))
      (setq major-mode 'emureader-mode)
      (set-window-buffer win (current-buffer))
      (should (let ((rendered (doom-modeline-reader-pages-test--render win)))
                (or (null rendered) (equal rendered "")))))))

(ert-deftest doom-modeline-reader-pages/emureader-inactive-when-fn-missing ()
  "EMuReader buffer renders nothing when EMuReader itself is not loaded."
  (with-temp-buffer
    (let ((emureader-current-doc-pagecount 100)
          (win (selected-window)))
      (setq major-mode 'emureader-mode)
      (set-window-buffer win (current-buffer))
      ;; `emureader-current-doc-pagenumber' is not defined in this session.
      (should-not (fboundp 'emureader-current-doc-pagenumber))
      (should (let ((rendered (doom-modeline-reader-pages-test--render win)))
                (or (null rendered) (equal rendered "")))))))

;;; doom-modeline-reader-pages-test.el ends here
