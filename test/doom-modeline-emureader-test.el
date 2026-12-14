;;; doom-modeline-emureader-test.el --- Tests for the emureader segment -*- lexical-binding: t; -*-

;; Copyright (C) 2018-2026 Vincent Zhang

;; Author: Vincent Zhang <seagle0128@gmail.com>
;; Homepage: https://github.com/seagle0128/doom-modeline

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
;;

;;; Commentary:
;;
;;  Tests for the emureader segment.  EMuReader is not a test
;;  dependency, so the page count is bound and the page number function
;;  is stubbed out.
;;

;;; Code:

(require 'cl-lib)
(require 'doom-modeline-core)
(require 'doom-modeline-segments)

;; EMuReader sets this from its dynamic module; give it a value here so the
;; tests can bind it dynamically.
(defvar emureader-current-doc-pagecount nil)

(ert-deftest doom-modeline-emureader/cache-format ()
  "The updater caches the page number and the page count."
  (let ((emureader-current-doc-pagecount 42))
    (cl-letf (((symbol-function 'emureader-current-doc-pagenumber)
               (lambda (&optional _window) 7)))
      (doom-modeline-update-emureader-pages))
    (should (equal doom-modeline--emureader-pages "  P7/P42 "))))

(ert-deftest doom-modeline-emureader/no-pagecount ()
  "The updater clears the cache when no document is loaded."
  (let ((doom-modeline--emureader-pages "  P1/P1 ")
        (emureader-current-doc-pagecount nil))
    (doom-modeline-update-emureader-pages)
    (should-not doom-modeline--emureader-pages)))

;;; doom-modeline-emureader-test.el ends here
