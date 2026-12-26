;;; doom-modeline-window-number-test.el --- Tests for the window-number segment -*- lexical-binding: t; -*-

;; Copyright (C) 2018-2026 Vincent Zhang

;; Author: Vincent Zhang <seagle0128@gmail.com>
;; Homepage: https://github.com/seagle0128/doom-modeline

;; This file is not part of GNU Emacs.

;;; Commentary:
;;
;;  The `window-number' segment must not call `aw-update' on every render:
;;  `aw-update' walks every window and sets a window parameter on each, so
;;  per-render calls cost windows x redisplays.  ace-window is not a
;;  dependency, so `aw-update' is stubbed.
;;
;;; Code:

(require 'cl-lib)
(require 'doom-modeline-core)
(require 'doom-modeline-segments)

(defvar ace-window-display-mode)
(defvar aw-scope)
(defvar aw-keys)

(defmacro doom-modeline-test--with-ace-window (&rest body)
  "Run BODY with `ace-window-display-mode' on and a counting `aw-update'.
`aw-update' labels every window of the selected frame.  The number of
calls is available as `calls' inside BODY."
  (declare (indent 0))
  `(let ((ace-window-display-mode t)
         (aw-scope 'global)
         (aw-keys '(?1 ?2 ?3 ?4))
         (doom-modeline--aw-update-key nil)
         (doom-modeline--aw-unlabeled nil)
         (calls 0)
         (config (current-window-configuration)))
     (ignore calls)
     (unwind-protect
         (cl-letf (((symbol-function 'aw-update)
                    (lambda ()
                      (cl-incf calls)
                      (let ((i 0))
                        (dolist (w (window-list nil 'never))
                          (set-window-parameter
                           w 'ace-window-path
                           (number-to-string (cl-incf i))))))))
           (dolist (w (window-list nil 'never))
             (set-window-parameter w 'ace-window-path nil))
           ,@body)
       (dolist (w (window-list nil 'never))
         (set-window-parameter w 'ace-window-path nil))
       (set-window-configuration config))))

(ert-deftest doom-modeline-window-number/no-aw-update-per-render ()
  "Repeated renders relabel windows once, not on every render."
  (doom-modeline-test--with-ace-window
    (delete-other-windows)
    (split-window)
    (let* ((doom-modeline-unicode-number nil)
           (first (doom-modeline-segment--window-number)))
      (should (equal (substring-no-properties first) " 1 "))
      (should (= calls 1))
      (dotimes (_ 50) (doom-modeline-segment--window-number))
      (should (= calls 1)))))

(ert-deftest doom-modeline-window-number/new-window-labeled ()
  "A window without a label yet triggers one `aw-update', then is cached."
  (doom-modeline-test--with-ace-window
    (delete-other-windows)
    (doom-modeline--aw-window-path (selected-window))
    (should (= calls 1))
    (let ((new (split-window)))
      (should (equal (doom-modeline--aw-window-path new) "2"))
      (should (= calls 2))
      (dotimes (_ 10) (doom-modeline--aw-window-path new))
      (should (= calls 2)))))

(ert-deftest doom-modeline-window-number/unlabelable-window-bounded ()
  "A window `aw-update' never labels does not cause an update per render."
  (doom-modeline-test--with-ace-window
    (delete-other-windows)
    (cl-letf (((symbol-function 'aw-update) (lambda () (cl-incf calls))))
      (dotimes (_ 10)
        (should-not (doom-modeline--aw-window-path (selected-window))))
      ;; One update for the new key, one for the unlabeled window.
      (should (= calls 2)))))

(ert-deftest doom-modeline-window-number/option-changes-relabel ()
  "Changing `aw-keys' or `aw-scope' relabels windows."
  (doom-modeline-test--with-ace-window
    (doom-modeline--aw-window-path (selected-window))
    (should (= calls 1))
    (setq aw-keys '(?a ?s ?d))
    (doom-modeline--aw-window-path (selected-window))
    (should (= calls 2))
    (setq aw-scope 'frame)
    (doom-modeline--aw-window-path (selected-window))
    (should (= calls 3))
    (doom-modeline--aw-window-path (selected-window))
    (should (= calls 3))))

(ert-deftest doom-modeline-window-number/frame-visibility-relabels ()
  "A frame visibility change relabels windows."
  (doom-modeline-test--with-ace-window
    (doom-modeline--aw-window-path (selected-window))
    (should (= calls 1))
    (cl-letf (((symbol-function 'frame-visible-p) (lambda (_f) 'icon)))
      (doom-modeline--aw-window-path (selected-window)))
    (should (= calls 2))))

(ert-deftest doom-modeline-window-number/display-mode-toggle-resets ()
  "Toggling `ace-window-display-mode' forces a relabel on the next render."
  (doom-modeline-test--with-ace-window
    (doom-modeline--aw-window-path (selected-window))
    (should (= calls 1))
    (doom-modeline--aw-reset)
    (doom-modeline--aw-window-path (selected-window))
    (should (= calls 2))))

(ert-deftest doom-modeline-window-number/display-mode-off-no-aw-update ()
  "With `ace-window-display-mode' off the segment never calls `aw-update'."
  (doom-modeline-test--with-ace-window
    (let ((ace-window-display-mode nil))
      (delete-other-windows)
      (split-window)
      (dotimes (_ 5) (doom-modeline-segment--window-number))
      (should (= calls 0)))))

;;; doom-modeline-window-number-test.el ends here
