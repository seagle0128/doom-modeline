;;; window-number-perf.el --- Benchmark the ace-window window-number path -*- lexical-binding: t; -*-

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
;;  Counts how often the `window-number' segment relabels windows through
;;  `aw-update' when `ace-window-display-mode' is on.  Each `aw-update'
;;  walks every window and calls `set-window-parameter' on all of them, so
;;  doing it per mode-line evaluation scales with windows x redisplays.
;;
;;  Two phases run with many windows on one frame:
;;
;;    redisplay - forced full redisplays in a tight loop (calls per redisplay)
;;    stream    - timers append text to a few visible buffers, like streaming
;;                output, while `sit-for' drives redisplay (calls per second)
;;
;;  Batch Emacs does not render mode lines, so this needs a real tty:
;;
;;    DM_OUT=/tmp/wn.txt TERM=xterm-256color \
;;      script -q -c 'stty rows 60 cols 240; emacs -Q -nw -l bench/window-number-perf.el' /dev/null
;;    cat /tmp/wn.txt
;;
;;  Environment variables:
;;
;;    DM_DIR          directory to load doom-modeline from (default: repo root)
;;    DM_ACE_DIR      directory containing ace-window.el (default: straight repo)
;;    DM_AVY_DIR      directory containing avy.el (default: straight repo)
;;
;;  Other dependencies (compat, nerd-icons, shrink-path, s, dash, f) come
;;  from package.el or, failing that, ~/.config/emacs/.local/straight/repos.
;;    DM_OUT          result file (default /tmp/doom-modeline-window-number.txt)
;;    DM_WINDOWS      number of windows (default 16)
;;    DM_ITERATIONS   forced redisplays in the first phase (default 500)
;;    DM_SECONDS      duration of the streaming phase (default 3)
;;    DM_STREAMS      buffers receiving streamed text (default 3)

;;; Code:

(require 'cl-lib)
(require 'package)

(let* ((here (file-name-directory (or load-file-name buffer-file-name)))
       (root (expand-file-name ".." here))
       (straight (expand-file-name "~/.config/emacs/.local/straight/repos/")))
  (setq package-user-dir (expand-file-name "~/.emacs.d/elpa"))
  (package-initialize)
  (setq load-path
        (cl-remove-if (lambda (dir) (string-match-p "/doom-modeline-[0-9]" dir))
                      load-path))
  ;; Dependencies from a straight.el checkout, when package.el has none.
  (dolist (repo '("compat" "nerd-icons.el" "shrink-path.el" "s.el" "dash.el" "f.el"))
    (let ((dir (expand-file-name repo straight)))
      (when (file-directory-p dir) (add-to-list 'load-path dir t))))
  (dolist (dir (list (or (getenv "DM_AVY_DIR") (expand-file-name "avy" straight))
                     (or (getenv "DM_ACE_DIR") (expand-file-name "ace-window" straight))
                     (or (getenv "DM_DIR") root)))
    (add-to-list 'load-path dir)))

(require 'ace-window)
(require 'doom-modeline)

(defun dm-wn--env (name default)
  "Return environment variable NAME as a number, or DEFAULT."
  (let ((v (getenv name)))
    (if (and v (not (string-empty-p v))) (string-to-number v) default)))

(defvar dm-wn-out (or (getenv "DM_OUT") "/tmp/doom-modeline-window-number.txt"))
(defvar dm-wn-windows (dm-wn--env "DM_WINDOWS" 16))
(defvar dm-wn-iterations (dm-wn--env "DM_ITERATIONS" 500))
(defvar dm-wn-seconds (dm-wn--env "DM_SECONDS" 3))
(defvar dm-wn-streams (dm-wn--env "DM_STREAMS" 3))

(defvar dm-wn-aw-update 0)
(defvar dm-wn-set-param 0)
(defvar dm-wn-mode-lines 0)

(defun dm-wn--count-aw-update (&rest _) (cl-incf dm-wn-aw-update))
(defun dm-wn--count-set-param (_window param &rest _)
  (when (eq param 'ace-window-path) (cl-incf dm-wn-set-param)))
(defun dm-wn--count-segment (&rest _) (cl-incf dm-wn-mode-lines))

(defun dm-wn--reset ()
  (setq dm-wn-aw-update 0 dm-wn-set-param 0 dm-wn-mode-lines 0))

(defun dm-wn--labels-ok ()
  "Return non-nil when every window has a distinct `ace-window-path'."
  (let ((labels (mapcar (lambda (w) (window-parameter w 'ace-window-path))
                        (window-list nil 'never))))
    (and (not (memq nil labels))
         (= (length labels) (length (delete-dups (copy-sequence labels)))))))

(defun dm-wn--setup ()
  (delete-other-windows)
  (dotimes (i (1- dm-wn-windows))
    (let ((win (split-window (get-largest-window) nil (if (cl-evenp i) 'right 'below))))
      (set-window-buffer win (get-buffer-create (format "*dm-wn-%d*" i)))))
  (balance-windows)
  (doom-modeline-mode 1)
  (ace-window-display-mode 1)
  (redisplay t))

(defun dm-wn--phase-redisplay ()
  (dm-wn--reset)
  (let ((start (float-time)))
    (dotimes (_ dm-wn-iterations)
      (force-mode-line-update t)
      (redisplay t))
    (let ((elapsed (- (float-time) start)))
      (list :phase "redisplay" :elapsed elapsed
            :aw-update dm-wn-aw-update :set-window-parameter dm-wn-set-param
            :segment-calls dm-wn-mode-lines
            :ms-per-redisplay (/ (* 1000 elapsed) dm-wn-iterations)
            :set-param-per-redisplay (/ (float dm-wn-set-param) dm-wn-iterations)))))

(defun dm-wn--phase-stream ()
  (dm-wn--reset)
  (let* ((bufs (cl-loop for i below dm-wn-streams
                        collect (get-buffer-create (format "*dm-wn-%d*" i))))
         (timer (run-with-timer
                 0 0.03
                 (lambda ()
                   (dolist (b bufs)
                     (with-current-buffer b
                       (goto-char (point-max))
                       (insert "streamed token ")
                       (when (> (current-column) 60) (insert "\n")))))))
         (start (float-time))
         (end (+ start dm-wn-seconds)))
    (unwind-protect
        (while (< (float-time) end)
          (sit-for 0.01))
      (cancel-timer timer))
    (let ((elapsed (- (float-time) start)))
      (list :phase "stream" :elapsed elapsed
            :aw-update dm-wn-aw-update :set-window-parameter dm-wn-set-param
            :segment-calls dm-wn-mode-lines
            :aw-update-per-s (/ dm-wn-aw-update elapsed)
            :set-param-per-s (/ dm-wn-set-param elapsed)
            :segment-calls-per-s (/ dm-wn-mode-lines elapsed)))))

(defun dm-wn--run ()
  (let (results)
    (condition-case err
        (progn
          (dm-wn--setup)
          (advice-add 'aw-update :before #'dm-wn--count-aw-update)
          (advice-add 'set-window-parameter :before #'dm-wn--count-set-param)
          (advice-add 'doom-modeline-segment--window-number :before #'dm-wn--count-segment)
          (push (list :windows (length (window-list nil 'never))
                      :frame-size (cons (frame-width) (frame-height))
                      :emacs emacs-version
                      :dm-dir (or (getenv "DM_DIR") "repo"))
                results)
          (push (dm-wn--phase-redisplay) results)
          (push (dm-wn--phase-stream) results)
          ;; Relabel after a split and a delete: labels must stay complete.
          (split-window (selected-window))
          (redisplay t)
          (let ((after-split (dm-wn--labels-ok)))
            (delete-window (next-window))
            (redisplay t)
            (push (list :labels-after-split after-split
                        :labels-after-delete (dm-wn--labels-ok))
                  results)))
      (error (push (list :error err) results)))
    (with-temp-file dm-wn-out
      (dolist (r (nreverse results))
        (insert (prin1-to-string r) "\n")))
    (kill-emacs 0)))

(add-hook 'emacs-startup-hook #'dm-wn--run)

;;; window-number-perf.el ends here
