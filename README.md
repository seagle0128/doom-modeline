# doom-modeline

[![CI](https://github.com/seagle0128/doom-modeline/actions/workflows/ci.yml/badge.svg)](https://github.com/seagle0128/doom-modeline/actions/workflows/ci.yml)
[![Release Tag](https://img.shields.io/github/tag/seagle0128/doom-modeline.svg?label=Release)](https://github.com/seagle0128/doom-modeline/release)
[![License](http://img.shields.io/:License-GPL3-blue.svg)](License)
[![MELPA](https://melpa.org/packages/doom-modeline-badge.svg)](https://melpa.org/#/doom-modeline)
[![MELPA Stable](https://stable.melpa.org/packages/doom-modeline-badge.svg)](https://stable.melpa.org/#/doom-modeline)

<!-- markdown-toc start - Don't edit this section. Run M-x markdown-toc-refresh-toc -->

## Table of Contents

- [Feature](#feature)
- [Screenshots](#screenshots)
- [Install](#install)
  - [Manual](#manual)
  - [Use-package](#use-package)
- [Customize](#customize)
- [FAQ](#faq)
- [Donate](#donate)

<!-- markdown-toc end -->

A fancy and fast mode-line inspired by minimalism design.

It's integrated into [Centaur Emacs](https://github.com/seagle0128/.emacs.d), [Doom
Emacs](https://github.com/hlissner/doom-emacs) and
[Spacemacs](https://github.com/syl20bnr/spacemacs).

## Feature

The `doom-modeline` was designed for minimalism, and offers:

- A match count panel (for `anzu`, `visual-replace`, `iedit`, `multiple-cursors`, `symbol-overlay`,
  and `evil-search`, etc.)
- An indicator for recording a macro
- Current environment version (e.g. `python`, `ruby`, `go`, etc.) in the major-mode
- A customizable mode-line height (see `doom-modeline-height`)
- A minor modes segment which is compatible with `minions`
- An error/warning count segment for `flymake`/`flycheck`
- A workspace name segment for `eyebrowse`/`tab-bar-mode`
- A perspective name segment for `persp-mode`
- A window number segment for `ace-window`, `winum` and `window-numbering`
- An indicator for modal editing state, including `evil`, `overwrite`, `god`, `ryo` and
  `xah-fly-keys`, etc.
- An indicator for `battery` status
- An indicator for current input method
- An indicator for debug state
- An indicator for remote host
- An indicator for Kubernetes state with [`kele.el`](https://github.com/jinnovation/kele.el)
- An indicator for LSP state with `lsp-mode` or `eglot`, including Eglot progress and code actions
- An indicator for Jupyter REPL kernel state with [`jupyter`](https://github.com/emacs-jupyter/jupyter)
- An indicator for GitHub notifications
- An indicator for unread emails with `mu4e-alert` and `gnus`
- An indicator for IRC notifications with `circe`, `rcirc` or `erc`
- An indicator for buffer position which is compatible with `nyan-mode` or `poke-line`
- An indicator for party `parrot`
- An indicator for PDF page number with `pdf-tools`
- An indicator for document page number with `reader` and `emureader`
- An indicator for the number of notes on the current page with `org-noter`
- An indicator for markdown/org preview with `grip`
- An indicator for [`keycast`](https://github.com/tarsius/keycast) events when `keycast-invisible-mode` is on.
- An indicator for `minibuffer-depth` when > 1
- Truncated file name, file icon, buffer state and project name in buffer
  information segment, which is compatible with `project`, `projectile` and
  `find-file-in-project`.
- New mode-line for `Info-mode` buffers
- New package mode-line for `paradox`
- New mode-line for `helm` buffers
- New mode-line for `git-timemachine` buffers

## Screenshots

![modeline](https://user-images.githubusercontent.com/140797/49694177-10dcd280-fbc0-11e8-8d21-971ede6afdb5.png "Mode-line")

![search_replace](https://user-images.githubusercontent.com/140797/49694189-6913d480-fbc0-11e8-93ae-9578455dcd2c.png "Search and Replace")

![evil_search](https://user-images.githubusercontent.com/140797/162925065-0ffe40fd-1efd-469b-bf09-c62fe2d22fd2.png "Evil Search")

![macro](https://user-images.githubusercontent.com/140797/49694199-cc056b80-fbc0-11e8-9bb1-533b1e64da66.png "Macro")

![no_icons](https://user-images.githubusercontent.com/140797/51301117-0805d900-1a69-11e9-957d-b4c7a70a1cf8.png "No Icons")

![color_icon_cpp](https://user-images.githubusercontent.com/140797/50414928-3c63ec00-0853-11e9-9b26-6a1df278d332.png "Color C++ icon")

![color_icon_java](https://user-images.githubusercontent.com/140797/50415081-1428bd00-0854-11e9-9ae5-91805290c524.png "Color Java icon")

![color_icon_elisp](https://user-images.githubusercontent.com/140797/50415381-9f568280-0855-11e9-9478-34a6dd614d96.png "Color Elisp icon")

![evil_normal_state_icon](https://user-images.githubusercontent.com/140797/68990534-332aa600-088f-11ea-920f-20c9527a6466.png "Evil Normal State icon")

![evil_insert_state_icon](https://user-images.githubusercontent.com/140797/68990540-4dfd1a80-088f-11ea-8e53-ab77af4c58c2.png "Evil Insert State icon")

![evil_normal_state](https://user-images.githubusercontent.com/140797/49694476-b8103880-fbc5-11e8-9c18-91f5e9258333.png "Evil Normal State")

![evil_insert_state](https://user-images.githubusercontent.com/140797/49694461-8b5c2100-fbc5-11e8-993e-d97baa9f01af.png "Evil Insert State")

![lsp_version](https://user-images.githubusercontent.com/140797/53592864-c751c180-3bc9-11e9-9914-493007c013d5.png "Perspective, LSP, Version, VCS and Flycheck")

![perspective](https://user-images.githubusercontent.com/140797/49694481-e0983280-fbc5-11e8-8cb2-c8d2e782bcdb.png "Perspective, LSP, Version and VCS")

![notifications](https://user-images.githubusercontent.com/140797/53592683-64602a80-3bc9-11e9-8054-91f79aa930b9.png "Notifications")

![minions](https://user-images.githubusercontent.com/140797/50301291-de857c00-04c1-11e9-84c5-bfbc8de8295f.png "Minions and minor modes")

![debug](https://user-images.githubusercontent.com/140797/50302008-c57dca80-04c3-11e9-8578-50154ef4f9f0.png "Debug state")

![nyan_parrot](https://user-images.githubusercontent.com/140797/51301061-da209480-1a68-11e9-9f64-905d889df9d6.png "Nyan and Parrot")

![irc](https://user-images.githubusercontent.com/140797/69004814-20c67000-0954-11ea-8489-f5a527a80574.png "IRC Notifications")

![battery](https://user-images.githubusercontent.com/140797/53593622-ba35d200-3bcb-11e9-85b3-38d64d05c127.png "Battery")

![package](https://user-images.githubusercontent.com/140797/57503916-e769d380-7324-11e9-906d-44c79f7408a3.png "Package")

![info](https://user-images.githubusercontent.com/140797/57506248-d96c8080-732d-11e9-8167-644c8fc4e0db.png "Info")

![helm](https://user-images.githubusercontent.com/140797/57506112-6531dd00-732d-11e9-8a5e-22166f42dd4c.png "Helm")

## Install

### Manual

From melpa, `M-x package-install RET doom-modeline RET`.

In `init.el`,

```emacs-lisp
(require 'doom-modeline)
(doom-modeline-mode 1)
```

### Use-package

```emacs-lisp
(use-package doom-modeline
  :ensure t
  :init (doom-modeline-mode 1))
```

This package is able to display icons if `nerd-icons` package and required
fonts are installed. Run `M-x nerd-icons-install-fonts` to install the
necessary fonts. Please refer to the
[installation guide](https://github.com/rainstormstudio/nerd-icons.el#installing-fonts).

Strongly recommend to use
[doom-themes](https://github.com/hlissner/emacs-doom-themes) at the same time.

## Customize

Run `M-x customize-group RET doom-modeline RET` or set the variables.

```emacs-lisp
;; If non-nil, cause imenu to see `doom-modeline' declarations.
;; This is done by adjusting `lisp-imenu-generic-expression' to
;; include support for finding `doom-modeline-def-*' forms.
;; Must be set before loading doom-modeline.
(setq doom-modeline-support-imenu t)

;; How tall the mode-line should be. It's only respected in GUI.
;; If the actual char height is larger, it respects the actual height.
(setq doom-modeline-height 25)

;; How wide the mode-line bar should be. It's only respected in GUI.
(setq doom-modeline-bar-width 4)

;; Whether to use hud instead of default bar. It's only respected in GUI.
(setq doom-modeline-hud nil)

;; Width in pixels of the \"thumb\" hud. It's only respected in GUI.
(setq doom-modeline-hud-width 8)

;; Minimum height in pixels of the \"thumb\" of the hud.
;; It's only respected in GUI."
(setq doom-modeline-hud-min-height 2)

;; The limit of the window width.
;; If `window-width' is smaller than the limit, some information won't be
;; displayed. It can be an integer or a float number. `nil' means no limit."
(setq doom-modeline-window-width-limit 85)

;; Override attributes of the face used for padding.
;; If the space character is very thin in the modeline, for example if a
;; variable pitch font is used there, then segments may appear unusually close.
;; To use the space character from the `fixed-pitch' font family instead, set
;; this variable to `(list :family (face-attribute 'fixed-pitch :family))'.
(setq doom-modeline-spc-face-overrides nil)

;; How to detect the project root.
;; nil means to use `default-directory'.
;; The project management packages have some issues on detecting project root.
;; e.g. `projectile' doesn't handle symlink folders well, while `project' is unable
;; to handle sub-projects.
;; You can specify one if you encounter the issue.
(setq doom-modeline-project-detection 'auto)

;; Determines the style used by `doom-modeline-buffer-file-name'.
;;
;; Given ~/Projects/FOSS/emacs/lisp/comint.el
;;   auto => emacs/l/comint.el (in a project) or comint.el
;;   truncate-upto-project => ~/P/F/emacs/lisp/comint.el
;;   truncate-from-project => ~/Projects/FOSS/emacs/l/comint.el
;;   truncate-with-project => emacs/l/comint.el
;;   truncate-except-project => ~/P/F/emacs/l/comint.el
;;   truncate-upto-root => ~/P/F/e/lisp/comint.el
;;   truncate-all => ~/P/F/e/l/comint.el
;;   truncate-nil => ~/Projects/FOSS/emacs/lisp/comint.el
;;   relative-from-project => emacs/lisp/comint.el
;;   relative-to-project => lisp/comint.el
;;   file-name => comint.el
;;   file-name-with-project => FOSS|comint.el
;;   project => FOSS
;;   buffer-name => comint.el<2> (uniquify buffer name)
;;
;; If you are experiencing the laggy issue, especially while editing remote files
;; with tramp, please try `file-name' style.
;; Please refer to https://github.com/bbatsov/projectile/issues/657.
(setq doom-modeline-buffer-file-name-style 'auto)

;; Whether display icons in the mode-line.
;; While using the server mode in GUI, should set the value explicitly.
(setq doom-modeline-icon t)

;; Whether display the icon for `major-mode'. It respects option `doom-modeline-icon'.
(setq doom-modeline-major-mode-icon t)

;; Whether display the colorful icon for `major-mode'.
;; It respects `nerd-icons-color-icons'.
(setq doom-modeline-major-mode-color-icon t)

;; Whether display the icon for the buffer state. It respects option `doom-modeline-icon'.
(setq doom-modeline-buffer-state-icon t)

;; Whether display the modification icon for the buffer.
;; It respects option `doom-modeline-icon' and option `doom-modeline-buffer-state-icon'.
(setq doom-modeline-buffer-modification-icon t)

;; Whether display the lsp icon. It respects option `doom-modeline-icon'.
(setq doom-modeline-lsp-icon t)

;; Whether display the time icon. It respects option `doom-modeline-icon'.
(setq doom-modeline-time-icon t)

;; Whether display the live icons of time.
;; It respects option `doom-modeline-icon' and option `doom-modeline-time-icon'.
(setq doom-modeline-time-live-icon nil)

;; Whether to use an analogue clock svg as the live time icon.
;; It respects options `doom-modeline-icon', `doom-modeline-time-icon', and `doom-modeline-time-live-icon'.
(setq doom-modeline-time-analogue-clock t)

;; The scaling factor used when drawing the analogue clock.
(setq doom-modeline-time-clock-size 0.7)

;; Whether to use unicode numbers.
(setq doom-modeline-unicode-number t)

;; Whether to use unicode as a fallback (instead of ASCII) when not using icons.
(setq doom-modeline-unicode-fallback nil)

;; Whether display the buffer name.
(setq doom-modeline-buffer-name t)

;; Whether highlight the modified buffer name.
(setq doom-modeline-highlight-modified-buffer-name t)

;; When non-nil, mode line displays column numbers zero-based.
;; See `column-number-indicator-zero-based'.
(setq doom-modeline-column-zero-based t)

;; Specification of \"percentage offset\" of window through buffer.
;; See `mode-line-percent-position'.
(setq doom-modeline-percent-position '(-3 "%p"))

;; Format used to display line numbers in the mode line.
;; See `mode-line-position-line-format'.
(setq doom-modeline-position-line-format '("L%l"))

;; Format used to display column numbers in the mode line.
;; See `mode-line-position-column-format'.
(setq doom-modeline-position-column-format '("C%c"))

;; Format used to display combined line/column numbers in the mode line. See `mode-line-position-column-line-format'.
(setq doom-modeline-position-column-line-format '("%l:%c"))

;; Whether display the minor modes in the mode-line.
(setq doom-modeline-minor-modes nil)

;; Whether display the selection information.
(setq doom-modeline-selection-info t)

;; If non-nil, a word count will be added to the selection-info modeline segment.
(setq doom-modeline-enable-word-count nil)

;; Major modes in which to display word count continuously.
;; Also applies to any derived modes. Respects `doom-modeline-enable-word-count'.
(setq doom-modeline-continuous-word-count-modes '(markdown-mode gfm-mode org-mode))

;; Minimum seconds between full-buffer word-count scans during editing.
;; Counting is throttled via the `timeout' package (GNU ELPA), so typing in a
;; large buffer never scans on every keystroke. Set to 0 to disable throttling.
(setq doom-modeline-word-count-throttle 1.0)

;; Whether display the buffer position information.
(setq doom-modeline-enable-buffer-position t)

;; Whether display the line number relative to the current Org Babel source block.
;; When non-nil, "src:N" is shown next to the buffer position in Org buffers.
(setq doom-modeline-enable-src-line nil)

;; Whether display the Unicode code point of the character after point.
;; When non-nil, "U+XXXX" is shown in the buffer-position segment.
(setq doom-modeline-enable-code-point nil)

;; Whether display the buffer encoding.
(setq doom-modeline-buffer-encoding t)

;; Whether display the indentation information.
(setq doom-modeline-indent-info nil)

;; Whether display the total line number。
(setq doom-modeline-total-line-number nil)

;; Whether display the icon of vcs segment. It respects option `doom-modeline-icon'."
(setq doom-modeline-vcs-icon t)

;; The maximum displayed length of the branch name of version control.
(setq doom-modeline-vcs-max-length 15)

;; The function to display the branch name.
(setq doom-modeline-vcs-display-function #'doom-modeline-vcs-name)

;; Whether query `vc-state' for remote files. When nil (default), remote
;; buffers show the branch name from `vc-mode' with a neutral state and
;; avoid synchronous TRAMP I/O that may hang on a lost connection.
(setq doom-modeline-vcs-remote-state-check nil)

;; Alist mapping VCS states to their corresponding faces.
;; See `vc-state' for possible values of the state.
;; For states not explicitly listed, the `doom-modeline-vcs-default' face is used.
(setq doom-modeline-vcs-state-faces-alist
      '((needs-update . (doom-modeline-warning bold))
        (removed . (doom-modeline-urgent bold))
        (conflict . (doom-modeline-urgent bold))
        (unregistered . (doom-modeline-urgent bold))))

;; Whether display the icon of check segment. It respects option `doom-modeline-icon'.
(setq doom-modeline-check-icon t)

;; How to display the check segment.
;; auto mode adapts to window width (see `doom-modeline-window-width-limit').
;; full displays all detailed error information.
;; simple summarizes error counts.
;; nil disables the check segment.
(setq doom-modeline-check 'auto)

;; The maximum number displayed for notifications.
(setq doom-modeline-number-limit 99)

;; Whether display the workspace name. Non-nil to display in the mode-line.
(setq doom-modeline-workspace-name nil)

;; Whether display the project name. Non-nil to display in the mode-line. When
;; the value is `non-remote', show the project name only for local files."
(setq doom-modeline-project-name 'non-remote)

;; Whether display the perspective name. Non-nil to display in the mode-line.
(setq doom-modeline-persp-name nil)

;; If non nil the default perspective name is displayed in the mode-line.
(setq doom-modeline-display-default-persp-name nil)

;; If non nil the perspective name is displayed alongside a folder icon.
(setq doom-modeline-persp-icon t)

;; Whether display the `lsp' state. Non-nil to display in the mode-line.
(setq doom-modeline-lsp t)

;; Whether display the Jupyter REPL kernel state. Non-nil to display in the
;; mode-line when `jupyter-repl-interaction-mode' is enabled. It requires the
;; `jupyter' package.
(setq doom-modeline-jupyter t)

;; Whether display the Eglot progress info in the `lsp' segment.
;; It requires `doom-modeline-lsp' to be non-nil.
(setq doom-modeline-lsp-progress t)

;; Mode-line elements rendered in the `lsp' segment for Eglot.
;; The default shows errors, pending requests, progress and code actions.
(setq doom-modeline-eglot-mode-line-format
      '(eglot-mode-line-error
        eglot-mode-line-pending-requests
        eglot-mode-line-progress
        (:eval (doom-modeline-eglot-code-actions))))

;; Whether display the GitHub notifications. It requires `ghub' package.
(setq doom-modeline-github nil)

;; The interval of checking GitHub.
(setq doom-modeline-github-interval (* 30 60))

;; Whether display the modal state.
;; Including `evil', `overwrite', `god', `ryo' and `xah-fly-keys', etc.
(setq doom-modeline-modal t)

;; Whether display the modal state icon.
;; Including `evil', `overwrite', `god', `ryo' and `xah-fly-keys', etc.
(setq doom-modeline-modal-icon t)

;; Whether display the modern icons for modals.
(setq doom-modeline-modal-modern-icon t)

;; Override evil state icons. Each entry is (STATE . PLIST), where
;; STATE is a symbol like `normal' or `insert'.  Supported keys are
;; :icon, :unicode, :set (icon set) and :text (state tag override).
;; User-specified icons take precedence over `doom-modeline-modal-modern-icon'.
(setq doom-modeline-evil-icon-alist
      '((normal . (:icon "nf-fa-home" :set faicon :unicode "N"))
        (insert . (:icon "nf-md-pencil" :unicode "I" :text "INS"))))

;; For dynamic icons, set a function called with the current `evil-state'.
(setq doom-modeline-evil-icon-function
      (lambda (state) (list :icon (format "nf-md-%s" state))))

;; When non-nil, always show the register name when recording an evil macro.
(setq doom-modeline-always-show-macro-register nil)

;; Whether display the number of org-noter notes on the current page.
;; It requires `org-noter' and an active session in the document buffer.
;; The segment hides itself when org-noter's own mode-line segment is present.
(setq doom-modeline-org-noter-notes t)

;; Whether display the mu4e notifications. It requires `mu4e-alert' package.
(setq doom-modeline-mu4e nil)
;; also enable the start of mu4e-alert
(mu4e-alert-enable-mode-line-display)

;; Whether display the gnus notifications.
(setq doom-modeline-gnus t)

;; Whether gnus should automatically be updated and how often (set to 0 or smaller than 0 to disable)
(setq doom-modeline-gnus-timer 2)

;; Whether groups should be excluded when gnus automatically being updated.
;; It accepts either a list of group names (matched exactly) or a predicate
;; called with the group name; a non-nil return excludes that group.
(setq doom-modeline-gnus-excluded-groups '("dummy.group"))
;; Or, e.g. only count a couple of important groups (whitelist):
;; (setq doom-modeline-gnus-excluded-groups
;;       (lambda (group) (not (member group '("important.group")))))
;; Or exclude groups by regex:
;; (setq doom-modeline-gnus-excluded-groups
;;       (lambda (group) (string-match-p "^nntp" group)))

;; Whether display the IRC notifications. It requires `circe', `erc' or `rcirc' package.
(setq doom-modeline-irc t)

;; Function to stylize the irc buffer names.
(setq doom-modeline-irc-stylize 'identity)

;; Whether to filter IRC notifications. It supports `circe' and `rcirc'.
(setq doom-modeline-irc-priority-only nil)

;; Whether display the battery status. It respects `display-battery-mode'.
(setq doom-modeline-battery t)

;; Whether display the time. It respects `display-time-mode'.
(setq doom-modeline-time t)

;; Whether display `doom-modeline-tab-bar-format-global' on the tab bar.
(setq doom-modeline-display-tab-bar-string 'active)

;; Whether display the misc segment on all mode lines.
;; If nil, display only if the mode line is active.
(setq doom-modeline-display-misc-in-all-mode-lines t)

;; Whether to display the remote host information.
(setq doom-modeline-remote-host t)

;; Whether to display spell information.
(setq  doom-modeline-spell nil)

;; The function to handle `buffer-file-name'.
(setq doom-modeline-buffer-file-name-function #'identity)

;; The function to handle `buffer-file-truename'.
(setq doom-modeline-buffer-file-truename-function #'identity)

;; Whether display the environment version.
(setq doom-modeline-env-version t)
;; Or for individual languages
(setq doom-modeline-env-enable-python t)
(setq doom-modeline-env-enable-ruby t)
(setq doom-modeline-env-enable-perl t)
(setq doom-modeline-env-enable-go t)
(setq doom-modeline-env-enable-elixir t)
(setq doom-modeline-env-enable-rust t)

;; Change the executables to use for the language version string
(setq doom-modeline-env-python-executable "python") ; or `python-shell-interpreter'
(setq doom-modeline-env-ruby-executable "ruby")
(setq doom-modeline-env-perl-executable "perl")
(setq doom-modeline-env-go-executable "go")
(setq doom-modeline-env-elixir-executable "iex")
(setq doom-modeline-env-rust-executable "rustc")

;; What to display as the version while a new one is being loaded
(setq doom-modeline-env-load-string "...")

;; By default, almost all segments are displayed only in the active window. To
;; display such segments in all windows, specify e.g.
(setq doom-modeline-always-visible-segments '(mu4e irc))

;; To show only a few segments in inactive windows, list them here.
;; All other segments are hidden there; the active window is unaffected.
(setq doom-modeline-inactive-segments '(buffer-info major-mode))

;; Hooks that run before/after the modeline version string is updated
(setq doom-modeline-before-update-env-hook nil)
(setq doom-modeline-after-update-env-hook nil)
```

## Programmatic Customization

You can programmatically define segments and modelines, and add segments to existing modelines.

### Defining Custom Segments

Use `doom-modeline-def-segment` to define a new segment:

```emacs-lisp
(doom-modeline-def-segment segment-name
  "Docstring describing the segment."
  ;; Body that returns the segment string
  (when some-condition
    (format "output: %s" value)))
```

Example:
```emacs-lisp
(doom-modeline-def-segment evil-state
  "Display evil state."
  (when (bound-and-true-p evil-mode)
    (format "[%s]" (symbol-name evil-state))))
```

### Defining Custom Modelines

Use `doom-modeline-def-modeline` to define a new modeline:

```emacs-lisp
(doom-modeline-def-modeline modeline-name
  '(left-hand-side segments)
  '(right-hand-side segments))
```

Example:
```emacs-lisp
(doom-modeline-def-modeline 'my-simple-line
  '(bar window-number buffer-info)
  '(major-mode time))

;; Set as the default modeline
(add-hook 'doom-modeline-mode-hook
          (lambda ()
            (doom-modeline-set-modeline 'my-simple-line t)))

;; Configure other mode-lines based on major modes
(add-to-list 'doom-modeline-mode-alist '(my-mode . my-simple-line))

;; Or disable other mode-lines
(setq 'doom-modeline-mode-alist nil)
```

### Adding Segments to Existing Modelines

- If the information is simple, add to `mode-line-misc-info` or `global-mode-string`.
- Use `doom-modeline-add-segment` to add a segment to modelines:

```emacs-lisp
;; Exclude certain modelines from automatic modification
(setq doom-modeline-excluded-modelines '(speedbar))

;; Add segment to all modelines (after anchor segment)
(doom-modeline-add-segment 'evil-state 'window-number)

;; Add segment before anchor
(doom-modeline-add-segment 'evil-state 'window-number :before)

;; Add segment to a specific modeline only
(doom-modeline-add-segment 'evil-state 'window-number :after 'main)
```

Function: `doom-modeline-add-segment SEGMENT ANCHOR &optional POSITION MODELINE`

- `SEGMENT`: The segment name to add (a symbol)
- `ANCHOR`: The segment name to anchor to (a symbol)
- `POSITION`: Can be `:before` or `:after` (default: `:after`)
- `MODELINE`: A modeline name (symbol) to add to a specific modeline, or `nil`/`'all` to add to all modelines (respecting `doom-modeline-excluded-modelines`)

### Removing Segments from Modelines

- Use `doom-modeline-remove-segment` to remove a segment from modelines:

```emacs-lisp
;; Remove segment from all modelines
(doom-modeline-remove-segment 'evil-state)

;; Remove segment from a specific modeline only
(doom-modeline-remove-segment 'evil-state 'main)
```

Function: `doom-modeline-remove-segment SEGMENT &optional MODELINE`

- `SEGMENT`: The segment name to remove (a symbol)
- `MODELINE`: A modeline name (symbol) to remove from a specific modeline, or `nil`/`'all` to remove from all modelines (respecting `doom-modeline-excluded-modelines`)

## FAQ

1. How to display icons correctly?

   [nerd-icons](https://github.com/rainstormstudio/nerd-icons.el) are necessary.
   Then run `M-x nerd-icons-install-fonts` to install the resource fonts.
   On Windows, the fonts should be installed manually. `nerd-icons` supports both
   GUI and TUI.

   If you don't like color icons, `(setq nerd-icons-color-icons nil)`
   to disable it. Please refer to [nerd-icons.el](https://github.com/rainstormstudio/nerd-icons.el)
   for details.

   If you prefer [all-the-icons](https://github.com/domtronn/all-the-icons.el), please
   use release `3.4.0`. It hasn't been supported since `4.0.0`.

1. I am experiencing the laggy issue, how to resolve it?

   Add this configuration into your init file:

   ```emacs-lisp
   ;; Don’t compact font caches during GC.
   (setq inhibit-compacting-font-caches t)
   ```

1. A ridiculous path is displayed on the mode-line while visiting a symbolink.

   It's the default behaviors of Vanilla Emacs. If you want to display the real
   names, please put this into your init file.

   ```emacs-lisp
   (setq find-file-visit-truename t)
   ```

   If the file is controlled by vc, refer to the documentation of
   `vc-follow-symlinks`.

1. Why doesn't change of branch reflect in modeline?

   Actually it's related to `magit` and `vc-mode`.

   - Workaround:
     - Revert the buffers manually.
     - `(setq auto-revert-check-vc-info t)` brings the performance issue.
   - Refer to:
     - [The mode-line information isn’t always
       up-to-date](https://magit.vc/manual/magit/The-mode_002dline-information-isn_0027t-always-up_002dto_002ddate.html)
     - [Maybe provide an alternative to VC's mode-line
       information](https://github.com/magit/magit/issues/2687)

1. How to specify font family and size in modeline?

   For example:

   ```emacs-lisp
   (setq doom-modeline-height 1) ; optional
   (if (facep 'mode-line-active)
       (set-face-attribute 'mode-line-active nil :family "Noto Sans" :height 100) ; For 29+
     (set-face-attribute 'mode-line nil :family "Noto Sans" :height 100))
   (set-face-attribute 'mode-line-inactive nil :family "Noto Sans" :height 100)
   ```

   or

   ```emacs-lisp
   (setq doom-modeline-height 1) ; optional
   (custom-set-faces
     '(mode-line ((t (:family "Noto Sans" :height 0.9))))
     '(mode-line-active ((t (:family "Noto Sans" :height 0.9)))) ; For 29+
     '(mode-line-inactive ((t (:family "Noto Sans" :height 0.9)))))
   ```

   Please refer to
   [#189](https://github.com/seagle0128/doom-modeline/issues/189) and
   [#301](https://github.com/seagle0128/doom-modeline/issues/301).

1. The right side of the modeline is cut off. How to fix it?

   - Tweak `nerd-icons-scale-factor`. e.g. `(setq nerd-icons-scale-factor 1.1)`
   - Use another font family or size. See above.

1. How to disable symbolic links expanding in mode-line?

   If you encounter the issue like this

   ![Screenshot](https://user-images.githubusercontent.com/9449246/62822565-c3f93380-bb74-11e9-95f6-f9c24a6cbd14.png)

   please try this:

   ```emacs-lisp
   ;; built-in `project' on 26+
   (setq doom-modeline-project-detection 'project)
   ;; or `find-in-project' if it's installed
   (setq doom-modeline-project-detection 'ffip)
   ```

   For more details, refer to
   [#209](https://github.com/seagle0128/doom-modeline/issues/209) and
   [#224](https://github.com/seagle0128/doom-modeline/issues/224).

1. Is `doom-modeline` able to show match count while search with `evil-search`?

   Yes. For better experience, should enable `anzu-mode` and load `evil-anzu`.

1. How to show that the R is running in inferior ess R mode?

   The ess R mode modifies `mode-line-buffer-identification` directly to display the status.
   To display the status in `doom-modeline`, you can add the status to `mode-line-process`
   or `global-mode-string` as below.

   ```emacs-lisp
   (add-hook 'inferior-ess-mode-hook
         (lambda ()
           (add-to-list 'mode-line-process '(:eval (nth ess--busy-count ess-busy-strings)))))
   ```

1. How to display company mode-line information?

   Enable `doom-modeline-minor-modes` or `(add-to-list 'global-mode-string company-lighter)`.

1. How to display LaTeX compilation information in the mode line?

   Use [process](https://github.com/haji-ali/procress) package.
   Please refer to [#387](https://github.com/seagle0128/doom-modeline/issues/387) for more details.

   ```emacs-lisp
   (require 'procress)
   (procress-load-default-svg-images)
   (add-hook 'LaTeX-mode-hook #'procress-auctex-mode)
   ```

1. How to prevent mode-line aligning with fill column in `visual-fill-column-mode`?

   Use `(setq mode-line-right-align-edge 'right-fringe)`.
   Please refer to [#672](https://github.com/seagle0128/doom-modeline/issues/672) for more details.

1. How to display match counts in `visual-replace`?

   It respects `visual-replace-display-total`, so you should use `(setq visual-replace-display-total t)` to display.

1. Why am I unable to get the GitHub notifications even though I enable `doom-modeline-github`?

   The functionality requires the `async` and `ghub` packages, and make sure the token has
   permission to access the Github repositories.

1. How to filter irc notifications to only mentions or keywords?

   Use `doom-modeline-irc-priority-only` to enable and set up your filters with
   `rcirc-keyword` for rcirc and `tracking-faces-priorities` for circe. ERC
   support is not yet available see [#820](https://github.com/seagle0128/doom-modeline/pull/820).

## Donate

If you think it's helpful for you, please consider paying a cup of coffee for
me. Thank you! :smile:

<img
src="https://user-images.githubusercontent.com/140797/65818854-44204900-e248-11e9-9cc5-3e6339587cd8.png"
alt="Alipay" width="120"/>
&nbsp;&nbsp;&nbsp;&nbsp;
<img
src="https://user-images.githubusercontent.com/140797/65818844-366ac380-e248-11e9-931c-4bd872d0566b.png"
alt="Wechat Pay" width="120"/>

<a href="https://paypal.me/seagle0128" target="_blank">
<img
src="https://www.paypalobjects.com/digitalassets/c/website/marketing/apac/C2/logos-buttons/optimize/44_Grey_PayPal_Pill_Button.png"
alt="PayPal" width="120" />
</a>
&nbsp;&nbsp;&nbsp;&nbsp;
<a href="https://www.buymeacoffee.com/s9giES1" target="_blank">
<img src="https://cdn.buymeacoffee.com/buttons/default-orange.png" alt="Buy Me A Coffee"
width="160"/>
</a>
