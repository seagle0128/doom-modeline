# AGENTS.md

Pure Elisp mode-line package; four root files (`doom-modeline.el`, `doom-modeline-core.el`, `doom-modeline-segments.el`, `doom-modeline-env.el`). `Eask` (`files "*.el"`) packages/compiles only those; `test/` and `bench/` are excluded. No Cask/Makefile.
`doom-modeline.el` header is authoritative (`Version: 4.3.1`, `Package-Requires`); `Eask` still says `0.1.0` and warns on every run. `Package-Requires` floors Emacs at 25.1, so gate newer APIs with `featurep` / version checks.

## Commands

```bash
eask test ert-runner                                   # CI full suite (locally often fails to require ert-runner; fallback below)
eask eval '(progn (require (quote ert)) (require (quote eieio))
                  (load "test/test-helper.el") (load "test/doom-modeline-check-test.el")
                  (ert-run-tests-batch-and-exit "doom-modeline-flymake"))'  # single test
eask compile                                           # byte-compiles the 4 root *.el only
eask package                                           # dist/doom-modeline-<ver>.tar, root *.el only
emacs -Q --batch -l scripts/lint-segments.el -- doom-modeline-segments.el
```

- `eask exec ert-runner` fails (`ert-runner: command not found`); ert-runner has no `-s/--selector`, and eask rejects unknown flags. `require 'eieio` is needed for check tests (`oset`); ert-runner loads it, bare ERT does not.
- `eask test ert-runner` can install ert-runner into `.eask/` then fail `require 'ert-runner` even on a second run. Reliable local full run (~9 s; 239 tests, 1 expected failure):
  ```bash
  emacs -Q --batch --eval '(progn
    (require (quote package)) (package-initialize)
    (add-to-list (quote load-path) ".") (add-to-list (quote load-path) "test")
    (require (quote ert)) (require (quote eieio))
    (load "test/test-helper.el")
    (dolist (f (directory-files "test" t "\\.el$"))
      (unless (string-match-p "test-helper" f) (load f)))
    (ert-run-tests-batch-and-exit))'
  ```
- `eask compile` leaves root `*.elc`; `load` prefers `.elc` even when `.el` is newer (`load-prefer-newer` is nil). Delete `*.elc` before testing later edits.
- Harmless eask noise: `Error loading autoloads: (void-function defmacro*)`, "Missing `lexical-binding` cookie in Eask", `Unmatched version 0.1.0; it should be 4.3.1`.
- CI (`.github/workflows/ci.yml`): Emacs 29.4 / 30.2 / 31.1 + snapshot (experimental): `eask package` → `eask install` → `eask test ert-runner` → `eask compile`, then segment lint.

## Redisplay-path contract (main design rule)

Segment bodies run on **every** redisplay and may only read caches; expensive work lives in `doom-modeline-update-*` invoked from hooks/advice.

- Cache render keys must include every option the render depends on (`doom-modeline-icon`, `doom-modeline-check-icon`, `doom-modeline-unicode-fallback`, `doom-modeline--limited-width-p`, `(display-graphic-p)`, `doom-modeline--active`, ...).
- Invalidate on real changes only: Flymake uses a buffer-local dirty flag set by advice on `flymake--handle-report`; Flycheck compares `flycheck-current-errors` / `flycheck-last-status-change` by `eq` (never deep `equal` over the error list).
- Scans that genuinely change on every edit (e.g. `word-count`) use `timeout-throttle` (GNU ELPA `timeout` >= 2.1.6), passing the option as a symbol so runtime changes take effect; tag the closure's global cached result `(BUFFER . COUNT)` and keep the displayed count buffer-local.
- `doom-modeline-def-modeline` pre-renders the RHS with `format-mode-line`; redisplay scans that string for `%` again, so escape literal `%` with `doom-modeline--escape-percent` (preserving text properties) and measure width on a copy so returned faces survive.
- `aw-update` relabels every window via `set-window-parameter`; call it only when `doom-modeline--aw-update-key` changes or a window still lacks a label (`doom-modeline--aw-window-path`), never per render.
- `scripts/lint-segments.el` exits 1 and fails CI when a segment body directly calls whole-buffer/file/subprocess/project functions (`count-words`, `line-number-at-pos`, `file-exists-p`, `project-current`, `call-process`, ...); `LINT_FORMAT=json` for machine output. Wrap them in cached helpers; calls guarded by `(unless doom-modeline--cache ...)` are allowed; `check` / `lsp` segments are exempt. It checks only `doom-modeline-def-segment` bodies, not helpers.
- Remote TRAMP: `doom-modeline--format-buffer-file-name` strips the prefix via `file-local-name`; never pass a stripped path to local-filesystem functions. `file-truename` stats locally (bogus `/System/Volumes/Data/...` on macOS), `file-relative-name` probes case sensitivity on its **first** argument, and `abbreviate-file-name`/`file-directory-p` also stat; macOS `/home` is `autofs` and stalls 10–150 ms. Use `doom-modeline--file-relative-name`, `doom-modeline--shrink-path-prompt`, and for remote buffers prefer cached `buffer-file-truename` or the name itself over `file-truename`.

## Tests

- ert-runner auto-loads `test/test-helper.el`, which mocks `project-current`, `projectile-project-root` and `ffip-get-project-root-directory` to return `default-directory`; `test/.nosearch` stops package.el recursion.
- Name tests `doom-modeline-feature/scenario`; `(doom-modeline-def-segment foo ...)` defines `doom-modeline-segment--foo`.
- Batch Emacs cannot render a mode line: `(format-mode-line ...)` returns `""`. Stub `format-mode-line` / `doom-modeline-string-pixel-width` or test helpers/segments directly (see `test/doom-modeline-core-perf-test.el`).
- Prove "no I/O on the redisplay path" with `cl-letf` spies on subrs (`file-truename`, `file-relative-name`, `file-directory-p`, ...). Prefer `/tmp/...` local paths and fake `/ssh:host:/tmp/...` TRAMP names; legacy `/home/user/...` paths still hit macOS autofs via `abbreviate-file-name`.
- Flycheck and ace-window are not dependencies: tests stub `flycheck-count-errors`, `flycheck-error-level-compilation-level`, `flycheck-mode-menu-map` (`doom-modeline-test--with-flycheck`) and `aw-update` (`doom-modeline-test--with-ace-window`).
- Flymake's backend-state constructor: Emacs 31 `flymake--make-backend-state`, older `make-flymake--backend-state`; helper probes both and `ert-skip`s otherwise.
- `doom-modeline-buffer-file-name/invalid` is deliberately `:expected-result :failed`; "1 expected failures" is the passing baseline.
- Tests mutate process-wide state (`doom-modeline--fn-alist`, `doom-modeline--modelines`, ...); use dynamic `let` bindings or `unwind-protect` restore, not order-dependent nil resets.

## Benchmarks

`bench/check-segment.el` (check segment), `bench/segments-perf.el` (hot vs cold cached segments), `bench/window-number-perf.el` (`aw-update`/`set-window-parameter` call counts; needs a real tty and ace-window/avy via `DM_ACE_DIR`/`DM_AVY_DIR` or a straight checkout):

```bash
emacs -Q --batch -l bench/check-segment.el
DM_DIR=/path/to/tree DM_ITERATIONS=5000 emacs -Q --batch -l bench/check-segment.el
DM_OUT=/tmp/wn.txt TERM=xterm-256color \
  script -q -c 'stty rows 60 cols 240; emacs -Q -nw -l bench/window-number-perf.el' /dev/null
```

- `DM_DIR`, `DM_ITERATIONS` are shared; `check-segment.el` adds `DM_N`, `segments-perf.el` adds `DM_LINES`/`DM_FORMAT`/`DM_SMOKE`, `window-number-perf.el` adds `DM_OUT`/`DM_WINDOWS`/`DM_SECONDS`/`DM_STREAMS`. All drop installed `doom-modeline-<ver>` from `load-path` so `DM_DIR` wins; for before/after, point `DM_DIR` at byte-compiled copies (`load` picks `.elc` first).
- To time full `doom-modeline-format--main` (which calls `format-mode-line`), use a tty frame or stub `format-mode-line` with a realistic pre-rendered RHS string.

## Conventions

- `(doom-modeline-def-segment foo BODY...)` defines `doom-modeline-segment--foo`, byte-compiles its body at load time unless native-compiled, and registers it in `doom-modeline--fn-alist`.
- `doom-modeline-def-modeline` is a **function**: pass a quoted name (`'main`); redefining updates `doom-modeline--modelines` in place.
- Rendering `defcustom`s use `doom-modeline-add-variable-watcher` to re-run `doom-modeline-update-*` for live buffers; new special modelines need an entry in `doom-modeline-mode-alist` (`doom-modeline.el`).
- `doom-modeline--active` compares `doom-modeline-current-window` with `frame-selected-window` (t in batch by default); bind/stub it for the inactive path, and `doom-modeline-inactive-segments` whitelists inactive segments.
- Do not `let`-bind buffer-local `buffer-file-name`/`buffer-file-truename` around helpers reading `(buffer-local-value ... (current-buffer))` — the dynamic binding shadows the buffer's value (this once hid remote names from the truename formatter).
- `subr-x` is `eval-when-compile` only: after `(require 'compat)` alone `string-empty-p` exists but `string-remove-suffix` does not; stick to built-ins/compat at runtime.
