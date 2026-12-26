# AGENTS.md

Pure Elisp Emacs package (a mode-line replacement). Four root source files (`doom-modeline.el`, `doom-modeline-core.el`, `doom-modeline-segments.el`, `doom-modeline-env.el`); no Cask/Makefile.
The real version is in `doom-modeline.el` (`4.3.1`); `Eask` still declares `0.1.0`, so eask commands warn about the mismatch. Trust the package header / `Package-Requires` over Eask metadata.

## Commands

```bash
eask test ert-runner                                   # full suite; green includes 1 expected failure
eask test ert-runner test/doom-modeline-env-test.el    # one test file
eask compile                                           # byte-compiles the 4 root *.el only
eask package                                           # dist/doom-modeline-<ver>.tar, root *.el only
emacs -Q --batch -l scripts/lint-segments.el -- doom-modeline-segments.el
```

- `eask exec ert-runner` fails (`ert-runner: command not found`). Use `eask test ert-runner`.
- On a first-ever run the test command can install ert-runner into `~/.eask` and then fail to `require` it; run it again. If the eask wrapper still cannot load ert-runner locally, run the same suite directly in one batch Emacs (fastest reliable full run, used below):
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
- ert-runner has no `-s/--selector`, and eask rejects unknown flags. For a single test, load it and pass an ERT selector:
  ```bash
  eask eval '(progn (require (quote ert)) (require (quote eieio))
                    (load "test/test-helper.el")
                    (load "test/doom-modeline-check-test.el")
                    (ert-run-tests-batch-and-exit "doom-modeline-flymake"))'
  ```
  `eieio` is needed because the check tests use `oset`; ert-runner happens to load it, a bare runner does not.
- `eask compile` leaves root `*.elc` behind, and `load` prefers `.elc` even when the `.el` is newer (`load-prefer-newer` is nil). Delete `*.elc` before testing edits made after a compile.
- Harmless noise on every eask invocation: `Error loading autoloads: (void-function defmacro*)`, "Missing `lexical-binding` cookie in Eask", the `0.1.0` warning.
- `scripts/lint-segments.el` exits 0 clean / 1 on violations / 2 on parse errors; `LINT_FORMAT=json` for machine output. It inspects only `doom-modeline-def-segment` bodies in the files passed (helper definitions are not checked).

## CI (`.github/workflows/ci.yml`)

Emacs 29.4 / 30.2 / 31.1 plus snapshot (experimental): `eask package` → `eask install` → `eask test ert-runner` → `eask compile`, then the segment lint.
`Package-Requires` still declares Emacs 25.1 as the floor, so gate newer APIs with `featurep` / `(when (>= emacs-major-version N) ...)` instead of assuming the CI versions.

## Redisplay-path contract (the repo's main design rule)

Segments run on **every** redisplay, so a segment body may only read caches:

- Expensive work lives in a `doom-modeline-update-*` function invoked from hooks/advice; it fills a `doom-modeline--*` cache plus a render key, and the segment rebuilds only when that key changes.
- The key must include every option the render depends on (`doom-modeline-icon`, `doom-modeline-check-icon`, `doom-modeline-unicode-fallback`, `doom-modeline--limited-width-p`, `(display-graphic-p)`, `doom-modeline--active`, ...), otherwise the cache cannot self-invalidate.
- Invalidate on real changes only: Flymake uses a buffer-local dirty flag set by advice on `flymake--handle-report`; Flycheck compares `flycheck-current-errors` / `flycheck-last-status-change` by `eq` identity (never deep `equal` over the error list).
- When every edit genuinely changes the result (e.g. `word-count`), a per-edit cache degenerates into a scan per keystroke. Throttle the scan with `timeout-throttle` (GNU ELPA `timeout`, min version 2.1.6), passing the option as a symbol so runtime changes take effect. Because the advice closure caches one global result, tag the result with `(BUFFER . COUNT)` and keep the displayed value buffer-local; never reuse another buffer's cached count.
- `doom-modeline-def-modeline` pre-renders the RHS once with `format-mode-line` and returns a string; redisplay then scans that string for `%`-constructs again, so literal `%` must be doubled (`doom-modeline--escape-percent`, also used by `doom-modeline-display-text`). Escaping must preserve text properties (faces); width is measured on a copy so the returned RHS keeps its own faces (see `test/doom-modeline-core-perf-test.el`).
- `scripts/lint-segments.el` fails CI when a segment body calls a whole-buffer, file, subprocess or project function (`count-words`, `line-number-at-pos`, `file-exists-p`, `project-current`, `call-process`, ...). Wrap it in a cached helper; calls guarded by `(unless doom-modeline--cache ...)` are allowed, and the `check` / `lsp` segments are exempt.
- Remote TRAMP names: `doom-modeline--format-buffer-file-name` strips the prefix with `file-local-name`; never pass such a stripped path to local-filesystem functions. `file-truename` resolves it locally (and returns a bogus `/System/Volumes/Data/...` path on macOS), `file-relative-name` probes case sensitivity on its **first** argument, and `abbreviate-file-name` / `file-directory-p` also stat. On macOS `/home` is `autofs` and stalls 10–150 ms. Use `doom-modeline--file-relative-name` (restores the prefix from the remote root), `doom-modeline--shrink-path-prompt`, and for remote buffers never call `file-truename` (use cached `buffer-file-truename` or the name itself).

## Tests

- ert-runner auto-loads `test/test-helper.el`, which mocks `project-current`, `projectile-project-root` and `ffip-get-project-root-directory` to return `default-directory`; tests never need a real project. `test/.nosearch` stops package.el from recursing into the directory.
- Name tests `doom-modeline-feature/scenario`. Segments are exercised through their generated internals: `(doom-modeline-def-segment foo ...)` defines `doom-modeline-segment--foo`.
- Batch Emacs cannot render a mode line: `(format-mode-line ...)` returns `""`. Do not assert modeline output with it; stub `format-mode-line` / `doom-modeline-string-pixel-width` (see `test/doom-modeline-core-perf-test.el`) or test the helper/segment directly.
- Prove "no I/O on the redisplay path" with `cl-letf` spies on subrs (`file-truename`, `file-relative-name`, `file-directory-p`, ...) as the perf/remote tests do. Prefer `/tmp/...` for local test paths and fake TRAMP names like `/ssh:host:/tmp/...` for remote tests (no connection is made); legacy tests use synthetic `/home/user/...` paths, which still trigger the macOS autofs probe via `abbreviate-file-name`.
- Flycheck is **not** a dependency. Tests stub `flycheck-count-errors`, `flycheck-error-level-compilation-level` and set `flycheck-mode-menu-map` (see `doom-modeline-test--with-flycheck`).
- Flymake's backend-state constructor was renamed: Emacs 31 has `flymake--make-backend-state`, older versions `make-flymake--backend-state`. The helper probes both and `ert-skip`s otherwise.
- One test is deliberately `:expected-result :failed` (`doom-modeline-buffer-file-name/invalid`); "1 expected failures" is the passing baseline, do not chase it.
- Tests mutate process-wide state (`doom-modeline--fn-alist`, `doom-modeline--modelines`, ...); use dynamic `let` bindings or `unwind-protect` restore instead of leaving globals nil (some old tests reset them to nil after use — do not rely on order).

## Benchmarks

`bench/check-segment.el` (check segment, Flymake and Flycheck), `bench/segments-perf.el` (cached segments, hot vs cold) and `bench/window-number-perf.el` (`aw-update` / `set-window-parameter` calls from the ace-window path; needs a real tty, usage in its header):

```bash
emacs -Q --batch -l bench/check-segment.el
DM_DIR=/path/to/tree DM_ITERATIONS=5000 emacs -Q --batch -l bench/check-segment.el
```

`DM_DIR` and `DM_ITERATIONS` are shared; `check-segment.el` adds `DM_N` (diagnostics), `segments-perf.el` adds `DM_LINES`, `DM_FORMAT`, `DM_SMOKE`. Both call `package-initialize` and drop any installed `doom-modeline-<ver>` from `load-path`, so local sources win. For before/after numbers, point `DM_DIR` at two byte-compiled copies of the sources (`load` picks `.elc` when present). `bench/` and `test/` fall outside `files "*.el"`, so they are never packaged or compiled; keep experiments there, not in the root.

- `bench/segments-perf.el` calls segment functions directly and works in batch. To time the full `doom-modeline-format--main` closure (which calls `format-mode-line`) you need a real tty frame, e.g. `TERM=xterm-256color script -q /dev/null emacs -Q -nw -l SCRIPT.el` and write results to a file; batch `format-mode-line` returns `""`.
- Stubbing `format-mode-line` with a realistic pre-rendered RHS string isolates the closure's work in batch without needing a tty.

## Conventions worth knowing

- `doom-modeline-def-segment` byte-compiles its body at load time (unless already native-compiled) and registers it in `doom-modeline--fn-alist`.
- `doom-modeline-def-modeline` is a **function**, not a macro: pass a quoted name (`'main`), and redefining the same name updates it in place.
- `defcustom`s that change rendering get a `doom-modeline-add-variable-watcher` that re-runs the matching `doom-modeline-update-*` for live buffers, so option changes apply without a restart.
- New special modelines need an entry in `doom-modeline-mode-alist` (`doom-modeline.el`).
- `doom-modeline--active` compares `doom-modeline-current-window` with `frame-selected-window`; in batch they match by default (so it returns t). Bind/stub it to exercise the inactive path in tests or benchmarks; `doom-modeline-inactive-segments` whitelists segments shown in inactive windows.
- Do not `let`-bind buffer-local variables (`buffer-file-name`, `buffer-file-truename`) around helpers that inspect them with `(buffer-local-value ... (current-buffer))` — the dynamic binding shadows the buffer's real value (this hid remote names from the truename formatter).
- `subr-x` is required only under `eval-when-compile`, so runtime code must stick to built-ins and what `compat` provides: after `(require 'compat)` alone `string-empty-p` exists but `string-remove-suffix` does not.
