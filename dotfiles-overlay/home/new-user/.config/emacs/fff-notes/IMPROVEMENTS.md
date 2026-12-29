# Emacs config: problem areas and candidate improvements

Written 2026-12-22. Every item has one number, used once in the whole
file, so you can answer with "do 9, 19 and 40".

- **Part A** (1-24): problems in this config. All fixed.
- **Part B** (28-74, with gaps): things Prot does that this config does
  not.
- **Part C** (75-90): my own suggestions, not from Prot.
- **Part D**: things of Prot's I looked at and would not copy.
- **Part E**: ideas for later.
- **Part F**: changes made but not yet confirmed in a real Emacs.
- **Part G** (91-115): things Doom Emacs does that this config does
  not.

Prot's config is the copy in `/tmp/dotfiles` (`emacs/.emacs.d`): his
`early-init.el`, `init.el` and the essentials, completion, window,
search, dired, git, langs and web modules. I skipped his email, Org
agenda and theme modules.

---

## Progress

Updated 2026-12-22. The descriptions of finished items are deleted from
this file; the numbers of the rest are unchanged, so there are gaps.

| Item | Status |
|------|--------|
| 1 | Done: `SPC f f` binding and `fff-transient-find.el` removed |
| 2 | Done: `fill-column` is 100 everywhere |
| 3 | Done: Eglot starts in `js-mode` and `c++-mode`. Also: no repeat after `SPC o`. |
| 4 | Done: `M-w` is `kill-ring-save` |
| 5 | Done: Embark `y` action removed |
| 6 | Done: `fff-hyperspec-lookup` exists from startup |
| 7 | Done: `key-chord` removed |
| 8 | Done: a project is a Git repository, or a directory with a `.project` file |
| 9 | Done: behavior kept as it is (code and Markdown wrap, the rest truncates); comments corrected |
| 10 | Done: the theme watcher leaves a terminal Emacs alone |
| 11 | Done: behavior kept as it is (`M-x` shows only the key binding); comment corrected |
| 12 | Done: echo-area height no longer changes when SLY loads |
| 13 | Done: all Org configuration and Org packages removed |
| 14 | Done: `hl-todo` face is the default plus italic |
| 15 | Done: the kill ring is no longer saved to disk |
| 16 | No longer applies: `agent-shell` was removed |
| 17 | No longer applies: the setting went with the Org configuration |
| 18 | Done: startup loads only what the first frame needs; the rest waits for the first key press, the first file, or first use |
| 19 | Done: `corfu-auto-delay` back to its default (0.2s) |
| 20 | Done: `early-init.el` keeps the file handlers added during init |
| 21 | Done: removed `shell-maker`, `acp`, `agent-shell`, `gptel`, `yeetube`, `tmr`, `read-aloud`, `gif-screencast`, `hacker-typer`, `fireplace`, `casual`, `switch-window`, `yasnippet`, `realgud`, `svelte-mode`, `pyvenv`, `deadgrep`, `wgrep`, `sublime-themes`, `zenburn-theme`, `doric-themes`, `standard-themes`, `keycast`, `posframe`, `diminish`, `markdown-toc`, `mw-thesaurus`, and earlier `key-chord`. Later the same day: `clhs`, `volatile-highlights`, `exato`, `evil-textobj-anyblock` and the separate `hyperspec` (sly's own copy is used), and `evil-iedit-state` replaced by plain `iedit`. `xclip` kept. `yasnippet` put back the next day: Eglot needs it for the snippet completions of a language server. |
| 22 | Done: dead `dumb-jump-selector` setting removed; the project-root advice is an honest `:override` |
| 23 | Done: `when-let` and `if-let` replaced by `when-let*` and `if-let*` (7 places) |
| 24 | Done: the cut-off comment is completed; "dommand" was already gone |
| 35, 46 | No longer apply as written: `wgrep` was removed |
| 86 | Done: startup was measured (per-file load times and `use-package` statistics) while doing item 18 |
| 25 | Done: `save-interprogram-paste-before-kill` is on |
| 26 | Done: `kill-do-not-save-duplicates` is on |
| 27 | Not needed: the full-screen rule already makes Help links reuse the window |
| 30 | Done: a nested minibuffer shows its depth before the prompt, in the stock `[2]` style |
| 28-90 | Not answered yet (except 30, 35, 46, 82 and 86) |
| 82, 95, 106, 113 | Chosen 2026-12-29: to do |
| 97 | Done 2026-12-29: `h` or `l` at the edge of a line no longer stops a macro. `j` and `k` at the edge of the buffer still do |
| 102 | Done 2026-12-29: a new script gets its mode when saved with its `#!` line (`fff-set-script-mode-after-save`). Not Doom's version, which sets the mode again at every save of a Fundamental-mode file and so removes its buffer-local settings |
| 103 | Done 2026-12-29: `SPC` in a y/n prompt gets "Please answer y or n". The longer prompts with more choices, such as "Save file?" on exit, still take `SPC` as yes |
| 104 | Done 2026-12-29, in part: a new build stops the one still running (`compilation-always-kill`). The other two settings were not asked for |
| 109 | Done 2026-12-29: an empty commit message opens in insert state and wraps at 72 |
| 112 | Done 2026-12-29: recentf keeps 200 files. The Dired directories and the reordering were not asked for |
| 111 | Chosen 2026-12-29, without the three bidi settings |
| 92 | Added 2026-12-29 (`kkp`, in `fff-emacs-shell.el`), not committed. Worked on a virtual display in Alacritty; to confirm in a real terminal |
| 91-115 | The rest: not answered yet |

---

## Part A: problems in this config

All fixed (items 1-24): see the table above.

---

## Part B: what Prot does that this config does not

### Help

28. Help keys: `C-h K` `describe-keymap`, `C-h u` `apropos-user-option`,
    `C-h F` / `C-h V` `apropos-function` / `apropos-variable`.
29. `which-key` (built into Emacs 30): shows the keys available after a
    prefix. You use Embark's prefix help for this; which-key appears by
    itself after a pause.

### Minibuffer

31. `file-name-shadow-mode`: dims the part of a path that typing `/` or
    `~` has overridden.
32. `minibuffer-electric-default-mode`: hides the `(default ...)` hint
    as soon as you type.
33. Case-insensitive completion: `completion-ignore-case`,
    `read-file-name-completion-ignore-case`,
    `read-buffer-completion-ignore-case`. Prescient may already give
    you most of this; worth a quick check before adding.
34. `echo-keystrokes 0.25` and `echo-keystrokes-help nil`: pending
    prefix keys show after a quarter second, without the "(C-h for
    help)" hint.
35. Embark in the minibuffer: `C-c C-e` for `embark-export` next to
    your `C-c C-o` for collect. Export of a `consult-ripgrep` search
    gives a grep buffer you can edit with wgrep.

### Windows, buffers, frames

36. `window-combination-resize t`: a new split takes space from all
    sibling windows, so they stay even.
37. `uniquify-buffer-name-style 'forward`: two `init.el` buffers are
    named `emacs/init.el` and `nvim/init.el`, not `init.el<emacs>`.
38. `undelete-frame-mode`: bring back a frame closed by accident.
39. `beframe`: each frame keeps its own buffer list. Possibly relevant
    to `CONTEXT-SWITCHING-PLAN.md`.
40. `frame-inhibit-implied-resize 'force` in `early-init.el`: the frame
    is not resized while fonts and bars are set up at startup.
41. `inhibit-x-resources t` and `use-file-dialog nil` in
    `early-init.el`.

### Search, xref, grep

42. `xref-search-program 'ripgrep`: faster "find references".
43. `xref-show-definitions-function`
    `#'xref-show-definitions-completing-read`: pick among several
    definitions in the minibuffer instead of a separate buffer. (With
    Consult installed, `consult-xref` is the better picker: see 76.)
44. `xref-file-name-display 'project-relative`: shorter paths in xref
    buffers.
45. ripgrep as `grep-program`, with `grep-use-headings` (Emacs 30).
46. wgrep: `wgrep-auto-save-buffer t` (edits are saved when you
    finish) and `wgrep-change-readonly-file t`.

### Dired

47. `dired-create-destination-dirs 'ask` and
    `dired-create-destination-dirs-on-trailing-dirsep t`: copying or
    moving to a directory that does not exist offers to create it.
48. `dired-vc-rename-file t`: renaming a tracked file in Dired uses
    `git mv`.
49. `wdired-allow-to-change-permissions t` and
    `wdired-create-parent-directories t`.
50. `dired-make-directory-clickable t` and `dired-mouse-drag-files t`
    (Emacs 29): click path parts in the header, drag files into other
    programs.
51. `dired-isearch-filenames 'dwim`: search matches file names only
    when point is on one.
52. Listing switches `-v` (natural sort: `file2` before `file10`) and
    `--time-style=long-iso`.
53. `dired-preview`: preview of the file at point in a side window.
54. `trashed`: a Dired-like view of the trash, to restore or delete.
    You already move deletions to the trash.

### Git, diff, ediff

55. `magit-diff-refine-hunk t`: highlights the changed words inside a
    changed line.
56. `git-commit-summary-max-length 50`: flags over-long commit
    subjects.
57. Ediff in one frame, side by side: `ediff-window-setup-function
    'ediff-setup-windows-plain`, `ediff-split-window-function
    'split-window-horizontally`. Without the first, Ediff opens a
    separate small control frame.
58. `vc-git-diff-switches '("--patch-with-stat" "--histogram")`:
    clearer diffs from `vc-diff`.
59. `diff-default-read-only t` and `diff-advance-after-apply-hunk t`.

### Programming

60. `show-paren-context-when-offscreen 'overlay`: when the matching
    opening paren is off screen, its line is shown at the top of the
    window. Overlaps with window-stool in part.
61. `eglot-autoshutdown t`: stops a language server when its last
    buffer is closed. Note that you bury buffers and seldom kill them,
    so this would rarely trigger (see 79).
62. `eglot-sync-connect nil`: Emacs does not block while a server
    starts.
63. `eldoc-idle-delay 1.0`: documentation in the echo area appears
    after a second of rest instead of half a second.
64. Flymake only on save: `flymake-no-changes-timeout nil`,
    `flymake-start-on-save-buffer t`. Fewer checks while typing.
65. `ansi-color-compilation-filter` on `compilation-filter-hook`:
    colors in `SPC c c` output instead of escape codes.
66. `next-error-recenter '(4)`: jumping to an error centers it.
67. Comint (shells, REPLs): `comint-prompt-read-only t`,
    `comint-input-ignoredups t`, `comint-buffer-maximum-size 9999` with
    `comint-truncate-buffer`, and `comint-osc-process-output` for
    hyperlinks and directory tracking.
68. `trusted-content` (Emacs 30) for your own Lisp directories. It only
    matters if you turn Flymake on for Emacs Lisp, which this config
    deliberately does not (see 77).
69. `markdown-fontify-code-blocks-natively t`: code blocks in Markdown
    get their language's highlighting.
70. Small modes for files you have: `sxhkdrc-mode` (you have an
    `sxhkdrc`), `csv-mode`.

### Session and misc

71. `recentf-max-saved-items 100` (yours is 25, which is little for
    `SPC x r`).
72. `bookmark-save-flag 1`: bookmarks are saved on every change, not
    only when Emacs exits.
73. Repeat maps time out: `repeat-exit-timeout 5`. Today a stray `H` or
    `L` long after `SPC H` still resizes the window.
74. A list of unsaved buffers before exit
    (`prot-simple-display-unsaved-buffers-on-exit`). You have a plain
    "Are you sure?" prompt; his shows what would be lost.

### Prot's own packages worth a look

These are whole packages, not settings:

- **`fontaine`**: named font presets. Your settings file has the note
  "for youtube change it to 150"; that is a preset.
- **`denote-journal`** and **`consult-denote`**: your Denote directory
  is `life/daily`; denote-journal is built for one note per day, and
  consult-denote adds search with preview.
- **`lin`**: a stronger current-line highlight in list buffers (Dired,
  Ibuffer, Magit log).
- **`spacious-padding`**: padding around windows and the mode line.
- **`olivetti`** / **`logos`**: centered text and a focus mode for
  reading and writing.
- **`substitute`**: rename the symbol at point within the function or
  the buffer.

(Not numbered: say the name if you want one.)

---

## Part C: my own suggestions

75. `read-extended-command-predicate`
    `#'command-completion-default-include-p`: `SPC SPC` hides commands
    that do not apply to the current mode.
76. `consult-xref` as both `xref-show-xrefs-function` and
    `xref-show-definitions-function`: definitions and references in the
    minibuffer with live preview. Replaces 43.
77. Turn Flymake on for Emacs Lisp in this config (with 68). The config
    is about 6,000 lines of Lisp with no linting; the byte-compiler
    check would have flagged three of the bugs fixed on 2026-12-22
    (commands that were bound or called but did not exist).
78. `consult-buffer` for `SPC x b`: buffers, recent files and bookmarks
    in one list, with preview.
79. `midnight-mode` (built in): closes buffers not shown for some days.
    You bury buffers and almost never kill them, so they pile up and
    language servers stay running.
80. `ws-butler`: removes trailing whitespace on save, only on lines you
    edited. You show trailing whitespace but nothing removes it.
81. `vertico-directory-tidy` on `rfn-eshadow-update-overlay-hook`:
    typing `~/` or `/` in a file prompt deletes the old path instead of
    dimming it. Alternative to 31.
82. Eglot performance: `eglot-events-buffer-config '(:size 0)` (no
    event log) and `read-process-output-max` of 1 MB.
83. `eglot-extend-to-xref t`: jumping into a library file outside the
    project keeps the language server attached there.
84. `global-auto-revert-non-file-buffers t`: Dired and other non-file
    buffers refresh too; replaces the `auto-revert-mode` hook on Dired.
85. `vundo`: a visual undo tree for the built-in undo you already use.
87. A unit test that every command bound in `fff-leader-map`,
    `fff-c-map` and the evil state maps exists. It would have caught
    two of the bugs fixed on 2026-12-22 (`SPC f f`, and `M-w` in insert
    state).
88. A unit test that byte-compiles `fff-lisp` and `fff-modules` and
    fails on "function is not known to be defined" warnings. It would
    have caught the Embark action that called a missing command
    (fixed on 2026-12-22).
89. `confirm-kill-emacs #'yes-or-no-p` in place of the hand-written
    `kill-emacs-query-functions` lambda; same behavior, one line.
90. Remove the `stt` command-line script, its completion, tldr page and
    rofi entry, now that the Emacs side is gone. (Asked before, not yet
    answered.)

---

## Part D: looked at, not recommended

- **Prot's scrolling settings** (`scroll-conservatively 1`,
  `scroll-margin 0`...): may fight with your `pixel-scroll-precision-mode`
  and evil's scrolling.
- **His isearch settings**: you search through evil and anzu.
- **His minibuffer, completion-category and `display-buffer-alist`
  libraries**: large, and you already have Vertico, Prescient and your
  own display rules.
- **`diff-hl`**: you already have git-gutter doing the same job.
- **Company, MCT, `completion-preview`**: alternatives to Corfu and
  Vertico that he keeps side by side.
- **`auto-revert-verbose t`**, **`display-time-mode`**, battery in the
  mode line: you removed these on purpose.
- **`turn-on-auto-fill` in text modes**: you use visual-line-mode for
  prose.
- **His global key overrides** (`C-a` duplicate line, `C-d` delete
  line...): written for Emacs keys, not evil.

## Part E: ideas for later

### Run code from Rust books in devdocs

Goal: while reading a Rust book in `devdocs-peruse`, select a code block
and either run it, or open it in a Rust buffer, change it, and run it,
with no prompts.

Decided 2026-12-22: config only, no forks. Built and confirmed the same
day, in `fff-modules/fff-emacs-docs.el`: with the cursor in an example,
`C-c C-c` runs it and `C-c '` copies it to a `*rust-example*` buffer,
where `C-c C-c` runs it and `C-c '` closes it. For a selection,
`M-x quickrun-region`. Markdown code blocks run the same way, in any
language quickrun knows. The keys follow Org in devdocs, Markdown and
Org, each with a `SPC` form: `SPC c c` (run), `SPC c '` (edit or
finish), `SPC c k` (discard), `SPC x s` (save back). The page shows an
example as the book does; the lines mdBook hides (kept by `rustbooks`
in a `data-full` attribute) are included when it is run or copied.

- **quickrun** (<https://github.com/emacsorphanage/quickrun>, not
  installed yet): runs a buffer or region by copying it to a temporary
  file, so a buffer with no file works. Set the buffer-local
  `quickrun-option-cmdkey` to `"rust"` to skip detection and the
  language prompt. Its mode table has `rust-mode` but not
  `rust-ts-mode`; map it in config (same for the other tree-sitter
  modes).
- **edit-indirect** (already installed): set
  `edit-indirect-guess-mode-function` to a function that returns
  `rust-ts-mode` when the parent buffer is a devdocs page of a Rust
  document; the default calls `normal-mode`, which gives Fundamental
  mode in a buffer with no file name.
- **Glue**: a hook on devdocs buffers sets both, for Rust documents
  only. The indirect buffer gets the quickrun variable too.
- **Limit**: only self-contained examples with a `fn main` run (plain
  `rustc`); fragments and examples needing crates will not compile.
- **Check first**: how devdocs records the document and the language of
  each code block.

### Third-party packages with a built-in alternative

Noted 2026-12-22, for Emacs 30.1 with 59 third-party packages. Nothing
here was tested. The Emacs 31 points are from its development branch:
check them against the release notes.

Emacs 30, a clean swap:

- **`modus-themes`**: an older version ships with Emacs. Dropping the
  package only costs the latest theme tweaks.

Emacs 30, a built-in exists but something is lost:

| Package | Built-in | What would be lost |
|---------|----------|--------------------|
| `vertico` | `fido-vertical-mode` (the `emacs-q` script uses it) | Vertico's speed and extensions; Prescient sorting |
| `marginalia` | `completions-detailed` | Most annotations; the custom key-binding column |
| `corfu` | `completion-preview-mode` (new in 30) | The popup list: it shows one inline suggestion |
| `cape` | `dabbrev-capf` for words in buffers | File-path completion (`cape-file`) |
| `evil-anzu` | `isearch-lazy-count` | Possibly the count in the mode line; depends on how evil searches |
| `pulsar` | `pulse.el` functions | The ready-made setup; the hooks would be hand-written |
| `dumb-jump` | `etags-regen-mode` (new in 30) | Jumping without tags; it is tag-based |
| `magit`, `git-timemachine` | `vc` (`vc-dir`, `vc-annotate`, `vc-region-history`) | Most of Magit's interface |
| `pdf-tools` | `doc-view` | Speed, text selection, search quality |
| `aggressive-indent` | `electric-indent-mode` | Re-indenting of surrounding code while typing |

None of these is recommended for its own sake: each trades a chosen
feature for one less package.

Emacs 31, should become replaceable:

- **`corfu-terminal`**: Emacs 31 draws child frames in a terminal, so
  Corfu's popup works in `emacs -nw` by itself. The config already
  checks for this (`tty-child-frames`).
- **`treesit-auto`**: Emacs 31 has its own switches for using
  tree-sitter modes automatically and installing missing grammars.
- **`markdown-mode`**: Emacs 31 has a built-in `markdown-ts-mode`. It
  is new and much smaller, so expect to lose commands; `gh-md` and the
  `edit-indirect` use depend on `markdown-mode` too.

Suggested: `modus-themes` now, if the newest Modus is not needed;
`corfu-terminal` and `treesit-auto` on moving to Emacs 31.

No built-in equivalent: `rainbow-delimiters`, `hl-todo`,
`expand-region`, `xclip`, `git-gutter`, `evil` and its add-ons,
`consult`, `embark`, `prescient`, `devdocs`, `denote`, `sly`, `vterm`,
`nov`, `emms`, `iedit`, `window-stool`, `web-mode`, `emmet-mode`.

### straight.el to the built-in `:vc`

Discussed 2026-12-22, not decided. In Emacs 30 use-package has a
built-in `:vc` keyword (the `vc-use-package` add-on is only for Emacs
29); `package.el` would replace straight.el.

- **Works the same**: installing from your own repository
  (`:vc (:url "https://github.com/wickedjargon/window-stool")`), and
  editing a package in place (it is a git checkout under `elpa/`).
- **Gain**: no third-party package manager to bootstrap.
- **Loss**: no lockfile of every package's commit, so `emsync`'s
  snapshot and restore have no direct replacement (about 1,000 lines
  and their tests are built on straight). Revisions can be pinned per
  package by hand.
- **Unknown**: the effect on startup time; not measured.
- **Work**: 59 `:straight` entries, the bootstrap in `init.el`, the
  advice that disables `package.el` commands.
- **If tried**: in a scratch copy first, to measure startup and see
  what `emsync` would need.

### Spell-check the parts of camelCase words

Discussed 2026-12-25, not decided. `ispell-word` (`z=`)
already checks `word_count` and `word-count` part by part. A camelCase
name is checked as one word, so a correct `wordCount` is flagged.
Aspell can split it:

```elisp
(setq ispell-extra-args '("--camel-case"))
```

- **Gain**: `wordCount`, `WordCount` and `HTTPServer` pass, and
  `wordCuont` suggests `wordCount` instead of "woodcut". `GitHub`,
  `iPhone` and ordinary words behave as before.
- **Loss**: Shift-key slips such as `THe` and `tHe` are no longer
  caught.
- **Still flagged**: names with a part that is not in the dictionary,
  such as `parseJSON`.
- **Take care**: a correction changes only the word at point. To rename
  something in code everywhere, use `M-x eglot-rename`.
- **Suggested**: turn it on everywhere, not only in code, since notes
  and Markdown mention code names too.

Tried 2026-12-25 with Aspell 0.60.8.1 in a batch Emacs.

---

## Part F: changed, not yet confirmed in a real Emacs

Made on 2026-12-22 and committed. Each was checked in a batch or a
scripted terminal Emacs where noted, but not yet tried by hand. Delete
a line once it is confirmed.

- **Rust Flymake error** ("Can't find state for rust-ts-flymake"):
  rust-ts-mode's own clippy backend no longer starts, since Eglot
  replaces it. The error depends on timing and was never reproduced,
  before or after the fix. To confirm: open Rust files for a while and
  watch `*Messages*` for the error.
- **`*Messages*` mode line**: should show the custom mode line, not the
  stock one (`U:%*-`). Checked in a terminal session.
- **Debian site files skipped** (`site-run-file` is nil): no
  `Loading /etc/emacs/site-start.d/...` lines in `*Messages*`, and a
  lower start time. Measured on a virtual display: 0.54-0.60s to
  0.44-0.48s.
- **`C-;` with plain `iedit`** (was `evil-iedit-state`, which never
  loaded): should behave as before. Not run as a real session.
- **`vib` / `dib` are parentheses only** now that
  `evil-textobj-anyblock` is gone; use `vi[`, `vi{`, `vi"` for the
  rest.
- **Kill ring**: text copied in another program should appear in
  `consult-yank-from-kill-ring` after a yank in Emacs (item 25). The
  duplicate setting (item 26) was checked in batch.
- **dumb-jump** project root (item 22): unchanged behavior, checked in
  batch only.
- **Package list links** (`fff-find-packages-with-categories`): RET
  anywhere on a line opens that package's `use-package` form in the
  same window. Checked in batch only.

Made on 2026-12-29, not committed. Checked in batch and in a terminal
Emacs on a virtual display, not yet by hand:

- **92, `kkp`**: in a new `emacs -nw` in Alacritty, `C-;`, `C-/`,
  `C-<backspace>` and `C-SPC` should work as in the GUI. `C-[` no
  longer leaves insert state there (Escape does).
- **102**: make a new file with no extension, write `#!/bin/sh`, save:
  the mode should change at once, and the evil state should not.
- **103**: `SPC` at a y/n prompt should answer nothing.
- **104**: `SPC c c` while a build runs should start the new one
  without asking.
- **109**: a new commit message should open in insert state; an amend
  in normal state.
- **Rust errors in a compilation buffer** (`fff-emacs-ide.el`): after
  `rustc` or `cargo build` fails, RET on an error should go to its
  line and column, and `next-error` should step through them. In a
  terminal Emacs they are not links yet: there rustc colors its
  output, and the color codes stay in the buffer. Item 65 fixes that.

---

## Part G: what Doom Emacs does that this config does not

Written 2026-12-29 from Doom's source: `doomemacs/core` at `49213b4`
(2026-12-12) and `doomemacs/modules` at `faf4152` (2026-12-13). Read:
the core defaults (`lisp/doom-emacs.el`) and the evil, default-keys,
vertico, corfu, undo, lsp, lookup, magit, vc, vc-gutter, dired,
emacs-lisp, tty and tree-sitter modules. Best first within each
group. Nothing here was tried in this config, except where noted.

### The top five

91. Live search of the project. `consult-ripgrep` is installed but no
    key runs it; `HELP.md` lists `rgrep`. Doom's keys: `SPC /` searches
    the project as you type, `SPC *` does the same for the symbol under
    the cursor, `SPC s s` searches the lines of this buffer
    (`consult-line`), `SPC '` reopens the last search
    (`vertico-repeat`). `SPC /`, `SPC *` and `SPC '` are free in
    `fff-leader-map`. With 35 and 46 the results can be edited in
    place.
92. The GUI's keys in a terminal: the `kkp` package (Kitty keyboard
    protocol), which Doom's tty module turns on. With it a terminal
    sends `C-;`, `C-<return>`, `S-<return>` and `C-<backspace>` as
    themselves, so most of `fff-tty-keys` would not be needed. The
    terminal must speak the protocol: Alacritty 0.15.1 is installed
    and should, but check first. Doom's code says Emacs 32 has this
    built in.
93. A lockfile in the dotfiles repo. Doom pins 562 of its 594 package
    declarations to a commit. `emsync` snapshots stay on this machine
    (`~/.local/state/emsync/snapshots`) and the repo holds no
    lockfile, so `emsync install` on a new machine clones the newest
    commit of everything: versions never run here. To do: a command
    that writes one snapshot into the repo, and `emsync install`
    checking out those commits.
94. Keys for the changes shown in the fringe. git-gutter is on, but
    none of its commands has a key. Doom: `]d` and `[d` go to the next
    and the previous change, `SPC g s` stages the one at point,
    `SPC g r` reverts it. git-gutter has all four
    (`git-gutter:next-hunk`, `git-gutter:previous-hunk`,
    `git-gutter:stage-hunk`, `git-gutter:revert-hunk`), and
    `git-gutter:popup-hunk` to show the old text.
95. Undo history that survives closing a file or restarting Emacs:
    `undo-fu-session`. It works with the built-in undo this config
    uses. Doom compresses the history with zstd (installed here),
    skips commit messages and `.gpg` files, and raises the undo limits
    to 256 kB, 2 MB and 36 MB (`undo-limit`, `undo-strong-limit`,
    `undo-outer-limit`; the defaults are 160 kB, 240 kB and 24 MB).
    Goes with 85 (`vundo`), which Doom installs too.

### Evil

96. `evil-visual-update-x-selection-p nil`. It is `t` in the running
    Emacs: each cursor move in visual state copies the selection to
    the X primary selection. Doom turns it off, for speed (xclip.el
    starts a process per copy in a terminal) and because it floods
    clipboard managers. Cost: a visual selection can no longer be
    pasted into another program with the middle mouse button.
97. `evil-kbd-macro-suppress-motion-error t`: a macro no longer stops
    when a motion such as `l` or `j` hits the end of the line or of
    the buffer.
98. Text objects. Doom adds `a` (function argument, from `evil-args`),
    `c` (comment), `f` (function), `g` (whole buffer), `i`
    (indentation level, from `evil-indent-plus`), `q` (any quote) and
    `u` (URL): `cia` changes an argument, `yig` copies the buffer,
    `vaf` selects a function. `f`, `g`, `q` and `u` are a few lines
    each in Doom's `editor/evil/autoload/textobjects.el`.
99. Operators: `gc` comments what a motion covers (`gcip`, `gc3j`;
    from `evil-nerd-commenter`), `gx` swaps two pieces of text
    (`evil-exchange`), `gl` and `gL` align lines on a character
    (`evil-lion`).
100. Bracket pairs, after Vim's unimpaired: `]e` `[e` next and
     previous error, `]t` `[t` next and previous TODO (hl-todo is
     installed), `] SPC` `[ SPC` a blank line below or above, `]b`
     `[b` next and previous buffer. The `]d` `[d` of 94 belong with
     these.
101. Three fixes Doom makes with advice: `<` and `>` keep the visual
     selection, `=` leaves the cursor where it was, and `o` or `O` on
     a comment line continues the comment.

### Files, prompts and builds

102. A new script gets its mode when it is saved. A new file with no
     extension opens in Fundamental mode and stays in it after the
     `#!` line is written and saved (checked in Emacs 30.1 with `-Q`).
     Doom runs `set-auto-mode` after a Fundamental-mode buffer is
     saved. `~/.local/bin` has 41 Python scripts with no extension.
103. `SPC` no longer answers "yes". In a y/n prompt `SPC` means `y`,
     and `SPC` is also the leader key, so a stray press confirms.
     Doom: `(define-key y-or-n-p-map " " nil)`.
104. Compile: `compilation-always-kill t` (a new build stops the one
     still running, without asking), `compilation-ask-about-save nil`
     (it saves the buffers itself) and `compilation-scroll-output
     'first-error` (the window follows the output and stops at the
     first error). With 65.
105. Auto-revert without a watcher per file.
     `global-auto-revert-mode` watches the file of every buffer, and
     this config buries buffers instead of killing them. Doom reverts
     only the buffers on screen (when a file is saved or Emacs gets
     the focus) and a buried one when it is switched to. About 40
     lines: `doom-auto-revert-mode` in `lisp/doom-emacs.el`. The gain
     was not measured here.

### Code and Git

106. Eglot. Doom's settings agree with 61, 62 and 82. Two more: a
     server is shut down 3 seconds after its last buffer closes, not
     at once, so reopening or reverting a file does not restart it;
     and `consult-eglot-symbols` jumps to any symbol of the project by
     name.
107. Emacs Lisp checks with less noise (77 is unanswered). Doom keeps
     the checker on in config files but turns off three kinds of
     byte-compiler warning, `free-vars`, `noruntime` and `unresolved`,
     which are most of the false alarms in a config. Those include
     "function is not known to be defined", so this does not replace
     87 and 88.
108. `git-link`: copy or open the web address of the current file and
     line on GitHub or Codeberg (Doom: `SPC g y` and `SPC g o o`).
109. A commit message opens in insert state when it is empty, and its
     `fill-column` is 72. With 56.
110. A doctor command. `doom doctor` runs each module's `doctor.el`,
     which checks that the outside programs the module needs exist.
     `emsync test` checks that the config loads, not that
     `rust-analyzer`, `clangd`, `csharp-ls` or `rg` can be found. An
     `emsync doctor` could, and here it could also say whether a
     program is on the host or only in archbox.

### Lower value

111. Display settings Doom makes for speed: left-to-right text only
     (`bidi-display-reordering`, `bidi-paragraph-direction`,
     `bidi-inhibit-bpa`), `fast-but-imprecise-scrolling`,
     `redisplay-skip-fontification-on-input`,
     `cursor-in-non-selected-windows nil` and
     `auto-window-vscroll nil`. Not measured here. The three bidi
     settings break the display of right-to-left text (Persian,
     Arabic, Hebrew); the others are safe.
112. recentf: 200 files (71 says 100; it is 25 now), Dired directories
     are added to the list, and a file moves to the top each time its
     buffer is switched to.
113. savehist also keeps the registers and the search history
     (`register-alist`, `search-ring`, `regexp-search-ring`). Doom
     saves the kill ring as well, which this config leaves out on
     purpose.
114. Loading when idle. Doom's core has a loader that requires a list
     of packages one at a time while Emacs is idle, and stops as soon
     as a key is pressed. Here it could take the wait out of the first
     `SPC m m` (Magit). Doom itself uses it only for small built-in
     libraries and Org.
115. Ediff: Doom puts the window layout back when Ediff quits. With
     57.

### On this list already, and Doom does the same

Seen in Doom's source: 29 (which-key, turned on at the first key
press), 35 (`C-c C-e` in the minibuffer exports to a buffer that can
be edited), 37, 47, 55, 56, 57, 61, 62, 65, 67 (the read-only
prompt), 68, 71, 75, 80, 81, 82 and 85.

From `FUTURE_FEATURES.md`: `apheleia` is Doom's formatter (its
`+onsave` flag formats on save), and `evil-snipe` is on by default in
Doom. Doom's debugger is `dape`.

### Looked at, not recommended

- **Popup rules, workspaces, mode line, dashboard**: this config has
  its own full-screen rule, tabs, mode line and home page.
- **lsp-mode, projectile, diff-hl, orderless, dirvish**: Doom's
  choices where this config already chose Eglot, project.el,
  git-gutter, Prescient and plain Dired.
- **`doom/escape` and its hook**: `fff-keyboard-quit-dwim` does this
  job.
- **No backup files** (`make-backup-files nil`): this config keeps
  numbered backups on purpose.
- **A cursor shape per evil state**: the box in every state was chosen
  here.
- **`evil-escape`** (leave insert state with a key pair): `key-chord`,
  which did this, was removed (item 7).
- **Tree-sitter text objects**: commented out in Doom itself, as a
  TODO.
- **The module system, the `doom` command and profiles**: these are
  the framework, not something to copy.
