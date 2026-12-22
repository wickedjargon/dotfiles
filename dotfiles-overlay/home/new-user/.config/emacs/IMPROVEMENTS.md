# Emacs config: problem areas and candidate improvements

Written 2026-12-22. Every item has one number, continuous through the
whole file, so you can answer with "do 3, 17 and 40".

- **Part A** (1-24): problems in this config.
- **Part B** (25-74): things Prot does that this config does not.
- **Part C** (75-90): my own suggestions, not from Prot.
- **Part D**: things of Prot's I looked at and would not copy.

Prot's config is the copy in `/tmp/dotfiles` (`emacs/.emacs.d`): his
`early-init.el`, `init.el` and the essentials, completion, window,
search, dired, git, langs and web modules. I skipped his email, Org
agenda and theme modules.

How sure each Part A item is:

- **verified**: I reproduced it by loading this config in batch Emacs
  (or `emacs -Q` where noted).
- **from the code**: I read it in the config and did not run it.

---

## Progress

Updated 2026-12-22. Changes are in the working tree, not yet committed:
waiting for you to confirm Emacs starts and behaves.

| Item | Status |
|------|--------|
| 1 | Done: `SPC f f` binding removed. Open: see the note on 1. |
| 2 | Done |
| 3 | Done. Also: no repeat after `SPC o`. |
| 4 | Done: `M-w` is `kill-ring-save` |
| 5 | Done: action removed |
| 6 | Done |
| 7 | Done: `key-chord` removed |
| 8 | **Later**: to discuss |
| 9 | **Later**: to discuss |
| 10 | Done |
| 11 | **Open**: question for you, see the note on 11 |
| 12 | Done |
| 13 | Done: all Org configuration and Org packages removed |
| 14 | Done |
| 15-24 | Not answered yet (17 no longer applies) |
| 25-90 | Not answered yet |

---

## Part A: problems in this config

### Bugs

1. **`SPC f f` does not work until Magit (or anything else using
   transient) has been loaded.** *verified.* `fff-transient-find` is
   defined inside `(with-eval-after-load 'transient ...)` in
   `fff-lisp/fff-transient-find.el`, so after a fresh start the command
   does not exist. Fix: `(require 'transient)` at the top of that file,
   or an autoload.

   **Done differently:** you do not use it, so the `SPC f f` binding is
   removed. **Open:** `fff-lisp/fff-transient-find.el` is still there
   and still loaded, and nothing calls it now. Delete the file?

2. **`fill-column` is 100 only in the buffer that was current during
   startup.** *verified: the default is still 70.*
   `fff-emacs-settings.el` uses `setq`; the variable is buffer-local, so
   it needs `setq-default`. **Done.**

3. **Eglot does not start by itself in `js-mode` buffers.** *verified
   with `emacs -Q`.* The eglot hook list names `javascript-mode`, which
   is only an alias: `javascript-mode-hook` never runs, `js-mode-hook`
   does. It works today only when the file opens in `js-ts-mode`. The
   list also has `c-mode` but not `c++-mode`. **Done:** the list now
   has `js-mode` and `c++-mode`.

   Added on your request: `SPC o` no longer starts a repeat. Emacs's own
   `other-window-repeat-map` made a following `o` or `O` switch windows
   again; it is now turned off for `other-window`.

4. **`M-w` in insert state is bound to `easy-kill`, which is not
   installed.** *verified: the command is undefined.* Pressing it
   signals an error. Install `easy-kill`, or bind `kill-ring-save`.
   **Done:** bound to `kill-ring-save`.

5. **Embark's file action `y` calls `yt-dlp-play-current-entry`, which
   does not exist.** *verified.* (`fff-emacs-completion.el`.)
   **Done:** the action is removed.

6. **`M-x fff-hyperspec-lookup` does not exist until the `hyperspec`
   package is loaded some other way.** *verified.* It is defined inside
   that package's `:config`, and the package is deferred. Move the
   `defun` to `:init` or to `fff-lisp`. **Done:** the `defun` is now
   at top level in `fff-emacs-lisp.el`.

### Probably not what you intend

7. **The `;;` key chord turns into `:` in every state, insert state
   included.** *from the code.* `(key-chord-define-global ";;" ":")`
   means two quick semicolons while typing (a Lisp comment, a C
   `for (;;)`) insert a colon. Defining the chord only in
   `evil-normal-state-map` and `evil-visual-state-map` keeps the
   shortcut without the side effect. **Done differently:** you do not
   use key chords, so the `key-chord` package is removed.

8. **Sub-directories become their own projects.** *verified: this
   Emacs config directory, inside the dotfiles repo, is detected as a
   separate project.* `project-vc-extra-root-markers` lists very common
   files (`README.md`, `.gitignore`, `Makefile`, `.env`, `Dockerfile`,
   `package.json`...), so any folder containing one is a project root.
   That changes what `SPC p p`, the project Ibuffer and the header-line
   path cover. Prot's list is just `(".project")`. **Later: to
   discuss.**

9. **`truncate-lines` is on by default, but `visual-line-mode` is
   turned on in every `prog-mode` buffer.** *from the code.* The comment
   says "don't wrap my text"; visual-line-mode wraps it. One of the two
   is not wanted. **Later: to discuss.**

10. **The theme watcher also re-themes a standalone terminal Emacs.**
    *from the code.* The comment in `fff-emacs-themes.el` says TTY
    frames are unaffected, but the watcher calls
    `modus-themes-load-theme` unconditionally, replacing `tty-dark`.
    **Done:** the watcher does nothing in a standalone terminal Emacs.

11. **Marginalia annotates only commands and variables.** *from the
    code.* The comment says "keep others default", but
    `marginalia-annotators` is replaced wholesale, so files, buffers,
    bookmarks and the rest get no annotations (no file sizes, dates,
    buffer modes).

    **Open.** What the code does today is what you say you prefer:
    `M-x` shows only the key binding. The one extra is variables
    (`C-h v`), which show their value and documentation. Everything
    else (files, buffers, bookmarks) shows nothing, which contradicts
    only the comment. Question: leave those without annotations (I
    would then just correct the comment), or give them Marginalia's
    defaults (file size and date, buffer mode and path)?

12. **`max-mini-window-height` changes to 10 lines the first time SLY
    loads.** *from the code.* It is a global setting inside SLY's
    `:config`, so the echo area behaves differently before and after
    the first Lisp session. **Done:** the global setting is gone.
    SLY buffers set `eldoc-echo-area-use-multiline-p` to 10 locally.
    The echo area itself now always stops at a quarter of the frame
    height, so on a frame under 40 lines a docstring gets fewer than 10
    lines.

13. **The first Dired buffer of a session loads Org.** *from the code.*
    `org-download-enable` is on `dired-mode-hook`; org-download requires
    Org, which is slow to load. **Done differently:** you do not use
    Org, so all Org configuration is removed: the `org` block (Babel
    settings), `ob-racket`, `org-download`, `evil-org`, the yasnippet
    hook on `org-mode`, and `denote-date-prompt-use-org-read-date`.
    Org itself is part of Emacs and stays available, unconfigured.
    `consult-gh` still pulls in `ox-gfm` as a dependency.

14. **`hl-todo`'s face inherits from itself**
    (`(hl-todo ((t (:inherit hl-todo :italic t))))`). *from the code.*
    Emacs ignores the loop, so the face ends up as "italic" and nothing
    else. **Done:** the face now spells out the package's default
    (bold, `#cc9393`) plus italic. Keywords are bold again.

### Risk

15. **The kill ring is saved to disk** (`savehist-additional-variables
    '(kill-ring)`). Anything you copy, passwords and keys included, is
    written in plain text to the savehist file and survives restarts.
    It can also make that file large. Prot does not persist it.

16. **Claude Code in `agent-shell` starts in `bypassPermissions`
    mode** by default (`fff-emacs-ai.el`), so it never asks before
    running commands or editing files.

17. **Org runs code blocks without asking**
    (`org-confirm-babel-evaluate nil`). Fine for your own notes; a risk
    with an Org file from somewhere else. **No longer applies:** the
    setting went with the Org configuration (item 13).

### Startup and performance

18. **Loaded at startup though not needed yet.** *verified loaded:*
    `yasnippet` (and `yas-reload-all`), `denote`, `consult`,
    `treesit-auto`, `exec-path-from-shell` (starts a shell to read your
    PATH). About 490 features are loaded after init. Deferring these is
    the usual first step if startup feels slow; see 86 for measuring.

19. **`corfu-auto-delay 0`.** Corfu's own documentation advises against
    zero: with Eglot every keystroke can trigger a server request. 0.1
    to 0.2 is the usual value.

20. **`early-init.el` restores `file-name-handler-alist` by
    overwriting it.** Handlers that a package registered during init
    are dropped. Merging the saved list with the current one avoids
    that. (Prot's file has the same flaw; this part was copied from
    him.)

### Clean-up

21. **Packages that nothing uses** (several are your own TODO notes):
    `switch-window`, `deadgrep`, `clhs`, the second `hyperspec`,
    `read-aloud` (now covered by `SPC s s`), `volatile-highlights`
    (overlaps pulsar), `diminish` (the mode line shows no minor modes).
    `doom-modeline` is no longer loaded but is still installed.

22. **Dead dumb-jump settings.** `dumb-jump-selector 'vertico` is not a
    valid value, and has no effect anyway through the xref backend. The
    `:around` advice on `dumb-jump-get-project-root` never calls the
    original, so it is really an `:override`.

23. **`when-let` and `if-let`** (in the Marginalia annotator and the
    dumb-jump advice) are obsolete in Emacs 31; `when-let*` and
    `if-let*` are the replacements.

24. **Small text slips.** A comment in `fff-emacs-settings.el` is cut
    off mid-sentence ("This replaces the old"), and
    `fff-emacs-themes.el` says "dommand t" for "demand t".

---

## Part B: what Prot does that this config does not

### Kill ring and clipboard

25. `save-interprogram-paste-before-kill t`: text copied in another
    program is put in the kill ring before an Emacs kill replaces the
    clipboard, so it is not lost.
26. `kill-do-not-save-duplicates t`: no repeated entries in the kill
    ring.

### Help

27. `help-window-keep-selected t`: following a link in a Help buffer
    reuses that window.
28. Help keys: `C-h K` `describe-keymap`, `C-h u` `apropos-user-option`,
    `C-h F` / `C-h V` `apropos-function` / `apropos-variable`.
29. `which-key` (built into Emacs 30): shows the keys available after a
    prefix. You use Embark's prefix help for this; which-key appears by
    itself after a pause.

### Minibuffer

30. `minibuffer-depth-indicate-mode`: shows `[2]` in the prompt when
    minibuffers are nested. You already allow recursive minibuffers.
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
    check would have flagged items 4, 5 and 6.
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
86. Measure startup before deferring (item 18):
    `use-package-compute-statistics t` then `M-x use-package-report`.
87. A unit test that every command bound in `fff-leader-map`,
    `fff-c-map` and the evil state maps exists. It would have caught
    items 1 and 4.
88. A unit test that byte-compiles `fff-lisp` and `fff-modules` and
    fails on "function is not known to be defined" warnings. It would
    have caught item 5.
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
