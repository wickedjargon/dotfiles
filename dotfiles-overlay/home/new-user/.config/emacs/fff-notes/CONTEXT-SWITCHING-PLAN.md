# Context-aware buffer switching — plan

A plan to make buffer/file/management commands **context aware**: the
same key does the global thing in lowercase and the *related* thing in
uppercase, where "related" is defined by what I'm currently doing.

Supersedes the one-liner in `FUTURE_FEATURES.md`:
> emacs' `SPC x B` should be fully context aware and should have an easy
> way to set a project base dir.

## The idea

`SPC x B` is not "the project version of switch-to-buffer" — it is
"switch among buffers **related to what I'm doing right now**." In a code
file that means the project; in ERC it already means IRC buffers
(`consult-erc`, set with `fff-leader-set-key-for-mode`). The per-mode
override mechanism *is* the context dispatcher — a lightweight
alternative to a workspace package.

Two problems are kept separate on purpose:

- **Switch to the right buffer fast** → this plan (related-buffers
  dispatch). 
- **Accidentally switching to the wrong window** → a window-focus/layout
  problem. A smarter switch command does not fix it; revisit `tabspaces`
  only if it keeps happening after buffer clutter drops.

## Convention

- lowercase key = global / unscoped
- UPPERCASE key = related / context-scoped

Already followed for `b`/`B` and roughly `f`/`F`. All `consult-*` and
`project-*` commands below are available (consult and project.el are
already in use).

## Verb pairs (global → scoped)

| Verb                | Global (lowercase)             | Related / scoped (UPPER)                                           | Status                      |
|---------------------|--------------------------------|--------------------------------------------------------------------|-----------------------------|
| switch buffer       | `switch-to-buffer` (`SPC x b`) | `consult-project-buffer` or `project-switch-to-buffer` (`SPC x B`) | partial                     |
| find file           | `find-file` (`SPC x f`)        | `project-find-file` / `fff-find-file-in-project-root` (`SPC x F`)  | done                        |
| list/manage buffers | `ibuffer` (`SPC x SPC b`)      | `project-ibuffer` (`SPC x SPC B`)                                  | done                        |
| **search contents** | `consult-ripgrep`              | `consult-ripgrep` rooted at project                                | **missing — highest value** | - i think i prefer occur and rgrep over consult ripgrep
| search lines        | `consult-line`                 | `consult-line-multi` (related buffers)                             | todo                        |
| dired               | `dired`                        | `project-dired` (dired at root)                                    | todo                        |
| shell               | `eshell` (`SPC t t`)           | `project-eshell` / `project-shell`                                 | todo                        |
| shell command       | `shell-command` (`SPC x x`)    | `project-async-shell-command`                                      | todo                        |
| compile             | `compile` (`SPC c c`)          | `project-compile`                                                  | todo                        |
| query-replace       | `query-replace`                | `project-query-replace-regexp`                                     | todo                        |
| kill buffers        | `kill-buffer` (`SPC x K`)      | `project-kill-buffers` (all related)                               | todo                        |
| imenu               | `consult-imenu` (`SPC i m`)    | `consult-imenu-multi`                                              | todo                        |

Note: `consult-project-buffer` merges project **buffers + recent files +
bookmarks** into one picker — covers switch *and* recent-file in the
related scope at once. Strong candidate for `SPC x B`.

## Per-context dispatch

Keep `SPC x B` / `SPC x F` / `SPC x SPC B` as three verbs whose meaning is
redefined per major mode via `fff-leader-set-key-for-mode` (as ERC
already does).

| Context | `SPC x B` (switch related) | `SPC x SPC B` (list related) |
|---------|----------------------------|------------------------------|
| code file (default) | project buffers | project ibuffer |
| `erc-mode` | `consult-erc` ✓ done | ibuffer of ERC buffers |
| `eshell` / `vterm` | pick among shell buffers | ibuffer of shells |
| `agent-shell` (Claude) | pick among `(agent-shell-buffers)` | ibuffer of agent shells |
| `dired-mode` | pick among dired buffers | ibuffer of dired buffers |
| `Info` / `devdocs` | pick among doc buffers | — |
| any mode (fallback) | `consult-buffer` filtered to current major-mode | ibuffer filtered to mode |

`agent-shell-buffers` (the function behind `SPC g g`) is the ready-made
"related shells" list for the Claude case.

## Phased implementation

**Phase 1 — obvious global→scoped pairs (daily payoff).**
- Project-scoped ripgrep on a free `SPC x` key (e.g. `SPC x G`).
- `consult-project-buffer` on `SPC x B`.
- `project-compile`, `project-async-shell-command`, `project-dired`.
Test each, keep what sticks.

**Phase 2 — per-mode `SPC x B` / `SPC x SPC B` overrides.**
Only for contexts actually lived in: shells, Claude (`agent-shell`),
maybe dired. Do not pre-build unused ones (the "forgot the binding"
trap).

**Phase 3 — "set a project base dir" ergonomics.**
An easy way to declare/override the base dir that "related" uses when a
directory is not a recognized project (the second half of the original
FUTURE_FEATURES note). Candidates: a transient prompt, or a dir-local /
per-context variable consulted by the dispatch.

**Phase 4 — decide on `tabspaces`.**
Separate decision, based purely on whether wrong-window switches persist
after clutter drops. Not a prerequisite for phases 1–3.

## Open questions / decisions

- `SPC x B` default: `consult-project-buffer` (buffers+recent+bookmarks)
  vs plain `project-switch-to-buffer`?
- Which free `SPC x` key for project ripgrep (`G`? `/`?).
- Fallback behavior outside any project/known context — global, or a
  prompted base dir (phase 3)?
- Keep `kill-buffer`/bury philosophy (`project-kill-buffers` would really
  kill, unlike the bury-everywhere setup).

## Pointers

- Leader map + `fff-leader-set-key-for-mode`: `fff-modules/fff-emacs-evil.el`
- Existing per-mode overrides: `fff-emacs-shell.el` (eshell/vterm `c c`),
  `fff-emacs-apps.el` (erc `x B`)
- Related new command: `fff-switch-or-create-claude` / `agent-shell-buffers`
