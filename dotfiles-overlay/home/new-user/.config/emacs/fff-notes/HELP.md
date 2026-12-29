# Help

Commands I use often. Run them with `M-x`.

## Email

| Key       | Command                     | What it does                      |
|-----------|-----------------------------|-----------------------------------|
|           | `fff-mail`                  | Open notmuch                      |
|           | `fff-mail-fetch`            | Fetch new mail, then open notmuch |
|           | `notmuch-search`            | Search mail                       |
| `C`       | `notmuch-mua-new-mail`      | Write a new email                 |
| `c r`     | `notmuch-show-reply-sender` | Reply to the sender               |
| `c R`     | `notmuch-show-reply`        | Reply to everyone                 |
| `C-c C-c` | `message-send-and-exit`     | Send                              |
| `C-c C-a` | `mml-attach-file`           | Attach a file                     |
| `C-c C-k` | `message-kill-buffer`       | Discard the email                 |

## Chat

| Key | Command   | What it does                                                              |
|-----|-----------|---------------------------------------------------------------------------|
|     | `fff-erc` | Connect to IRC, or pick an ERC buffer if connected; also on the home page |

## Writing

| Key       | Command                         | What it does                                         |
|-----------|---------------------------------|------------------------------------------------------|
|           | `dictionary-search`             | Look up a word, the one under the cursor by default  |
|           | `dictionary-lookup-definition`  | Show the definition of the word under the cursor     |
|           | `dictionary-match-words`        | Find words by pattern, such as a prefix              |
| `z=`      | `ispell-word`                   | Check the spelling of the word under the cursor      |
|           | `ispell`                        | Check the spelling of the selection or the buffer    |
|           | `flyspell-mode`                 | Mark misspelled words while typing                   |
| `SPC s s` | `fff-speak`                     | Read the selection, paragraph or PDF page aloud; again to stop |
|           | `count-words`                   | Count the words of the selection or the buffer       |
|           | `fff-title-case-region-or-line` | Put the selection or line in title case              |
|           | `fff-capitalize-sentences`      | Capitalize each sentence of the selection            |

## Search

| Key   | Command           | What it does                                                |
|-------|-------------------|-------------------------------------------------------------|
|       | `rgrep`           | Search file contents for a regexp, in a directory and below |
|       | `find-name-dired` | Find files by name pattern, in a directory and below        |
|       | `occur`           | List the lines of this buffer that match a regexp           |
| `M-%` | `query-replace`   | Replace text from here on, asking at each match             |

## Files

| Key       | Command                     | What it does                                      |
|-----------|-----------------------------|---------------------------------------------------|
| `SPC x f` | `find-file`                 | Open a file, starting from this directory         |
| `SPC x p` | `fff-open-file-in-projects` | Pick a project in ~/d/projects, then a file in it |
| `SPC p p` | `project-find-file`         | Open a file of the current project by name        |
| `SPC x m` | `fff-access-home-dir`       | Open a file, starting from ~                      |
| `SPC x n` | `fff-open-file-in-notes`    | Open a file, starting from ~/d/notes              |
| `SPC x /` | `fff-open-file-in-root-dir` | Open a file, starting from /                      |
| `SPC x t` | `fff-open-file-in-tmp`      | Open a file, starting from /tmp                   |
|           | `fff-copy-file-path`        | Copy the current file's path to the clipboard     |
|           | `fff-reopen-closed-file`    | Reopen the file closed last, then the one before  |
| `C-x r m` | `bookmark-set`              | Bookmark this place                               |
| `C-x r b` | `bookmark-jump`             | Go to a bookmark; also on the home page           |
| `C-x r l` | `list-bookmarks`            | List the bookmarks, to rename or delete them      |

## Buffer list

The `s` keys work in the buffer list, and filters add up.

| Key           | Command                           | What it does                                           |
|---------------|-----------------------------------|--------------------------------------------------------|
| `SPC x SPC b` | `ibuffer`                         | Open the buffer list                                   |
| `SPC x SPC B` | `fff-project-ibuffer`             | Open the buffer list of the current project            |
| `s ?`         |                                   | List all the filter keys                               |
| `s m`         | `ibuffer-filter-by-used-mode`     | Show only the buffers in one mode                      |
| `s n`         | `ibuffer-filter-by-name`          | Show only the names that match a regexp                |
| `s c`         | `ibuffer-filter-by-content`       | Show only the buffers that contain a regexp            |
| `s f`         | `ibuffer-filter-by-filename`      | Show only the file paths that match a regexp           |
| `s i`         | `ibuffer-filter-by-modified`      | Show only the buffers with unsaved changes             |
| `s v`         | `ibuffer-filter-by-visiting-file` | Show only the buffers that visit a file                |
|               | `fff-ibuffer-filter-by-project`   | Show only the buffers of a project                     |
|               | `ibuffer-filter-by-directory`     | Show only the buffers whose directory matches a regexp |
|               | `ibuffer-filter-by-process`       | Show only the buffers with a running process           |
| `s !`         | `ibuffer-negate-filter`           | Reverse the last filter: hide what it showed           |
| `s p`         | `ibuffer-pop-filter`              | Remove the last filter                                 |
| `s /`         | `ibuffer-filter-disable`          | Remove all the filters                                 |
| `s s`         | `ibuffer-save-filters`            | Save the current filters under a name                  |
| `s r`         | `ibuffer-switch-to-saved-filters` | Use saved filters                                      |

## Claude

| Key       | Command                                   | What it does                                    |
|-----------|-------------------------------------------|-------------------------------------------------|
| `SPC g g` | `fff-switch-or-create-claude`             | Switch to the most recent Claude buffer, or start one |
| `SPC g G` | `agent-shell-anthropic-start-claude-code` | Start a new Claude Code shell                   |
|           | `agent-shell`                             | Start an agent shell, or reuse an existing one  |
|           | `agent-shell-interrupt`                   | Stop what the agent is doing                    |
|           | `agent-shell-set-session-model`           | Change the model of this session                |
|           | `agent-shell-restart`                     | Clear the conversation: restart the shell in the same project |
|           | `agent-shell-resume-session`              | Resume an earlier session                       |

## Code

| Key       | Command                              | What it does                                               |
|-----------|--------------------------------------|------------------------------------------------------------|
| `K`       | `eldoc-doc-buffer`                   | Show the full documentation of the symbol under the cursor |
|           | `eldoc`                              | Show its short documentation in the echo area              |
| `C-h`     | `fff-corfu-documentation`            | Show the documentation of the selected completion          |
| `g d`     | `xref-find-definitions`              | Go to the definition, in libraries too                     |
| `g D`     | `xref-find-definitions-other-window` | Go to the definition, in another window                    |
| `M-,`     | `xref-go-back`                       | Go back to where I was                                     |
| `g r`     | `xref-find-references`               | List every use of the symbol                               |
|           | `xref-find-apropos`                  | Find symbols of the project by name                        |
|           | `eglot-find-typeDefinition`          | Go to the definition of the symbol's type                  |
|           | `eglot-find-implementation`          | Go to the implementations of a trait or method             |
| `SPC i m` | `consult-imenu`                      | Jump to a function or type in this file                    |
| `C-j`     | `fff-next-section`                   | Go to the next function, type or heading; in every mode    |
| `C-k`     | `fff-previous-section`               | Go to the previous function, type or heading               |
|           | `eglot-code-actions`                 | List the fixes and refactorings offered here               |
|           | `eglot-rename`                       | Rename the symbol everywhere                               |
|           | `consult-flymake`                    | Pick an error or warning in this file                      |
|           | `flymake-show-project-diagnostics`   | List the errors and warnings of the project                |
| `SPC c c` | `compile`                            | Run a build command                                        |
| `SPC m m` | `magit`                              | Show the Git status of this repository                     |
|           | `fff-playground`                     | Open a file to write and run code in                       |

## Devdocs

From anywhere:

| Key | Command              | What it does                                |
|-----|----------------------|---------------------------------------------|
|     | `devdocs-lookup`     | Look up an entry in an installed book       |
|     | `devdocs-peruse`     | Read a book from its first page             |
|     | `fff-devdocs-grep`   | Search the full text of an installed book   |
|     | `devdocs-install`    | Download and install a book                 |
|     | `devdocs-update-all` | Reinstall every book that has a new version |

In a devdocs buffer:

| Key       | Command                  | What it does                                         |
|-----------|--------------------------|------------------------------------------------------|
| `TAB`     | `fff-devdocs-contents`   | Jump to an entry from this book's table of contents  |
| `C-j`     | `devdocs-next-page`      | Next page                                            |
| `C-k`     | `devdocs-previous-page`  | Previous page                                        |
| `g t`     | `devdocs-first-page`     | Go to the book's first page                          |
| `SPC c c` | `fff-devdocs-run-block`  | Compile and run the code block under the cursor      |
| `SPC c '` | `fff-devdocs-edit-block` | Copy the code block under the cursor to a new buffer |

## Finding things

| Key | Command               | What it does                      |
|-----|-----------------------|-----------------------------------|
|     | `fff-ring-keys-start` | Make the Chipolo on the keys ring |
|     | `fff-ring-keys-stop`  | Stop it                           |

## Music

| Key | Command | What it does            |
|-----|---------|-------------------------|
|     | `emms`  | Open the music playlist |

## Config

| Key | Command             | What it does                                                     |
|-----|---------------------|------------------------------------------------------------------|
|     | `fff-reload-config` | Load init.el and every fff-lisp and fff-modules file again       |
|     | `restart-emacs`     | Restart Emacs                                                    |
|     | `fff-usage-report`  | Show which keys, functions and packages of my config I use       |
|     | `fff-home-add`      | Add the current file, directory or devdocs book to the home page |
|     | `fff-home-remove`   | Remove an item from the home page                                |

## Help

| Key     | Command                 | What it does                                             |
|---------|-------------------------|----------------------------------------------------------|
| `C-h h` | `fff-access-help`       | Open this page                                           |
|         | `apropos`               | Find any symbol (function, command, variable) by name    |
|         | `apropos-function`      | Find functions by name                                   |
|         | `apropos-variable`      | Find variables by name                                   |
| `C-h d` | `apropos-documentation` | Find symbols by what their documentation says            |
|         | `apropos-value`         | Find variables by their current value                    |
|         | `info-apropos`          | Search the indexes of all Info manuals                   |
|         | `describe-keymap`       | List every binding in a keymap, such as `fff-leader-map` |
| `C-h b` | `embark-bindings`       | Search all keys active right now                         |
