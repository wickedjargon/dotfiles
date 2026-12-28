# Future features

## Packages to explore

- auctex, org
- writing studio (https://leanpub.com/emacswritingstudio)
- dired-kill-when-opening-new-dired-buffer

## Packages to consider

- apheleia
- editorconfig
- smartparens
- evil-snipe

## Emacs starter configs

- emacs-kick: https://github.com/LionyxML/emacs-kick
- kickstart.emacs: https://github.com/MiniApollo/kickstart.emacs
- venom-emacs: https://gitlab.com/dvrbs/venom-emacs
- prot's basic: https://protesilaos.com/codelog/2024-11-28-basic-emacs-configuration/

## Common commands for Prot's Emacs

- prot-simple.el: https://protesilaos.com/emacs/dotemacs#h:5f78e837-0d27-4390-bd9a-6d0bca57fa50

## Start using email in Emacs

Mail clients:

- Rmail
- MH-E
- Gnus
- Mu4e
- Wanderlust
- Notmuch

## Home page

Ideas for the home page (`fff-lisp/fff-home.el`):

- Pinned bookmarks: a `bookmark` item type, so one bookmark can be a line of its own.
- Reorder commands: move an item up or down without editing the config.
- Git notes on projects: a note like `(3 changed, 1 unpushed)` after a project.
- PDF progress: the page I am on after a PDF item, such as `(p. 84 of 310)`.
- Missing targets: dim an item whose file or devdocs book no longer exists.
- Live notes: refresh the mail count and the other notes on a timer while the page is visible.
- Sections: group the items under small headings such as Projects, Reading and Tools.
- Add more types: let `fff-home-add` add commands and mail searches too.
- Rename items: a command to set or change an item's label.
- Schedule refresh: a command to fetch the calendar now.
- Current event: highlight the calendar event that is happening now.
- Recent files line: a `Recent` line that opens a picker of recent files, like the Bookmarks line.

## Improve `space c p` file display

Only display file names (without path), or display file names first with the
path less prominent in grey next to them.
