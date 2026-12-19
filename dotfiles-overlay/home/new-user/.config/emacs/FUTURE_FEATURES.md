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

## Improve `space c p` file display

Only display file names (without path), or display file names first with the
path less prominent in grey next to them.



Simplify
5. Use the built-in modes for typescript, go and rust. You have treesit-auto and eglot set up for the -ts-mode variants, yet you also install typescript-mode, go-mode and rust-mode. Emacs 30 ships typescript-ts-mode, go-ts-mode and rust-ts-mode, so those three packages are probably redundant.
6. Replace evil-leader. It hasn't been maintained in years. Evil now has evil-set-leader and <leader> key bindings built in, and general.el is the common alternative. This is the biggest job on the list, since your whole SPC keymap goes through it, but it's the oldest piece of your setup.
7. Consider dropping undo-fu. Emacs 28+ has undo-redo, so (setq evil-undo-system 'undo-redo) needs no extra package. Add vundo if you want a visual undo tree.
8. Consider diff-hl over git-gutter + git-gutter-fringe. It's one package instead of two and refreshes together with magit.

Make it sturdier
9. Add a startup test to the dotfiles test suite. Your pre-commit hook runs 755 tests, but none of them load the emacs config. A test could start the repo's emacs config in batch mode using your installed packages, as I did to check the reorg, and fail if any fff-emacs-* module doesn't load. That would have caught the broken intermediate commit.
