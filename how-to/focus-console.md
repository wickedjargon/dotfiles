# Focus console (kmscon on tty2)

A text-only place to work with no graphical session, so no web browser:
switch to it with **Ctrl+Alt+F2**, log in, and run Emacs. **Ctrl+Alt+F1**
goes back.

tty2 runs [kmscon](https://github.com/kmscon/kmscon) in place of the
kernel's console. The kernel console can show only the 512 characters of
its font, so anything else (arrows, symbols, most of Unicode) comes out as
a blank or a box. kmscon draws with the system fonts and their fallbacks,
like a graphical terminal does.

Only tty2 gets it. tty1 and tty3 to tty6 stay plain consoles that do not
depend on kmscon, so there is always a way in if kmscon breaks.

## What deploy.py does

- adds the Debian backports source (`/etc/apt/sources.list.d/backports.list`):
  kmscon is not in Debian stable itself. apt takes nothing else from
  backports unless asked to.
- installs `kmscon` from it.
- enables `kmsconvt@tty2.service`. It is not started on the spot: kmscon
  takes tty2 over the next time you switch to it, or at the next boot.

## Settings

`/etc/kmscon/kmscon.conf`, for example:

```
font-name=DejaVu Sans Mono
font-size=14
```

Restart it to apply (this ends the session on tty2):

```bash
sudo systemctl restart kmsconvt@tty2.service
```

## Keys that do not arrive

`C-'`, `C-;`, `C-<return>` and the like reach Emacs in Alacritty through
the Kitty keyboard protocol, which kmscon does not speak. Use their
terminal twins (`M-'`, `M-;`, ...): `M-x fff-tty-keys-show` lists them.

## If it hangs

kmscon reads the keyboard itself on tty2, the Ctrl+Alt+F1 switch
included, so a hung kmscon can leave the keyboard dead there. From
another machine:

```bash
ssh HOST sudo systemctl restart kmsconvt@tty2.service
```

A crash is not a problem: systemd falls back to the plain login prompt on
tty2.

## Turning it off

```bash
sudo systemctl disable --now kmsconvt@tty2.service
```

tty2 is a plain console again.
