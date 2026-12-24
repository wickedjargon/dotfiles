# Use Arch packages on the host

Run everything from the dotfiles repo.

## Command-line tools

```bash
# 1. Install the package in archbox (official repos and AUR)
distrobox enter archbox -- yay -S PACKAGE

# 2. append the command (not the package) to host-names file
echo COMMAND >> dotfiles-overlay/home/new-user/.config/archbox/host-commands

# 3. Copy the list to $HOME and create the wrapper
dsync sync
distrobox enter archbox -- scripts/archbox/archbox-host-commands
```

- To remove a command from the host, delete its line and repeat step 3.
- A command Debian also has is skipped: Debian's copy wins.

## GUI apps

```bash
distrobox enter archbox -- yay -S PACKAGE
```

- The app is added to the app launcher automatically, and removed when you
  uninstall it.
- To hide an app, add its `.desktop` filename to
  `dotfiles-overlay/home/new-user/.config/archbox/launcher-skip` and run
  `dsync sync`. It disappears at the next app install or upgrade in archbox.

## New machines

To install a package on new machines too, add it to
`packages/arch-pacman-packages.txt` or `packages/arch-aur-packages.txt`.
