# My Dot Files

Here are my dotfiles intended for use on a Debian-based system. Feel free to use them if you like. Use `super + /` to get the keybindings.

## Repository Structure

| Path | Description |
|---|---|
| `deploy.py` | CLI entry point — deploys dotfiles and installs packages |
| `deploy_lib.py` | Business logic library used by `deploy.py` |
| `CLI_DESIGN.md` | Style guide for the `.local/bin` CLI utilities |
| `dotfiles-overlay/` | Filesystem mirror copied to matching system paths |
| `dotfiles-overlay/…/.local/bin/` | `pass`-inspired CLI utilities — see [CLI_DESIGN.md](CLI_DESIGN.md) |
| `dotfiles-patches/` | Patches applied to system files post-deploy |
| `firefox/` | Firefox extensions and `user.js` config |
| `how-to/` | Setup guides (Mullvad VPN, psync, timezone, cpupower) |
| `packages/` | Package lists |
| `packages/preseed.cfg` | Debian installer preseed: minimal system with NetworkManager, no desktop |
| `packages/archbox.ini` | Declarative definition of the `archbox` Arch Distrobox container |
| `scripts/` | Install and setup helper scripts |
| `tests-live/` | Shell-based integration tests |
| `tests-unit/` | Python unit tests |


## Installing Debian

Start the installer one of two ways, then follow "During the install".

### Option A: Build preseeded installer on Debian

```bash
debian-download        # netinst ISO into /tmp
debian-preseed-iso     # /tmp/debian-*-netinst-preseed.iso
debian-install         # optional: test it in a QEMU VM
lsblk
sudo dd if=/tmp/debian-*-netinst-preseed.iso of=/dev/sdX bs=4M status=progress oflag=sync
```

Boot the USB stick and pick `Install`.

### Option B: Regular netinst ISO, preseed by URL

Select `Advanced options` → `Automated install`. On the `Download debconf preconfiguration file` screen, enter:

```
https://raw.githubusercontent.com/wickedjargon/dotfiles/main/packages/preseed.cfg
```

NOTE: Unfortunately, the installer will not prompt for a `hostname` and will be set to its default, `debian`. Once install is complete, you can change it. See [Rename the machine (optional)](#rename-the-machine-optional).

### During the install

Answer wifi, hostname (Option A only), and user name and password. At `Partition disks`, select `Guided - use entire disk and set up encrypted LVM`.

### Rename the machine (optional)

After an Option B install, replace `debian` with your hostname:

```bash
sudo hostnamectl set-hostname NAME
sudo sed -i 's/\bdebian\b/NAME/g' /etc/hosts
```

## Deployment

Deploy my dotfiles and install packages to a new Debian system:

```bash
sudo apt update && sudo apt upgrade -y
git clone https://github.com/wickedjargon/dotfiles.git ~/dotfiles
cd ~/dotfiles
sudo python3 deploy.py --username "$USER" --yes --with-archbox
```

## Post-Deployment

### 1. Verify Deployment

```bash
sudo ~/d/projects/dotfiles/tests-live/run_tests.sh "$USER"
```

### 2. Run `update` script

```bash
update
```

### 3. Restore Keys

Log in to GitHub (choose **Skip** for the SSH key), then restore the SSH and GPG keys, syncthing's identity and rclone's config, and clone the password store:

```bash
gh auth login
secrets pull
```

Then pull down `~/d/notes`:

```bash
gdrive pull
```

### 4. Verify Keyring Unlock

Log out and back in, then confirm the login keyring unlocks without a prompt:

```bash
echo -n test | secret-tool store --label=test check me
secret-tool lookup check me
secret-tool clear check me
```

If prompted for a keyring password, delete stale keyrings and log in again:

```bash
rm -rf ~/.local/share/keyrings/*
```

### 5. Git & GitHub

```bash
git config --global user.name "Farzin Firouzi"
git config --global user.email "farzineff@gmail.com"
```

### 6. Claude Code

Log in on first run:

```bash
claude
```

### 7. SSH Remotes

Convert the cloned repos from HTTPS to SSH remotes:

```bash
~/d/projects/dotfiles/scripts/setup-ssh-repos.py
```

### 8. Android Password Sync

Install [Password Store](https://f-droid.org/packages/dev.msfjarvis.aps/) from F-Droid.

Copy the GPG and SSH keys to the phone:

```bash
gpg --armor --export-secret-keys > /tmp/private-key.asc
scp -P 8022 /tmp/private-key.asc ~/.ssh/id_ed25519 pixel-8:storage/downloads/
```

In Password Store:

- Settings → PGP settings → Key manager → **+** → Import from file → `Download/private-key.asc`
- Settings → Repository → Authentication key → Import SSH key → `Download/id_ed25519`
- Settings → Repository → Git server settings: URL `git@github.com:wickedjargon/pass-store.git`, authentication **Public key**
- Menu → Pull from remote

Delete the copies:

```bash
ssh -p 8022 pixel-8 'rm storage/downloads/private-key.asc storage/downloads/id_ed25519'
shred -u /tmp/private-key.asc
```

### 9. Mullvad VPN Setup

To configure the `vpn` tool to manage your Mullvad WireGuard connections, follow the guide here:

[How to Set Up Mullvad VPN](how-to/mullvad-vpn.md)

### 10. Tailscale & psync

Join the tailnet on the laptop:

```bash
sudo tailscale up
```

On the phone, install the Tailscale app and join the tailnet. Then in Termux:

```bash
pkg install openssh rsync termux-services
termux-setup-storage
passwd                # set SSH password
sshd                  # start SSH server
sv-enable sshd        # auto-start on Termux launch (after restart)
```

Back on the laptop, install the SSH key and verify:

```bash
ssh-copy-id -p 8022 pixel-8
psync status
```

### 11. Bluetooth Setup

Pair (and trust) your Bluetooth devices with `bt`:

```bash
bt toggle                    # only if Bluetooth is off
bt scan
bt pair XX:XX:XX:XX:XX:XX
bt connect XX:XX:XX:XX:XX:XX
```

### 12. Vimium Key Mappings

I set `Custom key mappings` in the Vimium extension to the below so that i only have a small subset of the keybindings the extension uses.


```
unmapAll
map h scrollLeft
map j scrollDown
map k scrollUp
map l scrollRight
map d scrollPageDown
map u scrollPageUp
map gg scrollToTop
map G scrollToBottom
map 0 zoomReset
map = zoomIn
map - zoomOut
map H goBack
map L goForward
```

### 13. Install Offline Speech Models

```bash
kokoro --install   # ~380 MB
stt --install      # ~200 MB
```

### 14. Prefetch Emacs Packages

Pre-clone all straight.el packages so Emacs's first launch is instant:

```bash
emsync
```
