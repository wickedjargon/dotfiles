# secrets

> Back up and restore keys through the private repo wickedjargon/secrets, encrypted with age.
> Covers ~/.ssh keys, GPG secret keys, syncthing's identity and rclone.conf.
> pull never overwrites a different file: it keeps it as <name>.bak-<time>.

- Show when the keys were last backed up:

`secrets`

- Encrypt the keys and push them (after a key or syncthing change):

`secrets push`

- Restore the keys on a new machine and clone the password store and notes (after gh auth login):

`secrets pull`
