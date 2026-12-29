# secrets

> Back up and restore keys through the private repo wickedjargon/secrets, encrypted with age.
> Covers ~/.ssh keys, GPG secret keys, syncthing's identity, rclone.conf, the Mullvad key, app signing keys, Google Calendar's login, upload's and shorten-url's API keys and ~/.gitconfig.
> pull never overwrites a different file: it keeps it as <name>.bak-<time>.

- Show when the keys were last backed up:

`secrets`

- Push the notes and the password store, and the keys if they changed (asks for the passphrase only then):

`secrets push`

- Restore the keys on a new machine and clone or update the password store and notes (after gh auth login):

`secrets pull`
