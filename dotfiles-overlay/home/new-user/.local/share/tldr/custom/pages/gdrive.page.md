# gdrive

> Back up and restore ~/d/notes, ~/.ssh and ~/.gnupg on Google Drive with rclone.
> The rest of ~/d (videos, books, ...) only with --all; push refuses to exceed the 15 GB free tier.
> .git directories are skipped. Push and pull ask before deleting.
> Needs an rclone remote named "gdrive" (rclone config).

- Show what differs between local files and Drive:

`gdrive`

- Back up notes, ~/.ssh and ~/.gnupg:

`gdrive push`

- Restore them on a new machine (fixes ~/.ssh and ~/.gnupg permissions):

`gdrive pull`

- Restore only one target:

`gdrive pull {{notes|ssh|gnupg}}`

- Back up all of ~/d instead of just ~/d/notes:

`gdrive push --all`

- Back up without being asked about deletions:

`gdrive push --yes`
