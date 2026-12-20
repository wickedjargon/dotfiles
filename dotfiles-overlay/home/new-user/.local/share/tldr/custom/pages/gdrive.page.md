# gdrive

> Back up and restore ~/d/notes on Google Drive with rclone (keys are not backed up: Drive is unencrypted).
> The rest of ~/d (videos, books, ...) only with --all; push refuses to exceed the 15 GB free tier.
> .git directories are skipped. Push and pull ask before deleting.
> Needs an rclone remote named "gdrive" (rclone config).

- Show what differs between local files and Drive:

`gdrive`

- Back up ~/d/notes:

`gdrive push`

- Restore it on a new machine:

`gdrive pull`

- Back up all of ~/d instead of just ~/d/notes:

`gdrive push --all`

- Back up without being asked about deletions:

`gdrive push --yes`
