# gdrive

> Back up and restore ~/d (videos, books, ...) on Google Drive with rclone.
> ~/d/projects and ~/d/notes are left out (git, on GitHub); keys never go here (Drive is unencrypted).
> .git directories are skipped. Push and pull ask before deleting; push refuses to exceed the 15 GB free tier.
> Needs an rclone remote named "gdrive" (rclone config).

- Show what differs between local files and Drive:

`gdrive`

- Show what differs for only some subdirs of ~/d:

`gdrive {{books}} {{images}}`

- Back up ~/d:

`gdrive push`

- Back up only one subdir of ~/d:

`gdrive push {{books}}`

- Restore it on a new machine:

`gdrive pull`

- Back up without being asked about deletions:

`gdrive push --yes`
