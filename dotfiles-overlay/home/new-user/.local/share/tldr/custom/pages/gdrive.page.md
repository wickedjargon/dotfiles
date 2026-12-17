# gdrive

> Back up and restore ~/d, ~/.ssh and ~/.gnupg on Google Drive with rclone.
> Push and pull share one exclude list (~/d/projects, node_modules), and both ask before deleting.
> Needs an rclone remote named "gdrive" (rclone config).

- Show what differs between local files and Drive:

`gdrive`

- Back up everything to Drive:

`gdrive push`

- Restore everything from Drive (fixes ~/.ssh and ~/.gnupg permissions):

`gdrive pull`

- Restore only one target:

`gdrive pull {{d|ssh|gnupg}}`

- Back up without being asked about deletions:

`gdrive push --yes`
