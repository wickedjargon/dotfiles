# emsync

> Install, update and roll back the Emacs config's straight.el packages.
> A snapshot of every package's commit is saved before install, update, clean and snap restore.
> Snapshots live in ~/.local/state/emsync/snapshots, in straight.el's lockfile format.

- Show what's installed, missing, unused and outdated:

`emsync`

- Clone the packages and tree-sitter grammars the config adds:

`emsync install`

- Fetch and list the packages with updates, then see what's new in one:

`emsync check && emsync log {{magit}}`

- Update every package, or only the named ones:

`emsync update {{corfu vertico}}`

- Check that the config still loads after an update:

`emsync test`

- Undo the last update (go back to the newest snapshot), or put back only one package:

`emsync snap restore {{magit}}`

- List snapshots, and see what restoring an older one would change:

`emsync snap && emsync snap diff {{2026-12-02}}`

- Delete repos the config no longer uses, or recompile everything after an Emacs upgrade:

`emsync clean && emsync rebuild`
