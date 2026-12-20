# rustbooks

> Install Rust books into Emacs devdocs: from rustup's local docs, or free books on GitHub built with mdbook.
> Pages are in reading order, so devdocs' next/previous page keys go chapter by chapter.
> Re-run install after `rustup update`, or to update a GitHub book.

- Show which books are installed:

`rustbooks`

- List the books that can be installed:

`rustbooks list`

- Install the default books (The Book, Rust by Example, Cargo, Reference, Nomicon, Edition Guide):

`rustbooks install`

- Install another book, e.g. the Clippy book:

`rustbooks install {{clippy}}`

- Install or update every book (also: `rustup` or `github` for one source):

`rustbooks install all`

- Fetch, build and install a GitHub book (needs mdbook, e.g. in archbox):

`rustbooks install {{too-many-lists}}`

- Remove a book rustbooks installed:

`rustbooks remove {{clippy}}`
