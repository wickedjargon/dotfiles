# rustbooks

> Install the Rust books from rustup's local docs into Emacs devdocs.
> Pages are in reading order, so devdocs' next/previous page keys go chapter by chapter.
> Re-run install after `rustup update`.

- Show which books are installed:

`rustbooks`

- List the books in the local Rust docs:

`rustbooks list`

- Install the default books (The Book, Rust by Example, Cargo, Reference, Nomicon, Edition Guide):

`rustbooks install`

- Install another book, e.g. the Clippy book:

`rustbooks install {{clippy}}`

- Remove a book rustbooks installed:

`rustbooks remove {{clippy}}`
