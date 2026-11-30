# css

## read-at: a read of a sheet or a style at an offset (#98)

`book_sheet_read_at` and `book_style_read_at` read `len` bytes of a borrow from `off`, with
`off + len <= n` in the type (no runtime check), so a style that starts inside a chapter's cells
is read where it lies. The spans of the tree are indices of the borrow itself, so a walk is given
the same borrow. `book_sheet_read` and `book_style_read` keep their types beside them (the
overlap rule of repository-prototype's CLAUDE.md) and are removed by #102 once no dependent calls
them; `tests/dynamic/book_old` calls them. `tests/static/accept/book-read-at` reads at a non-zero
offset and `tests/static/reject/book-read-at-past-end` refuses an offset plus length past the
borrow; `book_tests.bats` (`bats test`) walks a sheet and a style read at an offset.
