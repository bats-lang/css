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

## plain-walk: a layout-3 walk with plain selectors (#104)

`book_sheet_pieces_plain` and `book_sheet_walk_plain` take a sheet read in the SVG paint grammar (`book_read(cs, n, 3)`, by `book_sheet_read_at`) and hand the sink its selectors as the sheet wrote them: no `[data-book-container]` prefix, no `:where([data-book-element])`, no `:is(div, span)` scoping, a class as `.x` and an id as `#x`, so a page `<style>` that paints an SVG element matches it (quire#1066). Declarations are written as in the scoped walk (a font-family still names the generated `book-<container>-<n>`, so the walk takes the container id). `book_sheet_pieces` and `book_sheet_walk` keep their types and scoped selectors beside it (layouts 1 and 2 use them, and `book_tests` calls them, `test_plain_scoped_walk_kept`). `tests/static/accept/book-plain-walk` reads a sheet at an offset in grammar 3 and takes both forms; `tests/static/reject/book-plain-walk-reflow` gives the plain walk a reflow read (the container scope's grammar) and is refused by type; `book_tests` (`bats test`) walks SVG paint rules (`test_plain_*`).

## math-type: a MathML type selector is its name (bats-lang/quire#1178)

A math element of a chapter is made by dom's `add_math_element`, in the MathML namespace and with no
`data-book-element`, so the scoped walk's `:is(div, span):where([data-book-element="math"])` matched none and a
book's `math{font-family}` never reached its equations. A type selector that names one of MathML Core's elements
(dom's `_math_element_ok` list: `math`, `mi`, `mtable`, ...) is now written as the name alone
(`[data-book-container="c1"] math{...}`), which the container's prefix limits to the chapter's own elements; the
other type selectors are as before. Not a signature or type change (no dependent fails to check), so the old form
is not kept: the old output matched only a stray `div` or `span` named `mtable`, which no book makes. Limits: the
reader gives a MathML element a `class`, not `data-book-class`, so a class or id on one is not matched, and the
`nth-child(... of :where([data-book-element]))` counts skip them. `book_tests.bats`: `test_math_type_*` and the
Typst fixtures.
