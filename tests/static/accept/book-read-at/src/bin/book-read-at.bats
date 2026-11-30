(* A sheet and a style attribute are read at an offset of a borrow (bats-lang/css#98,
   keyword: read-at): the offset and the length are in range by their types, so a read of
   bytes 4 to 7 of a borrow of at least 8 bytes type-checks, and so does the read of the
   rest of the borrow from an offset *)
#include "share/atspre_staload.hats"
#use css as C
#use array as A
staload B = "css/src/book.sats"

fn sheet_inside {l:agz}{n:nat | n >= 8}{cs:$A.cells}
  (src: !$A.cborrow(l, n, cs), light: $B.rgb256, sepia: $B.rgb256): $B.book_read(cs, n, 1) =
  $B.book_sheet_read_at(src, 4, 4, 1, light, sepia)

fn sheet_rest {l:agz}{n:nat}{cs:$A.cells}{off:nat | off <= n}
  (src: !$A.cborrow(l, n, cs), size: int n, off: int off, light: $B.rgb256, sepia: $B.rgb256)
  : $B.book_read(cs, n, 2) =
  $B.book_sheet_read_at(src, off, size - off, 2, light, sepia)

fn style_inside {l:agz}{n:nat | n >= 8}{cs:$A.cells}
  (src: !$A.cborrow(l, n, cs), light: $B.rgb256, sepia: $B.rgb256)
  : [r:nat] $B.book_decls(cs, n, 3, r) =
  $B.book_style_read_at(src, 4, 4, 3, light, sepia)

implement main0 () = ()
