(* An offset plus a length past the borrow is not in range: bytes 5 to 8 of a borrow of
   8 bytes, so the read is refused by the type (keyword: read-at) *)
#include "share/atspre_staload.hats"
#use css as C
#use array as A
staload B = "css/src/book.sats"

fn sheet_past {l:agz}{n:nat | n >= 8}{cs:$A.cells}
  (src: !$A.cborrow(l, n, cs), light: $B.rgb256, sepia: $B.rgb256): $B.book_read(cs, n, 1) =
  $B.book_sheet_read_at(src, 5, 4, 1, light, sepia)

implement main0 () = ()
