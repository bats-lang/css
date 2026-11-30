(* A sheet read in the reflow grammar (1) needs the container scope (its selectors are
   limited to the book's elements), so the plain walk, which takes only the SVG paint
   grammar (3), refuses it by type (bats-lang/css#104, keyword: plain-walk) *)
#include "share/atspre_staload.hats"
#use css as C
#use array as A
staload B = "css/src/book.sats"

fn plain_reflow {l:agz}{n:nat | n >= 8}{cs:$A.cells}
  (src: !$A.cborrow(l, n, cs), light: $B.rgb256, sepia: $B.rgb256)
  : [t:nat] $B.book_pieces(cs, n, t) = let
  val read = $B.book_sheet_read_at(src, 4, 4, 1, light, sepia)
  val pieces = $B.book_sheet_pieces_plain(src, read)
  val () = $B.book_read_free(read)
in pieces end

implement main0 () = ()
