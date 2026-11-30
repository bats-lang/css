(* The plain walk (bats-lang/css#104, keyword: plain-walk): a sheet read in the SVG paint
   grammar (3) at an offset is given its pieces with the selectors as written (no container
   prefix, no :where([data-book-element]), no :is(div, span)), so a page <style> that paints
   an SVG element matches it. The scoped walk is called beside it on the same read type. *)
#include "share/atspre_staload.hats"
#use css as C
#use array as A
staload B = "css/src/book.sats"

fn plain_pieces {l:agz}{n:nat | n >= 8}{cs:$A.cells}
  (src: !$A.cborrow(l, n, cs), light: $B.rgb256, sepia: $B.rgb256)
  : [t:nat] $B.book_pieces(cs, n, t) = let
  val read = $B.book_sheet_read_at(src, 4, 4, 3, light, sepia)
  val pieces = $B.book_sheet_pieces_plain(src, read)
  val () = $B.book_read_free(read)
in pieces end

fn scoped_pieces {l:agz}{n:nat | n >= 8}{cs:$A.cells}
  (src: !$A.cborrow(l, n, cs), light: $B.rgb256, sepia: $B.rgb256)
  : [t:nat] $B.book_pieces(cs, n, t) = let
  val read = $B.book_sheet_read_at(src, 4, 4, 3, light, sepia)
  val pieces = $B.book_sheet_pieces(src, read)
  val () = $B.book_read_free(read)
in pieces end

implement main0 () = ()
