(* book_sheet_read and book_style_read keep their types beside book_sheet_read_at and
   book_style_read_at (bats-lang/css#98, keyword: read-at): this calls the two old forms, so
   an edit cannot drop them before their removal ticket, and the two new forms on the same
   bytes at an offset. Each tree is freed. *)
#include "share/atspre_staload.hats"
#use builder as B
#use array as A
#use css as C
staload CB = "css/src/book.sats"

implement main0 () = let
  var sheet : $B.builder(0) = $B.create()
  val () = $B.bput(sheet, "zz;p{margin:0}")
  val @(arr, len) = $B.to_arr(sheet)
  val @(len_pf | barr) = $A.barr_of_arr(arr)
  val @(frozen, view) = $A.barr_freeze(barr)
  val light = @(250, 248, 245)
  val sepia = @(244, 236, 216)
  val old_sheet = $CB.book_sheet_read(view, len, 1, light, sepia)
  val () = $CB.book_read_free(old_sheet)
  val () = println! ("old sheet read")
  val old_style = $CB.book_style_read(view, len, 1, light, sepia)
  val () = $CB.book_decls_free(old_style)
  val () = println! ("old style read")
  val at_sheet = $CB.book_sheet_read_at(view, 0, len, 1, light, sepia)
  val () = $CB.book_read_free(at_sheet)
  val () = println! ("sheet read at 0")
  val at_style = $CB.book_style_read_at(view, 0, len, 1, light, sepia)
  val () = $CB.book_decls_free(at_style)
  val () = println! ("style read at 0")
  val () = $A.cborrow_drop(frozen, view)
in $A.barr_free($A.barr_thaw(frozen)) end
