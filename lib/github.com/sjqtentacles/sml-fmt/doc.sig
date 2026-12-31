(* doc.sig

   Text with optional line breaks, and a renderer that picks the breaks to fit
   a width.

   Rendering depends only on the document, and a break that was taken can be
   replaced by `hard` without changing the result. The formatter's idempotence
   rests on that: a break it chose is a break of the source next time. *)

signature FMT_DOC =
sig
  type doc

  val empty : doc
  val text  : string -> doc
  (* text that may have several lines and began at this column in the source;
     its later lines move as far as its first one. Several lines count as a line
     break: a group with them inside does not fit on a line. *)
  val moved : string * int -> doc
  val cat   : doc list -> doc

  val hard  : doc                    (* a line break *)
  val blank : doc                    (* a line break and a blank line *)
  (* this text, or a line break if the enclosing group does not fit on a line *)
  val soft  : string -> doc
  val group : doc -> doc

  val nest  : int * doc -> doc       (* indent the lines after the first *)
  val align : doc -> doc             (* indent them to the current column *)

  (* When `flex` asks whether the first line of an item fits, this part of it
     has to be on that line as a whole. *)
  val whole : doc -> doc

  (* `flat` and then `item`, or `item` on a line of its own, indented by `by`.
     The item stays if all of it fits, and moves if that makes it fit. An item
     that fits nowhere is broken over several lines. It then stays, indented by
     `stay`, if its first line fits and starts less than `hug` columns to the
     right of where it would move to, and in the left half of the width. A `hug`
     of the width or more puts no limit on where it starts. *)
  val flex  : { flat : string, hug : int, by : int, stay : int, item : doc } -> doc

  val render : int -> doc -> string
end
