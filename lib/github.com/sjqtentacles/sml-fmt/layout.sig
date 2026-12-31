(* layout.sig

   Chooses the line breaks and the indentation. *)

signature FMT_LAYOUT =
sig
  (* The text of `pieces`, which are the tokens of `program` as FmtComments
     gives them, in lines of at most `width` columns where that is possible.
     Raises Fail if the tokens are not those of the program. *)
  val program : { width : int, program : Ast.program,
                  pieces : FmtComments.piece list } -> string
end
