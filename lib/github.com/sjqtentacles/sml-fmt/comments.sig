(* comments.sig

   Finds where the comments and line breaks of a source text belong in its
   re-rendered form.

   The Ast holds neither, so text printed from it has none. This module walks
   the tokens of both texts side by side and gives each printed token what stood
   before it in the source. *)

signature FMT_COMMENTS =
sig
  (* `col` is the column in the source *)
  type comment = { text : string, col : int }

  (* a space or nothing, one line break, or at least one blank line *)
  datatype break = Space | Line | Blank

  (* comments, each with the break before it, and the break after the last *)
  type run = (break * comment) list * break

  (* A printed token, what stood before it, and whether the printer has white
     space there. `text` can hold line breaks if the token is a string; `col` is
     then its column in the source. *)
  type piece = { run : run, tok : Token.token, text : string, col : int, space : bool }

  (* A comment between two tokens on one line belongs to the second, unless that
     is one of these: a token that closes, separates or starts a declaration. *)
  val closes : Token.token -> bool

  (* `printed` must be PpAst's rendering of `source`. The pieces are its tokens
     in order, up to and including EOF, except that a structure's ascription
     comes before the `=`. Every comment of `source` is in them once. *)
  val attach : { source : string, printed : string } -> piece list
end
