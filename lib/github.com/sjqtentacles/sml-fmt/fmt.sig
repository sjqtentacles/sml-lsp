(* fmt.sig

   A deterministic source formatter built on the sml-mlast frontend: parse the
   text to an Ast and write it again with fixed layout rules (full
   parenthesisation of infix/typed/andalso/orelse, 2-space block indentation,
   one declaration per line, lines broken to fit 80 columns), terminated by a single newline.

   Every comment is kept, next to the token it was written next to. One that
   ends a line, or has a line to itself, still does. When a comment moves, its
   later lines move with it. Strings are kept as written.

   Blank lines between declarations, clauses, arms and items are kept as one.
   So are some line breaks; see the README.

   The defining property is idempotence: `string (string s) = string s`.
   Raises Parser.Parse / Lexer.Lex on malformed input, and
   Fail rather than return text whose tokens do not match the source's. *)

signature FORMAT =
sig
  (* Format a source string. *)
  val string : string -> string
  (* Read a file and return its formatted contents. If it cannot be opened or
     read, the Basis library's exception (normally IO.Io) passes through; the
     stream is closed either way. *)
  val file   : string -> string
end
