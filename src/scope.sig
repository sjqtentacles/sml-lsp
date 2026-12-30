(* scope.sig

   Scope resolution over one parsed source file: for every identifier, the
   declaration it refers to under the SML'97 scope rules. Covers val/fun
   (with their patterns, `rec` and `and`), type, datatype, exception, open,
   local, let, fn/case/handle matches, structures, signatures and functors,
   with separate name spaces for values, types, structures, signatures and
   functors.

   An identifier is left unresolved rather than guessed at when the file does
   not say what it means: Basis names, names from other files, and names that
   may come from an `open` or `include` of something declared elsewhere.
   Pure and deterministic. *)

signature LSP_SCOPE =
sig
  (* A declaring occurrence. `kind` is the keyword that introduces the name;
     "val" also for variables bound by patterns, "structure" also for functor
     parameters, and "constructor" for datatype constructors. *)
  type def = { name : string, kind : string, span : Pos.span }

  (* `span` is that of one name: "S.x" gives one use for S and one for x. A
     declaring occurrence is a use of itself, and the name in each further
     clause of a `fun` is a use of the first. *)
  type use = { name : string, span : Pos.span, def : def option }

  (* `program` must be the parse of `tokens`. *)
  val uses : Ast.program * Lexer.ptoken list -> use list

  (* The identifier at a position (bytes, 0-based): one that contains it, else
     one that ends there. NONE when there is none. *)
  val useAt : use list * Pos.pos -> use option
end
