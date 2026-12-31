(* fmt.sml - see fmt.sig *)

structure Format :> FORMAT =
struct
  val width = 80

  fun string s =
    let
      val program = Parser.parseString s
      (* with the parentheses and `op`s to write, some of them from `s` *)
      val marked = PpAst.mark (PpAst.hints s) program
      val pieces = FmtComments.attach { source = s, printed = PpAst.ppMarked marked }
      val out = FmtLayout.program { width = width, program = marked, pieces = pieces }
    in
      if Lexer.tokensOnly out <> List.map #tok pieces
      then raise Fail "Format: tokens differ"
      else if Ast.eraseProgram (Parser.parseString out) <> Ast.eraseProgram program
      then raise Fail "Format: the result is other code"
      else out
    end

  fun file path =
    let
      val ins = TextIO.openIn path
      val s = TextIO.inputAll ins
              handle e => (TextIO.closeIn ins; raise e)
      val () = TextIO.closeIn ins
    in string s end
end
