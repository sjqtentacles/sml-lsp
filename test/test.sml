(* test.sml - sml-lsp pure handler tests over recorded JSON-RPC transcripts.

   The server core (`Lsp.handleMsg`, `Lsp.run`) is a pure function from incoming
   JSON-RPC text to outgoing serialized messages. We pin exact golden outputs
   for the lifecycle (initialize/shutdown), diagnostics (didOpen valid/invalid),
   documentSymbol, hover, go-to-definition, formatting, and error handling. *)

structure Tests =
struct
  open Harness

  val uri = "file:///a.sml"

  (* A document opened so subsequent requests have something to work on. *)
  val src = "val x = 1\nfun id y = y\n"

  fun didOpen text =
    "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didOpen\",\"params\":"
    ^ "{\"textDocument\":{\"uri\":\"" ^ uri ^ "\",\"text\":\"" ^ text ^ "\"}}}"

  fun openState () =
    let val (st, _) = Lsp.handleMsg Lsp.initial (didOpen "val x = 1\\nfun id y = y\\n")
    in st end

  fun openWith text = #1 (Lsp.handleMsg Lsp.initial (didOpen text))

  (* one-shot: feed a single message to the given state, return first output *)
  fun out1 st msg =
    case Lsp.handleMsg st msg of
        (_, res :: _) => res
      | (_, []) => "<no output>"

  fun has sub s = String.isSubstring sub s

  fun checkGolden name (got, expected) =
    if got = expected then check name true
    else (print ("    expected:\n" ^ expected ^ "\n    got:\n" ^ got ^ "\n");
          check name false)

  (* ---- transcripts ---- *)

  val initReq =
    "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}"
  val initResp =
    "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"capabilities\":{\"textDocumentSync\":1,\"documentSymbolProvider\":true,\"hoverProvider\":true,\"definitionProvider\":true,\"documentFormattingProvider\":true},\"serverInfo\":{\"name\":\"sml-lsp\",\"version\":\"0.1.0\"}}}"

  val shutdownReq =
    "{\"jsonrpc\":\"2.0\",\"id\":9,\"method\":\"shutdown\"}"
  val shutdownResp =
    "{\"jsonrpc\":\"2.0\",\"id\":9,\"result\":null}"

  val didOpenValid = didOpen "val x = 1"
  val diagValidResp =
    "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/publishDiagnostics\",\"params\":{\"uri\":\"" ^ uri ^ "\",\"diagnostics\":[]}}"

  val didOpenBad = didOpen "val x = ("

  val symReq =
    "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"textDocument/documentSymbol\",\"params\":{\"textDocument\":{\"uri\":\"" ^ uri ^ "\"}}}"
  val symResp =
    "{\"jsonrpc\":\"2.0\",\"id\":2,\"result\":[{\"name\":\"x\",\"kind\":13,\"location\":{\"uri\":\"" ^ uri ^ "\",\"range\":{\"start\":{\"line\":0,\"character\":4},\"end\":{\"line\":0,\"character\":5}}}},{\"name\":\"id\",\"kind\":12,\"location\":{\"uri\":\"" ^ uri ^ "\",\"range\":{\"start\":{\"line\":1,\"character\":4},\"end\":{\"line\":1,\"character\":6}}}}]}"

  (* line and character as raw JSON text *)
  fun hoverReq' (l, c) =
    "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"textDocument/hover\",\"params\":{\"textDocument\":{\"uri\":\"" ^ uri ^ "\"},\"position\":{\"line\":" ^ l ^ ",\"character\":" ^ c ^ "}}}"
  fun defReq' (l, c) =
    "{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":\"textDocument/definition\",\"params\":{\"textDocument\":{\"uri\":\"" ^ uri ^ "\"},\"position\":{\"line\":" ^ l ^ ",\"character\":" ^ c ^ "}}}"

  fun hoverReq (l, c) =
    "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"textDocument/hover\",\"params\":{\"textDocument\":{\"uri\":\"" ^ uri ^ "\"},\"position\":{\"line\":" ^ Int.toString l ^ ",\"character\":" ^ Int.toString c ^ "}}}"
  val hoverResp =
    "{\"jsonrpc\":\"2.0\",\"id\":3,\"result\":{\"contents\":{\"kind\":\"plaintext\",\"value\":\"val x\"}}}"

  fun defReq (l, c) =
    "{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":\"textDocument/definition\",\"params\":{\"textDocument\":{\"uri\":\"" ^ uri ^ "\"},\"position\":{\"line\":" ^ Int.toString l ^ ",\"character\":" ^ Int.toString c ^ "}}}"
  val defResp =
    "{\"jsonrpc\":\"2.0\",\"id\":4,\"result\":{\"uri\":\"" ^ uri ^ "\",\"range\":{\"start\":{\"line\":1,\"character\":4},\"end\":{\"line\":1,\"character\":6}}}}"

  val fmtReq =
    "{\"jsonrpc\":\"2.0\",\"id\":5,\"method\":\"textDocument/formatting\",\"params\":{\"textDocument\":{\"uri\":\"" ^ uri ^ "\"}}}"

  val unknownReq =
    "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"textDocument/rename\",\"params\":{}}"
  val unknownResp =
    "{\"jsonrpc\":\"2.0\",\"id\":7,\"error\":{\"code\":-32601,\"message\":\"method not found: textDocument/rename\"}}"

  (* Boundary: a JSON-RPC id larger than 2^31 (1_700_000_000_000, a ms epoch
     stamp). The json AST now stores it as an arbitrary-precision IntInf.int, so
     it parses losslessly and echoes back byte-for-byte -- MLton's fixed-width
     default int (32-bit) would have overflowed at parse under the old JInt of
     int. Poly/ML's 63-bit int would have survived, so this also guards the two
     compilers staying identical. The id is preserved verbatim in the response. *)
  val bigIdReq =
    "{\"jsonrpc\":\"2.0\",\"id\":1700000000000,\"method\":\"initialize\",\"params\":{}}"
  val bigIdResp =
    "{\"jsonrpc\":\"2.0\",\"id\":1700000000000,\"result\":{\"capabilities\":{\"textDocumentSync\":1,\"documentSymbolProvider\":true,\"hoverProvider\":true,\"definitionProvider\":true,\"documentFormattingProvider\":true},\"serverInfo\":{\"name\":\"sml-lsp\",\"version\":\"0.1.0\"}}}"

  (* An unknown-method request with a huge id round-trips the id through errObj
     the same way (id echoed verbatim; code narrowed via IntInf). *)
  val bigIdUnknownReq =
    "{\"jsonrpc\":\"2.0\",\"id\":1700000000000,\"method\":\"textDocument/rename\",\"params\":{}}"
  val bigIdUnknownResp =
    "{\"jsonrpc\":\"2.0\",\"id\":1700000000000,\"error\":{\"code\":-32601,\"message\":\"method not found: textDocument/rename\"}}"

  (* getInt narrowing on a request field: a position whose `line` is > 2^31.
     It is clamped to 2^31 - 1 on both compilers, which is past the end of the
     document, so no `Overflow` escapes and the reply is a null hover. *)
  val bigLineHoverReq =
    "{\"jsonrpc\":\"2.0\",\"id\":8,\"method\":\"textDocument/hover\",\"params\":{\"textDocument\":{\"uri\":\"" ^ uri ^ "\"},\"position\":{\"line\":1700000000000,\"character\":0}}}"

  fun runAll () =
    let
      val st = openState ()

      val () = section "lifecycle"
      val () = checkGolden "initialize" (out1 Lsp.initial initReq, initResp)
      val () = checkGolden "shutdown" (out1 Lsp.initial shutdownReq, shutdownResp)
      val () = check "initialized notification has no response"
                 (#2 (Lsp.handleMsg Lsp.initial
                        "{\"jsonrpc\":\"2.0\",\"method\":\"initialized\",\"params\":{}}") = [])

      val () = section "diagnostics"
      val () = checkGolden "didOpen valid -> empty diagnostics"
                 (out1 Lsp.initial didOpenValid, diagValidResp)
      val () = check "didOpen invalid -> severity 1"
                 (has "\"severity\":1" (out1 Lsp.initial didOpenBad)
                  andalso has "publishDiagnostics" (out1 Lsp.initial didOpenBad))

      val () = section "documentSymbol"
      val () = checkGolden "two symbols" (out1 st symReq, symResp)

      val () = section "hover"
      val () = checkGolden "hover on val x" (out1 st (hoverReq (0, 4)), hoverResp)
      val () = check "hover off-token -> null"
                 (has "\"result\":null" (out1 st (hoverReq (0, 6))))

      val () = section "definition"
      val () = checkGolden "definition of id" (out1 st (defReq (1, 4)), defResp)

      val () = section "formatting"
      val () = check "formatting returns a text edit"
                 (let val res = out1 st fmtReq
                  in has "newText" res andalso has "val x = 1" res end)

      val () = section "errors"
      val () = checkGolden "unknown request -> -32601"
                 (out1 Lsp.initial unknownReq, unknownResp)
      val () = check "unknown notification -> silent"
                 (#2 (Lsp.handleMsg Lsp.initial
                        "{\"jsonrpc\":\"2.0\",\"method\":\"$/foo\",\"params\":{}}") = [])

      val () = section "large integers (boundary)"
      val () = checkGolden "id > 2^31 round-trips in result"
                 (out1 Lsp.initial bigIdReq, bigIdResp)
      val () = checkGolden "id > 2^31 round-trips in error"
                 (out1 Lsp.initial bigIdUnknownReq, bigIdUnknownResp)
      val () = check "huge position line handled, no overflow"
                 (let val res = out1 st bigLineHoverReq
                  in has "\"jsonrpc\":\"2.0\"" res andalso has "\"id\":8" res
                     andalso has "\"result\"" res end)

      val () = section "full transcript"
      val () = check "run folds outputs in order"
                 (let val outs = Lsp.run Lsp.initial [initReq, didOpenValid, symReq, shutdownReq]
                  in List.length outs = 4 end)

      (* run a request, or any message, against a document; first output *)
      fun ask text msg = out1 (openWith text) msg
      fun errorIs code res =
        has ("\"error\":{\"code\":" ^ (if code < 0 then "-" ^ Int.toString (~code) else Int.toString code) ^ ",") res
      fun noReply st msg = #2 (Lsp.handleMsg st msg) = []
      val nullResp = "{\"jsonrpc\":\"2.0\",\"id\":3,\"result\":null}"

      val () = section "formatting keeps comments"
      fun formats name text =
        check name (has "\"newText\"" (ask text fmtReq))
      (* formatted, with the comment in the new text *)
      fun keeps name text =
        check name (let val res = ask text fmtReq
                    in has "\"newText\"" res andalso has "(* note *)" res
                       andalso not (has "\"error\"" res) end)
      val () = keeps "comment above a declaration" "(* note *)\\nval x = 1\\n"
      val () = keeps "trailing comment" "val x = 1 (* note *)"
      val () = keeps "comment after a string with an escaped quote"
                 "val s = \\\"a\\\\\\\"b\\\" (* note *)"
      val () = keeps "comment after a char literal of a quote"
                 "val c = #\\\"\\\\\\\"\\\" (* note *)"
      val () = check "the edit is the text of sml-fmt"
                 (has "\"newText\":\"(* note *)\\nval x = 1 (* one *)\\n\""
                      (ask "(* note *)\\nval   x=1 (* one *)" fmtReq))
      val () = formats "comment opener inside a string is no comment"
                 "val s = \\\"(* no *)\\\""
      (* The backslash that closes a gap does not escape the next character, and
         \^\ is one escape, so both strings end at the quote that follows. *)
      val () = keeps "comment after a string ending in a gap"
                 "val s = \\\"a\\\\\\n  \\\\\\\" (* note *)"
      val () = keeps "comment after a string ending in \\^\\"
                 "val s = \\\"\\\\^\\\\\\\" (* note *)"
      val () = formats "comment opener in a string after one ending in a gap"
                 "val s = \\\"a\\\\\\n  \\\\\\\" val t = \\\"(* no *)\\\""

      val () = section "handler never raises"
      val () = check "escape \\999 -> a diagnostic"
                 (let val res = out1 Lsp.initial (didOpen "val s = \\\"\\\\999\\\"")
                  in has "publishDiagnostics" res andalso has "\"severity\":1" res end)
      val () = check "hover at character -1 -> -32602"
                 (errorIs ~32602 (out1 st (hoverReq' ("0", "-1"))))
      val () = check "definition at line -1 -> -32602"
                 (errorIs ~32602 (out1 st (defReq' ("-1", "0"))))

      val () = section "declared names"
      fun names text =
        let
          fun go s =
            let val (_, r) = Substring.position "\"name\":\"" s
            in if Substring.isEmpty r then []
               else let val (nm, rest) = Substring.splitl (fn c => c <> #"\"")
                                           (Substring.triml 8 r)
                    in Substring.string nm :: go rest end end
        in go (Substring.full (ask text symReq)) end
      fun checkNames text expected =
        checkStringList text (expected, names text)
      val () = checkNames "val _ = print 1" []
      val () = checkNames "val rec f = fn x => x" ["f"]
      val () = checkNames "fun op + (a, b) = a" ["+"]
      val () = checkNames "val op f = 1" ["f"]
      val () = checkNames "fun 'a op ++ (a : 'a, b) = a" ["++"]
      val () = checkNames "val rec op g = fn x => x" ["g"]
      val () = checkNames "val record = 1 val opt = 2" ["record", "opt"]
      val () = checkNames "val s = \\\"\\\\ \\\\\\\" val t = 1" ["s", "t"]
      val () = checkNames "val s = \\\"\\\\^\\\\\\\" val t = 1" ["s", "t"]
      val () = check "position is that of the name, not of rec"
                 (has "\"start\":{\"line\":0,\"character\":8},\"end\":{\"line\":0,\"character\":9}"
                    (ask "val rec f = fn x => x" symReq))

      val () = section "lifecycle phases"
      fun after st msgs = List.foldl (fn (m, s) => #1 (Lsp.handleMsg s m)) st msgs
      val exitNote = "{\"jsonrpc\":\"2.0\",\"method\":\"exit\"}"
      val down = after st [shutdownReq]
      val () = check "request before initialize -> -32002"
                 (errorIs ~32002 (out1 Lsp.uninitialized symReq))
      val () = check "notification before initialize is dropped"
                 (noReply Lsp.uninitialized didOpenValid
                  andalso has "\"result\":[]"
                            (out1 (after Lsp.uninitialized [didOpenValid, initReq]) symReq))
      val () = check "request after shutdown -> -32600" (errorIs ~32600 (out1 down symReq))
      val () = check "notification after shutdown is dropped" (noReply down didOpenValid)
      val () = check "nothing is answered after exit"
                 (noReply (after down [exitNote]) symReq
                  andalso noReply (after st [exitNote]) symReq
                  andalso noReply (after Lsp.uninitialized [exitNote]) initReq)
      val () = check "initial needs no initialize, uninitialized accepts it"
                 (has "\"result\":[" (out1 Lsp.initial symReq)
                  andalso has "\"result\":[]"
                            (out1 (after Lsp.uninitialized [initReq]) symReq))

      val () = section "malformed messages"
      val () = checkGolden "invalid JSON -> -32700, id null"
                 (out1 Lsp.initial "{",
                  "{\"jsonrpc\":\"2.0\",\"id\":null,\"error\":{\"code\":-32700,\"message\":\"parse error\"}}")
      val () = check "array -> -32600" (errorIs ~32600 (out1 Lsp.initial "[1]"))
      val () = check "id without method -> -32600 with that id"
                 (let val res = out1 Lsp.initial "{\"jsonrpc\":\"2.0\",\"id\":6}"
                  in errorIs ~32600 res andalso has "\"id\":6" res end)
      val () = check "method that is not a string -> -32600"
                 (errorIs ~32600 (out1 Lsp.initial "{\"jsonrpc\":\"2.0\",\"id\":6,\"method\":5}"))
      val () = check "client responses are ignored"
                 (noReply Lsp.initial "{\"jsonrpc\":\"2.0\",\"id\":6,\"result\":null}"
                  andalso noReply Lsp.initial "{\"jsonrpc\":\"2.0\",\"id\":6,\"error\":{\"code\":1,\"message\":\"\"}}")

      val () = section "invalid params"
      fun bare method =
        "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"textDocument/" ^ method
        ^ "\",\"params\":{\"textDocument\":{\"uri\":\"" ^ uri ^ "\"}}}"
      val () = check "hover without a position -> -32602"
                 (errorIs ~32602 (out1 st (bare "hover")))
      val () = check "definition without a position -> -32602"
                 (errorIs ~32602 (out1 st (bare "definition")))
      val () = check "fractional line -> -32602"
                 (errorIs ~32602 (out1 st (hoverReq' ("0.5", "0"))))
      val () = check "missing uri -> -32602"
                 (errorIs ~32602 (out1 st
                    "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"textDocument/documentSymbol\",\"params\":{}}"))
      val () = check "didOpen without a uri is dropped"
                 (noReply st
                    "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didOpen\",\"params\":{\"textDocument\":{\"text\":\"\"}}}")
      val () = checkGolden "line past 2^31 -> null, not line 0"
                 (out1 st (hoverReq' ("1700000000000", "0")), nullResp)
      val () = checkGolden "character past 2^31 -> end of line"
                 (out1 st (hoverReq' ("1", "1700000000000")),
                  out1 st (hoverReq (1, 12)))

      val () = section "didChange"
      fun change cs =
        "{\"jsonrpc\":\"2.0\",\"method\":\"textDocument/didChange\",\"params\":{\"textDocument\":{\"uri\":\""
        ^ uri ^ "\"},\"contentChanges\":" ^ cs ^ "}}"
      fun symbolsAfter cs = out1 (after st [change cs]) symReq
      val () = check "the last change wins"
                 (let val res = symbolsAfter "[{\"text\":\"val a = 1\"},{\"text\":\"val b = 2\"}]"
                  in has "\"name\":\"b\"" res andalso not (has "\"name\":\"a\"" res) end)
      val () = checkGolden "no changes leave the document alone" (symbolsAfter "[]", symResp)
      val () = checkGolden "a change without text leaves the document alone"
                 (symbolsAfter "[{}]", symResp)

      val () = section "UTF-16 columns"
      (* U+00E9 is 2 bytes and 1 unit; U+1D11E is 4 bytes and 2 units. *)
      val accent = openWith "(* \195\169 *) val y = 1"
      val clef = openWith "(* \240\157\132\158 *) val y = 1"
      fun symAt (l, c) res =
        has ("\"start\":{\"line\":" ^ Int.toString l ^ ",\"character\":"
             ^ Int.toString c ^ "}") res
      val () = check "symbol after a 2-byte character" (symAt (0, 12) (out1 accent symReq))
      val () = check "symbol after a surrogate pair" (symAt (0, 13) (out1 clef symReq))
      val () = check "hover after a 2-byte character"
                 (has "\"val y\"" (out1 accent (hoverReq (0, 12))))
      val () = check "hover after a surrogate pair"
                 (has "\"val y\"" (out1 clef (hoverReq (0, 13))))
      val () = check "definition after a 2-byte character"
                 (symAt (0, 12) (out1 accent (defReq (0, 12))))
      val () = check "format range ends at a UTF-16 column"
                 (has "\"end\":{\"line\":0,\"character\":11}"
                    (ask "val s = \\\"\195\169\\\"" fmtReq))

      val () = section "diagnostic positions"
      fun checkDiag name (text, (l1, c1, l2, c2)) =
        let
          fun p (l, c) = "{\"line\":" ^ Int.toString l ^ ",\"character\":" ^ Int.toString c ^ "}"
          val expected = "\"diagnostics\":[{\"range\":{\"start\":" ^ p (l1, c1)
                         ^ ",\"end\":" ^ p (l2, c2) ^ "}"
          val res = out1 Lsp.initial (didOpen text)
        in if has expected res then check name true
           else (print ("    " ^ res ^ "\n"); check name false) end
      val () = checkDiag "end of input" ("val x = 1\\nval y = (", (1, 9, 1, 9))
      val () = checkDiag "unexpected token" ("val x = 1\\nval 12 = = 3", (1, 9, 1, 10))
      val () = checkDiag "clause with another name"
                 ("fun f 0 = 1\\n  | gg n = 2", (1, 4, 1, 6))
      val () = checkDiag "lexer error" ("val a = 1\\nval s = \\\"\\\\999\\\"", (1, 9, 1, 13))
      val () = checkDiag "unterminated comment" ("val a = 1\\n  (* b", (1, 2, 1, 4))
      val () = checkDiag "UTF-16 columns"
                 ("val s = \\\"\195\169\240\157\132\158\\\" )", (0, 14, 0, 15))
      val () = checkDiag "illegal multi-byte character"
                 ("val \195\169 = 1", (0, 4, 0, 5))
      fun checkMsg name (text, expected) =
        check name (has ("\"message\":\"" ^ expected ^ "\"")
                      (out1 Lsp.initial (didOpen text)))
      val () = checkMsg "its message holds the whole character"
                 ("val \195\169 = 1", "lex error: illegal character: \195\169")
      val () = checkMsg "the same after a backslash"
                 ("val s = \\\"\\\\\240\159\152\128\\\"", "lex error: bad escape: \\\\\240\159\152\128")
      val () = checkMsg "a byte that is not UTF-8 is escaped"
                 ("val \233 = 1", "lex error: illegal character: \\\\233")

      val () = section "definition follows scope"
      (* `at` is (line, character); `target` (line, start, end), NONE for null *)
      fun checkDef name text (at, target) =
        let
          val res = ask text (defReq at)
          val expected =
            case target of
                NONE => "{\"jsonrpc\":\"2.0\",\"id\":4,\"result\":null}"
              | SOME (l, c1, c2) =>
                  "{\"jsonrpc\":\"2.0\",\"id\":4,\"result\":{\"uri\":\"" ^ uri
                  ^ "\",\"range\":{\"start\":{\"line\":" ^ Int.toString l
                  ^ ",\"character\":" ^ Int.toString c1
                  ^ "},\"end\":{\"line\":" ^ Int.toString l
                  ^ ",\"character\":" ^ Int.toString c2 ^ "}}}}"
        in checkGolden name (res, expected) end

      val t = "val x = 1\\nval x = 2\\nval y = x"
      val () = checkDef "the latest of two declarations" t ((2, 8), SOME (1, 4, 5))
      val () = checkDef "a declaration is its own" t ((0, 4), SOME (0, 4, 5))
      val () = checkDef "just after the name" t ((2, 9), SOME (1, 4, 5))
      val () = checkDef "a val is not in scope in its own body"
                 "val x = 1\\nval x = x" ((1, 8), SOME (0, 4, 5))
      val () = checkDef "val rec is"
                 "val f = 1\\nval rec f = fn n => f n" ((1, 20), SOME (1, 8, 9))
      val t = "val a = 1\\nval a = 2 and b = a"
      val () = checkDef "val ... and binds at once" t ((1, 18), SOME (0, 4, 5))
      val t = "fun f 0 = g 1\\n  | f n = f n\\nand g n = f n"
      val () = checkDef "fun ... and: forward" t ((0, 10), SOME (2, 4, 5))
      val () = checkDef "fun: a later clause" t ((1, 4), SOME (0, 4, 5))
      val () = checkDef "fun: parameter of its clause" t ((1, 12), SOME (1, 6, 7))
      val () = checkDef "fun: another parameter" t ((2, 12), SOME (2, 6, 7))
      val t = "val x = 1\\nval y = let val x = 2 in x end + x"
      val () = checkDef "inside let" t ((1, 25), SOME (1, 16, 17))
      val () = checkDef "after let" t ((1, 33), SOME (0, 4, 5))
      val t = "val x = 1\\nlocal val x = 2 val z = x in val w = x end\\nval y = (x, z)"
      val () = checkDef "inside local" t ((1, 37), SOME (1, 10, 11))
      val () = checkDef "local is hidden afterwards" t ((2, 9), SOME (0, 4, 5))
      val () = checkDef "a name only local declares" t ((2, 12), NONE)
      val t = "val x = 1\\nval f = fn x => x\\nval y = x"
      val () = checkDef "fn parameter" t ((1, 16), SOME (1, 11, 12))
      val () = checkDef "after fn" t ((2, 8), SOME (0, 4, 5))
      val t = "datatype d = A of int | B\\nval f = fn d => case d of A n => n | B => f"
      val () = checkDef "case variable" t ((1, 33), SOME (1, 28, 29))
      val () = checkDef "constructor with argument in a pattern" t ((1, 26), SOME (0, 13, 14))
      val () = checkDef "constant constructor in a pattern" t ((1, 37), SOME (0, 24, 25))
      val () = checkDef "f is not recursive" t ((1, 42), NONE)
      val () = checkDef "handle"
                 "exception E of int\\nval r = 1 handle E n => n"
                 ((1, 24), SOME (1, 19, 20))
      val t = "fun g {a, b = (c, d as e :: _)} = [a, b, c, d, e]"
      val () = checkDef "record pun" t ((0, 35), SOME (0, 7, 8))
      val () = checkDef "a record label binds nothing" t ((0, 38), NONE)
      val () = checkDef "as-pattern" t ((0, 44), SOME (0, 18, 19))
      val () = checkDef "infix pattern" t ((0, 47), SOME (0, 23, 24))
      val t = "infix ++\\nfun op ++ (a, b) = a\\nval z = 1 ++ 2"
      val () = checkDef "infix use" t ((2, 10), SOME (1, 7, 9))

      val () = section "definition: name spaces and types"
      val t = "type t = int\\nval t = 1\\nval u : t = t"
      val () = checkDef "type name" t ((2, 8), SOME (0, 5, 6))
      val () = checkDef "value of the same name" t ((2, 12), SOME (1, 4, 5))
      val () = checkDef "record type label"
                 "type a = int\\nval u : {a : a} = {a = 1}" ((1, 9), NONE)
      val t = "type t = int\\ndatatype t = L | N of t * u withtype u = t list"
      val () = checkDef "datatype is recursive" t ((1, 22), SOME (1, 9, 10))
      val () = checkDef "withtype name" t ((1, 26), SOME (1, 37, 38))
      val () = checkDef "a type is not" "type t = int\\ntype t = t list"
                 ((1, 9), SOME (0, 5, 6))

      val () = section "definition: modules"
      val t = "structure S = struct val x = 1 structure T = struct val y = 2 end end\\nval y = S.x\\nval z = S.T.y"
      val () = checkDef "S.x" t ((1, 10), SOME (0, 25, 26))
      val () = checkDef "the S of S.x" t ((1, 8), SOME (0, 10, 11))
      val () = checkDef "the T of S.T.y" t ((2, 10), SOME (0, 41, 42))
      val () = checkDef "S.T.y" t ((2, 12), SOME (0, 56, 57))
      val () = checkDef "S.y is not there" "structure S = struct val x = 1 end\\nval y = 1\\nval z = S.y"
                 ((2, 10), NONE)
      val () = checkDef "names of a structure stay inside"
                 "structure S = struct val x = 1 end\\nval y = x" ((1, 8), NONE)
      val t = "structure S = struct val x = 1 end\\nval x = 2 val y = 3\\nopen S\\nval z = (x, y)"
      val () = checkDef "open brings a name in" t ((3, 9), SOME (0, 25, 26))
      val () = checkDef "open leaves the others" t ((3, 12), SOME (1, 14, 15))
      val t = "val x = 1\\nopen Elsewhere\\nval y = x\\nval z = y"
      val () = checkDef "may come from an unknown open" t ((2, 8), NONE)
      val () = checkDef "declared after an unknown open" t ((3, 8), SOME (2, 4, 5))
      val t = "val x = 1\\nstructure S : sig val y : int end = struct val x = 2 val y = x end\\nopen S\\nval z = (x, y)"
      val () = checkDef "a name the signature hides" t ((3, 9), SOME (0, 4, 5))
      val () = checkDef "a name it shows" t ((3, 12), SOME (1, 57, 58))
      val t = "val x = 1\\nstructure S : ELSEWHERE = struct val x = 2 end\\nval a = S.x\\nopen S\\nval b = x"
      val () = checkDef "qualified through an unknown signature" t ((2, 10), SOME (1, 37, 38))
      val () = checkDef "opened through an unknown signature" t ((4, 8), NONE)
      val t = "signature A = sig type t val v : t end\\nfunctor F (X : A) = struct val w = X.v type t = X.t end\\nstructure R = F (struct type t = int val v = 1 end)\\nval q = R.w"
      val () = checkDef "functor parameter" t ((1, 35), SOME (1, 11, 12))
      val () = checkDef "value of a functor parameter" t ((1, 37), SOME (0, 29, 30))
      val () = checkDef "signature" t ((1, 15), SOME (0, 10, 11))
      val () = checkDef "type inside a signature" t ((0, 33), SOME (0, 23, 24))
      val () = checkDef "functor" t ((2, 14), SOME (1, 8, 9))
      val () = checkDef "functor result" t ((3, 10), SOME (1, 31, 32))
      val () = checkDef "functor parameter with an unknown signature"
                 "val v = 1\\nfunctor F (X : B) = struct val w = X.v end" ((1, 37), NONE)

      val () = section "definition: null rather than a guess"
      val () = checkDef "Basis name" "val y = length []" ((0, 8), NONE)
      val () = checkDef "may be a constructor declared elsewhere"
                 "fun f Red = Red" ((0, 12), NONE)
      val () = checkDef "the same, in a nested match"
                 "fun f x = case x of Red => case x of Red => Red" ((0, 45), NONE)
      val () = checkDef "Basis constructor" "val nl = fn nil => nil" ((0, 19), NONE)
      val () = checkDef "record label" "val a = 1\\nval r = {a = 2}" ((1, 9), NONE)
      val () = checkDef "word in a comment" "val a = 1 (* a *)" ((0, 13), NONE)
      val () = checkDef "document that does not parse: by name"
                 "val a = 1\\nval b = a )" ((1, 8), SOME (0, 4, 5))
      val () = checkDef "no such name in a document that does not parse"
                 "val a = 1\\nval b = c )" ((1, 8), NONE)
      val () = checkDef "valid document outside the parser's subset: by name"
                 "abstype t = A with val a = A end\\nval b = a" ((1, 8), SOME (0, 23, 24))
      val () = checkDef "UTF-16 columns on both sides"
                 "val p = (\\\"\195\169\\\", fn q => q)" ((0, 22), SOME (0, 17, 18))

      val () = section "hover follows scope"
      fun checkHover name text (at, value) =
        checkGolden name
          (ask text (hoverReq at),
           "{\"jsonrpc\":\"2.0\",\"id\":3,\"result\":{\"contents\":{\"kind\":\"plaintext\",\"value\":\""
           ^ value ^ "\"}}}")
      val t = "val x = 1\\nfun x n = n\\ndatatype d = C\\nval y = (x, C, z)"
      val () = checkHover "the declaration in scope" t ((3, 9), "fun x")
      val () = checkHover "parameter" t ((1, 10), "val n")
      val () = checkHover "constructor" t ((3, 12), "constructor C")
      val () = checkHover "unknown name" t ((3, 15), "z")
      val () = checkHover "document that does not parse"
                 "fun x n = n\\nval y = x )" ((1, 8), "fun x")
    in () end

  fun run () = (reset (); runAll (); Harness.run ())
end
