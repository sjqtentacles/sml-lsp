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
      fun refuses name text =
        check name (let val res = ask text fmtReq
                    in errorIs ~32803 res andalso not (has "newText" res) end)
      val () = refuses "comment -> -32803, no edit" "(* note *)\\nval x = 1\\n"
      val () = refuses "trailing comment" "val x = 1 (* note *)"
      val () = refuses "comment after a string with an escaped quote"
                 "val s = \\\"a\\\\\\\"b\\\" (* note *)"
      val () = refuses "comment after a char literal of a quote"
                 "val c = #\\\"\\\\\\\"\\\" (* note *)"
      val () = formats "comment opener inside a string is no comment"
                 "val s = \\\"(* no *)\\\""
      (* The backslash that closes a gap does not escape the next character, and
         \^\ is one escape, so both strings end at the quote that follows. *)
      val () = refuses "comment after a string ending in a gap"
                 "val s = \\\"a\\\\\\n  \\\\\\\" (* note *)"
      val () = refuses "comment after a string ending in \\^\\"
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
    in () end

  fun run () = (reset (); runAll (); Harness.run ())
end
