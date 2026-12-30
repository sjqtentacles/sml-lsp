(* lsp.sml - see lsp.sig *)

structure Lsp :> LSP =
struct
  open Json

  (* ---- JSON navigation / construction helpers ---- *)

  fun jfield (JObj kvs) k =
        (case List.find (fn (k2, _) => k2 = k) kvs of
             SOME (_, v) => SOME v | NONE => NONE)
    | jfield _ _ = NONE

  fun jpath j [] = SOME j
    | jpath j (k :: ks) = (case jfield j k of SOME j2 => jpath j2 ks | NONE => NONE)

  fun getStr j path = case jpath j path of SOME (JStr s) => SOME s | _ => NONE
  (* JSON-RPC integers (ids, line/character, codes) fit a machine `int`, but the
   * json AST now carries an arbitrary-precision `IntInf.int` (so oversized ids
   * parse without overflowing MLton's fixed-width default `int`). `posp` below
   * narrows them. *)

  (* Raised inside a handler to answer the request with a JSON-RPC error. *)
  exception Reject of int * string

  fun invalidParams path =
    Reject (~32602, "invalid params: " ^ String.concatWith "." path)

  (* A required string field. *)
  fun str path j =
    case getStr j path of SOME s => s | NONE => raise invalidParams path

  (* A required line/character. A value past the 32-bit range is beyond the end
     of any document, so it is clamped rather than refused. *)
  val maxPos = 2147483647
  fun posp path j =
    case jpath j path of
        SOME (JInt n) =>
          if n < 0 then raise invalidParams path
          else if n > IntInf.fromInt maxPos then maxPos
          else IntInf.toInt n
      | _ => raise invalidParams path

  (* LSP line/character are protocol ints; lift to the json AST's IntInf.int. *)
  fun jpos (l, c) = JObj [("line", JInt (IntInf.fromInt l)),
                          ("character", JInt (IntInf.fromInt c))]
  fun jrange (l1, c1, l2, c2) =
    JObj [("start", jpos (l1, c1)), ("end", jpos (l2, c2))]

  fun serialize j = JsonPretty.toString j

  (* ---- document store ---- *)

  (* Exited carries whether `shutdown` came before `exit`. *)
  datatype phase = Starting | Running | ShutDown | Exited of bool

  type state = { docs : (string * string) list, phase : phase }
  val initial = { docs = [], phase = Running } : state
  val uninitialized = { docs = [], phase = Starting } : state

  fun setPhase ({docs, ...} : state, p) = { docs = docs, phase = p } : state
  fun putDoc ({docs, phase} : state, uri, text) =
    { docs = (uri, text) :: List.filter (fn (u, _) => u <> uri) docs,
      phase = phase } : state
  fun getDoc ({docs, ...} : state, uri) =
    case List.find (fn (u, _) => u = uri) docs of
        SOME (_, t) => SOME t | NONE => NONE

  (* ---- UTF-16 columns ---- *)

  (* LSP counts `character` in UTF-16 code units; documents are UTF-8 bytes.
     The units a character takes are charged to its first byte. *)
  fun isCont c = Char.ord c >= 0x80 andalso Char.ord c < 0xC0
  fun utf16Units c =
    if isCont c then 0 else if Char.ord c >= 0xF0 then 2 else 1

  fun utf16Size s = CharVector.foldl (fn (c, k) => k + utf16Units c) 0 s

  (* Byte offset in line `s` of UTF-16 column `u`, clamped to the line end. *)
  fun byteOfUtf16 (s, u) =
    let
      val n = String.size s
      fun go (i, k) =
        if i >= n then n
        else
          let val c = String.sub (s, i)
          in if k >= u andalso not (isCont c) then i
             else go (i + 1, k + utf16Units c) end
    in go (0, 0) end

  (* ---- positions ---- *)

  fun lineOf text ln =
    let val lines = String.fields (fn c => c = #"\n") text
    in if ln >= 0 andalso ln < List.length lines
       then List.nth (lines, ln) else "" end

  (* LSP coordinates to and from the byte columns of Pos. *)
  fun fromPos text ({ line, col } : Pos.pos) =
    let val s = lineOf text line
    in (line, utf16Size (String.substring (s, 0, Int.min (col, String.size s)))) end
  fun toPos text (ln, chr) : Pos.pos =
    { line = ln, col = byteOfUtf16 (lineOf text ln, chr) }

  fun spanRange text ({ lo, hi } : Pos.span) =
    let
      val (l1, c1) = fromPos text lo
      val (l2, c2) = fromPos text hi
    in jrange (l1, c1, l2, c2) end

  (* ---- string escapes and comments ---- *)

  (* Index just past the escape whose backslash is at `i`: a gap `\ ... \`,
     a control escape `\^c`, or a backslash and one character. *)
  fun escapeEnd (s, i) =
    let
      val n = String.size s
      fun gap j =
        if j < n andalso Char.isSpace (String.sub (s, j)) then gap (j + 1)
        else if j < n andalso String.sub (s, j) = #"\\" then j + 1
        else j
    in
      if i + 1 >= n then n
      else if Char.isSpace (String.sub (s, i + 1)) then gap (i + 1)
      else if String.sub (s, i + 1) = #"^" then Int.min (i + 3, n)
      else i + 2
    end

  (* Does the source hold a comment (outside string and char literals)? *)
  fun hasComment s =
    let
      val n = String.size s
      fun ch i = String.sub (s, i)
      fun code i =
        if i >= n then false
        else if ch i = #"\"" then str (i + 1)
        else if ch i = #"(" andalso i + 1 < n andalso ch (i + 1) = #"*" then true
        else code (i + 1)
      and str i =
        if i >= n then false
        else if ch i = #"\\" then str (escapeEnd (s, i))
        else if ch i = #"\"" then code (i + 1)
        else str (i + 1)
    in code 0 end

  (* ---- symbol scanner (positions: 0-based line, UTF-16 character) ---- *)

  type sym = { name : string, kind : string, line : int, character : int }

  fun scanSymbols src : sym list =
    let
      val n = String.size src
      val i = ref 0 and line = ref 0 and col = ref 0
      val out = ref ([] : sym list)
      fun cur () = String.sub (src, !i)
      fun at k = String.sub (src, k)
      fun adv () =
        (if !i < n then
           (if at (!i) = #"\n" then (line := !line + 1; col := 0)
            else col := !col + utf16Units (at (!i)))
         else ();
         i := !i + 1)
      fun isIdCh c =
        Char.isAlphaNum c orelse c = #"_" orelse c = #"'" orelse c = #"."
      fun isKw w =
        List.exists (fn k => k = w)
          ["val", "fun", "type", "datatype", "exception",
           "structure", "signature", "functor"]
      fun skipComment () =
        let
          val depth = ref 0
          fun go () =
            if !i >= n then ()
            else if !i + 1 < n andalso cur () = #"(" andalso at (!i + 1) = #"*"
              then (adv (); adv (); depth := !depth + 1; go ())
            else if !i + 1 < n andalso cur () = #"*" andalso at (!i + 1) = #")"
              then (adv (); adv (); depth := !depth - 1;
                    if !depth = 0 then () else go ())
            else (adv (); go ())
        in go () end
      fun skipString () =
        (adv ();
         let
           fun go () =
             if !i >= n then ()
             else if cur () = #"\\" then
               let val e = escapeEnd (src, !i)
               in while !i < e do adv (); go () end
             else if cur () = #"\"" then adv ()
             else (adv (); go ())
         in go () end)
      fun readWord () =
        let
          val start = !i
          fun go () = if !i < n andalso isIdCh (cur ()) then (adv (); go ()) else ()
          val () = go ()
        in String.substring (src, start, !i - start) end
      fun skipWs () = if !i < n andalso Char.isSpace (cur ()) then (adv (); skipWs ()) else ()
      fun skipTyvars () =
        (skipWs ();
         if !i < n andalso cur () = #"'" then ignore (readWord ())
         else if !i < n andalso cur () = #"(" then
           let
             val d = ref 0
             fun go () =
               if !i >= n then ()
               else if cur () = #"(" then (adv (); d := !d + 1; go ())
               else if cur () = #")" then (adv (); d := !d - 1;
                                           if !d = 0 then () else go ())
               else (adv (); go ())
           in go () end
         else ())
      fun readSymbolic () =
        let
          val start = !i
          fun go () =
            if !i < n andalso Char.contains "!%&$#+-/:<=>?@\\~`^|*" (cur ())
            then (adv (); go ()) else ()
          val () = go ()
        in String.substring (src, start, !i - start) end
      (* The name a declaration binds, with its position: skips `rec` and `op`
         (only `op` may be followed by a symbolic name); "" when there is none,
         as for a pattern or the wildcard `_`. *)
      fun readName afterOp =
        let
          val () = skipWs ()
          val nl = !line and nc = !col
        in
          if !i < n andalso (Char.isAlpha (cur ()) orelse cur () = #"_") then
            case readWord () of
                "rec" => readName false
              | "op" => readName true
              | "_" => ("", nl, nc)
              | w => (w, nl, nc)
          else if afterOp then (readSymbolic (), nl, nc)
          else ("", nl, nc)
        end
      fun kindOf w = w
      fun loop () =
        if !i >= n then ()
        else
          let val c = cur () in
            if !i + 1 < n andalso c = #"(" andalso at (!i + 1) = #"*"
              then (skipComment (); loop ())
            else if c = #"\"" then (skipString (); loop ())
            else if Char.isAlpha c then
              let val w = readWord () in
                if isKw w then
                  (skipTyvars ();
                   let
                     val (name, nl, nc) = readName false
                   in
                     if name <> "" then
                       out := { name = name, kind = kindOf w,
                                line = nl, character = nc } :: !out
                     else ();
                     loop ()
                   end)
                else loop ()
              end
            else (adv (); loop ())
          end
      val () = loop ()
    in List.rev (!out) end

  fun kindNum k =
    case k of
        "structure" => 2 | "functor" => 2 | "signature" => 11
      | "val" => 13 | "fun" => 12 | "type" => 5
      | "datatype" => 10 | "exception" => 9 | _ => 13

  (* ---- identifier under a cursor position ---- *)

  fun identAt (text, ln, chr) =
    let
      val s = lineOf text ln
      val n = String.size s
      fun isIdCh c =
        Char.isAlphaNum c orelse c = #"_" orelse c = #"'" orelse c = #"."
      fun left k = if k > 0 andalso isIdCh (String.sub (s, k - 1)) then left (k - 1) else k
      fun right k = if k < n andalso isIdCh (String.sub (s, k)) then right (k + 1) else k
      val p = byteOfUtf16 (s, chr)
      val a = left p and b = right p
    in if b > a then SOME (String.substring (s, a, b - a)) else NONE end

  (* The identifier at a position with its declaration under the scope rules,
     or NONE; `Unparsed` when the document has no tree to resolve in. *)
  datatype lookup = Unparsed | Parsed of LspScope.use option

  fun useAt (text, ln, chr) =
    let val toks = Lexer.tokenize text
    in Parsed (LspScope.useAt (LspScope.uses (Parser.parse toks, toks),
                               toPos text (ln, chr))) end
    handle Lexer.Lex _ => Unparsed
         | Parser.Parse _ => Unparsed

  (* Without a tree there are no scopes: the first declaration with the name
     under the cursor. *)
  fun guess (text, ln, chr) =
    Option.mapPartial
      (fn name => List.find (fn s => #name s = name) (scanSymbols text))
      (identAt (text, ln, chr))

  (* ---- diagnostics from the sml-mlast parser ---- *)

  fun mkDiag (range, msg) =
    JObj [ ("range", range),
           ("severity", JInt 1),
           ("source", JStr "sml-mlast"),
           ("message", JStr msg) ]

  fun diagnostics text =
    (case Parser.parseStringResult text of
         Parser.Ok _ => []
       | Parser.Error { message, span, lexical } =>
           [mkDiag (spanRange text span,
                    if lexical then "lex error: " ^ message else message)])
    (* a failure the parser does not report has no position *)
    handle e => [mkDiag (jrange (0, 0, 0, 1),
                         "parser failure: " ^ General.exnName e)]

  fun publishDiag (uri, text) =
    JObj [ ("jsonrpc", JStr "2.0"),
           ("method", JStr "textDocument/publishDiagnostics"),
           ("params", JObj [ ("uri", JStr uri),
                             ("diagnostics", JArr (diagnostics text)) ]) ]

  (* ---- response builders ---- *)

  fun respObj (idOpt, result) =
    JObj [ ("jsonrpc", JStr "2.0"),
           ("id", Option.getOpt (idOpt, JNull)),
           ("result", result) ]
  fun errObj (idOpt, code, msg) =
    JObj [ ("jsonrpc", JStr "2.0"),
           ("id", Option.getOpt (idOpt, JNull)),
           ("error", JObj [("code", JInt (IntInf.fromInt code)),
                           ("message", JStr msg)]) ]

  val capabilities =
    JObj [ ("capabilities",
            JObj [ ("textDocumentSync", JInt 1),
                   ("documentSymbolProvider", JBool true),
                   ("hoverProvider", JBool true),
                   ("definitionProvider", JBool true),
                   ("documentFormattingProvider", JBool true) ]),
           ("serverInfo",
            JObj [("name", JStr "sml-lsp"), ("version", JStr "0.1.0")]) ]

  (* ---- per-method result builders ---- *)

  fun formatResult (st, j) =
    let val uri = str ["params", "textDocument", "uri"] j in
      case getDoc (st, uri) of
          NONE => JArr []
        | SOME text =>
            (* sml-fmt re-prints the AST, which holds no comments *)
            if hasComment text then
              raise Reject (~32803, "cannot format: comments would be lost")
            else
            ((let
                val formatted = Format.string text
                val lines = String.fields (fn c => c = #"\n") text
                val lastLine = List.length lines - 1
                val lastCol = utf16Size (List.last lines)
                val edit = JObj [ ("range", jrange (0, 0, lastLine, lastCol)),
                                  ("newText", JStr formatted) ]
              in JArr [edit] end)
             handle _ => JArr [])
    end

  fun symbolResult (st, j) =
    let val uri = str ["params", "textDocument", "uri"] j in
      case getDoc (st, uri) of
          NONE => JArr []
        | SOME text =>
            JArr (List.map (fn s =>
              JObj [ ("name", JStr (#name s)),
                     ("kind", JInt (IntInf.fromInt (kindNum (#kind s)))),
                     ("location",
                      JObj [ ("uri", JStr uri),
                             ("range",
                              jrange (#line s, #character s,
                                      #line s,
                                      #character s + String.size (#name s))) ]) ])
              (scanSymbols text))
    end

  fun hoverResult (st, j) =
    let
      val uri = str ["params", "textDocument", "uri"] j
      val ln = posp ["params", "position", "line"] j
      val ch = posp ["params", "position", "character"] j
    in
      case getDoc (st, uri) of
          NONE => JNull
        | SOME text =>
            let
              fun contents v =
                JObj [ ("contents", JObj [ ("kind", JStr "plaintext"),
                                           ("value", JStr v) ]) ]
              fun word () =
                case identAt (text, ln, ch) of
                    NONE => JNull
                  | SOME name => contents name
            in
              case useAt (text, ln, ch) of
                  Parsed (SOME { def = SOME { kind, name, ... }, ... }) =>
                    contents (kind ^ " " ^ name)
                | Parsed _ => word ()
                | Unparsed =>
                    (case guess (text, ln, ch) of
                         SOME s => contents (#kind s ^ " " ^ #name s)
                       | NONE => word ())
            end
    end

  fun defResult (st, j) =
    let
      val uri = str ["params", "textDocument", "uri"] j
      val ln = posp ["params", "position", "line"] j
      val ch = posp ["params", "position", "character"] j
    in
      case getDoc (st, uri) of
          NONE => JNull
        | SOME text =>
            let
              fun location range = JObj [ ("uri", JStr uri), ("range", range) ]
            in
              case useAt (text, ln, ch) of
                  Parsed (SOME { def = SOME { span, ... }, ... }) =>
                    location (spanRange text span)
                | Parsed _ => JNull     (* unresolved: not a guess by name *)
                | Unparsed =>
                    (case guess (text, ln, ch) of
                         SOME { name, line, character, ... } =>
                           location (jrange (line, character, line,
                                             character + String.size name))
                       | NONE => JNull)
            end
    end

  (* The changes apply in order and each carries the full text, so the last one
     is the document. NONE when no change has a text. *)
  fun changeText j =
    case jpath j ["params", "contentChanges"] of
        SOME (JArr cs) =>
          List.foldl (fn (c, acc) =>
            case getStr c ["text"] of NONE => acc | some => some) NONE cs
      | _ => NONE

  (* ---- dispatch ---- *)

  (* Requests and notifications in the Running phase. *)
  fun dispatch (state, j, method, idOpt) =
    let
      fun reply result = (state, [serialize (respObj (idOpt, result))])
      fun store (uri, text) =
        (putDoc (state, uri, text), [serialize (publishDiag (uri, text))])
      val uriPath = ["params", "textDocument", "uri"]
    in
      case method of
          "initialize" => reply capabilities
        | "initialized" => (state, [])
        | "textDocument/didOpen" =>
            store (str uriPath j, str ["params", "textDocument", "text"] j)
        | "textDocument/didChange" =>
            let val uri = str uriPath j
            in case changeText j of
                   SOME text => store (uri, text)
                 | NONE => (state, []) end
        | "textDocument/formatting" => reply (formatResult (state, j))
        | "textDocument/documentSymbol" => reply (symbolResult (state, j))
        | "textDocument/hover" => reply (hoverResult (state, j))
        | "textDocument/definition" => reply (defResult (state, j))
        | m => raise Reject (~32601, "method not found: " ^ m)
    end

  fun handleMsg (state : state) msg =
    let
      fun error (idOpt, code, text) =
        (state, [serialize (errObj (idOpt, code, text))])
      fun handleJson j =
        let
          val idOpt = jfield j "id"
          (* a notification (no id) is never answered *)
          fun refuse (code, text) =
            if Option.isSome idOpt then error (idOpt, code, text) else (state, [])
          fun isResponse () =
            Option.isSome (jfield j "result") orelse Option.isSome (jfield j "error")
        in
          case (getStr j ["method"], #phase state) of
              (NONE, _) =>
                if isResponse () then (state, [])
                else error (idOpt, ~32600, "invalid request")
            | (SOME "exit", p) => (setPhase (state, Exited (p = ShutDown)), [])
            | (SOME "initialize", Starting) =>
                (setPhase (state, Running), [serialize (respObj (idOpt, capabilities))])
            | (SOME _, Starting) => refuse (~32002, "server not initialized")
            | (SOME "shutdown", Running) =>
                (setPhase (state, ShutDown), [serialize (respObj (idOpt, JNull))])
            | (SOME m, Running) =>
                (dispatch (state, j, m, idOpt)
                 handle Reject e => refuse e
                      | e => refuse (~32603, "internal error: " ^ General.exnName e))
            | (SOME _, _) => refuse (~32600, "server is shut down")
        end
    in
      case #phase state of
          Exited _ => (state, [])
        | _ =>
            (case Json.parseJson msg of
                 CharParsec.Err _ => error (NONE, ~32700, "parse error")
               | CharParsec.Ok j => handleJson j)
    end

  fun run state inputs =
    let
      fun go st acc [] = acc
        | go st acc (m :: ms) =
            let val (st', outs) = handleMsg st m
            in go st' (acc @ outs) ms end
    in go state [] inputs end

  (* ---- impure stdio shell ---- *)

  fun stripCR line =
    if String.size line > 0 andalso String.sub (line, String.size line - 1) = #"\n"
    then stripCR (String.substring (line, 0, String.size line - 1))
    else if String.size line > 0 andalso String.sub (line, String.size line - 1) = #"\r"
    then stripCR (String.substring (line, 0, String.size line - 1))
    else line

  fun serveStatus () =
    let
      val st = ref uninitialized
      fun readHeaders len =
        case TextIO.inputLine TextIO.stdIn of
            NONE => NONE
          | SOME raw =>
              let val line = stripCR raw in
                if line = "" then SOME len
                else if String.isPrefix "Content-Length:" line then
                  (* Parse the length via `IntInf` and bound to the portable
                     signed-32-bit range, so an oversized Content-Length yields
                     NONE identically on both compilers rather than raising
                     `Overflow` under MLton's 32-bit `int`. *)
                  readHeaders (case IntInf.fromString
                                        (String.extract (line, 15, NONE)) of
                                   SOME n => if n >= 0 andalso n <= 2147483647
                                             then SOME (IntInf.toInt n) else NONE
                                 | NONE => NONE)
                else readHeaders len
              end
      fun emit out =
        ( TextIO.output (TextIO.stdOut,
            "Content-Length: " ^ Int.toString (String.size out) ^ "\r\n\r\n" ^ out);
          TextIO.flushOut TextIO.stdOut )
      fun status clean =
        if clean then OS.Process.success else OS.Process.failure
      fun loop () =
        case readHeaders NONE of
            NONE => status (#phase (!st) = ShutDown)   (* end of input *)
          | SOME NONE => loop ()
          | SOME (SOME len) =>
              let
                val body = TextIO.inputN (TextIO.stdIn, len)
                val (st', outs) = handleMsg (!st) body
              in
                st := st'; List.app emit outs;
                case #phase st' of Exited clean => status clean | _ => loop ()
              end
    in loop () end

  fun serve () = ignore (serveStatus ())
end
