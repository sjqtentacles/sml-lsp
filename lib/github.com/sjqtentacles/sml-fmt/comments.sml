(* comments.sml - see comments.sig

   Both texts are token lists that differ only in what the printer adds or
   drops: parentheses, `op`, semicolons between declarations, the `= a` of a
   punned record pattern, a default fixity, and struct/end around the
   declarations of a functor argument. A signature ascription may also be on
   either side of a structure's body; `ascribeFirst` moves it to the binding in
   both lists.

   The breaks of the source are reported as they are. Which of them count is for
   FmtLayout to say. *)

structure FmtComments :> FMT_COMMENTS =
struct
  structure T = Token

  (* `col` is the column in the source *)
  type comment = { text : string, col : int }

  datatype break = Space | Line | Blank

  (* comments, each with the break before it, and the break after the last *)
  type run = (break * comment) list * break

  (* `col` is the column in the source *)
  type item = { tok : T.token, text : string, col : int, lead : run, trail : run }

  type piece = { run : run, tok : T.token, text : string, col : int, space : bool }

  fun widest (Blank, _) = Blank
    | widest (_, Blank) = Blank
    | widest (Line, _) = Line
    | widest (_, Line) = Line
    | widest _ = Space

  val none : run = ([], Space)

  fun append (([], a), (cs, b)) : run =
        (case cs of [] => ([], widest (a, b))
                  | (k, c) :: rest => ((widest (a, k), c) :: rest, b))
    | append ((cs, a), ([], b)) = (cs, widest (a, b))
    | append ((cs, a), ((k, c) :: rest, b)) =
        (cs @ (widest (a, k), c) :: rest, b)

  (* the same comments, followed by a line break *)
  fun endLine (([], k) : run) : run = ([], k)
    | endLine (cs, k) = (cs, widest (k, Line))

  (* ---- reading ---- *)

  (* the tokens of `s` as (token, start, end, span); start and end are offsets
     into `s` *)
  fun offsets s =
    let
      val n = String.size s
      fun starts (i, acc) =
        if i >= n then Vector.fromList (List.rev acc)
        else starts (i + 1, if String.sub (s, i) = #"\n" then i + 1 :: acc else acc)
      val lineAt = starts (0, [0])
      fun offset ({ line, col } : Pos.pos) = Vector.sub (lineAt, line) + col
    in
      List.map (fn (t, sp as { lo, hi } : Pos.span) => (t, offset lo, offset hi, sp))
               (Lexer.tokenize s)
    end

  (* The text between two tokens is white space and comments. `col` is the
     column of index i. *)
  fun readGap s (i, stop, col) : run =
    let
      fun ch k = String.sub (s, k)
      fun two (k, a, b) = k + 1 < stop andalso ch k = a andalso ch (k + 1) = b
      fun close (k, 0) = k
        | close (k, depth) =
            if k >= stop then k
            else if two (k, #"(", #"*") then close (k + 2, depth + 1)
            else if two (k, #"*", #")") then close (k + 2, depth - 1)
            else close (k + 1, depth)
      fun colAfter (text, col) =
        CharVector.foldl (fn (c, k) => if c = #"\n" then 0 else k + 1) col text
      fun break 0 = Space
        | break 1 = Line
        | break _ = Blank
      fun go (i, col, newlines, acc) =
        if i >= stop then (List.rev acc, break newlines)
        else if two (i, #"(", #"*") then
          let
            val j = close (i + 2, 1)
            val text = String.substring (s, i, j - i)
          in
            go (j, colAfter (text, col), 0,
                (break newlines, { text = text, col = col }) :: acc)
          end
        else if ch i = #"\n" then go (i + 1, 0, newlines + 1, acc)
        else go (i + 1, col + 1, newlines, acc)
    in go (i, col, 0, []) end

  fun closes t =
    case t of
        T.RPAREN => true | T.RBRACK => true | T.RBRACE => true
      | T.COMMA => true | T.SEMICOLON => true | T.EOF => true
      | T.BAR => true | T.THEN => true | T.ELSE => true
      | T.OF => true | T.DO => true | T.IN => true | T.END => true
      | T.AND => true | T.WITHTYPE => true
      | T.VAL => true | T.FUN => true | T.TYPE => true | T.EQTYPE => true
      | T.DATATYPE => true | T.EXCEPTION => true | T.OPEN => true
      | T.LOCAL => true | T.INFIX => true | T.INFIXR => true | T.NONFIX => true
      | T.STRUCTURE => true | T.SIGNATURE => true | T.FUNCTOR => true
      | T.INCLUDE => true
      | _ => false

  (* Divide a gap: comments that finish the line of the previous token belong
     to that token, the others to the next one. On a single line the next token
     has them unless it closes, separates or starts a declaration. *)
  fun split (next, (cs, last)) : run * run =
    let
      fun go (acc, []) =
            if last <> Space orelse closes next then ((List.rev acc, last), none)
            else (none, (cs, last))
        | go (acc, (Space, c) :: rest) = go ((Space, c) :: acc, rest)
        | go (acc, rest as (k, _) :: _) = ((List.rev acc, k), (rest, last))
    in if null cs then ((cs, last), none) else go ([], cs) end

  (* the source's tokens, each with the comments that belong to it *)
  fun readSource s : item list =
    let
      fun go (_, []) = []
        | go (lead, [(t, _, _, _)]) =
            [{ tok = t, text = "", col = 0, lead = lead, trail = none }]
        | go (lead, (t, lo, hi, sp : Pos.span) :: (rest as (t2, lo2, _, _) :: _)) =
            let
              val gap = readGap s (hi, lo2, #col (#hi sp))
              val (trail, lead2) = split (t2, gap)
            in
              { tok = t, text = String.substring (s, lo, hi - lo),
                col = #col (#lo sp), lead = lead, trail = trail } :: go (lead2, rest)
            end
      val toks = offsets s
      val first = case toks of (_, lo, _, _) :: _ => lo | [] => 0
    in go (readGap s (0, first, 0), toks) end

  fun opensBlock t =
    t = T.STRUCT orelse t = T.SIG orelse t = T.LET orelse t = T.LOCAL

  (* ---- ascriptions ---- *)

  (* structure S = body : SIG   ->   structure S : SIG = body

     `handOver (b, a)` is given the last items of a body and of the ascription
     that followed it, and returns them with what came after both on `b`. *)
  fun ascribeFirst (tokOf, handOver) items =
    let
      val v = Array.fromList items
      val n = Array.length v
      fun tok i = if i < n then tokOf (Array.sub (v, i)) else T.EOF

      (* the index after the bracketed phrase that starts at i *)
      fun skip (opens, shuts) i =
        let
          fun go (i, depth) =
            if i >= n then n
            else if opens (tok i) then go (i + 1, depth + 1)
            else if shuts (tok i) then
              (if depth = 1 then i + 1 else go (i + 1, depth - 1))
            else go (i + 1, depth)
        in go (i, 0) end
      val block = skip (opensBlock, fn t => t = T.END)
      val parens = skip (fn t => t = T.LPAREN, fn t => t = T.RPAREN)
      val braces = skip (fn t => t = T.LBRACE, fn t => t = T.RBRACE)

      fun ty i =
        case tok i of
            T.ID _ => ty (i + 1)
          | T.TYVAR _ => ty (i + 1)
          | T.ARROW => ty (i + 1)
          | T.LPAREN => ty (parens i)
          | T.LBRACE => ty (braces i)
          | _ => i
      fun sigexp i =
        let
          fun wheres i =
            if tok i <> T.WHERE then i
            else
              let
                val j = i + 2
                val name = case tok j of T.TYVAR _ => j + 1
                                       | T.LPAREN => parens j
                                       | _ => j
              in wheres (ty (name + 2)) end
        in wheres (case tok i of T.SIG => block i | _ => i + 1) end
      fun colon t = t = T.COLON orelse t = T.COLONGT
      (* the end of a structure expression and its last ascription, if any *)
      fun strexp i =
        let
          fun ascriptions (i, last) =
            if colon (tok i) then
              let val j = sigexp (i + 1) in ascriptions (j, SOME (i, j)) end
            else (i, last)
          val j = case tok i of
                      T.STRUCT => block i
                    | T.LET => block i
                    | _ => if tok (i + 1) = T.LPAREN then parens (i + 1) else i + 1
        in ascriptions (j, NONE) end

      (* moves.[i] = SOME (from, to): that range is written before item i *)
      val moves = Array.array (n, NONE : (int * int) option)
      val leaves = Array.array (n, NONE : int option)
      fun bind i =
        let
          val (equals, given) =
            if colon (tok (i + 1)) then (sigexp (i + 2), true) else (i + 1, false)
        in
          if tok equals <> T.EQUALS then ()
          else
            let val (stop, last) = strexp (equals + 1)
            in
              case last of
                  SOME (from, to) =>
                    if given then ()
                    else (let val (b, a) = handOver (Array.sub (v, from - 1),
                                                     Array.sub (v, to - 1))
                          in Array.update (v, from - 1, b);
                             Array.update (v, to - 1, a)
                          end;
                          Array.update (moves, equals, SOME (from, to));
                          Array.update (leaves, from, SOME to))
                | NONE => ();
              if tok stop = T.AND then bind (stop + 1) else ()
            end
        end
      fun scan i =
        if i >= n then ()
        else (if tok i = T.STRUCTURE then bind (i + 1) else (); scan (i + 1))
      val () = scan 0

      fun range (i, stop, acc) =
        if i >= stop then acc
        else range (i + 1, stop, Array.sub (v, i) :: acc)
      fun go (i, acc) =
        if i >= n then List.rev acc
        else
          case Array.sub (leaves, i) of
              SOME to => go (to, acc)
            | NONE =>
                let
                  val acc = case Array.sub (moves, i) of
                                SOME (from, to) => range (from, to, acc)
                              | NONE => acc
                in go (i + 1, Array.sub (v, i) :: acc) end
    in go (0, []) end

  (* ---- matching ---- *)

  (* a printed token, and the white space before it: a line break or a space *)
  type printed = { tok : T.token, text : string, newline : bool, space : bool }

  fun readPrinted s : printed list =
    let
      fun go (_, []) = []
        | go (prev, (t, lo, hi, _) :: rest) =
            let
              val white = String.substring (s, prev, lo - prev)
            in
              { tok = t, text = String.substring (s, lo, hi - lo),
                newline = Char.contains white #"\n",
                space = white <> "" } :: go (hi, rest)
            end
    in go (0, offsets s) end

  (* The printed tokens, each with the comments to write before it. *)
  fun place (source : item list, printed : printed list) : piece list =
    let
      fun piece (run, { tok, text, space, ... } : printed) : piece =
        { run = run, tok = tok, text = text, col = 0, space = space }
      (* Constants keep the spelling of the source, so a string that goes on
         over several lines still does. *)
      fun matched (run, s : item, p : printed) : piece =
        case #tok s of
            T.STRING _ => { run = run, tok = #tok p, text = #text s, col = #col s,
                            space = #space p }
          | T.CHAR _ => { run = run, tok = #tok p, text = #text s, col = #col s,
                          space = #space p }
          | _ => piece (run, p)

      (* `waiting` holds comments until their place is known, `opened` holds
         the added openers met meanwhile: comments go in front of those. *)
      fun emit (opened, run, out) =
        case List.rev opened of
            [] => (run, out)
          | p :: rest =>
              (none, List.foldl (fn (q, out) => piece (none, q) :: out)
                                (piece (run, p) :: out) rest)

      (* for each open block, whether the printer added its struct and end *)
      val blocks = ref ([] : bool list)
      fun enter (t, added) = if opensBlock t then blocks := added :: !blocks else ()
      fun leave () = blocks := (case !blocks of _ :: bs => bs | [] => [])

      (* how many `)` the source has here *)
      fun parens (n, (s : item) :: ss) =
            if #tok s = T.RPAREN then parens (n + 1, ss) else n
        | parens (n, []) = n
      (* and how many the printer has, going past the `end`s it added *)
      fun printedParens (n, added, (p : printed) :: ps) =
            (case (#tok p, added) of
                 (T.RPAREN, _) => printedParens (n + 1, added, ps)
               | (T.END, true :: more) => printedParens (n, more, ps)
               | _ => n)
        | printedParens (n, _, []) = n

      fun unit ((s : item) :: s' :: _) = #tok s = T.LPAREN andalso #tok s' = T.RPAREN
        | unit _ = false
      fun printedUnit ((p : printed) :: p' :: _) =
            #tok p = T.LPAREN andalso #tok p' = T.RPAREN
        | printedUnit _ = false

      fun go (_, [], _, _, out) = List.rev out
        | go ([], _, _, _, _) = raise Fail "FmtComments: printed text is longer"
        | go (ss as s :: ss', ps as p :: ps', waiting, opened, out) =
            let
              fun match () =
                let
                  val first = case List.rev opened of q :: _ => q | [] => p
                  val waiting = if #newline first then endLine waiting else waiting
                  val (run, out) = emit (opened, append (waiting, #lead s), out)
                in
                  if #tok p = T.END then leave () else enter (#tok p, false);
                  go (ss', ps', #trail s, [], matched (run, s, p) :: out)
                end
              (* a source token that was not printed leaves its comments *)
              fun drop () =
                go (ss', ps, append (append (waiting, #lead s), #trail s), opened, out)
              (* an added token that ends a phrase stays with the token before
                 it, one that starts a phrase with the token after it *)
              fun addAfter k =
                go (ss, List.drop (ps, k), waiting, opened,
                    List.revAppend (List.map (fn q => piece (none, q)) (List.take (ps, k)), out))
              fun addEnd () =
                (leave (); go (ss, ps', none, opened, piece (endLine waiting, p) :: out))
              (* does `)` close the functor argument, or is it one to drop? *)
              fun endsArgument () =
                (case !blocks of b :: _ => b | [] => false) andalso
                parens (0, ss) <= printedParens (0, !blocks, ps)
              fun addBefore () =
                (enter (#tok p, true); go (ss, ps', waiting, p :: opened, out))
            in
              (* the brackets of `()` match only each other *)
              if #tok s = T.LPAREN andalso #tok p = T.LPAREN
                 andalso unit ss <> printedUnit ps
              then (if unit ss then addBefore () else drop ())
              else if #tok s = #tok p then match ()
              else
                case (#tok s, #tok p) of
                    (_, T.RPAREN) => addAfter 1
                  | (T.RPAREN, T.END) => if endsArgument () then addEnd () else drop ()
                  | (T.RPAREN, _) => drop ()
                  | (T.SEMICOLON, _) => drop ()
                  | (T.LPAREN, _) => drop ()
                  | (T.OP, _) => drop ()
                  | (_, T.END) => addEnd ()
                  | (_, T.EQUALS) =>
                      addAfter (case ps' of q :: _ => if #tok q = T.OP then 3 else 2
                                          | [] => 1)
                  | (_, T.INT _) => addAfter 1
                  | (_, T.LPAREN) => addBefore ()
                  | (_, T.OP) => addBefore ()
                  | (_, T.STRUCT) => addBefore ()
                  | (t, u) => raise Fail ("FmtComments: " ^ T.toString t
                                          ^ " was printed as " ^ T.toString u)
            end
      val placed = go (source, printed, none, [], [])
    in
      if List.map #tok placed = List.map #tok printed then placed
      else raise Fail "FmtComments: tokens out of order"
    end

  fun attach { source, printed } =
    let
      fun trailTogether (b : item, a : item) =
        ({ tok = #tok b, text = #text b, col = #col b, lead = #lead b,
           trail = append (#trail b, #trail a) },
         { tok = #tok a, text = #text a, col = #col a, lead = #lead a, trail = none })
    in
      place (ascribeFirst (#tok, trailTogether) (readSource source),
             ascribeFirst (#tok, fn both => both) (readPrinted (printed ^ "\n")))
    end
end
