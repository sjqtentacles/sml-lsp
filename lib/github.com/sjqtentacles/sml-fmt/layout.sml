(* layout.sml - see layout.sig

   A walk over the Ast, as PpAst.mark has marked it, that takes the printed
   tokens one by one, in the order in which PpAst wrote them, and puts optional line breaks between them. `gap`
   describes the space before the next token, `tok` is the token itself; each
   token needs one call of either, in this order.

   Some line breaks of the source are kept: those before `|`, `else`, `handle`
   and `and`, after the `=` or `=>` of a binding or an arm, after `;`, and those
   of a list with an item on every line. So are blank lines, where the result
   breaks the line in any case or can do so between two items or arms. The
   others are chosen by width. *)

structure FmtLayout :> FMT_LAYOUT =
struct
  structure T = Token
  structure C = FmtComments
  structure D = FmtDoc
  open Ast

  (* The space before a token.
       trail   comments that belong to the token before
       forced  the line break after these that a comment needs
       asked   the same, or any line break that the source has there
       flat    what to write there on one line
       lead    comments that belong to the next token
       last    what comes after those *)
  type gap = { trail : D.doc, forced : C.break, asked : C.break, flat : string,
               lead : D.doc, last : D.doc }

  fun hard C.Blank = D.blank
    | hard _ = D.hard

  fun opener t =
    case t of T.LPAREN => true | T.LBRACK => true | T.LBRACE => true | _ => false
  fun hugsLeft t =
    case t of
        T.RPAREN => true | T.RBRACK => true | T.RBRACE => true
      | T.COMMA => true | T.SEMICOLON => true
      | _ => false

  fun program { width, program = decs, pieces } =
    let
      (* How far to the right of its place on a new line may something start that
         does not fit on a line? The lines after it are indented to there, except
         those of a block or a function. *)
      val never = 0
      val near = 12
      val always = width
      val arg = { hug = near, by = 2, stay = 2 }

      (* ---- tokens ---- *)

      val left = ref (pieces : C.piece list)
      val before' = ref (NONE : T.token option)

      fun wrong what = raise Fail ("FmtLayout: " ^ what)
      fun next () = case !left of p :: _ => p | [] => wrong "no more tokens"
      fun sees t = #tok (next ()) = t

      fun tok () =
        let val { tok, text, col, ... } = next ()
        in
          left := tl (!left);
          before' := SOME tok;
          case tok of
              T.STRING _ => D.moved (text, col)
            | T.CHAR _ => D.moved (text, col)
            | _ => D.text text
        end
      fun want t =
        if sees t then tok ()
        else wrong (T.toString (#tok (next ())) ^ " instead of " ^ T.toString t)

      (* ---- gaps ---- *)

      fun gap () : gap =
        let
          val { run = (cs, last), tok, space, ... } = next ()
          val tight = case !before' of NONE => true | SOME t => opener t
          fun comment ({ text, col } : C.comment) = D.moved (text, col)
          fun trailing ([], _) = []
            | trailing (c :: cs, s) = D.text s :: comment c :: trailing (cs, " ")
          fun leading [] = []
            | leading ((_, c) :: cs) =
                comment c
                :: List.concat (List.map (fn (C.Space, c) => [D.text " ", comment c]
                                           | (k, c) => [hard k, comment c]) cs)
          (* as FmtComments divides them, so that this holds the next time *)
          fun split (acc, []) =
                if last <> C.Space orelse C.closes tok then (List.rev acc, last, [])
                else ([], C.Space, cs)
            | split (acc, (C.Space, c) :: rest) = split (c :: acc, rest)
            | split (acc, rest as (k, _) :: _) = (List.rev acc, k, rest)
          val (trail, break, lead) = split ([], cs)
          val hugs = if hugsLeft tok then "" else " "
          val some = not (null cs)
        in
          { trail = D.cat (trailing (trail, if tight then "" else " ")),
            forced = if some then break else C.Space,
            asked = break,
            flat = if not some then (if space then " " else "")
                   else if null lead then hugs
                   else if null trail andalso tight then "" else " ",
            lead = D.cat (leading lead),
            last = if null lead then D.empty
                   else if last = C.Space then D.text hugs
                   else hard last }
        end

      (* never a line break, unless a comment needs one *)
      fun glue ({ trail, forced, flat, lead, last, ... } : gap) =
        D.cat [trail,
               if forced = C.Space then D.cat [D.text flat, lead, last]
               else D.nest (4, D.cat [hard forced, lead, last])]
      (* one if the group is broken *)
      fun soft ({ trail, forced, flat, lead, last, ... } : gap) =
        D.cat [trail, if forced = C.Space then D.soft flat else hard forced, lead, last]
      (* always *)
      fun line ({ trail, asked, lead, last, ... } : gap) =
        D.cat [trail, hard asked, lead, last]
      (* `soft`, or `line` if `on` *)
      fun softIf on g = if on then line g else soft g
      fun asks (g : gap) = #asked g <> C.Space

      fun flex { hug, by, stay } ({ trail, forced, flat, lead, last, ... } : gap, item) =
        D.cat [trail,
               if forced = C.Space
               then D.flex { flat = flat, hug = hug, by = by, stay = stay,
                             item = D.cat [lead, last, item] }
               else D.nest (by, D.cat [hard forced, lead, last, item])]
      (* the same, but it keeps the line break of the source *)
      fun flexAsked how (g as { trail, lead, last, ... } : gap, item) =
        if asks g
        then D.cat [trail, D.nest (#by how, D.cat [D.hard, lead, last, item])]
        else flex how (g, item)
      (* keep a blank line, but no other line break *)
      fun flexBlank how (g : gap, item) =
        if #asked g = C.Blank then D.nest (#by how, D.cat [line g, item])
        else flex how (g, item)

      (* a token after a `glue` *)
      fun then' t = let val g = glue (gap ()) in D.cat [g, want t] end
      fun thenAny () = let val g = glue (gap ()) in D.cat [g, tok ()] end
      (* `f ()` after a `glue` *)
      fun after f = let val g = glue (gap ()) in D.cat [g, f ()] end

      fun flexed how f = let val g = gap () in flex how (g, f ()) end

      (* The token that ends a block, or that ends its first part. Comments on
         lines of their own before it are indented like the block. *)
      fun blockEnd (always, t) =
        let
          val g as { trail, forced, asked, lead, last, flat } = gap ()
          val space =
            case (#run (next ())) of
                (_, C.Space) =>
                  D.cat [if always orelse forced <> C.Space then hard asked
                         else D.text flat, lead, last]
              | (cs, _) =>
                  if List.all (fn (k, _) => k = C.Space) cs
                  then (if always orelse not (null cs) then hard asked else D.text flat)
                  else D.cat [D.nest (2, D.cat [hard forced, lead]), last]
        in D.cat [trail, space, want t] end

      (* ---- sequences ---- *)

      (* `f` on each, with what `between` gives before all but the first *)
      fun each between f [] = []
        | each between f (x :: xs) =
            let
              val first = f x
              fun go [] = []
                | go (x :: xs) =
                    let val g = between () val d = f x in g :: d :: go xs end
            in first :: go xs end

      (* Items with commas or semicolons, in brackets. They are all on one line
         or all on lines of their own. If they are small, a line takes as many
         as fit. *)
      fun items { opens, separator, shuts, small } fs =
        let
          val a = want opens
          val body =
            case fs of
                [] => D.empty
              | f :: fs =>
                  let
                    val g = glue (gap ())
                    val first = D.align (f ())
                    fun go [] = []
                      | go (f :: fs) =
                          let
                            val s = then' separator
                            val g = gap ()
                            val d = D.align (f ())
                          in (s, g, d) :: go fs end
                    val rest = go fs
                    val lines = List.all (fn (_, g, _) => asks g) rest
                                orelse (separator = T.SEMICOLON
                                        andalso List.exists (fn (_, g, _) => asks g) rest)
                    fun write (s, g, d) =
                      if small andalso not lines
                      then D.cat [s, flexBlank { hug = never, by = 0, stay = 0 } (g, d)]
                      else D.cat [s, softIf (lines orelse #asked g = C.Blank) g, d]
                  in
                    D.cat [g, D.align (D.group (D.cat (first :: List.map write rest)))]
                  end
          val z = then' shuts
        in D.cat [a, body, z] end

      fun tuple small =
        items { opens = T.LPAREN, separator = T.COMMA, shuts = T.RPAREN, small = small }
      fun list small =
        items { opens = T.LBRACK, separator = T.COMMA, shuts = T.RBRACK, small = small }
      fun record fs =
        items { opens = T.LBRACE, separator = T.COMMA, shuts = T.RBRACE, small = false } fs

      fun parens f =
        let
          val a = want T.LPAREN
          val b = after f
          val z = then' T.RPAREN
        in D.cat [a, b, z] end
      fun aligned f () = D.align (f ())

      (* ---- bindings ---- *)

      (* bindings joined by `and` on lines of their own *)
      fun ands f bs =
        D.cat (each (fn () => let val g = line (gap ())
                              in D.cat [g, want T.AND, glue (gap ())] end) f bs)
      (* or on one line, if they fit and were *)
      fun shortAnds f bs =
        let
          val first = f (hd bs)
          fun go [] = []
            | go (b :: bs) =
                let
                  val g = gap ()
                  val a = want T.AND
                  val s = glue (gap ())
                in (g, D.cat [a, s, f b]) :: go bs end
          val rest = go (tl bs)
          val broken = List.exists (fn (g, _) => asks g) rest
        in
          D.group (D.cat (first :: List.map (fn (g, d) => D.cat [softIf broken g, d]) rest))
        end

      (* What follows the `=` of a module binding, and `how` it does. A block
         whose first word was on a line of its own keeps that, without being
         indented. *)
      fun module (f, how) x =
        let val g = gap () in flexAsked (how x) (g, f x) end
      fun ofStr se =
        case se of
            StrStruct _ => { hug = always, by = 0, stay = 0 }
          | StrLet _ => { hug = always, by = 0, stay = 0 }
          | StrConstraint (se, _, _) => ofStr se
          | StrApp (_, se) => { hug = #hug (ofStr se), by = 2, stay = 0 }
          | StrId _ => { hug = never, by = 2, stay = 0 }
      fun ofSig sg =
        case sg of
            SigSig _ => { hug = always, by = 0, stay = 0 }
          | SigWhere (sg, _) => ofSig sg
          | SigId _ => { hug = never, by = 2, stay = 0 }

      (* ---- names ---- *)

      fun name () = if sees T.OP then D.cat [tok (), after tok] else tok ()

      (* type variables before a name, and the space after them *)
      fun tyvars [] = D.empty
        | tyvars [_] = let val a = tok () val g = glue (gap ()) in D.cat [a, g] end
        | tyvars vs =
            let
              val a = tuple true (List.map (fn _ => tok) vs)
              val g = glue (gap ())
            in D.cat [a, g] end

      (* ---- types ---- *)

      (* `->` and `*` go to the start of a line *)
      fun chainTy f ts =
        let
          fun go [] = []
            | go (t :: ts) =
                let
                  val g = gap ()
                  val s = tok ()
                  val d = D.cat [s, after (fn () => f t)]
                  val d = flex { hug = never, by = 0, stay = 0 } (g, d)
                in d :: go ts end
          val first = f (hd ts)
        in D.cat (first :: go (tl ts)) end
      fun ty t =
        case t of
            TyVar _ => tok ()
          | TyCon ([], _) => tok ()
          | TyCon ([t], _) => D.cat [tyAtom t, after tok]
          | TyCon (ts, _) =>
              D.cat [tuple false (List.map (fn t => fn () => ty t) ts), after tok]
          | TyTuple ts => chainTy tyAtom ts
          | TyArrow _ =>
              let
                fun parts (TyArrow (a, b)) = a :: parts b
                  | parts t = [t]
                fun part t = case t of TyArrow _ => tyAtom t | _ => ty t
              in chainTy part (parts t) end
          | TyRecord fs =>
              record (List.map (fn (_, t) => fn () =>
                                  D.cat [tok (), then' T.COLON, after (fn () => ty t)]) fs)
      and tyAtom t =
        case t of
            TyArrow _ => parens (aligned (fn () => ty t))
          | TyTuple _ => parens (aligned (fn () => ty t))
          | _ => ty t

      (* `: ty` and `of ty` *)
      fun colonTy t =
        let
          val g = gap ()
          val d = D.cat [tok (), after (aligned (fn () => ty t))]
        in flex { hug = never, by = 4, stay = 4 } (g, d) end
      fun ofTy NONE = D.empty
        | ofTy (SOME t) = D.cat [then' T.OF, after (aligned (fn () => ty t))]

      (* ---- infix operators ---- *)

      (* An operator goes to the start of a line. An operand with the same
         operator is broken at the same column, so a long chain stays flat.
         `chain` tells whether this is such an operand. *)
      fun infixed chain (l, r) =
        let
          val a = l ()
          val g = gap ()
          (* a chain of `andalso` or of `orelse` is broken before each or none *)
          val together = chain andalso (sees T.ANDALSO orelse sees T.ORELSE)
          val s = tok ()
          val b = after r
          val d = D.cat [a, soft g, s, b]
        in if together then d else if chain then D.group d else D.align (D.group d) end

      (* ---- patterns ---- *)

      fun smallPat p =
        case patNode p of PWild => true | PVar _ => true | PLit _ => true | _ => false
      fun smallPats p =
        case patNode p of
            PTuple ps => List.all smallPat ps
          | PList ps => List.all smallPat ps
          | _ => smallPat p

      fun pat p =
        case patNode p of
            PWild => tok ()
          | PVar _ => name ()
          | PLit _ => tok ()
          | PTuple [p] => parens (aligned (fn () => pat p))
          | PTuple ps => tuple (List.all smallPats ps) (List.map (fn p => fn () => pat p) ps)
          | PList ps => list (List.all smallPats ps) (List.map (fn p => fn () => pat p) ps)
          | PRecord (fs, flexible) =>
              record (List.map (fn (_, p) => fn () =>
                                  case patNode p of
                                      PVar "" => tok ()    (* the label alone *)
                                    | _ => D.cat [tok (), then' T.EQUALS,
                                                  after (fn () => pat p)]) fs
                      @ (if flexible then [tok] else []))
          | PCon (_, p) => D.cat [name (), flexed arg (fn () => pat p)]
          | PInfix _ => patInfix false p
          | PTyped (p, t) => let val a = pat p in D.cat [a, colonTy t] end
          | PAs (_, p) => D.cat [name (), then' T.AS, after (fn () => pat p)]
      and patInfix chain p =
        case patNode p of
            PInfix (oper, l, r) =>
              let
                fun operand p () =
                  case patNode p of
                      PInfix (oper', _, _) =>
                        if oper = oper' then patInfix true p else pat p
                    | _ => D.align (pat p)
              in infixed chain (operand l, operand r) end
          | _ => pat p

      (* ---- expressions ---- *)

      fun smallExp e =
        case expNode e of
            ELit _ => true | EVar _ => true | ESelector _ => true
          | ETuple [] => true | EList [] => true
          | _ => false
      fun smallExps e =
        case expNode e of
            ETuple es => List.all smallExp es
          | EList es => List.all smallExp es
          | _ => smallExp e

      (* what the parentheses that PpAst.mark has put around `e` hold *)
      fun bare e = case expNode e of ESeq [x] => x | _ => e

      (* May a binding or an arm end its first line with the start of `e`? *)
      fun hugs e =
        case expNode (bare e) of
            ELet _ => true | ECase _ => true | EFn _ => true
          | ELit _ => true    (* a string of several lines *)
          | _ => false

      (* a tuple that ends in a function, after small items: f (x, fn y => ...) *)
      fun endsInFn e =
        case expNode e of
            ETuple es =>
              (case List.rev es of
                   last :: rest =>
                     (case expNode last of EFn [_] => true | _ => false)
                     andalso List.all smallExps rest
                 | [] => false)
          | _ => false

      (* `exp` indents from the column where the expression starts, `inner` from
         where the line does *)
      fun exp e = D.align (inner e)
      and inner e =
        case expNode e of
            ELit _ => tok ()
          | EVar _ => name ()
          | ESelector _ => D.cat [want T.HASH, after tok]
          | ETuple es =>
              if endsInFn e then withFn es
              else tuple (List.all smallExps es)
                         (List.map (fn e => fn () => exp e) es)
          | EList es => list (List.all smallExps es) (List.map (fn e => fn () => exp e) es)
          | ERecord fs =>
              record (List.map (fn (_, e) => fn () =>
                                  D.cat [tok (), then' T.EQUALS,
                                         result { by = 2, stay = 0 } exp e]) fs)
          (* the operand or argument in parentheses. The lines of a function
             start from the indentation of the line it begins on. *)
          | ESeq [e] =>
              parens (fn () => case expNode e of EFn [_] => inner e | _ => exp e)
          | ESeq es =>
              items { opens = T.LPAREN, separator = T.SEMICOLON, shuts = T.RPAREN,
                      small = false } (List.map (fn e => fn () => exp e) es)
          | EInfix (":=", l, r) =>
              let
                val a = operand l
                val s = thenAny ()
                val b = result { by = 2, stay = 0 } operand r
              in D.cat [a, s, b] end
          | EInfix _ => infixExp false e
          | EAndalso _ => infixExp false e
          | EOrelse _ => infixExp false e
          | ETyped (e, t) => let val a = operand e in D.cat [a, colonTy t] end
          | EApp _ => application e
          | ERaise e => D.cat [want T.RAISE, after (fn () => inner e)]
          | EIf _ => D.align (D.group (D.cat (conditional e)))
          | EWhile (c, b) =>
              let
                val a = D.cat [want T.WHILE, after (fn () => D.align (inner c)), then' T.DO]
              in D.cat [a, flexed { hug = never, by = 2, stay = 0 } (fn () => inner b)] end
          | ECase (e, ms) =>
              let
                val a = D.whole (D.cat [want T.CASE, after (fn () => exp e), then' T.OF])
                val g = gap ()
                val (broken, d) = arms 2 ms
              in
                D.group (D.cat [a, D.nest (4, softIf broken g), d])
              end
          | EFn ms =>
              let
                val a = want T.FN
                val g = glue (gap ())
              in D.group (D.cat [a, g, #2 (arms 1 ms)]) end
          | EHandle (e, ms) =>
              let
                val a = operand e
                val g = gap ()
                val h = want T.HANDLE
                val s = glue (gap ())
                val h = D.align (D.group (D.cat [h, s, #2 (arms 5 ms)]))
              in D.cat [a, flexAsked { hug = near, by = 2, stay = 2 } (g, h)] end
          | ELet (ds, body) =>
              let
                val a = want T.LET
                val b = block' ds
                val i = blockEnd (true, T.IN)
                val g = line (gap ())
                (* several expressions, each on a line of its own *)
                val c =
                  case expNode body of
                      ESeq (es as _ :: _ :: _) =>
                        D.cat (each (fn () => let val s = then' T.SEMICOLON
                                              in D.cat [s, line (gap ())] end)
                                    exp es)
                    | _ => inner body
                val z = blockEnd (true, T.END)
              in D.cat [a, b, i, D.nest (2, D.cat [g, c]), z] end

      and atom e =
        case expNode e of
            ESeq [_] => inner e
          | _ => if endsInFn e then inner e else exp e
      (* The function stays on the line of the other items if its head fits, and
         its lines start from the indentation of that line. *)
      and withFn es =
        let
          val a = want T.LPAREN
          val b = after (fn () => inner (hd es))
          fun go [] = []
            | go (e :: es) =
                let
                  val s = then' T.COMMA
                  val g = gap ()
                  val hug = if null es then always else never
                  val d = inner e
                in D.cat [s, flexBlank { hug = hug, by = 0, stay = 0 } (g, d)] :: go es end
          val c = go (tl es)
        in D.cat (a :: b :: c @ [then' T.RPAREN]) end
      and operand e =
        case expNode e of
            EApp _ => exp e
          | _ => atom e

      and application e =
        let
          fun parts (e, args) =
            case expNode e of EApp (f, x) => parts (f, x :: args) | _ => (e, args)
          val (f, args) = parts (e, [])
          val f = atom f
        in D.cat (f :: List.map (fn x =>
                     let
                       val function = case expNode (bare x) of
                                          EFn [_] => true
                                        | _ => endsInFn x
                       val how = { hug = if function then always else near,
                                   by = 2, stay = 2 }
                     in flexed how (fn () => atom x) end) args) end

      and infixExp chain e =
        let
          fun split e =
            case expNode e of
                EInfix (oper, l, r) => SOME (oper, l, r)
              | EAndalso (l, r) => SOME ("andalso", l, r)
              | EOrelse (l, r) => SOME ("orelse", l, r)
              | _ => NONE
        in
          case split e of
              NONE => inner e
            | SOME (oper, l, r) =>
                let
                  fun side e () =
                    case split e of
                        SOME (oper', _, _) =>
                          if oper = oper' then infixExp true e else exp e
                      | NONE => operand e
                in infixed chain (side l, side r) end
        end

      (* `if` and all the `else if`s that follow, as the parts of one group *)
      and conditional e =
        case expNode e of
            EIf (c, a, b) =>
              let
                val i = want T.IF
                val c = after (fn () => D.align (inner c))
                val t = then' T.THEN
                val a = flexed { hug = never, by = 2, stay = 0 } (fn () => inner a)
                val g = gap ()
                val g = softIf (asks g) g
                val l = want T.ELSE
                val b =
                  case expNode b of
                      EIf _ => let val s = glue (gap ()) in s :: conditional b end
                    | _ => [flexed { hug = never, by = 2, stay = 0 } (fn () => inner b)]
              in i :: c :: t :: a :: g :: l :: b end
          | _ => [inner e]

      (* what follows the `=` of a binding or the `=>` of an arm *)
      and result { by, stay } f e =
        let val g = gap ()
        in flexAsked { hug = if hugs e then always else never, by = by, stay = stay } (g, f e) end

      (* The arms of a match, with `|` indented by `bar` and patterns by 2 more.
         The bool tells whether the source has a line break before a `|`. *)
      and arms bar ms =
        let
          fun arm (p, e) =
            let
              val a = D.align (pat p)
              val s = then' T.DARROW
              (* a single `fn` counts from the indentation of its line *)
              val base = if null (tl ms) andalso bar = 1 then 0 else bar + 2
              val head = D.cat [a, s]
              val head = if bar = 1 then D.whole head else head
            in D.nest (base, D.cat [head, result { by = 2, stay = 0 } inner e]) end
          fun go [] = []
            | go (m :: ms) =
                let
                  val g = gap ()
                  val s = want T.BAR
                  val d = D.cat [s, D.nest (bar + 2, glue (gap ())), arm m]
                in (g, d) :: go ms end
          val first = arm (hd ms)
          val rest = go (tl ms)
          val broken = List.exists (fn (g, _) => asks g) rest
        in
          (broken,
           D.cat (first :: List.map (fn (g, d) =>
                                       D.cat [D.nest (bar, softIf broken g), d]) rest))
        end

      (* ---- declarations ---- *)

      and declarations ds = D.cat (each (fn () => line (gap ())) dec ds)
      (* the same, after the word that opens a block *)
      and block ds =
        D.nest (2, let val g = line (gap ()) in D.cat [g, declarations ds] end)

      and dec d =
        case decNode d of
            DVal (tvs, binds, recursive) =>
              let
                val a = want T.VAL
                val r = if recursive then then' T.REC else D.empty
                val g = glue (gap ())
                val v = tyvars tvs
                fun bind (p, e) =
                  let
                    val a = D.align (pat p)
                    val s = then' T.EQUALS
                  in D.cat [a, s, result { by = 2, stay = 0 } inner e] end
              in D.cat [a, r, g, v, ands bind binds] end
          | DFun (tvs, funs) =>
              let
                val a = want T.FUN
                val g = glue (gap ())
                val v = tyvars tvs
              in D.cat [a, g, v, ands function funs] end
          | DType binds =>
              let
                val a = want T.TYPE
                val g = glue (gap ())
              in D.cat [a, g, shortAnds typbind binds] end
          | DDatatype (dbs, withs) =>
              let
                val a = D.cat [want T.DATATYPE, glue (gap ())]
                val b = ands datbind dbs
                val w =
                  if null withs then D.empty
                  else
                    let val g = line (gap ())
                    in D.cat [g, want T.WITHTYPE, glue (gap ()), shortAnds typbind withs] end
              in D.cat [a, b, w] end
          | DException ebs =>
              let val a = D.cat [want T.EXCEPTION, glue (gap ())]
              in D.cat [a, shortAnds constructor ebs] end
          | DOpen ids => names (T.OPEN, ids)
          | DLocal (ds1, ds2) =>
              let
                val a = want T.LOCAL
                val b = block' ds1
                val i = blockEnd (true, T.IN)
                val c = block' ds2
                val z = blockEnd (true, T.END)
              in D.cat [a, b, i, c, z] end
          | DInfix (_, ids) => names (T.INFIX, "" :: ids)
          | DInfixr (_, ids) => names (T.INFIXR, "" :: ids)
          | DNonfix ids => names (T.NONFIX, ids)
          | DStructure binds =>
              let
                val a = D.cat [want T.STRUCTURE, glue (gap ())]
                fun bind (_, se) =
                  case se of
                      (* FmtComments has moved the ascription *)
                      StrConstraint (se, sg, _) =>
                        let
                          val n = tok ()
                          val c = ascription sg
                          val s = then' T.EQUALS
                        in D.cat [n, c, s, module (strexp, ofStr) se] end
                    | _ =>
                        let
                          val n = tok ()
                          val s = then' T.EQUALS
                        in D.cat [n, s, module (strexp, ofStr) se] end
              in D.cat [a, ands bind binds] end
          | DSignature binds =>
              let
                val a = D.cat [want T.SIGNATURE, glue (gap ())]
                fun bind (_, sg) =
                  let
                    val n = tok ()
                    val s = then' T.EQUALS
                  in D.cat [n, s, module (sigexp, ofSig) sg] end
              in D.cat [a, ands bind binds] end
          | DFunctor binds =>
              let
                val a = D.cat [want T.FUNCTOR, glue (gap ())]
                fun bind { name = _, arg = _, argSig, ascription = asc, body } =
                  let
                    val n = tok ()
                    val g = gap ()
                    val p = parens (fn () =>
                      D.cat [tok (), then' T.COLON, after (fn () => sigexp argSig)])
                    val p = flex { hug = near, by = 2, stay = 0 } (g, p)
                    val c = case asc of SOME (_, sg) => ascription sg | NONE => D.empty
                    val s = then' T.EQUALS
                  in D.cat [n, p, c, s, module (strexp, ofStr) body] end
              in D.cat [a, ands bind binds] end

      (* a block that may be empty *)
      and block' [] = D.empty
        | block' ds = block ds

      and names (t, ids) =
        let val a = want t
        in D.cat (a :: List.map (fn _ => flexed { hug = never, by = 2, stay = 2 } tok) ids) end

      and function (_, clauses) =
        let
          val several = not (null (tl clauses))
          val base = if several then 4 else 0
          fun clause { pats, ret, body = e } =
            let
              val n = name ()
              val ps = List.map (fn p => flexed { hug = near, by = 4, stay = 4 }
                                                (fn () => pat p)) pats
              val r = case ret of SOME t => colonTy t | NONE => D.empty
              val s = then' T.EQUALS
            in
              D.nest (base, D.cat [n, D.cat ps, r, s,
                                   result { by = 2, stay = 0 } inner e])
            end
          fun go [] = []
            | go (c :: cs) =
                let
                  val g = gap ()
                  val s = want T.BAR
                  val sp = D.nest (base, glue (gap ()))
                  val d = clause c
                in (g, D.cat [s, sp, d]) :: go cs end
          val first = clause (hd clauses)
          val rest = go (tl clauses)
          val broken = List.exists (fn (g, _) => asks g) rest
        in
          D.group (D.cat (first :: List.map (fn (g, d) =>
                                       D.cat [D.nest (2, softIf broken g), d]) rest))
        end

      and typbind (tvs, _, t) =
        let
          val v = tyvars tvs
          val n = tok ()
          val s = then' T.EQUALS
          val g = gap ()
          val how = { hug = never, by = 2, stay = 0 }
        in D.cat [v, n, s, flexAsked how (g, D.align (ty t))] end

      and constructor (_, t) = let val n = name () in D.cat [n, ofTy t] end

      (* Constructors are on one line, or each on a line of its own. If none has
         an argument, a line takes as many as fit. *)
      and datbind { tyvars = tvs, name = _, cons } =
        let
          val v = tyvars tvs
          val n = D.cat [tok (), then' T.EQUALS]
          val g = gap ()
          val first = D.nest (4, constructor (hd cons))
          fun go [] = []
            | go (c :: cs) =
                let
                  val g = gap ()
                  val s = want T.BAR
                  val d = D.cat [s, D.nest (4, glue (gap ())), D.nest (4, constructor c)]
                in (g, d) :: go cs end
          val rest = go (tl cons)
          val plain = List.all (fn (_, t) => not (isSome t)) cons
          val lines =
            if plain then not (null rest) andalso List.all (fn (g, _) => asks g) rest
            else List.exists (fn (g, _) => asks g) rest
          fun write (g, d) =
            if plain andalso not lines
            then flexBlank { hug = never, by = 2, stay = 2 } (g, d)
            else D.nest (2, D.cat [softIf (lines orelse #asked g = C.Blank) g, d])
        in
          D.group (D.cat (v :: n :: D.nest (4, soft g) :: first :: List.map write rest))
        end

      (* ---- modules ---- *)

      and ascription sg =
        let
          val g = gap ()
          val c = tok ()
          val d = D.cat [c, after (fn () => sigexp sg)]
        in flex { hug = near, by = 2, stay = 0 } (g, d) end

      and strexp se =
        case se of
            StrStruct [] => D.cat [want T.STRUCT, blockEnd (false, T.END)]
          | StrStruct ds => D.cat [want T.STRUCT, block ds, blockEnd (true, T.END)]
          | StrId _ => tok ()
          | StrApp (_, se) =>
              let val f = tok ()
              in
                D.cat [f, flexed { hug = Int.max (near, #hug (ofStr se)), by = 2, stay = 0 }
                                 (fn () => parens (fn () => strexp se))]
              end
          | StrLet (ds, se) =>
              let
                val a = want T.LET
                val b = block' ds
                val i = blockEnd (true, T.IN)
                val g = line (gap ())
                val c = strexp se
              in D.cat [a, b, i, D.nest (2, D.cat [g, c]), blockEnd (true, T.END)] end
          | StrConstraint (se, sg, _) =>
              let val a = strexp se in D.cat [a, ascription sg] end

      and sigexp sg =
        case sg of
            SigSig [] => D.cat [want T.SIG, blockEnd (false, T.END)]
          | SigSig sps =>
              let
                val a = want T.SIG
                val g = line (gap ())
                val b = D.cat (each (fn () => line (gap ())) spec sps)
              in D.cat [a, D.nest (2, D.cat [g, b]), blockEnd (true, T.END)] end
          | SigId _ => tok ()
          | SigWhere (sg, binds) =>
              let
                val a = sigexp sg
                fun bind (tvs, _, t) =
                  let
                    val g = gap ()
                    val w = D.cat [want T.WHERE, then' T.TYPE, glue (gap ()), tyvars tvs,
                                   tok (), then' T.EQUALS, after (aligned (fn () => ty t))]
                  in flex { hug = never, by = 2, stay = 0 } (g, w) end
              in D.cat (a :: List.map bind binds) end

      and spec s =
        let
          fun start t = D.cat [want t, glue (gap ())]
          fun typ (tvs, _) = let val v = tyvars tvs in D.cat [v, tok ()] end
        in
          case specNode s of
              SpecVal binds =>
                let val a = start T.VAL
                in
                  D.cat [a, shortAnds (fn (_, t) =>
                    let
                      val n = tok ()
                      val c = then' T.COLON
                      val g = gap ()
                    in
                      D.cat [n, c, flex { hug = never, by = 4, stay = 4 }
                                        (g, D.align (ty t))]
                    end) binds]
                end
            | SpecType binds => D.cat [start T.TYPE, shortAnds typ binds]
            | SpecEqtype binds => D.cat [start T.EQTYPE, shortAnds typ binds]
            | SpecTypeDef binds => D.cat [start T.TYPE, shortAnds typbind binds]
            | SpecDatatype dbs => D.cat [start T.DATATYPE, ands datbind dbs]
            | SpecException ebs => D.cat [start T.EXCEPTION, shortAnds constructor ebs]
            | SpecStructure binds =>
                let val a = start T.STRUCTURE
                in
                  D.cat [a, ands (fn (_, sg) =>
                    let
                      val n = tok ()
                      val c = then' T.COLON
                    in D.cat [n, c, module (sigexp, ofSig) sg] end) binds]
                end
            | SpecInclude sg => D.cat [start T.INCLUDE, sigexp sg]
        end

      (* ---- the whole text ---- *)

      (* Before the first token of all there is no line break but those that
         comments need. *)
      fun noTrail () =
        case #run (next ()) of ((C.Space, _) :: _, _) => false | _ => true
      fun beginning () =
        let
          val bare = noTrail ()
          val { trail, forced, flat, lead, last, ... } = gap ()
          val space = if bare then D.empty
                      else if forced = C.Space then D.text flat else hard forced
        in D.cat [trail, space, lead, last] end
      fun ending () =
        let
          val bare = noTrail () andalso not (isSome (!before'))
          val { trail, forced, lead, ... } = gap ()
          val space = if bare orelse forced = C.Space then D.empty else hard forced
          (* no line break if nothing comes after it *)
          val alone = case #run (next ()) of
                          (cs, _) => List.all (fn (k, _) => k = C.Space) cs
        in
          ignore (want T.EOF);
          D.cat [trail, if alone then D.empty else space, lead, D.hard]
        end
    in
      case decs of
          [] => D.render width (ending ())
        | _ =>
            let
              val a = beginning ()
              val b = declarations decs
              val z = ending ()
            in D.render width (D.cat [a, b, z]) end
    end
end
