(* scope.sml - see scope.sig

   The AST has spans on expressions, patterns, declarations and specs but not
   on names, types, structures or signatures. Those are found by walking the
   token vector alongside the tree: functions that take a token index `i` start
   there, and those for unpositioned phrases return the index after them. *)

structure LspScope :> LSP_SCOPE =
struct
  open Ast

  type def = { name : string, kind : string, span : Pos.span }
  type use = { name : string, span : Pos.span, def : def option }

  (* ---- environments ---- *)

  (* Newest first. A NONE def is a name known to be bound, but not where. Any
     stands for bindings that cannot be known: a value, type or structure
     looked up past it is unresolved. *)
  datatype item =
      Val of string * def option * bool          (* constructor? *)
    | Ty of string * def option
    | Str of string * def option * contents
    | Sig of string * def option * contents
    | Fct of string * def option * contents      (* of the result *)
    | Any
  (* Of a structure or signature. `exact` is false when some of the names may
     be hidden by a signature that is not known. *)
  withtype contents = { items : item list, exact : bool }

  val unknown : contents = { items = [Any], exact = true }

  fun lookVal env s =
    case env of
        [] => NONE
      | (it as Val (n, _, _)) :: rest => if n = s then SOME it else lookVal rest s
      | Any :: _ => SOME Any
      | _ :: rest => lookVal rest s
  fun lookTy env s =
    case env of
        [] => NONE
      | Ty (n, d) :: rest => if n = s then d else lookTy rest s
      | Any :: _ => NONE
      | _ :: rest => lookTy rest s
  fun lookStr env s =
    case env of
        [] => (NONE, unknown)
      | Str (n, d, c) :: rest => if n = s then (d, c) else lookStr rest s
      | Any :: _ => (NONE, unknown)
      | _ :: rest => lookStr rest s
  (* signatures and functors are never part of a structure, so an `open`
     cannot bring them in *)
  fun lookSig env s =
    case env of
        [] => (NONE, unknown)
      | Sig (n, d, c) :: rest => if n = s then (d, c) else lookSig rest s
      | _ :: rest => lookSig rest s
  fun lookFct env s =
    case env of
        [] => (NONE, unknown)
      | Fct (n, d, c) :: rest => if n = s then (d, c) else lookFct rest s
      | _ :: rest => lookFct rest s

  fun valDef env s =
    case lookVal env s of SOME (Val (_, d, _)) => d | _ => NONE

  (* What `open` adds. When a name may be hidden, it is not known whether a
     later use means it or an earlier binding. *)
  fun opened { items, exact } =
    if exact then items
    else
      List.map (fn Val (n, _, c) => Val (n, NONE, c)
                 | Ty (n, _) => Ty (n, NONE)
                 | Str (n, _, _) => Str (n, NONE, unknown)
                 | it => it) items

  (* The structure `str` seen through the signature `sg`: the names of `sg`,
     declared where the structure declares them if that is known. *)
  fun ascribe (str as { items, ... } : contents, sg : contents) : contents =
    if List.exists (fn Any => true | _ => false) (#items sg) then
      { items = items, exact = false }
    else
      let
        fun or (SOME d, _) = SOME d
          | or (NONE, d) = d
        fun one it =
          case it of
              Val (n, d, c) => Val (n, or (valDef items n, d), c)
            | Ty (n, d) => Ty (n, or (lookTy items n, d))
            | Str (n, d, c) =>
                let val (d', c') = lookStr items n
                in Str (n, or (d', d), ascribe (c', c)) end
            | other => other
      in { items = List.map one (#items sg), exact = #exact sg } end

  (* Lower-case Basis constructors: these names cannot be variables. *)
  fun basisCon s = List.exists (fn c => c = s) ["nil", "true", "false", "ref"]

  (* ---- the walk ---- *)

  (* How a pattern's variables bind: `Whole` is the entire pattern of a `val`,
     `Rec` one under `val rec`. *)
  datatype mode = Part | Whole | Rec

  fun before' (a : Pos.pos, b : Pos.pos) =
    #line a < #line b orelse (#line a = #line b andalso #col a < #col b)

  fun uses (program, ptokens : Lexer.ptoken list) =
    let
      val toks = Vector.fromList ptokens
      val n = Vector.length toks
      fun tok i = if i < n then #1 (Vector.sub (toks, i)) else Token.EOF
      fun tokSpan i = #2 (Vector.sub (toks, i))

      (* index of the first token at or after a position *)
      fun indexAt pos =
        let
          fun search (lo, hi) =
            if lo >= hi then lo
            else
              let val mid = (lo + hi) div 2
              in if before' (#lo (tokSpan mid), pos) then search (mid + 1, hi)
                 else search (lo, mid) end
        in search (0, n) end
      fun first (sp : span) = indexAt (#lo sp)
      fun after (sp : span) = indexAt (#hi sp)

      val out = ref ([] : use list)
      fun record (name, sp, d) =
        out := { name = name, span = sp, def = d } :: !out

      (* the walk and the parse disagree: a bug here, not in the source *)
      fun lost i = raise Fail ("LspScope: unexpected token " ^ Token.toString (tok i))
      fun skip t i = if tok i = t then i + 1 else lost i
      fun skipSemis i = if tok i = Token.SEMICOLON then skipSemis (i + 1) else i

      (* Next token from i that is a name being used or bound; it follows only
         `op`, parentheses, keywords and type variables. *)
      fun nameIndex i =
        case tok i of
            Token.ID _ => i
          | Token.EQUALS => i                  (* op = *)
          | Token.EOF => lost i
          | _ => nameIndex (i + 1)

      (* Bind the name at token i: its definition, recorded as a use. *)
      fun bind (kind, i) =
        case tok i of
            Token.ID s =>
              let val d = SOME { name = s, kind = kind, span = tokSpan i }
              in record (s, tokSpan i, d); d end
          | _ => NONE

      (* Resolve the long name at token i. `find items s` is the definition of
         its last part. Returns what `find` does, or `other` for no name. *)
      fun refer (env, find, i) =
        case tok i of
            Token.ID s =>
              let
                val { lo = { line, col }, ... } = tokSpan i
                fun part (s, c) =
                  { lo = { line = line, col = c },
                    hi = { line = line, col = c + String.size s } } : span
                fun go (items, c, parts) =
                  case parts of
                      [] => lost i
                    | [s] =>
                        let val (d, r) = find items s
                        in record (s, part (s, c), d); r end
                    | s :: rest =>
                        let val (d, { items, ... }) = lookStr items s
                        in record (s, part (s, c), d);
                           go (items, c + String.size s + 1, rest) end
              in go (env, col, String.fields (fn c => c = #".") s) end
          | _ => #2 (find [Any] "=")
      fun referVal (env, i) = refer (env, fn e => fn s => (valDef e s, ()), i)
      fun referTy (env, i) = refer (env, fn e => fn s => (lookTy e s, ()), i)
      fun referStr (env, i) =
        refer (env, lookStr, i)
      fun referSig (env, i) =
        refer (env, lookSig, i)
      fun referFct (env, i) =
        refer (env, lookFct, i)

      (* ---- types ---- *)

      (* the type constructors among tokens [i, j), which hold types only *)
      fun types env (i, j) =
        if i >= j then ()
        else
          (case tok i of
               Token.ID "*" => ()
             | Token.ID _ =>
                 if tok (i + 1) = Token.COLON
                    andalso (tok (i - 1) = Token.LBRACE orelse tok (i - 1) = Token.COMMA)
                 then ()                                  (* a record label *)
                 else referTy (env, i)
             | _ => ();
           types env (i + 1, j))

      (* index after the type that starts at i *)
      fun typeEnd i =
        let
          fun go (i, depth) =
            case tok i of
                Token.LPAREN => go (i + 1, depth + 1)
              | Token.LBRACE => go (i + 1, depth + 1)
              | Token.RPAREN => if depth = 0 then i else go (i + 1, depth - 1)
              | Token.RBRACE => if depth = 0 then i else go (i + 1, depth - 1)
              | Token.ID _ => go (i + 1, depth)
              | Token.TYVAR _ => go (i + 1, depth)
              | Token.ARROW => go (i + 1, depth)
              | Token.EOF => i
              | _ => if depth = 0 then i else go (i + 1, depth)
        in go (i, 0) end
      fun typeAt env i = let val j = typeEnd i in types env (i, j); j end

      (* `one i`, then again after each `and`; the results and the index after
         the last *)
      fun ands one i =
        let val (x, j) = one i
        in if tok j = Token.AND
           then let val (xs, k) = ands one (j + 1) in (x :: xs, k) end
           else ([x], j)
        end

      (* `tyvars name [= ty]`: the name's item; types are resolved in env *)
      fun typbind env i =
        let
          val i = nameIndex i
          val name = case tok i of Token.ID s => s | _ => lost i
          val d = bind ("type", i)
          val j = if tok (i + 1) = Token.EQUALS then typeAt env (i + 2) else i + 1
        in (Ty (name, d), j) end

      (* `[op] name [of ty]` *)
      fun conbind (kind, env) i =
        let
          val i = nameIndex i
          val name = case tok i of Token.ID s => s | _ => "="
          val d = bind (kind, i)
          val j = if tok (i + 1) = Token.OF then typeAt env (i + 2) else i + 1
        in (Val (name, d, true), j) end

      fun exbinds env i = List.rev (#1 (ands (conbind ("exception", env)) i))

      (* The datatypes and their constructors, from the token after `datatype`,
         then any `withtype`. The type names are in scope in all of it. *)
      fun datbinds env i =
        let
          (* the names first: index of each, found by skipping the bodies *)
          fun cons j =
            let
              val j = nameIndex j + 1
              val j = if tok j = Token.OF then typeEnd (j + 1) else j
            in if tok j = Token.BAR then cons (j + 1) else j end
          fun datName i =
            let val i = nameIndex i in (i, cons (skip Token.EQUALS (i + 1))) end
          fun aliasName i =
            let val i = nameIndex i
            in (i, typeEnd (skip Token.EQUALS (i + 1))) end
          fun item (kind, i) =
            case tok i of
                Token.ID s => Ty (s, bind (kind, i))
              | _ => lost i
          val (dats, j) = ands datName i
          val (aliases, _) = if tok j = Token.WITHTYPE then ands aliasName (j + 1)
                             else ([], j)
          val datItems = List.map (fn i => item ("datatype", i)) dats
          val aliasItems = List.map (fn i => item ("type", i)) aliases
          val bodyEnv = aliasItems @ datItems @ env
          (* compilers differ on whether one alias may use another *)
          val aliasEnv =
            List.map (fn Ty (s, _) => Ty (s, NONE) | it => it) aliasItems
            @ datItems @ env
          fun body (i, acc) =
            let val (c, j) = conbind ("constructor", bodyEnv) i
            in if tok j = Token.BAR then body (j + 1, c :: acc) else c :: acc end
          val conItems =
            List.foldl (fn (i, acc) => body (i + 2, acc)) [] dats
          val () = List.app (fn i => ignore (typeAt aliasEnv (i + 2))) aliases
        in conItems @ aliasItems @ datItems end

      (* ---- patterns: the bindings they make ---- *)

      fun pat env mode ((node, sp) : pat, acc) =
        case node of
            PWild => acc
          | PLit _ => acc
          | PVar id =>
              let
                val i = nameIndex (first sp)
                fun binds () = Val (id, bind ("val", i), false) :: acc
                (* a constructor, or perhaps one declared elsewhere *)
                fun refers () = (referVal (env, i); acc)
                val upper = Char.isUpper (String.sub (id, 0))
                fun unclear () =
                  (record (id, tokSpan i, NONE); Val (id, NONE, false) :: acc)
              in
                if mode = Rec then binds ()
                else if Char.contains id #"." then refers ()
                else
                  case lookVal env id of
                      SOME (Val (_, _, true)) => refers ()
                    | SOME (Val (_, SOME _, false)) => binds ()
                    | _ =>
                        if basisCon id then refers ()
                        else if mode = Part andalso upper then unclear ()
                        else binds ()
              end
          | PTuple ps => List.foldl (pat env Part) acc ps
          | PList ps => List.foldl (pat env Part) acc ps
          | PRecord (fs, _) =>
              List.foldl (fn ((_, p), acc) => pat env Part (p, acc)) acc fs
          | PCon (_, p) => (referVal (env, nameIndex (first sp)); pat env Part (p, acc))
          | PInfix (_, l, r) =>
              let val acc = pat env Part (l, acc)
              in referVal (env, after (patSpan l)); pat env Part (r, acc) end
          | PTyped (p, _) =>
              let val acc = pat env mode (p, acc)
              in types env (after (patSpan p), after sp); acc end
          | PAs (id, p) =>
              let val d = bind ("val", nameIndex (first sp))
              in pat env Part (p, Val (id, d, false) :: acc) end

      (* ---- expressions ---- *)

      fun exp env ((node, sp) : exp) =
        case node of
            ELit _ => ()
          | ESelector _ => ()
          | EVar _ => referVal (env, nameIndex (first sp))
          | ETuple es => List.app (exp env) es
          | EList es => List.app (exp env) es
          | ESeq es => List.app (exp env) es
          | ERecord fs => List.app (fn (_, e) => exp env e) fs
          | EApp (f, x) => (exp env f; exp env x)
          | EInfix (_, l, r) =>
              (exp env l; referVal (env, after (expSpan l)); exp env r)
          | ETyped (e, _) => (exp env e; types env (after (expSpan e), after sp))
          | EAndalso (a, b) => (exp env a; exp env b)
          | EOrelse (a, b) => (exp env a; exp env b)
          | EHandle (e, m) => (exp env e; match env m)
          | ERaise e => exp env e
          | EIf (a, b, c) => (exp env a; exp env b; exp env c)
          | EWhile (a, b) => (exp env a; exp env b)
          | ECase (e, m) => (exp env e; match env m)
          | EFn m => match env m
          | ELet (ds, e) => exp (decs env ds @ env) e

      and match env arms =
        List.app (fn (p, e) => exp (pat env Part (p, []) @ env) e) arms

      (* ---- declarations: the items they add, newest first ---- *)

      and decs env ds =
        #2 (List.foldl (fn (d, (env, acc)) =>
                          let val new = dec env d in (new @ env, new @ acc) end)
                       (env, []) ds)

      and dec env ((node, sp) : dec) =
        case node of
            DVal (_, binds, isRec) =>
              let
                val mode = if isRec then Rec else Whole
                val new = List.foldl (fn ((p, _), acc) => pat env mode (p, acc)) [] binds
                val env' = if isRec then new @ env else env
              in List.app (fn (_, e) => exp env' e) binds; new end
          | DFun (_, funs) => fundec env (first sp + 1, funs)
          | DType _ => List.rev (#1 (ands (typbind env) (first sp + 1)))
          | DDatatype _ => datbinds env (first sp + 1)
          | DException _ => exbinds env (first sp + 1)
          | DOpen ids =>
              #2 (List.foldl (fn (_, (i, acc)) =>
                                (i + 1, opened (referStr (env, i)) @ acc))
                             (first sp + 1, []) ids)
          | DLocal (ds1, ds2) => decs (decs env ds1 @ env) ds2
          | DInfix _ => []
          | DInfixr _ => []
          | DNonfix _ => []
          | DStructure binds =>
              let
                fun one ((name, body), (i, acc)) =
                  let
                    val d = bind ("structure", i)
                    val (c, j) = ascribed env (i + 1, body)
                  in (j + 1, Str (name, d, c) :: acc) end
              in #2 (List.foldl one (first sp + 1, []) binds) end
          | DSignature binds =>
              let
                fun one ((name, sg), (i, acc)) =
                  let
                    val d = bind ("signature", i)
                    val (c, j) = sigexp env (sg, skip Token.EQUALS (i + 1))
                  in (j + 1, Sig (name, d, c) :: acc) end
              in #2 (List.foldl one (first sp + 1, []) binds) end
          | DFunctor binds =>
              let
                fun one ({ name, arg, argSig, ascription, body }, (i, acc)) =
                  let
                    val d = bind ("functor", i)
                    val i = skip Token.LPAREN (i + 1)
                    val argDef = bind ("structure", i)
                    val (argC, i) = sigexp env (argSig, skip Token.COLON (i + 1))
                    val env' = Str (arg, argDef, argC) :: env
                    val body' = case ascription of
                                    SOME (opaque, sg) => StrConstraint (body, sg, opaque)
                                  | NONE => body
                    val (c, j) = ascribed env' (skip Token.RPAREN i, body')
                  in (j + 1, Fct (name, d, c) :: acc) end
              in #2 (List.foldl one (first sp + 1, []) binds) end

      (* `[: sigexp] = strexp` from i, where the tree has the constraint around
         the body *)
      and ascribed env (i, body) =
        case (tok i, body) of
            (Token.EQUALS, _) => strexp env (body, i + 1)
          | (_, StrConstraint (body, sg, _)) =>
              let
                val (sgC, j) = sigexp env (sg, i + 1)
                val (c, k) = strexp env (body, skip Token.EQUALS j)
              in (ascribe (c, sgC), k) end
          | _ => lost i

      and fundec env (start, funs) =
        let
          (* the name token of each clause *)
          fun clauseNames (i, []) = ([], i)
            | clauseNames (i, ({ body, ... } : fclause) :: cs) =
                let val (is, j) = clauseNames (after (expSpan body) + 1, cs)
                in (nameIndex i :: is, j) end
          fun names (_, []) = []
            | names (i, (name, cs) :: rest) =
                let val (is, j) = clauseNames (i, cs)
                in (name, is) :: names (j, rest) end
          fun one ((name, is), acc) =
            let
              val d = bind ("fun", List.hd is)
              fun again i =
                case tok i of Token.ID s => record (s, tokSpan i, d) | _ => ()
            in List.app again (List.tl is); Val (name, d, false) :: acc end
          val new = List.foldl one [] (names (start, funs))
          val env = new @ env
          fun clause ({ pats, ret, body } : fclause) =
            let val params = List.foldl (pat env Part) [] pats
            in
              if Option.isSome ret then
                types env (after (patSpan (List.last pats)), first (expSpan body))
              else ();
              exp (params @ env) body
            end
        in List.app (fn (_, cs) => List.app clause cs) funs; new end

      (* ---- structures and signatures: contents and the index after ---- *)

      and afterDecs (i, ds) =
        skipSemis (case ds of [] => i | _ => after (decSpan (List.last ds)))

      and strexp env (node, i) : contents * int =
        case node of
            StrStruct ds =>
              let
                val items = decs env ds
                val c = { items = items, exact = true }
              in
                if tok i = Token.STRUCT
                then (c, skip Token.END (afterDecs (i + 1, ds)))
                else (c, afterDecs (i, ds))              (* F (val x = 1) *)
              end
          | StrId _ => (referStr (env, i), i + 1)
          | StrApp (_, arg) =>
              let
                val c = referFct (env, i)
                val (_, j) = strexp env (arg, skip Token.LPAREN (i + 1))
              in (c, skip Token.RPAREN j) end
          | StrLet (ds, body) =>
              let
                val new = decs env ds
                val (c, j) = strexp (new @ env)
                               (body, skip Token.IN (afterDecs (i + 1, ds)))
              in (c, skip Token.END j) end
          | StrConstraint (body, sg, _) =>
              let
                val (c, j) = strexp env (body, i)
                val (sgC, k) = sigexp env (sg, j + 1)
              in (ascribe (c, sgC), k) end

      and sigexp env (node, i) : contents * int =
        case node of
            SigSig sps =>
              let
                val (_, items) =
                  List.foldl (fn (s, (env, acc)) =>
                                let val new = spec env s
                                in (new @ env, new @ acc) end) (env, []) sps
                val j = case sps of [] => i + 1 | _ => after (specSpan (List.last sps))
              in ({ items = items, exact = true }, skip Token.END (skipSemis j)) end
          | SigId _ => (referSig (env, i), i + 1)
          | SigWhere (sg, _) =>
              let
                val (c, j) = sigexp env (sg, i)
                val k = nameIndex (skip Token.TYPE (skip Token.WHERE j))
              in referTy (#items c, k);
                 (c, typeAt env (skip Token.EQUALS (k + 1))) end

      and spec env ((node, sp) : spec) =
        let
          val i = first sp + 1
          fun valspec i =
            let
              val i = nameIndex i
              val name = case tok i of Token.ID s => s | _ => "="
              val d = bind ("val", i)
            in (Val (name, d, false), typeAt env (skip Token.COLON (i + 1))) end
          fun types () = List.rev (#1 (ands (typbind env) i))
        in
          case node of
              SpecVal _ => List.rev (#1 (ands valspec i))
            | SpecType _ => types ()
            | SpecEqtype _ => types ()
            | SpecTypeDef _ => types ()
            | SpecDatatype _ => datbinds env i
            | SpecException _ => exbinds env i
            | SpecStructure binds =>
                let
                  fun one ((name, sg), (i, acc)) =
                    let
                      val d = bind ("structure", i)
                      val (c, j) = sigexp env (sg, skip Token.COLON (i + 1))
                    in (j + 1, Str (name, d, c) :: acc) end
                in #2 (List.foldl one (i, []) binds) end
            | SpecInclude sg => #items (#1 (sigexp env (sg, i)))
        end

      val _ = decs [] program
    in List.rev (!out) end

  fun useAt (us : use list, p) =
    let
      fun symbolic ({ name, ... } : use) =
        not (Char.isAlpha (String.sub (name, 0)))
      fun contains ({ span = { lo, hi }, ... } : use) =
        not (before' (p, lo)) andalso before' (p, hi)
      fun endsAt ({ span = { hi, ... }, ... } : use) = Pos.samePos (hi, p)
      fun first [] = NONE
        | first (f :: fs) = (case List.find f us of NONE => first fs | some => some)
    in
      (* in `x+1` with the cursor after x, x is meant *)
      first [ fn u => contains u andalso not (symbolic u),
              fn u => endsAt u andalso not (symbolic u),
              contains, endsAt ]
    end
end
