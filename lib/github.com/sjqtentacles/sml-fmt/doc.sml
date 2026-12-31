(* doc.sml - see doc.sig *)

structure FmtDoc :> FMT_DOC =
struct
  datatype node =
      Empty
    | Text of string
    | Moved of string * int
    | Cat of doc list
    | Hard of string
    | Soft of string
    | Group of doc
    | Nest of int * doc
    | Align of doc
    | Whole of doc
    | Flex of { flat : string, hug : int, by : int, stay : int, item : doc }
  (* the flag tells whether there is a line break inside in any case *)
  withtype doc = node * bool

  val empty = (Empty, false)
  fun text s = (Text s, false)
  fun moved (s, col) = (Moved (s, col), Char.contains s #"\n")
  fun cat ds = (Cat ds, List.exists (fn (_, h) => h) ds)
  val hard = (Hard "\n", true)
  val blank = (Hard "\n\n", true)
  fun soft s = (Soft s, false)
  fun group d = (Group d, #2 d)
  fun nest (n, d) = (Nest (n, d), #2 d)
  fun align d = (Align d, #2 d)
  fun whole d = (Whole d, #2 d)
  fun flex (r as { item, ... }) = (Flex r, #2 item)

  fun spaces k = CharVector.tabulate (Int.max (k, 0), fn _ => #" ")

  (* Move the second and later lines as far as the first line moved, but not
     beyond the left edge: they keep their places relative to each other. Lines
     indented with tabs, and blank ones, are left alone. *)
  fun shift by text =
    let
      (* the indentation of a line that can move, and the rest of it *)
      fun split l =
        let val (white, body) = Substring.splitl (fn c => c = #" ") (Substring.full l)
        in
          case Substring.first body of
              NONE => NONE
            | SOME c => if Char.isSpace c then NONE
                        else SOME (Substring.size white, Substring.string body)
        end
      fun least (l, k) = case split l of SOME (n, _) => Int.min (n, k) | NONE => k
      fun line by l =
        case split l of SOME (n, body) => spaces (n + by) ^ body | NONE => l
    in
      if by = 0 then text
      else
        case String.fields (fn c => c = #"\n") text of
            first :: rest =>
              let val by = Int.max (by, ~ (List.foldl least (String.size text) rest))
              in String.concatWith "\n" (first :: List.map (line by) rest) end
          | [] => text
    end

  (* the size of the first line, and whether there are more *)
  fun firstLine s =
    let val line = Substring.takel (fn c => c <> #"\n") (Substring.full s)
    in (Substring.size line, Substring.size line < String.size s) end

  (* Does the text up to the next place that can be a line break fit into `w`
     columns? The entries are those of `render`: an indentation, whether the
     document is on one line, and the document. *)
  fun fits (w, stack) =
    w >= 0 andalso
    (case stack of
         [] => true
       | (ind : int, flat, (node, _)) :: rest =>
           case node of
               Empty => fits (w, rest)
             | Text s => fits (w - String.size s, rest)
             | Moved (s, _) =>
                 let val (k, more) = firstLine s
                 in if more then k <= w else fits (w - k, rest) end
             | Cat ds => fits (w, List.foldr (fn (d, st) => (ind, flat, d) :: st) rest ds)
             | Hard _ => true
             | Soft s => not flat orelse fits (w - String.size s, rest)
             | Group d => fits (w, (ind, flat, d) :: rest)
             | Nest (_, d) => fits (w, (ind, flat, d) :: rest)
             | Align d => fits (w, (ind, flat, d) :: rest)
             | Whole d => not (#2 d) andalso fits (w, (ind, true, d) :: rest)
             | Flex { flat = s, item, ... } =>
                 not flat orelse fits (w - String.size s, (ind, flat, item) :: rest))

  fun render width doc =
    let
      fun colAfter (s, col) =
        CharVector.foldl (fn (c, k) => if c = #"\n" then 0 else k + 1) col s
      fun go (_, [], out) = String.concat (List.rev out)
        | go (col, (ind, flat, (node, _)) :: rest, out) =
            let
              fun onLine (col, d) =
                not (#2 d) andalso
                fits (width - col, (0, true, d) :: rest)
              fun put s = go (col + String.size s, rest, s :: out)
              fun newline (s, ind, rest) = go (ind, rest, spaces ind :: s :: out)
            in
              case node of
                  Empty => go (col, rest, out)
                | Text s => put s
                | Moved (s, from) =>
                    let val s = shift (col - from) s
                    in go (colAfter (s, col), rest, s :: out) end
                | Cat ds =>
                    go (col, List.foldr (fn (d, st) => (ind, flat, d) :: st) rest ds, out)
                | Hard s => newline (s, ind, rest)
                | Soft s => if flat then put s else newline ("\n", ind, rest)
                | Group d => go (col, (ind, flat orelse onLine (col, d), d) :: rest, out)
                | Nest (n, d) => go (col, (ind + n, flat, d) :: rest, out)
                | Align d => go (col, (col, flat, d) :: rest, out)
                | Whole d => go (col, (ind, flat, d) :: rest, out)
                | Flex { flat = s, hug, by, stay, item } =>
                    let
                      val after = col + String.size s
                      fun here flat =
                        go (after, (ind + stay, flat, item) :: rest, s :: out)
                      fun below flat =
                        newline ("\n", ind + by, (ind + by, flat, item) :: rest)
                    in
                      if flat orelse onLine (after, item) then here true
                      else if onLine (ind + by, item) then below true
                      else if after - (ind + by) < hug
                              andalso (hug >= width orelse after < width div 2)
                              andalso fits (width - after, [(0, false, item)])
                      then here false
                      else below false
                    end
            end
    in go (0, [(0, false, doc)], []) end
end
