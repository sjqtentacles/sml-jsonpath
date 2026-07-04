(* jsonpath.sml -- a JSONPath query engine over the sml-json `Json.json` AST.

   The pipeline is: `compile` parses a path string into a list of (axis,
   selector) steps; `queryPath` folds the steps over a node list that starts as
   the singleton root. Each `Child` step maps every current node to its matching
   children; each `Descendant` step first expands every current node to its
   descendants-or-self (document order) and then applies the selector. This
   "descendants-or-self then selector" model gives the consensus results for
   `..` (e.g. `$..*` enumerates every node except the root exactly once, since
   every non-root node is the direct child of exactly one node).

   Everything is pure: no mutation, no I/O, no ordering surprises -- the node
   list is always in document order with duplicates preserved. *)

structure JsonPath :> JSON_PATH =
struct
  open Json

  exception SyntaxError of string

  datatype cmpop = Eq | Ne | Lt | Le | Gt | Ge

  (* a relative path inside a filter: `@`, `@.a`, `@['a']`, `@[0]`, chained *)
  datatype relsel = RName of string | RIndex of int

  datatype operand = OpPath of relsel list | OpLit of Json.json

  datatype filt =
      FExists of operand
    | FCmp of operand * cmpop * operand

  datatype sel =
      Name of string
    | Wildcard
    | Index of int
    | Slice of int option * int option * int option
    | Filter of filt

  datatype axis = Child | Descendant

  type step = axis * sel
  type path = step list

  (* ================= lexical helpers ================= *)
  fun isSpace c = c = #" " orelse c = #"\t" orelse c = #"\n" orelse c = #"\r"

  fun dropSpaces (c :: cs) = if isSpace c then dropSpaces cs else c :: cs
    | dropSpaces [] = []

  fun trim s =
      implode (rev (dropSpaces (rev (dropSpaces (explode s)))))

  (* Member-name characters in dotted form: letters, digits, '_' and '-'. *)
  fun isNameChar c =
      Char.isAlphaNum c orelse c = #"_" orelse c = #"-"

  fun takeName cs =
      let
        fun go (c :: rest) acc =
              if isNameChar c then go rest (c :: acc)
              else (implode (rev acc), c :: rest)
          | go [] acc = (implode (rev acc), [])
      in go cs [] end

  (* Parse an integer literal with an optional leading '-' (JSONPath uses '-1';
     SML's Int.fromString wants '~1'). *)
  fun strToInt s =
      let
        val t = trim s
        val sml = String.translate (fn #"-" => "~" | c => str c) t
      in
        (* Parse via `IntInf` and bound to the portable signed-32-bit range so
           an oversized index/bound is rejected identically on both compilers
           rather than raising `Overflow` under MLton's 32-bit `int`. *)
        case IntInf.fromString sml of
            SOME n => if n >= ~2147483648 andalso n <= 2147483647
                      then IntInf.toInt n
                      else raise SyntaxError ("integer out of range: " ^ s)
          | NONE => raise SyntaxError ("expected an integer, got: " ^ s)
      end

  (* Read up to (and consuming) the first `ch`; raise if it is absent. *)
  fun readUntil ch cs =
      let
        fun go (c :: rest) acc =
              if c = ch then (implode (rev acc), rest) else go rest (c :: acc)
          | go [] _ = raise SyntaxError ("expected '" ^ str ch ^ "'")
      in go cs [] end

  (* Read a balanced-parenthesis body; `cs` is positioned just after the
     opening '('. Returns the inner text and the input after the matching ')'. *)
  fun readParen cs =
      let
        fun go (c :: rest) depth acc =
              if c = #"(" then go rest (depth + 1) (c :: acc)
              else if c = #")" then
                (if depth = 0 then (implode (rev acc), rest)
                 else go rest (depth - 1) (c :: acc))
              else go rest depth (c :: acc)
          | go [] _ _ = raise SyntaxError "unbalanced parentheses in filter"
      in go cs 0 [] end

  fun expectClose cs =
      case dropSpaces cs of
          #"]" :: r => r
        | _ => raise SyntaxError "expected ']'"

  (* ================= filter parsing ================= *)
  (* relative path after a leading '@' has been consumed *)
  fun parseRel cs acc =
      case cs of
          #"." :: rest =>
            let val (nm, rest2) = takeName rest
            in if nm = "" then (rev acc, cs)
               else parseRel rest2 (RName nm :: acc)
            end
        | #"[" :: rest =>
            let val rest1 = dropSpaces rest
            in case rest1 of
                   #"'" :: r =>
                     let val (nm, r2) = readUntil #"'" r
                     in parseRel (expectClose r2) (RName nm :: acc) end
                 | #"\"" :: r =>
                     let val (nm, r2) = readUntil #"\"" r
                     in parseRel (expectClose r2) (RName nm :: acc) end
                 | _ =>
                     let val (body, r2) = readUntil #"]" rest1
                     in parseRel r2 (RIndex (strToInt body) :: acc) end
            end
        | _ => (rev acc, cs)

  (* a number / true / false / null / bare token literal *)
  fun parseLiteral cs =
      let
        fun stop c =
            isSpace c orelse c = #"=" orelse c = #"!" orelse c = #"<"
            orelse c = #">" orelse c = #")"
        fun go (c :: rest) acc =
              if stop c then (implode (rev acc), c :: rest)
              else go rest (c :: acc)
          | go [] acc = (implode (rev acc), [])
        val (raw, rest) = go cs []
        val tok = trim raw
        val sml = String.translate (fn #"-" => "~" | c => str c) tok
        val isRealLit =
            List.exists (fn c => c = #"." orelse c = #"e" orelse c = #"E")
                        (explode tok)
        val lit =
            if tok = "true" then JBool true
            else if tok = "false" then JBool false
            else if tok = "null" then JNull
            else if isRealLit then
              (case Real.fromString sml of SOME r => JReal r | NONE => JStr tok)
            else
              (* `JInt` carries an `IntInf.int` (arbitrary precision), so we parse
                 the integer literal with `IntInf.fromString`. This is lossless
                 for any size and never raises `Overflow` -- a plain
                 `Int.fromString` would overflow under MLton's fixed-width
                 default `int` (32-bit) on a literal past ~2^31. *)
              (case IntInf.fromString sml of SOME n => JInt n | NONE => JStr tok)
      in (OpLit lit, rest) end

  fun parseOperand cs =
      case cs of
          #"@" :: rest =>
            let val (rs, rest2) = parseRel rest []
            in (OpPath rs, rest2) end
        | #"'" :: rest =>
            let val (s, r) = readUntil #"'" rest in (OpLit (JStr s), r) end
        | #"\"" :: rest =>
            let val (s, r) = readUntil #"\"" rest in (OpLit (JStr s), r) end
        | _ => parseLiteral cs

  fun parseOp cs =
      case cs of
          #"=" :: #"=" :: r => SOME (Eq, r)
        | #"!" :: #"=" :: r => SOME (Ne, r)
        | #"<" :: #"=" :: r => SOME (Le, r)
        | #">" :: #"=" :: r => SOME (Ge, r)
        | #"<" :: r => SOME (Lt, r)
        | #">" :: r => SOME (Gt, r)
        | _ => NONE

  fun parseFilter body =
      let
        val cs = dropSpaces (explode body)
        val (left, cs1) = parseOperand cs
        val cs1' = dropSpaces cs1
      in
        case parseOp cs1' of
            NONE => FExists left
          | SOME (operator, cs2) =>
              let val (right, _) = parseOperand (dropSpaces cs2)
              in FCmp (left, operator, right) end
      end

  (* ================= bracket / step parsing ================= *)
  fun parseIndexOrSlice body =
      let val parts = String.fields (fn c => c = #":") body
          fun optInt s = let val t = trim s
                         in if t = "" then NONE else SOME (strToInt t) end
      in
        case parts of
            [one] => Index (strToInt one)
          | [a, b] => Slice (optInt a, optInt b, NONE)
          | [a, b, c] => Slice (optInt a, optInt b, optInt c)
          | _ => raise SyntaxError ("malformed subscript: [" ^ body ^ "]")
      end

  (* `cs` is positioned just after a '['. *)
  fun parseBracket cs =
      case dropSpaces cs of
          #"?" :: rest =>
            let
              val rest1 = case dropSpaces rest of
                              #"(" :: r => r
                            | _ => raise SyntaxError "filter: expected '(' after '?'"
              val (body, rest2) = readParen rest1
              val rest3 = expectClose rest2
            in (Filter (parseFilter body), rest3) end
        | #"'" :: rest =>
            let val (nm, r) = readUntil #"'" rest
            in (Name nm, expectClose r) end
        | #"\"" :: rest =>
            let val (nm, r) = readUntil #"\"" rest
            in (Name nm, expectClose r) end
        | #"*" :: rest => (Wildcard, expectClose rest)
        | other =>
            let val (body, r) = readUntil #"]" other
            in (parseIndexOrSlice body, r) end

  fun parseDotSel cs =
      case cs of
          #"*" :: rest => (Wildcard, rest)
        | _ => let val (nm, rest) = takeName cs
               in if nm = "" then raise SyntaxError "expected a name after '.'"
                  else (Name nm, rest)
               end

  (* selector immediately following `..` (no dot before the name) *)
  fun parseDescSel cs =
      case cs of
          #"[" :: rest => parseBracket rest
        | #"*" :: rest => (Wildcard, rest)
        | _ => let val (nm, rest) = takeName cs
               in if nm = "" then raise SyntaxError "expected a selector after '..'"
                  else (Name nm, rest)
               end

  fun parseSteps cs =
      case cs of
          [] => []
        | #"." :: #"." :: rest =>
            let val (s, rest2) = parseDescSel rest
            in (Descendant, s) :: parseSteps rest2 end
        | #"." :: rest =>
            let val (s, rest2) = parseDotSel rest
            in (Child, s) :: parseSteps rest2 end
        | #"[" :: rest =>
            let val (s, rest2) = parseBracket rest
            in (Child, s) :: parseSteps rest2 end
        | c :: _ =>
            raise SyntaxError ("unexpected character '" ^ str c ^ "' in path")

  fun compile s =
      case explode s of
          #"$" :: rest => parseSteps rest
        | _ => raise SyntaxError "a JSONPath must start with '$'"

  (* ================= evaluation ================= *)
  fun lookupAll k kvs = List.map #2 (List.filter (fn (k', _) => k' = k) kvs)

  fun arrNth (xs, i) =
      let val n = length xs
          val j = if i < 0 then i + n else i
      in if j >= 0 andalso j < n then SOME (List.nth (xs, j)) else NONE end

  fun children node =
      case node of
          JArr xs => xs
        | JObj kvs => List.map #2 kvs
        | _ => []

  (* the node itself, then every descendant, in document order *)
  fun descSelf node = node :: List.concat (List.map descSelf (children node))

  (* Python-style slice indices for a sequence of length n. *)
  fun sliceIndices (aOpt, bOpt, cOpt) n =
      let
        val step = case cOpt of SOME c => c | NONE => 1
        fun clamp lo hi x = Int.max (lo, Int.min (hi, x))
        fun adj i = if i < 0 then i + n else i
      in
        if step = 0 then []
        else if step > 0 then
          let
            val start = case aOpt of NONE => 0 | SOME a => clamp 0 n (adj a)
            val stop  = case bOpt of NONE => n | SOME b => clamp 0 n (adj b)
            fun loop i acc = if i < stop then loop (i + step) (i :: acc)
                             else rev acc
          in loop start [] end
        else
          let
            val start = case aOpt of NONE => n - 1
                                   | SOME a => clamp (~1) (n - 1) (adj a)
            val stop  = case bOpt of NONE => ~1
                                   | SOME b => clamp (~1) (n - 1) (adj b)
            fun loop i acc = if i > stop then loop (i + step) (i :: acc)
                             else rev acc
          in loop start [] end
      end

  (* ---- filter evaluation ---- *)
  fun evalRel [] node = [node]
    | evalRel (RName k :: rest) node =
        (case node of
             JObj kvs => List.concat (List.map (evalRel rest) (lookupAll k kvs))
           | _ => [])
    | evalRel (RIndex i :: rest) node =
        (case node of
             JArr xs => (case arrNth (xs, i) of
                             SOME v => evalRel rest v
                           | NONE => [])
           | _ => [])

  (* `n` is an `IntInf.int` (= `LargeInt.int`), so widen it to `real` with
     `Real.fromLargeInt` rather than `Real.fromInt`. *)
  fun toNum (JInt n) = SOME (Real.fromLargeInt n)
    | toNum (JReal r) = SOME r
    | toNum _ = NONE

  fun valEq (a, b) =
      case (toNum a, toNum b) of
          (SOME x, SOME y) => Real.== (x, y)
        | _ => (case (a, b) of
                    (JStr x, JStr y) => x = y
                  | (JBool x, JBool y) => x = y
                  | (JNull, JNull) => true
                  | _ => false)

  fun valOrd (a, b) =
      case (toNum a, toNum b) of
          (SOME x, SOME y) => SOME (Real.compare (x, y))
        | _ => (case (a, b) of
                    (JStr x, JStr y) => SOME (String.compare (x, y))
                  | _ => NONE)

  fun evalSingle (OpLit j) _ = SOME j
    | evalSingle (OpPath rs) node =
        (case evalRel rs node of [v] => SOME v | _ => NONE)

  fun evalExists (OpLit _) _ = true
    | evalExists (OpPath rs) node =
        (case evalRel rs node of [] => false | _ => true)

  fun evalFilt (FExists oper) node = evalExists oper node
    | evalFilt (FCmp (l, c, r)) node =
        (case (evalSingle l node, evalSingle r node) of
             (SOME a, SOME b) =>
               (case c of
                    Eq => valEq (a, b)
                  | Ne => not (valEq (a, b))
                  | Lt => valOrd (a, b) = SOME LESS
                  | Le => (case valOrd (a, b) of
                               SOME LESS => true | SOME EQUAL => true | _ => false)
                  | Gt => valOrd (a, b) = SOME GREATER
                  | Ge => (case valOrd (a, b) of
                               SOME GREATER => true | SOME EQUAL => true | _ => false))
           | _ => false)

  (* ---- selector application (direct children only) ---- *)
  fun applySel (Name k) node =
        (case node of JObj kvs => lookupAll k kvs | _ => [])
    | applySel Wildcard node = children node
    | applySel (Index i) node =
        (case node of
             JArr xs => (case arrNth (xs, i) of SOME v => [v] | NONE => [])
           | _ => [])
    | applySel (Slice spec) node =
        (case node of
             JArr xs =>
               let val v = Vector.fromList xs
               in List.map (fn i => Vector.sub (v, i))
                           (sliceIndices spec (length xs))
               end
           | _ => [])
    | applySel (Filter f) node =
        List.filter (fn e => evalFilt f e) (children node)

  fun applyStep (Child, sel) nodes =
        List.concat (List.map (applySel sel) nodes)
    | applyStep (Descendant, sel) nodes =
        List.concat
          (List.map
             (fn n => List.concat (List.map (applySel sel) (descSelf n)))
             nodes)

  fun queryPath p json = List.foldl (fn (st, ns) => applyStep st ns) [json] p

  fun query s json = queryPath (compile s) json
end
