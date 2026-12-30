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

  (* Member-name characters in dotted form: letters, digits, '_', '-' and every
     byte of a non-ASCII UTF-8 character. *)
  fun isNameChar c =
      Char.isAlphaNum c orelse c = #"_" orelse c = #"-" orelse ord c >= 128

  fun takeName cs =
      let
        fun go (c :: rest) acc =
              if isNameChar c then go rest (c :: acc)
              else (implode (rev acc), c :: rest)
          | go [] acc = (implode (rev acc), [])
      in go cs [] end

  (* Parse an integer literal with an optional leading '-' or '+' (JSONPath uses
     '-1'; SML's Int.fromString wants '~1'). *)
  fun strToInt s =
      let
        fun bad () = raise SyntaxError ("expected an integer, got: " ^ s)
        val (sign, digits) = case explode (trim s) of
                                 #"-" :: cs => ("~", cs)
                               | #"+" :: cs => ("", cs)
                               | cs => ("", cs)
        (* `IntInf.fromString` alone would accept any text after the digits *)
        val () = if not (null digits) andalso List.all Char.isDigit digits
                 then () else bad ()
      in
        (* Parse via `IntInf` and bound to the portable signed-32-bit range so
           an oversized index/bound is rejected identically on both compilers
           rather than raising `Overflow` under MLton's 32-bit `int`. *)
        case IntInf.fromString (sign ^ implode digits) of
            SOME n => if n >= ~2147483648 andalso n <= 2147483647
                      then IntInf.toInt n
                      else raise SyntaxError ("integer out of range: " ^ s)
          | NONE => bad ()
      end

  (* Read up to (and consuming) the first `ch`; raise if it is absent. *)
  fun readUntil ch cs =
      let
        fun go (c :: rest) acc =
              if c = ch then (implode (rev acc), rest) else go rest (c :: acc)
          | go [] _ = raise SyntaxError ("expected '" ^ str ch ^ "'")
      in go cs [] end

  fun utf8 n =
      let fun tail k = chr (128 + (n div k) mod 64)
      in
        implode
          (if n < 0x80 then [chr n]
           else if n < 0x800 then [chr (192 + n div 64), tail 1]
           else if n < 0x10000 then [chr (224 + n div 4096), tail 64, tail 1]
           else [chr (240 + n div 262144), tail 4096, tail 64, tail 1])
      end

  (* Four hex digits: their value and the rest of the input. *)
  fun hex4 (a :: b :: c :: d :: rest) =
        let
          fun digit ch =
              if Char.isDigit ch then ord ch - ord #"0"
              else if Char.isHexDigit ch then ord (Char.toLower ch) - ord #"a" + 10
              else raise SyntaxError "malformed \\u escape"
        in (((digit a * 16 + digit b) * 16 + digit c) * 16 + digit d, rest) end
    | hex4 _ = raise SyntaxError "malformed \\u escape"

  fun unicodeEscape cs =
      let val (n, rest) = hex4 cs
      in
        if n < 0xD800 orelse n > 0xDFFF then (utf8 n, rest)
        else
          case (n < 0xDC00, rest) of
              (true, #"\\" :: #"u" :: rest1) =>
                let val (m, rest2) = hex4 rest1
                in if m >= 0xDC00 andalso m <= 0xDFFF
                   then (utf8 (0x10000 + (n - 0xD800) * 1024 + (m - 0xDC00)), rest2)
                   else raise SyntaxError "lone surrogate in \\u escape"
                end
            | _ => raise SyntaxError "lone surrogate in \\u escape"
      end

  (* Read a string literal up to (and consuming) its closing `quote`; `cs` is
     positioned just after the opening one. Decodes the escapes of RFC 9535
     section 2.3.1.1: \b \f \n \r \t \/ \\ \uXXXX and the escaped quote. *)
  fun scanString quote cs =
      let
        fun go (#"\\" :: c :: rest) acc =
              if c = quote then go rest (str c :: acc)
              else
                (case c of
                     #"b" => go rest ("\b" :: acc)
                   | #"f" => go rest ("\f" :: acc)
                   | #"n" => go rest ("\n" :: acc)
                   | #"r" => go rest ("\r" :: acc)
                   | #"t" => go rest ("\t" :: acc)
                   | #"/" => go rest ("/" :: acc)
                   | #"\\" => go rest ("\\" :: acc)
                   | #"u" => let val (s, rest1) = unicodeEscape rest
                             in go rest1 (s :: acc) end
                   | _ => raise SyntaxError ("unknown escape: \\" ^ str c))
          | go (c :: rest) acc =
              if c = quote then (String.concat (rev acc), rest)
              else go rest (str c :: acc)
          | go [] _ = raise SyntaxError ("expected '" ^ str quote ^ "'")
      in go cs [] end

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
                     let val (nm, r2) = scanString #"'" r
                     in parseRel (expectClose r2) (RName nm :: acc) end
                 | #"\"" :: r =>
                     let val (nm, r2) = scanString #"\"" r
                     in parseRel (expectClose r2) (RName nm :: acc) end
                 | _ =>
                     let val (body, r2) = readUntil #"]" rest1
                     in parseRel r2 (RIndex (strToInt body) :: acc) end
            end
        | _ => (rev acc, cs)

  (* Real.fromString, but right on Poly/ML 5.9.2 for arm64 too: that returns
     half the value of many decimals that round to a power of two, such as
     2.220446049250313E~16 or 9223372036854775808.0. Text cut to 3 significant
     digits is not misread and is at most 1% low, which is enough to tell. Where
     Real.fromString is right this changes nothing. *)
  fun realFromString s =
    case Real.fromString s of
      NONE => NONE
    | SOME r =>
        if not (Real.== (Real.abs (#man (Real.toManExp r)), 0.5)) then SOME r
        else
          let
            fun cut (_, []) = []
              | cut (n, c :: cs) =
                  if c = #"e" orelse c = #"E" then c :: cs
                  else if not (Char.isDigit c) orelse (n = 0 andalso c = #"0")
                  then c :: cut (n, cs)
                  else (if n < 3 then c else #"0") :: cut (n + 1, cs)
          in
            case Real.fromString (String.implode (cut (0, String.explode s))) of
              SOME low => if Real.abs low > 1.5 * Real.abs r then SOME (2.0 * r) else SOME r
            | NONE => SOME r
          end

  (* A number token, or NONE. Besides JSON numbers this takes a leading '+',
     leading zeros, and a '.' with digits on one side only. Integers of any size
     stay exact; a value beyond the range of `real` reads as an infinity. *)
  fun parseNumber tok =
      let
        fun digits cs =
            let fun go (c :: rest) acc =
                      if Char.isDigit c then go rest (c :: acc) else (rev acc, c :: rest)
                  | go [] acc = (rev acc, [])
            in go cs [] end
        fun sign (#"-" :: cs) = ("~", cs)
          | sign (#"+" :: cs) = ("", cs)
          | sign cs = ("", cs)
        val (sgn, cs1) = sign (explode tok)
        val (ip, cs2) = digits cs1
        val (dot, (fp, cs3)) = case cs2 of
                                   #"." :: cs => (true, digits cs)
                                 | _ => (false, ([], cs2))
        val whole = if null ip then "0" else implode ip
        (* Poly/ML 5.7.1 raises Overflow from Real.fromString when the exponent
           does not fit an `int`; nine digits are already far out of range. *)
        fun cap (#"0" :: (rest as _ :: _)) = cap rest
          | cap ds = if length ds > 9 then "999999999" else implode ds
        fun real ep =
            Option.map JReal
              (realFromString
                 (sgn ^ whole ^ (if null fp then "" else "." ^ implode fp) ^ ep))
      in
        if null ip andalso null fp then NONE
        else
          case cs3 of
              [] => if dot then real "e0"
                    else Option.map JInt (IntInf.fromString (sgn ^ whole))
            | c :: cs =>
                if c <> #"e" andalso c <> #"E" then NONE
                else
                  let val (esgn, cs4) = sign cs
                  in case digits cs4 of
                         (ds as _ :: _, []) => real ("e" ^ esgn ^ cap ds)
                       | _ => NONE
                  end
      end

  (* A bare word, as in `@.category==fiction`, stands for that string. *)
  fun isWord tok =
      case explode tok of
          [] => false
        | c :: cs =>
            isNameChar c andalso not (Char.isDigit c) andalso c <> #"-"
            andalso List.all (fn c => isNameChar c orelse c = #".") cs

  (* a number / true / false / null / bare word literal *)
  fun parseLiteral cs =
      let
        fun stop c =
            isSpace c orelse c = #"=" orelse c = #"!" orelse c = #"<"
            orelse c = #">" orelse c = #")"
        fun go (c :: rest) acc =
              if stop c then (implode (rev acc), c :: rest)
              else go rest (c :: acc)
          | go [] acc = (implode (rev acc), [])
        val (tok, rest) = go cs []
        val lit =
            if tok = "true" then JBool true
            else if tok = "false" then JBool false
            else if tok = "null" then JNull
            else if isWord tok then JStr tok
            else
              case parseNumber tok of
                  SOME n => n
                | NONE => raise SyntaxError ("filter: expected a value, got: " ^ tok)
      in (OpLit lit, rest) end

  fun parseOperand cs =
      case cs of
          #"@" :: rest =>
            let val (rs, rest2) = parseRel rest []
            in (OpPath rs, rest2) end
        | #"'" :: rest =>
            let val (s, r) = scanString #"'" rest in (OpLit (JStr s), r) end
        | #"\"" :: rest =>
            let val (s, r) = scanString #"\"" rest in (OpLit (JStr s), r) end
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

  (* `cs` is positioned just after the opening '('. Returns the filter and the
     input after the matching ')'. *)
  fun parseFilter cs =
      let
        fun close cs =
            case dropSpaces cs of
                #")" :: r => r
              | [] => raise SyntaxError "unbalanced parentheses in filter"
              | c :: _ =>
                  raise SyntaxError ("unexpected character '" ^ str c ^ "' in filter")
        val start = dropSpaces cs
        val (left, cs1) = parseOperand start
        (* a bare word is an operand of a comparison, not a test by itself *)
        fun checkTest () =
            case (left, start) of
                (OpLit (JStr s), c :: _) =>
                  if c = #"'" orelse c = #"\"" then ()
                  else raise SyntaxError ("filter: bare word without a comparison: " ^ s)
              | _ => ()
      in
        case parseOp (dropSpaces cs1) of
            NONE => (checkTest (); (FExists left, close cs1))
          | SOME (operator, cs2) =>
              let val (right, cs3) = parseOperand (dropSpaces cs2)
              in (FCmp (left, operator, right), close cs3) end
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
              val (filt, rest2) = parseFilter rest1
            in (Filter filt, expectClose rest2) end
        | #"'" :: rest =>
            let val (nm, r) = scanString #"'" rest
            in (Name nm, expectClose r) end
        | #"\"" :: rest =>
            let val (nm, r) = scanString #"\"" rest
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
            (* compare before adding: i + step may not fit an `int` *)
            fun loop i acc = if i >= stop then rev acc
                             else if step >= stop - i then rev (i :: acc)
                             else loop (i + step) (i :: acc)
          in loop start [] end
        else
          let
            val start = case aOpt of NONE => n - 1
                                   | SOME a => clamp (~1) (n - 1) (adj a)
            val stop  = case bOpt of NONE => ~1
                                   | SOME b => clamp (~1) (n - 1) (adj b)
            fun loop i acc = if i <= stop then rev acc
                             else if step <= stop - i then rev (i :: acc)
                             else loop (i + step) (i :: acc)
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

  (* Exact comparison of an integer with a real; NONE for NaN. *)
  fun cmpIntReal (n, r) =
      if Real.isNan r then NONE
      else if not (Real.isFinite r) then SOME (if r > 0.0 then LESS else GREATER)
      else
        let val f = Real.realFloor r
        in case IntInf.compare (n, Real.toLargeInt IEEEReal.TO_NEGINF f) of
               EQUAL => SOME (if r > f then LESS else EQUAL)
             | ord => SOME ord
        end

  fun flip LESS = GREATER
    | flip GREATER = LESS
    | flip EQUAL = EQUAL

  (* NONE when the two values have no order: different types, or a NaN. *)
  fun valOrd (a, b) =
      case (a, b) of
          (JInt x, JInt y) => SOME (IntInf.compare (x, y))
        | (JInt x, JReal y) => cmpIntReal (x, y)
        | (JReal x, JInt y) => Option.map flip (cmpIntReal (y, x))
        | (JReal x, JReal y) =>
            if Real.isNan x orelse Real.isNan y then NONE
            else SOME (Real.compare (x, y))
        | (JStr x, JStr y) => SOME (String.compare (x, y))
        | _ => NONE

  fun valEq (a, b) =
      case (a, b) of
          (JBool x, JBool y) => x = y
        | (JNull, JNull) => true
        | _ => valOrd (a, b) = SOME EQUAL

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
