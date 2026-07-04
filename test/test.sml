(* test.sml

   Strict-TDD suite for `JsonPath`, anchored on the canonical JSONPath
   "bookstore" document (Goessner) and the queries used by the JSONPath
   consensus / compliance discussions. We assert the result node lists match
   the consensus behaviour for child, recursive-descent, wildcard, index,
   slice, and filter selectors.

   `Json.json` has no derived equality (it contains `real`), so results are
   compared with an explicit `jsonEq` (JReal within a tolerance), exactly like
   the sml-json suite. Where convenient we project results to strings/counts
   so failures are legible and identical across MLton and Poly/ML. *)

structure Tests =
struct
  structure J = Json
  structure P = JsonPath

  (* ---- the canonical bookstore document ---- *)
  val bookstoreSrc = String.concat
    [ "{ \"store\": {",
      "    \"book\": [",
      "      { \"category\": \"reference\", \"author\": \"Nigel Rees\",",
      "        \"title\": \"Sayings of the Century\", \"price\": 8.95 },",
      "      { \"category\": \"fiction\", \"author\": \"Evelyn Waugh\",",
      "        \"title\": \"Sword of Honour\", \"price\": 12.99 },",
      "      { \"category\": \"fiction\", \"author\": \"Herman Melville\",",
      "        \"title\": \"Moby Dick\", \"isbn\": \"0-553-21311-3\",",
      "        \"price\": 8.99 },",
      "      { \"category\": \"fiction\", \"author\": \"J. R. R. Tolkien\",",
      "        \"title\": \"The Lord of the Rings\", \"isbn\": \"0-395-19395-8\",",
      "        \"price\": 22.99 }",
      "    ],",
      "    \"bicycle\": { \"color\": \"red\", \"price\": 19.95 }",
      "  }",
      "}" ]

  fun parse s = case J.parseJson s of
                    CharParsec.Ok v => v
                  | CharParsec.Err _ => raise Fail ("test fixture failed to parse: " ^ s)

  val doc = parse bookstoreSrc

  (* ---- large-integer fixture ----
     Two integers past the 32-bit range so a naive machine-`int` parser would
     overflow under MLton (fixed-width default `int`, 32-bit): a millisecond-ish
     timestamp (1700000000000, > 2^31) and a 30-digit integer. Since `JInt` now
     carries an `IntInf.int` (arbitrary precision), both must round-trip through
     a JSONPath query losslessly and identically on MLton and Poly/ML. *)
  val bigTimestamp : IntInf.int = 1700000000000
  val big30 : IntInf.int = valOf (IntInf.fromString "123456789012345678901234567890")

  val bigIntSrc = String.concat
    [ "{ \"events\": [",
      "    { \"id\": 1, \"ts\": 1700000000000 },",
      "    { \"id\": 2, \"ts\": 123456789012345678901234567890 }",
      "  ] }" ]

  val bigDoc = parse bigIntSrc

  (* ---- json equality (JReal compared within a small tolerance) ---- *)
  fun jsonEq (a, b) =
      case (a, b) of
          (J.JNull, J.JNull) => true
        | (J.JBool x, J.JBool y) => x = y
        | (J.JInt x, J.JInt y) => x = y  (* IntInf is an eqtype: exact, lossless *)
        | (J.JReal x, J.JReal y) => Real.abs (x - y) < 1E~9
        (* JInt payloads are `IntInf.int`, so widen with `Real.fromLargeInt`. *)
        | (J.JInt x, J.JReal y) => Real.abs (Real.fromLargeInt x - y) < 1E~9
        | (J.JReal x, J.JInt y) => Real.abs (x - Real.fromLargeInt y) < 1E~9
        | (J.JStr x, J.JStr y) => x = y
        | (J.JArr xs, J.JArr ys) => listEq (xs, ys)
        | (J.JObj xs, J.JObj ys) => memEq (xs, ys)
        | _ => false
  and listEq (xs, ys) =
      length xs = length ys andalso ListPair.all jsonEq (xs, ys)
  and memEq (xs, ys) =
      length xs = length ys andalso
      ListPair.all (fn ((k1, v1), (k2, v2)) => k1 = k2 andalso jsonEq (v1, v2))
                   (xs, ys)

  fun jsonListEq (xs, ys) =
      length xs = length ys andalso ListPair.all jsonEq (xs, ys)

  (* project a node list of strings down to an SML string list *)
  fun strs js = List.map (fn J.JStr s => s | _ => "<non-string>") js

  (* the author of a book object (or "?" if missing) *)
  fun authorOf (J.JObj kvs) =
        (case List.find (fn (k, _) => k = "author") kvs of
             SOME (_, J.JStr s) => s
           | _ => "?")
    | authorOf _ = "?"

  fun authorsOf js = List.map authorOf js

  fun q s = P.query s doc

  (* expected scalar nodes from the document *)
  val allAuthors = [ "Nigel Rees", "Evelyn Waugh", "Herman Melville",
                     "J. R. R. Tolkien" ]
  val allPrices  = [ J.JReal 8.95, J.JReal 12.99, J.JReal 8.99,
                     J.JReal 22.99, J.JReal 19.95 ]

  (* ================= the suite ================= *)
  fun run () =
    let
      open Harness
      val () = reset ()

      (* ---------- child / dotted ---------- *)
      val () = section "child selectors"
      val () = check "root $ returns the whole document (a single object node)"
                 (case q "$" of [J.JObj _] => true | _ => false)
      val () = check "$.store.bicycle.color -> [\"red\"]"
                 (jsonListEq (q "$.store.bicycle.color", [J.JStr "red"]))
      val () = check "$.store.bicycle.price -> [19.95]"
                 (jsonListEq (q "$.store.bicycle.price", [J.JReal 19.95]))
      val () = check "bracket child $['store']['bicycle']['color'] -> [\"red\"]"
                 (jsonListEq (q "$['store']['bicycle']['color']", [J.JStr "red"]))
      val () = check "missing key yields empty node list"
                 (jsonListEq (q "$.store.nope", []))

      (* ---------- wildcard ---------- *)
      val () = section "wildcard selectors"
      val () = check "$.store.* -> [book-array, bicycle-object] (length 2)"
                 (case q "$.store.*" of [J.JArr xs, J.JObj _] => length xs = 4
                                      | _ => false)
      val () = check "$.store.book[*].author -> all four authors in order"
                 (strs (q "$.store.book[*].author") = allAuthors)
      val () = check "$.store.book.* (wildcard over array) -> 4 book objects"
                 (length (q "$.store.book.*") = 4)

      (* ---------- index ---------- *)
      val () = section "index selectors"
      val () = check "$.store.book[0].author -> Nigel Rees"
                 (strs (q "$.store.book[0].author") = ["Nigel Rees"])
      val () = check "$.store.book[2].author -> Herman Melville"
                 (strs (q "$.store.book[2].author") = ["Herman Melville"])
      val () = check "$.store.book[-1].author -> J. R. R. Tolkien (negative index)"
                 (strs (q "$.store.book[-1].author") = ["J. R. R. Tolkien"])
      val () = check "$.store.book[10] -> [] (out of range)"
                 (jsonListEq (q "$.store.book[10]", []))
      (* An oversized index must raise the library's SyntaxError, never a raw
         Overflow: the old `Int.fromString` overflowed under MLton's 32-bit int
         (Poly/ML's 63-bit int silently accepted it, then returned []) -- a crash
         and a cross-compiler divergence. Now bounded, both raise SyntaxError. *)
      val () = check "oversized index raises SyntaxError, not Overflow"
                 ((q "$.store.book[99999999999]"; false)
                    handle P.SyntaxError _ => true | _ => false)

      (* ---------- slice ---------- *)
      val () = section "slice selectors"
      val () = check "$.store.book[0:2] -> first two books"
                 (authorsOf (q "$.store.book[0:2]") = ["Nigel Rees", "Evelyn Waugh"])
      val () = check "$.store.book[:2] -> first two books (omitted start)"
                 (authorsOf (q "$.store.book[:2]") = ["Nigel Rees", "Evelyn Waugh"])
      val () = check "$.store.book[2:] -> last two books (omitted end)"
                 (authorsOf (q "$.store.book[2:]") = ["Herman Melville", "J. R. R. Tolkien"])
      val () = check "$..book[-1:] -> last book only"
                 (authorsOf (q "$..book[-1:]") = ["J. R. R. Tolkien"])
      val () = check "$.store.book[0:4:2] -> books 0 and 2 (step 2)"
                 (authorsOf (q "$.store.book[0:4:2]") = ["Nigel Rees", "Herman Melville"])

      (* ---------- recursive descent ---------- *)
      val () = section "recursive descent"
      val () = check "$..author -> all four authors"
                 (strs (q "$..author") = allAuthors)
      val () = check "$.store..price -> 5 prices in document order"
                 (jsonListEq (q "$.store..price", allPrices))
      val () = check "$..price -> 5 prices (from the root)"
                 (jsonListEq (q "$..price", allPrices))
      val () = check "$..book[2].author -> Herman Melville"
                 (strs (q "$..book[2].author") = ["Herman Melville"])
      val () = check "$..* -> every node except the root (27 nodes)"
                 (length (q "$..*") = 27)

      (* ---------- filters ---------- *)
      val () = section "filter selectors"
      val () = check "$..book[?(@.price<10)] -> the two cheap books"
                 (authorsOf (q "$..book[?(@.price<10)]")
                  = ["Nigel Rees", "Herman Melville"])
      val () = check "$..book[?(@.price<=8.99)] -> the two cheap books (<=)"
                 (authorsOf (q "$..book[?(@.price<=8.99)]")
                  = ["Nigel Rees", "Herman Melville"])
      val () = check "$..book[?(@.price>=10)] -> the two expensive books (>=)"
                 (authorsOf (q "$..book[?(@.price>=10)]")
                  = ["Evelyn Waugh", "J. R. R. Tolkien"])
      val () = check "$..book[?(@.price>22)] -> just LOTR (>)"
                 (authorsOf (q "$..book[?(@.price>22)]") = ["J. R. R. Tolkien"])
      val () = check "$..book[?(@.isbn)] -> books that have an isbn (existence)"
                 (authorsOf (q "$..book[?(@.isbn)]")
                  = ["Herman Melville", "J. R. R. Tolkien"])
      val () = check "$..book[?(@.category=='fiction')] -> the three fiction books (== string)"
                 (authorsOf (q "$..book[?(@.category=='fiction')]")
                  = ["Evelyn Waugh", "Herman Melville", "J. R. R. Tolkien"])
      val () = check "$..book[?(@.category!='fiction')] -> the one reference book (!=)"
                 (authorsOf (q "$..book[?(@.category!='fiction')]") = ["Nigel Rees"])
      val () = check "$.store.book[?(@.price!=8.99)] -> three books (!= number)"
                 (length (q "$.store.book[?(@.price!=8.99)]") = 3)

      (* ---------- compiled-path variant ---------- *)
      val () = section "compiled paths"
      val () =
        let val p = P.compile "$.store.book[*].author"
        in check "compile + queryPath matches query"
                 (jsonListEq (P.queryPath p doc, q "$.store.book[*].author"))
        end

      (* ---------- large integers (lossless, arbitrary precision) ---------- *)
      val () = section "large integers"
      val () = check "$.events[*].ts selects both large integers (in order, as JInt)"
                 (jsonListEq (P.query "$.events[*].ts" bigDoc,
                              [J.JInt bigTimestamp, J.JInt big30]))
      val () = check "$.events[0].ts -> 1700000000000 exactly (> 2^31, no overflow)"
                 (case P.query "$.events[0].ts" bigDoc of
                      [J.JInt n] => n = bigTimestamp
                    | _ => false)
      val () = check "$.events[1].ts -> 30-digit integer exactly (arbitrary precision)"
                 (case P.query "$.events[1].ts" bigDoc of
                      [J.JInt n] => n = big30
                    | _ => false)
      val () = check "large-int filter $.events[?(@.ts==1700000000000)] selects id 1"
                 (case P.query "$.events[?(@.ts==1700000000000)].id" bigDoc of
                      [J.JInt n] => n = (1 : IntInf.int)
                    | _ => false)

      (* ---------- syntax errors ---------- *)
      val () = section "syntax errors"
      val () = checkRaises "missing leading $ raises SyntaxError"
                 (fn () => P.query "store.book" doc)
      val () = checkRaises "unterminated bracket raises SyntaxError"
                 (fn () => P.query "$.store.book[0" doc)
      val () = checkRaises "empty path raises SyntaxError"
                 (fn () => P.query "" doc)
    in
      Harness.run ()
    end
end
