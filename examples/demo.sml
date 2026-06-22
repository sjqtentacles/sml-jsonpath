(* demo.sml

   A short tour of `JsonPath`: parse the canonical JSONPath "bookstore"
   document and run a handful of queries -- child, recursive descent, wildcard,
   slice, and a price filter -- printing each result. Build and run with
   `make example`.

   To keep output byte-identical across MLton and Poly/ML we project results to
   string fields and counts rather than printing `real`-valued nodes (whose
   `Real.toString` rendering can differ between compilers). *)

structure J = Json
structure P = JsonPath

fun line s = print (s ^ "\n")

val bookstore = String.concat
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

val doc =
  case J.parseJson bookstore of
      CharParsec.Ok v => v
    | CharParsec.Err _ => (line "!! failed to parse the bookstore document"; J.JNull)

(* render a node list of strings as a comma-separated list *)
fun strs js = List.map (fn J.JStr s => s | _ => "<non-string>") js
fun showStrs js = line ("  -> " ^ String.concatWith ", " (strs js))

fun field k (J.JObj kvs) =
      (case List.find (fn (k', _) => k' = k) kvs of
           SOME (_, J.JStr s) => s
         | _ => "?")
  | field _ _ = "?"

fun titles js = List.map (field "title") js
fun showTitles js = line ("  -> " ^ String.concatWith ", " (titles js))

fun run (label, q, render) =
  (line label; render (P.query q doc))

val () = line "JSONPath over the canonical bookstore document"
val () = line "================================================"

val () = line ""
val () = run ("$.store.book[*].author   (all authors)", "$.store.book[*].author", showStrs)
val () = line ""
val () = run ("$..author                (recursive authors)", "$..author", showStrs)
val () = line ""
val () = run ("$.store.bicycle.color    (child path)", "$.store.bicycle.color", showStrs)
val () = line ""
val () = run ("$..book[-1:]             (last book, slice)", "$..book[-1:]", showTitles)
val () = line ""
val () = run ("$..book[?(@.price<10)]   (cheap books, filter)", "$..book[?(@.price<10)]", showTitles)
val () = line ""
val () = run ("$..book[?(@.isbn)]       (books with an isbn)", "$..book[?(@.isbn)]", showTitles)

val () = line ""
val () = line ("$..*  matches "
               ^ Int.toString (length (P.query "$..*" doc))
               ^ " nodes (every node except the root)")
