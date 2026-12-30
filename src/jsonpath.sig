(* jsonpath.sig

   A JSONPath query engine over the `Json.json` AST from sml-json. A path is
   compiled once into an opaque `path`, then evaluated against any document to
   produce a node list (a `Json.json list`, in document order, duplicates kept).

   Supported grammar (the Goessner / JSONPath-consensus subset):

     $              the root node
     .name          child by member name
     ['name']       child by member name (bracket form, also "name")
     ..             recursive descent (descendants-or-self of the current node)
     *  / [*]       wildcard: all member values / all array elements
     [n]            array index (negative counts from the end)
     [a:b:c]        array slice (Python semantics; any of a/b/c may be omitted)
     [?(<filter>)]  filter: keep children for which the predicate holds

   Filter predicates compare a relative path (`@`, `@.field`, `@['field']`,
   `@[n]`, dotted/bracketed chains) or a literal (number / "string" / true /
   false / null) using `==`, `!=`, `<`, `<=`, `>`, `>=`; a bare relative path
   (e.g. `?(@.isbn)`) is an existence test. Numeric comparisons coerce
   `JInt`/`JReal` and are exact; string comparisons are lexicographic. Anything
   else inside a filter (`&&`, `!`, `$`) is a `SyntaxError`. Beyond RFC 9535, a
   bare word compared with a path (`@.category==fiction`) stands for that
   string, and numbers may be written `+1`, `01`, `.5` or `5.`.

   Quoted names and strings take the RFC 9535 escapes: \b \f \n \r \t \/ \\
   \uXXXX, and \ before the enclosing quote.

   Evaluation is pure and deterministic: the same path and document yield the
   same node list, byte-identically under MLton and Poly/ML. *)

signature JSON_PATH =
sig
  (* A compiled JSONPath expression. *)
  type path

  (* Raised by `compile`/`query` on a malformed path expression. *)
  exception SyntaxError of string

  (* Compile a path string (e.g. "$..book[?(@.price<10)]"). Raises
     `SyntaxError` if the expression is malformed. *)
  val compile : string -> path

  (* Evaluate a compiled path against a document, returning the matching nodes
     in document order (duplicates preserved). *)
  val queryPath : path -> Json.json -> Json.json list

  (* Compile then evaluate in one step: `query s = queryPath (compile s)`. *)
  val query : string -> Json.json -> Json.json list
end
