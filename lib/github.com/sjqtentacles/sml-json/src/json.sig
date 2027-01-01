(* src/json.sig -- public signature for the sml-json AST + parser.

   `json` is the JSON value tree (RFC 8259). Numbers are split at parse time
   into `JInt` (no '.', 'e', or 'E') and `JReal` (has a fraction/exponent);
   objects keep their members in source order and preserve duplicate keys.

   `JInt` carries an arbitrary-precision `IntInf.int`, so integers of any size
   (large ids, millisecond timestamps, …) parse losslessly and *identically*
   under MLton and Poly/ML, whose default `int` types are fixed-width (32-bit
   and 63-bit here) -- a naive `int` would overflow under MLton on values past
   ~2^31. Use `asInt` to narrow to a machine `int` where you know the value
   fits the portable 32-bit range.

   `JStr` and object keys hold UTF-8 bytes: `\uXXXX` escapes are decoded to
   UTF-8 (surrogate pairs combined, a lone surrogate is an error) and raw bytes
   0x80..0xFF pass through unvalidated.

   A `JReal` is the double nearest the number written (ties to even),
   computed exactly, so it is the same under every compiler and
   `JsonPretty` output reads back bit for bit.

   `parseJson` parses a whole document and rejects trailing garbage and empty
   input, as well as reals too large for `real`. It returns the vendored
   sml-parsec `result`: `Ok v` on success or `Err e` carrying the
   position/expected-set (`CharParsec.errorToString` renders a human-readable
   message). Serializers live in `structure JsonPretty`
   (`toString`, `toStringIndent`, `toStringWith`), accessors and equality in
   `structure JsonUtil`.

   `parseText` / `parseTextWith` are a second entry point over the same
   grammar that needs no sml-parsec types: they return this library's own
   `parseResult`, and take options for a nesting limit, a duplicate-key
   policy, a leading byte-order mark and UTF-8 validation. With
   `{maxDepth = NONE, duplicateKeys = KeepAll, allowBom = false,
   validateUtf8 = false}` they accept exactly the documents `parseJson`
   accepts and return the same value. Their names avoid `parse`, `result`,
   `error` and `errorToString` on purpose: callers commonly `open CharParsec`
   and then `open Json`, and those names would shadow the sml-parsec ones. *)

signature JSON =
sig
  datatype json =
      JNull
    | JBool of bool
    | JInt  of IntInf.int  (* JSON number with no '.', 'e', or 'E' (any size) *)
    | JReal of real        (* JSON number with a fraction/exponent *)
    | JStr  of string
    | JArr  of json list
    | JObj  of (string * json) list

  (* Parse a complete JSON document. Leading/trailing whitespace is allowed;
     trailing non-whitespace and empty/whitespace-only input are errors. *)
  val parseJson : string -> json CharParsec.result

  (* Narrow a `JInt` to a machine `int`; `NONE` for a non-integer or a value
     outside the portable signed 32-bit range (identical on both compilers).
     A safe replacement for pattern-matching `JInt n` and using `n` as an `int`. *)
  val asInt : json -> int option

  (* ---- parsing without sml-parsec types ---- *)

  (* Where and why a parse failed. `line` and `col` start at 1 and `offset`
     at 0; all three count bytes, as sml-parsec does (a UTF-8 character of
     three bytes advances `col` by 3). *)
  type parseError = {line : int, col : int, offset : int, msg : string}

  datatype 'a parseResult = Parsed of 'a | ParseFailed of parseError

  (* "parse error at line L, column C: msg", the same shape as
     `CharParsec.errorToString`. *)
  val parseErrorToString : parseError -> string

  (* What to do with an object that names a key more than once.
       KeepAll    keep every member, in source order (what `parseJson` does)
       KeepFirst  keep the first member with each key, drop the later ones
       KeepLast   keep the last member with each key, drop the earlier ones
       RejectDup  fail, at the repeated key. Keys are compared when an
                  object closes, so a syntax error later in the same object
                  is reported instead. *)
  datatype dupPolicy = KeepAll | KeepFirst | KeepLast | RejectDup

  (* maxDepth       the deepest nesting of arrays/objects allowed: `SOME 0`
                    admits only scalars, `SOME 1` also `[1,2]`, and `NONE`
                    is unbounded (memory use then grows with the input). A
                    negative limit is treated as 0.
     duplicateKeys  see `dupPolicy`.
     allowBom       skip one leading UTF-8 byte-order mark (EF BB BF).
     validateUtf8   reject a string or key whose raw bytes are not
                    well-formed UTF-8 (truncated, overlong, a surrogate, or
                    beyond U+10FFFF). Off, bytes 0x80..0xFF pass through. *)
  type parseOptions = { maxDepth : int option
                      , duplicateKeys : dupPolicy
                      , allowBom : bool
                      , validateUtf8 : bool }

  (* {maxDepth = SOME 512, duplicateKeys = KeepAll, allowBom = false,
      validateUtf8 = false} *)
  val defaultParseOptions : parseOptions

  (* Parse a complete JSON document. `parseText` is
     `parseTextWith defaultParseOptions`. Neither raises. *)
  val parseText     : string -> json parseResult
  val parseTextWith : parseOptions -> string -> json parseResult

  (* ---- member lists ---- *)

  (* Raised by `dedupMembers RejectDup` with the first repeated key. *)
  exception DuplicateKey of string

  (* Apply a duplicate-key policy to one member list (not recursive; see
     `JsonUtil.dedupKeys`). Surviving members keep their relative order.
     O(n log n). *)
  val dedupMembers : dupPolicy -> (string * 'a) list -> (string * 'a) list

  (* Stable sort of one member list by key, comparing bytes
     (`String.compare`); members with equal keys keep their order. *)
  val sortMembers : (string * 'a) list -> (string * 'a) list
end
