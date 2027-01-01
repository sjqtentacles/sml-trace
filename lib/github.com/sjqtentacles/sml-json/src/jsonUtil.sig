(* src/jsonUtil.sig -- accessors, equality, ordering and object helpers over
   `Json.json`. Nothing here parses or prints; path queries live in
   sml-jsonpath and sml-jsonpatch.

   No function raises, except `dedupKeys Json.RejectDup`. An accessor applied
   to the wrong kind of value returns `NONE` (or an empty list), and an
   object helper applied to a value that is not an object returns that value
   unchanged. *)

signature JSON_UTIL =
sig
  type json = Json.json

  (* ---- looking inside ---- *)

  (* The value of the first member named `k`; NONE if there is none or the
     value is not an object. *)
  val get : json -> string -> json option

  (* The values of every member named `k`, in order ([] for a non-object). *)
  val getAll : json -> string -> json list

  (* Element `i` of an array, counting from 0; NONE when `i` is negative or
     past the end, or the value is not an array. *)
  val at : json -> int -> json option

  (* The keys of an object in member order, repeats included ([] for a
     non-object). *)
  val keys : json -> string list

  (* ---- narrowing ---- *)
  val asBool   : json -> bool option
  val asString : json -> string option
  val asIntInf : json -> IntInf.int option          (* `JInt` only *)
  (* `JReal r` gives `r`; `JInt n` gives the nearest real, or NONE when `n`
     is too large for a finite real. *)
  val asReal   : json -> real option
  val asArray  : json -> json list option
  val asObject : json -> (string * json) list option

  (* "null", "boolean", "number" (both `JInt` and `JReal`), "string",
     "array" or "object". *)
  val typeName : json -> string

  (* ---- comparing ---- *)

  (* Equality of the JSON values, ignoring how they are written: member order
     does not matter, and `JInt n` equals `JReal r` when they are the same
     number (compared exactly, so `JInt 9007199254740993` is not equal to
     `JReal 9007199254740992.0`). Reals compare by `Real.==`, so 0.0 equals
     -0.0 and NaN equals nothing, itself included. Objects that repeat a key
     are equal when they hold the same keys the same number of times and the
     values under each key are equal in order of appearance. *)
  val equal : json * json -> bool

  (* Equality of the trees as built: member order and the constructor of a
     number both matter; reals compare by `Real.==`. *)
  val equalOrdered : json * json -> bool

  (* A total order, for using `json` as a map key. Kinds order as
     null < boolean < `JInt` < `JReal` < string < array < object; false < true;
     strings by `String.compare`; arrays and objects lexicographically
     (objects as their member lists, key before value). Among reals NaN is
     greatest and equal to itself, and 0.0 equals -0.0. Away from NaN,
     `compare (a, b) = EQUAL` exactly when `equalOrdered (a, b)`. *)
  val compare : json * json -> order

  (* ---- editing objects ---- *)

  (* Set member `k`: the first member with that key gets the new value and
     keeps its place, later members with that key are dropped; with no such
     member the new one goes at the end. *)
  val insert : string * json -> json -> json

  (* Drop every member named `k`. *)
  val remove : string -> json -> json

  (* `merge (a, b)`: when both are objects, the members of `a` in their
     order, each replaced by its merge with the member of `b` of the same
     key, followed by the members of `b` whose key `a` lacks; otherwise `b`.
     So the right side wins and nested objects merge key by key. A key
     repeated within one side counts as its last member (`Json.KeepLast`). *)
  val merge : json * json -> json

  (* ---- whole-tree transforms ---- *)

  (* Sort the members of every object, at every depth, by key (bytes
     compared; members with equal keys keep their order). *)
  val sortKeys : json -> json

  (* Apply a duplicate-key policy to every object, at every depth.
     `dedupKeys Json.RejectDup` raises `Json.DuplicateKey k` at the first
     repeated key found. *)
  val dedupKeys : Json.dupPolicy -> json -> json

  (* Rebuild the tree bottom-up: `f` is applied to each array and object
     after its children have been mapped, and to each scalar. *)
  val map : (json -> json) -> json -> json

  (* Fold over every node of the tree, a container before its children and
     children left to right (object keys are not nodes). *)
  val fold : (json * 'a -> 'a) -> 'a -> json -> 'a
end
