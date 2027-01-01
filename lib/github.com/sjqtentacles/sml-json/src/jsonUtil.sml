(* src/jsonUtil.sml -- see jsonUtil.sig. *)

structure JsonUtil :> JSON_UTIL =
struct
  open Json

  type json = Json.json

  (* ---- looking inside ---- *)

  fun get (JObj kvs) k =
        (case List.find (fn (k', _) => k' = k) kvs of
             SOME (_, v) => SOME v
           | NONE => NONE)
    | get _ _ = NONE

  fun getAll (JObj kvs) k =
        List.mapPartial (fn (k', v) => if k' = k then SOME v else NONE) kvs
    | getAll _ _ = []

  fun at (JArr xs) i =
        if i < 0 then NONE
        else (SOME (List.nth (xs, i)) handle Subscript => NONE)
    | at _ _ = NONE

  fun keys (JObj kvs) = List.map #1 kvs
    | keys _ = []

  (* ---- narrowing ---- *)

  fun asBool (JBool b) = SOME b
    | asBool _ = NONE

  fun asString (JStr s) = SOME s
    | asString _ = NONE

  fun asIntInf (JInt n) = SOME n
    | asIntInf _ = NONE

  (* The real nearest an integer, ties to even; infinite when out of range.
     Done over IntInf (keep the top 53 bits, round, scale back by doubling)
     so the answer does not depend on a compiler's Real.fromLargeInt. *)
  fun nearestReal (n : IntInf.int) : real =
      let
        val a = IntInf.abs n
        fun small (q : IntInf.int) : real =       (* q <= 2^53, exact *)
            let val (hi, lo) = IntInf.quotRem (q, 67108864)
            in Real.fromInt (IntInf.toInt hi) * Real.fromInt 67108864
               + Real.fromInt (IntInf.toInt lo)
            end
        fun double (x : real, k) =
            if k <= 0 orelse not (Real.isFinite x) then x
            else double (x * 2.0, k - 1)
        val r =
            if a = 0 then 0.0
            else
              let
                val shift = IntInf.log2 a + 1 - 53
              in
                if shift <= 0 then small a
                else
                  let
                    val unit = IntInf.pow (2, shift)
                    val (q, rest) = IntInf.quotRem (a, unit)
                    val twice = rest * 2
                    val q = if twice > unit orelse (twice = unit andalso q mod 2 = 1)
                            then q + 1 else q
                  in
                    double (small q, shift)
                  end
              end
      in
        if n < 0 then ~r else r
      end

  fun asReal (JReal r) = SOME r
    | asReal (JInt n) =
        let val r = nearestReal n
        in if Real.isFinite r then SOME r else NONE end
    | asReal _ = NONE

  fun asArray (JArr xs) = SOME xs
    | asArray _ = NONE

  fun asObject (JObj kvs) = SOME kvs
    | asObject _ = NONE

  fun typeName JNull = "null"
    | typeName (JBool _) = "boolean"
    | typeName (JInt _) = "number"
    | typeName (JReal _) = "number"
    | typeName (JStr _) = "string"
    | typeName (JArr _) = "array"
    | typeName (JObj _) = "object"

  (* ---- comparing ---- *)

  (* The integer a finite, integral real stands for, exactly. The real is
     split with arithmetic that is exact (halving, and two pieces below 2^27)
     rather than Real.toLargeInt, so every compiler agrees. *)
  fun twoTo k = if k = 0 then 1.0 else 2.0 * twoTo (k - 1)
  val two26 = twoTo 26
  val two53 = twoTo 53

  fun integral (r : real) : IntInf.int option =
      if not (Real.isFinite r) orelse not (Real.== (Real.realTrunc r, r)) then NONE
      else
        let
          fun down (x, e) = if x >= two53 then down (x / 2.0, e + 1) else (x, e)
          val (m, e) = down (Real.abs r, 0)
          val hi = Real.realFloor (m / two26)
          val lo = m - hi * two26
          val f = IntInf.fromInt (Real.floor hi) * 67108864
                  + IntInf.fromInt (Real.floor lo)
          val v = f * IntInf.pow (2, e)
        in
          SOME (if r < 0.0 then ~v else v)
        end

  fun sameNumber (n : IntInf.int, r : real) =
      case integral r of SOME m => m = n | NONE => false

  fun equal (a, b) =
      case (a, b) of
          (JNull, JNull) => true
        | (JBool x, JBool y) => x = y
        | (JInt x, JInt y) => x = y
        | (JReal x, JReal y) => Real.== (x, y)
        | (JInt n, JReal r) => sameNumber (n, r)
        | (JReal r, JInt n) => sameNumber (n, r)
        | (JStr x, JStr y) => x = y
        | (JArr xs, JArr ys) => allEqual (xs, ys)
        | (JObj xs, JObj ys) =>
            (* the cheap test first: unequal sizes never need a sort *)
            List.length xs = List.length ys andalso
            membersEqual (sortMembers xs, sortMembers ys)
        | _ => false
  and allEqual ([], []) = true
    | allEqual (x :: xs, y :: ys) = equal (x, y) andalso allEqual (xs, ys)
    | allEqual _ = false
  and membersEqual ([], []) = true
    | membersEqual ((k1, v1) :: xs, (k2, v2) :: ys) =
        k1 = k2 andalso equal (v1, v2) andalso membersEqual (xs, ys)
    | membersEqual _ = false

  fun equalOrdered (a, b) =
      case (a, b) of
          (JNull, JNull) => true
        | (JBool x, JBool y) => x = y
        | (JInt x, JInt y) => x = y
        | (JReal x, JReal y) => Real.== (x, y)
        | (JStr x, JStr y) => x = y
        | (JArr xs, JArr ys) => allOrdered (xs, ys)
        | (JObj xs, JObj ys) => membersOrdered (xs, ys)
        | _ => false
  and allOrdered ([], []) = true
    | allOrdered (x :: xs, y :: ys) = equalOrdered (x, y) andalso allOrdered (xs, ys)
    | allOrdered _ = false
  and membersOrdered ([], []) = true
    | membersOrdered ((k1, v1) :: xs, (k2, v2) :: ys) =
        k1 = k2 andalso equalOrdered (v1, v2) andalso membersOrdered (xs, ys)
    | membersOrdered _ = false

  fun rank JNull = 0
    | rank (JBool _) = 1
    | rank (JInt _) = 2
    | rank (JReal _) = 3
    | rank (JStr _) = 4
    | rank (JArr _) = 5
    | rank (JObj _) = 6

  fun compareReal (x : real, y : real) =
      case (Real.isNan x, Real.isNan y) of
          (true, true) => EQUAL
        | (true, false) => GREATER
        | (false, true) => LESS
        | _ => if x < y then LESS else if x > y then GREATER else EQUAL

  fun compare (a, b) =
      case (a, b) of
          (JBool x, JBool y) =>
            if x = y then EQUAL else if y then LESS else GREATER
        | (JInt x, JInt y) => IntInf.compare (x, y)
        | (JReal x, JReal y) => compareReal (x, y)
        | (JStr x, JStr y) => String.compare (x, y)
        | (JArr xs, JArr ys) => compareAll (xs, ys)
        | (JObj xs, JObj ys) => compareMembers (xs, ys)
        | _ => Int.compare (rank a, rank b)
  and compareAll ([], []) = EQUAL
    | compareAll ([], _) = LESS
    | compareAll (_, []) = GREATER
    | compareAll (x :: xs, y :: ys) =
        (case compare (x, y) of EQUAL => compareAll (xs, ys) | other => other)
  and compareMembers ([], []) = EQUAL
    | compareMembers ([], _) = LESS
    | compareMembers (_, []) = GREATER
    | compareMembers ((k1, v1) :: xs, (k2, v2) :: ys) =
        (case String.compare (k1, k2) of
             EQUAL => (case compare (v1, v2) of
                           EQUAL => compareMembers (xs, ys)
                         | other => other)
           | other => other)

  (* ---- editing objects ---- *)

  fun insert (k, v) (JObj kvs) =
        let
          fun go ([], acc, placed) =
                List.rev (if placed then acc else (k, v) :: acc)
            | go ((kv as (k', _)) :: rest, acc, placed) =
                if k' <> k then go (rest, kv :: acc, placed)
                else if placed then go (rest, acc, true)
                else go (rest, (k, v) :: acc, true)
        in
          JObj (go (kvs, [], false))
        end
    | insert _ j = j

  fun remove k (JObj kvs) = JObj (List.filter (fn (k', _) => k' <> k) kvs)
    | remove _ j = j

  (* A lookup over one member list: the members sorted by key in a vector,
     searched by halving. The list must not repeat a key. *)
  fun lookupIn (kvs : (string * 'a) list) : string -> 'a option =
      let
        val table = Vector.fromList (sortMembers kvs)
        fun search (k, lo, hi) =
            if lo >= hi then NONE
            else
              let
                val mid = (lo + hi) div 2
                val (k', v) = Vector.sub (table, mid)
              in
                case String.compare (k, k') of
                    EQUAL => SOME v
                  | LESS => search (k, lo, mid)
                  | GREATER => search (k, mid + 1, hi)
              end
      in
        fn k => search (k, 0, Vector.length table)
      end

  fun merge (JObj xs, JObj ys) =
        let
          val xs = dedupMembers KeepLast xs
          val ys = dedupMembers KeepLast ys
          val inX = lookupIn xs
          val inY = lookupIn ys
          val merged =
              List.map (fn (k, v) =>
                           case inY k of
                               SOME w => (k, merge (v, w))
                             | NONE => (k, v))
                       xs
          val added = List.filter (fn (k, _) => not (isSome (inX k))) ys
        in
          JObj (merged @ added)
        end
    | merge (_, b) = b

  (* ---- whole-tree transforms ---- *)

  fun map f j =
      case j of
          JArr xs => f (JArr (List.map (map f) xs))
        | JObj kvs => f (JObj (List.map (fn (k, v) => (k, map f v)) kvs))
        | _ => f j

  fun fold f init j =
      case j of
          JArr xs => List.foldl (fn (x, acc) => fold f acc x) (f (j, init)) xs
        | JObj kvs => List.foldl (fn ((_, v), acc) => fold f acc v) (f (j, init)) kvs
        | _ => f (j, init)

  fun sortKeys j =
      map (fn JObj kvs => JObj (sortMembers kvs) | other => other) j

  fun dedupKeys policy j =
      map (fn JObj kvs => JObj (dedupMembers policy kvs) | other => other) j
end
