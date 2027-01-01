(* src/jsonPretty.sml -- JSON serializers (minified + indented).
 *
 * Two entry points:
 *   toString       : json -> string        compact, no insignificant whitespace
 *   toStringIndent : int -> json -> string  pretty, `n`-space indent per level
 *
 * Both re-escape strings to valid JSON and print numbers in JSON form (SML's
 * `~` sign is translated to `-`). Output of either re-parses to a jsonEq-equal
 * value (see the round-trip tests), except that a caller-built NaN or infinite
 * JReal prints as `null`; parseJson never produces one. A negative indent is
 * treated as 0.
 *
 * Further entry points:
 *   toStringWith   : options -> json -> string   the same output under
 *                    `defaultOptions`, plus sorted keys, ASCII-only output,
 *                    `\/`, an exception for NaN/infinity, and short reals
 *   realToString   : real -> string   shortest text that reads back as the
 *                    same real (0.1 prints as 0.1)
 *
 * All three serializers push fragments onto one list and concatenate once,
 * so cost is linear in the size of the output however deep the value is. *)

structure JsonPretty =
struct
  open Json

  (* SML prints negatives as `~3`; JSON requires `-3`. Translate a leading `~`.
   * (`~` only ever appears at the front for Int/Real.toString output.) *)
  fun fixSign s =
      if String.size s > 0 andalso String.sub (s, 0) = #"~"
      then "-" ^ String.extract (s, 1, NONE)
      else s

  (* Escape one character for inclusion in a JSON string literal. *)
  fun escapeChar c =
      case c of
          #"\"" => "\\\""
        | #"\\" => "\\\\"
        | #"\b" => "\\b"
        | #"\f" => "\\f"
        | #"\n" => "\\n"
        | #"\r" => "\\r"
        | #"\t" => "\\t"
        | _ =>
            if Char.isCntrl c
            then (* other control chars -> \uXXXX (BMP, low byte) *)
              let
                val hex = Int.fmt StringCvt.HEX (ord c)
                val padded = StringCvt.padLeft #"0" 4 hex
              in
                "\\u" ^ String.map Char.toLower padded
              end
            else String.str c

  fun needsEscape c = c = #"\"" orelse c = #"\\" orelse Char.isCntrl c

  (* Escape a whole string (no surrounding quotes). A string with nothing to
   * escape, the usual case, is returned as it is; otherwise the runs between
   * escapes are copied whole. *)
  fun escapeString s =
      if not (CharVector.exists needsEscape s) then s
      else
        let
          val n = String.size s
          fun flush (start, i, acc) =
              if i = start then acc
              else String.substring (s, start, i - start) :: acc
          fun go (i, start, acc) =
              if i >= n then String.concat (List.rev (flush (start, i, acc)))
              else
                let val c = String.sub (s, i)
                in
                  if needsEscape c
                  then go (i + 1, i + 1, escapeChar c :: flush (start, i, acc))
                  else go (i + 1, start, acc)
                end
        in
          go (0, 0, [])
        end

  fun quote s = "\"" ^ escapeString s ^ "\""

  (* Deterministic JSON real formatting. Real.toString differs between MLton
   * and Poly/ML (e.g. "30" vs "30.0"), so reals print as either
   *   <integer>.0            for integral values below 1e15, or
   *   fixed 17-significant-digit scientific notation otherwise,
   * both of which the compilers render byte-identically. Special values
   * (nan/inf) have no JSON representation and serialize as null, matching
   * common JSON encoders. *)
  fun realStr r =
      if not (Real.isFinite r) then "null"
      else if Real.== (Real.realTrunc r, r) andalso Real.abs r < 1E15
      then fixSign (LargeInt.toString (Real.toLargeInt IEEEReal.TO_NEAREST r)) ^ ".0"
      else
        String.translate
          (fn #"~" => "-" | #"E" => "e" | c => String.str c)
          (Real.fmt (StringCvt.SCI (SOME 16)) r)

  fun numStr (JInt n)  = fixSign (IntInf.toString n)
    | numStr (JReal r) = realStr r
    | numStr _ = raise Fail "numStr: not a number"

  (* ---- shortest real printing ----
   * `realToString r` is the shortest decimal text that reads back as exactly
   * `r` (the free-format algorithm of Steele & White and Burger & Dybvig,
   * over IntInf), laid out as ECMAScript's Number::toString does:
   *   plain decimal        for 1e-6 <= |r| < 1e21     0.1   123.456   1500.0
   *   d.ddde+N / d.ddde-N  otherwise                  1e+21   1.5e-7
   * with two differences that keep the text a JSON real: an integral value
   * keeps a trailing `.0`, and negative zero prints as `-0.0`. NaN and the
   * infinities, which have no JSON form, print as `NaN`, `Infinity` and
   * `-Infinity`. When two shortest texts are equally near, the one ending in
   * an even digit is printed (2^-25 is 2.9802322387695312e-8). Only real arithmetic that is exact is used to take the
   * number apart (no Real.fmt, Real.toManExp or Real.toLargeInt), so both
   * compilers print the same text. *)
  local
    (* powers of two by doubling, not from decimal literals: Poly/ML 5.9.2
       misreads some decimal literals that are powers of two *)
    fun twoTo k = if k = 0 then 1.0 else 2.0 * twoTo (k - 1)
    val two26 = twoTo 26
    val two52 = twoTo 52
    val two53 = twoTo 53
    val minExp = ~1074
    val ten : IntInf.int = 10

    fun pow2 (k : int) : IntInf.int = IntInf.pow (2, k)
    fun pow10 (k : int) : IntInf.int = IntInf.pow (10, k)

    (* x > 0 finite. Returns (f, e) with x = f * 2^e exactly, and either
       2^52 <= f < 2^53, or e = minExp for a subnormal. Halving and doubling
       are exact here. *)
    fun decompose (x : real) : IntInf.int * int =
        let
          fun down (x, e) = if x >= two53 then down (x / 2.0, e + 1) else (x, e)
          fun up (x, e) =
              if x < two52 andalso e > minExp then up (x * 2.0, e - 1) else (x, e)
          val (m, e) = up (down (x, 0))
          val hi = Real.realFloor (m / two26)
          val lo = m - hi * two26
        in
          (IntInf.fromInt (Real.floor hi) * 67108864 + IntInf.fromInt (Real.floor lo), e)
        end

    (* Shortest digits d1 d2 ... dn and exponent k with
       x = 0.d1d2...dn * 10^k to within the rounding interval of x. *)
    fun shortest (f : IntInf.int, e : int) : int list * int =
        let
          val even = f mod 2 = 0
          val boundary = f = pow2 52 andalso e > minExp
          val (r, s, mp, mm) =
              if e >= 0 then
                let val be = pow2 e
                in if boundary then (f * be * 4, 4 : IntInf.int, be * 2, be)
                   else (f * be * 2, 2, be, be)
                end
              else if boundary then (f * 4, pow2 (~e) * 4, 2, 1)
              else (f * 2, pow2 (~e) * 2, 1, 1)
          (* a first guess at k, put right by `fixup` whichever way it is off *)
          val est = ((e + 52) * 30103) div 100000
          val (r, s, mp, mm) =
              if est >= 0 then (r, s * pow10 est, mp, mm)
              else let val p = pow10 (~est) in (r * p, s, mp * p, mm * p) end
          fun tooBig (r, s, mp) = if even then r + mp >= s else r + mp > s
          fun fixup (r, s, mp, mm, k) =
              if tooBig (r, s, mp) then fixup (r, s * ten, mp, mm, k + 1)
              else if not (tooBig (r * ten, s, mp * ten))
              then fixup (r * ten, s, mp * ten, mm * ten, k - 1)
              else (r, s, mp, mm, k)
          val (r, s, mp, mm, k) = fixup (r, s, mp, mm, est)
          fun gen (r, mp, mm, acc) =
              let
                val (d, r) = IntInf.quotRem (r * ten, s)
                val mp = mp * ten
                val mm = mm * ten
                val low = if even then r <= mm else r < mm
                val high = if even then r + mp >= s else r + mp > s
                val d = IntInf.toInt d
              in
                if not low andalso not high then gen (r, mp, mm, d :: acc)
                else
                  let
                    val last = if low andalso not high then d
                               else if high andalso not low then d + 1
                               (* both ends fit: the nearer, and on an exact tie the
                                  even digit, as ECMAScript and Python print *)
                               else if r * 2 < s orelse (r * 2 = s andalso d mod 2 = 0)
                               then d else d + 1
                  in
                    List.rev (last :: acc)
                  end
              end
        in
          (gen (r, mp, mm, []), k)
        end

    fun zeros k = CharVector.tabulate (k, fn _ => #"0")

    fun layout (ds : int list, k : int) : string =
        let
          val text = String.implode (List.map (fn d => Char.chr (48 + d)) ds)
          val nd = String.size text
        in
          if 0 < k andalso k <= 21 then
            if nd <= k then text ^ zeros (k - nd) ^ ".0"
            else String.substring (text, 0, k) ^ "." ^ String.extract (text, k, NONE)
          else if ~6 < k andalso k <= 0 then "0." ^ zeros (~k) ^ text
          else
            let
              val e = k - 1
              val mant = if nd = 1 then text
                         else String.substring (text, 0, 1) ^ "."
                              ^ String.extract (text, 1, NONE)
            in
              mant ^ (if e < 0 then "e-" else "e+") ^ Int.toString (Int.abs e)
            end
        end
  in
    fun realToString (r : real) : string =
        if Real.isNan r then "NaN"
        else if not (Real.isFinite r) then (if r > 0.0 then "Infinity" else "-Infinity")
        else if Real.== (r, 0.0) then (if Real.signBit r then "-0.0" else "0.0")
        else
          (if r < 0.0 then "-" else "") ^ layout (shortest (decompose (Real.abs r)))
  end

  (* ---- options ---- *)

  (* What to do with a NaN or infinite `JReal`, which JSON cannot express. *)
  datatype nonFinite = AsNull | Raise
  exception NonFinite

  (* indent       NONE prints compact (as `toString`), SOME n indented by n
                  spaces per level (as `toStringIndent n`).
     sortKeys     print each object's members sorted by key (bytes compared,
                  stable for repeated keys).
     asciiOnly    print every character above U+007F as `\uXXXX`, with a
                  surrogate pair above U+FFFF. A byte that is not part of
                  well-formed UTF-8 prints as `\ufffd`.
     escapeSlash  print `/` as `\/`.
     nonFinite    `AsNull` prints NaN and the infinities as `null`; `Raise`
                  raises `NonFinite`.
     shortReals   print reals with `realToString` instead of the fixed
                  17-digit form. *)
  type options = { indent : int option
                 , sortKeys : bool
                 , asciiOnly : bool
                 , escapeSlash : bool
                 , nonFinite : nonFinite
                 , shortReals : bool }

  (* `toStringWith defaultOptions` is `toString`. *)
  val defaultOptions : options =
      { indent = NONE, sortKeys = false, asciiOnly = false
      , escapeSlash = false, nonFinite = AsNull, shortReals = false }

  local
    fun u4 n =
        "\\u" ^ String.map Char.toLower
                  (StringCvt.padLeft #"0" 4 (Int.fmt StringCvt.HEX n))

    (* The code point of the well-formed UTF-8 sequence that starts with the
       byte >= 0x80 at `i`, and its length; NONE if there is none. *)
    fun decodeUtf8 (s, i) : (int * int) option =
        let
          val n = String.size s
          fun byte j = Char.ord (String.sub (s, j))
          fun cont (j, lo, hi) =
              if j < n andalso byte j >= lo andalso byte j <= hi
              then SOME (byte j - 0x80) else NONE
          val b0 = byte i
          fun two () =
              case cont (i + 1, 0x80, 0xBF) of
                  SOME c1 => SOME ((b0 - 0xC0) * 64 + c1, 2)
                | NONE => NONE
          fun three (lo, hi) =
              case (cont (i + 1, lo, hi), cont (i + 2, 0x80, 0xBF)) of
                  (SOME c1, SOME c2) => SOME (((b0 - 0xE0) * 64 + c1) * 64 + c2, 3)
                | _ => NONE
          fun four (lo, hi) =
              case (cont (i + 1, lo, hi), cont (i + 2, 0x80, 0xBF),
                    cont (i + 3, 0x80, 0xBF)) of
                  (SOME c1, SOME c2, SOME c3) =>
                    SOME ((((b0 - 0xF0) * 64 + c1) * 64 + c2) * 64 + c3, 4)
                | _ => NONE
        in
          if b0 >= 0xC2 andalso b0 <= 0xDF then two ()
          else if b0 = 0xE0 then three (0xA0, 0xBF)
          else if b0 = 0xED then three (0x80, 0x9F)
          else if b0 >= 0xE1 andalso b0 <= 0xEF then three (0x80, 0xBF)
          else if b0 = 0xF0 then four (0x90, 0xBF)
          else if b0 >= 0xF1 andalso b0 <= 0xF3 then four (0x80, 0xBF)
          else if b0 = 0xF4 then four (0x80, 0x8F)
          else NONE
        end

    fun escapeWith {asciiOnly, escapeSlash} s =
        let
          val n = String.size s
          fun special c =
              needsEscape c orelse (escapeSlash andalso c = #"/")
              orelse (asciiOnly andalso c >= #"\128")
          fun flush (start, i, acc) =
              if i = start then acc
              else String.substring (s, start, i - start) :: acc
          fun go (i, start, acc) =
              if i >= n then String.concat (List.rev (flush (start, i, acc)))
              else
                let
                  val c = String.sub (s, i)
                in
                  if not (special c) then go (i + 1, start, acc)
                  else
                    let
                      val acc = flush (start, i, acc)
                    in
                      if c = #"/" then go (i + 1, i + 1, "\\/" :: acc)
                      else if c < #"\128" then go (i + 1, i + 1, escapeChar c :: acc)
                      else
                        case decodeUtf8 (s, i) of
                            NONE => go (i + 1, i + 1, "\\ufffd" :: acc)
                          | SOME (cp, len) =>
                              if cp < 0x10000
                              then go (i + len, i + len, u4 cp :: acc)
                              else
                                let val v = cp - 0x10000
                                in go (i + len, i + len,
                                       u4 (0xDC00 + v mod 1024)
                                       :: u4 (0xD800 + v div 1024) :: acc)
                                end
                    end
                end
        in
          if CharVector.exists special s then go (0, 0, []) else s
        end

    (* The one emitter behind toString, toStringIndent and toStringWith.
       `acc` holds the output so far as fragments, last first. *)
    fun render (opts : options) (json : json) : string =
        let
          val {indent, sortKeys, asciiOnly, escapeSlash, nonFinite, shortReals} = opts
          val esc =
              if asciiOnly orelse escapeSlash
              then escapeWith {asciiOnly = asciiOnly, escapeSlash = escapeSlash}
              else escapeString
          fun real r =
              if Real.isFinite r
              then (if shortReals then realToString r else realStr r)
              else (case nonFinite of AsNull => "null" | Raise => raise NonFinite)
          fun members kvs = if sortKeys then Json.sortMembers kvs else kvs
          fun str (s, acc) = "\"" :: esc s :: "\"" :: acc

          fun compact (j, acc) =
              case j of
                  JNull => "null" :: acc
                | JBool b => (if b then "true" else "false") :: acc
                | JInt n => fixSign (IntInf.toString n) :: acc
                | JReal r => real r :: acc
                | JStr s => str (s, acc)
                | JArr [] => "[]" :: acc
                | JArr (x :: xs) =>
                    "]" :: List.foldl (fn (v, acc) => compact (v, "," :: acc))
                                      (compact (x, "[" :: acc)) xs
                | JObj [] => "{}" :: acc
                | JObj kvs =>
                    let
                      fun member ((k, v), acc) = compact (v, ":" :: str (k, acc))
                    in
                      case members kvs of
                          [] => "{}" :: acc
                        | kv :: rest =>
                            "}" :: List.foldl (fn (kv, acc) => member (kv, "," :: acc))
                                              (member (kv, "{" :: acc)) rest
                    end

          (* `ind` is the indentation of the line the value starts on *)
          fun pretty pad (j, ind, acc) =
              case j of
                  JArr (x :: xs) =>
                    let
                      val inner = ind ^ pad
                      val sep = ",\n" ^ inner
                    in
                      "]" :: ind :: "\n"
                      :: List.foldl (fn (v, acc) => pretty pad (v, inner, sep :: acc))
                                    (pretty pad (x, inner, inner :: "[\n" :: acc)) xs
                    end
                | JObj (kvs as _ :: _) =>
                    let
                      val inner = ind ^ pad
                      val sep = ",\n" ^ inner
                      fun member ((k, v), acc) =
                          pretty pad (v, inner, ": " :: str (k, acc))
                    in
                      case members kvs of
                          [] => "{}" :: acc
                        | kv :: rest =>
                            "}" :: ind :: "\n"
                            :: List.foldl (fn (kv, acc) => member (kv, sep :: acc))
                                          (member (kv, inner :: "{\n" :: acc)) rest
                    end
                | _ => compact (j, acc)
          val out =
              case indent of
                  NONE => compact (json, [])
                | SOME n =>
                    pretty (CharVector.tabulate (Int.max (0, n), fn _ => #" "))
                           (json, "", [])
        in
          String.concat (List.rev out)
        end
  in
    val toStringWith : options -> json -> string = render
  end

  (* ---- minified ---- *)
  fun toString json = toStringWith defaultOptions json

  (* ---- indented ----
   * Each nesting level adds `n` spaces. Empty arrays/objects stay on one line
   * (`[]` / `{}`); non-empty containers put each element on its own line. *)
  fun toStringIndent n json =
      toStringWith { indent = SOME n, sortKeys = false, asciiOnly = false
                   , escapeSlash = false, nonFinite = AsNull, shortReals = false }
                   json
end
