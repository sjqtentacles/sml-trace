(* src/json.sml -- JSON AST + parser. Built on the vendored sml-parsec. *)

structure Json :> JSON =
struct
  datatype json =
      JNull
    | JBool of bool
    | JInt  of IntInf.int  (* JSON number with no '.', 'e', or 'E' (any size) *)
    | JReal of real        (* JSON number with a fraction/exponent *)
    | JStr  of string
    | JArr  of json list
    | JObj  of (string * json) list

  (* Decimal text to `real`, exactly: the double nearest the number written,
     ties to even, worked out over IntInf. The platform's Real.fromString is
     not used, because it is not correctly rounded everywhere: MLton 20241230
     reads some decimals just below a power of two (3.839223843572815e-239)
     as that power of two, Poly/ML 5.9.2 reads some decimals that round to a
     power of two as half their value and is one unit in the last place off
     for about 4% of literals with 18 or more digits, and Poly/ML 5.7.1 raises
     Overflow on a long exponent. With this reader a document gives the same
     reals under every compiler, and `JsonPretty` output reads back bit for
     bit. Only real arithmetic that is exact is used to build the result. *)
  local
    fun twoTo k = if k = 0 then 1.0 else 2.0 * twoTo (k - 1)
    val two26 = twoTo 26
    val two60 = twoTo 60

    (* 10^0 .. 10^400, enough for every number in the range of `real` that
       is written without hundreds of surplus digits *)
    val tens : IntInf.int vector =
        let fun build (0, _, acc) = Vector.fromList (List.rev acc)
              | build (k, p : IntInf.int, acc) = build (k - 1, p * 10, p :: acc)
        in build (401, 1, []) end
    fun pow10 k = if k <= 400 then Vector.sub (tens, k) else IntInf.pow (10, k)
    fun shl (n : IntInf.int, k : int) = IntInf.<< (n, Word.fromInt k)

    (* x * 2^e. Every step is exact: the caller's result is representable,
       and so is each value on the way to it (or it overflows to infinity,
       as the result then does). *)
    fun scale (x : real, e : int) : real =
        if e >= 60 then (if Real.isFinite x then scale (x * two60, e - 60) else x)
        else if e > 0 then scale (x * 2.0, e - 1)
        else if e <= ~60 then scale (x / two60, e + 60)
        else if e < 0 then scale (x / 2.0, e + 1)
        else x

    fun small (q : IntInf.int) : real =            (* 0 <= q <= 2^53, exact *)
        let val (hi, lo) = IntInf.quotRem (q, 67108864)
        in Real.fromInt (IntInf.toInt hi) * two26 + Real.fromInt (IntInf.toInt lo)
        end

    (* The double nearest d * 10^e10 for d > 0; infinite if out of range. *)
    fun nearest (d : IntInf.int, e10 : int) : real =
        let
          val (n, m) = if e10 >= 0 then (d * pow10 e10, 1 : IntInf.int)
                       else (d, pow10 (~e10))
          (* b = floor (log2 (n / m)) *)
          val guess = IntInf.log2 n - IntInf.log2 m
          val b = if (if guess >= 0 then n >= shl (m, guess)
                      else shl (n, ~guess) >= m)
                  then guess else guess - 1
          (* q = floor (n / m * 2^s) has 53 bits, or fewer for a subnormal,
             whose exponent stops at -1074 *)
          val s = Int.min (52 - b, 1074)
          val (num, den) = if s >= 0 then (shl (n, s), m) else (n, shl (m, ~s))
          val (q, rest) = IntInf.quotRem (num, den)
          val twice = rest * 2
          val q = if twice > den orelse (twice = den andalso q mod 2 = 1)
                  then q + 1 else q
        in
          scale (small q, ~s)
        end
  in
    (* `digits` are the digits of the integer and fraction parts run
       together, and the number is digits * 10^exp10. NONE when it is beyond
       the range of `real`; a number too small for `real` reads as zero. *)
    fun decimalToReal (neg : bool, digits : string, exp10 : int) : real option =
        let
          fun lead i = if i < String.size digits andalso String.sub (digits, i) = #"0"
                       then lead (i + 1) else i
          val z = lead 0
          val nd = String.size digits - z
          fun signed r = SOME (if neg then ~r else r)
        in
          if nd = 0 then signed 0.0
          (* 10^(nd + exp10 - 1) <= value < 10^(nd + exp10) *)
          else if nd + exp10 > 310 then NONE
          else if nd + exp10 < ~330 then signed 0.0
          else
            case IntInf.fromString (String.extract (digits, z, NONE)) of
                NONE => NONE
              | SOME d =>
                  let val r = nearest (d, exp10)
                  in if Real.isFinite r then signed r else NONE end
        end

    (* The pieces a number is scanned into: integer digits, fraction digits,
       and the exponent as "", or "e" with an optional sign and at most nine
       digits (see capExponent). *)
    fun realOfParts (neg : bool, ip : string, frac : string, ep : string) : real option =
        let
          val e =
              if ep = "" then 0
              else
                let
                  val body = String.extract (ep, 1, NONE)
                  val (minus, ds) =
                      case String.sub (body, 0) of
                          #"-" => (true, String.extract (body, 1, NONE))
                        | #"+" => (false, String.extract (body, 1, NONE))
                        | _ => (false, body)
                  val v = CharVector.foldl (fn (c, a) => a * 10 + (Char.ord c - 48)) 0 ds
                in
                  if minus then ~v else v
                end
        in
          decimalToReal (neg, ip ^ frac, e - String.size frac)
        end
  end

  (* An exponent's digits as text that fits an `int`: leading zeros are
   * dropped and a longer exponent capped at nine digits, which is already
   * far outside the range of `real`, so the result (zero, or out of range)
   * is unchanged. *)
  fun capExponent ds =
      let
        fun strip (#"0" :: (rest as _ :: _)) = strip rest
          | strip cs = cs
        val cs = strip ds
      in
        if List.length cs > 9 then "999999999" else implode cs
      end

  fun hexVal c =
      if c >= #"0" andalso c <= #"9" then ord c - ord #"0"
      else if c >= #"a" andalso c <= #"f" then ord c - ord #"a" + 10
      else (* A-F *) ord c - ord #"A" + 10

  (* UTF-8 encoding of a code point in 0..0x10FFFF. *)
  fun utf8 cp =
      let
        fun cont n = chr (0x80 + n mod 64)
      in
        if cp < 0x80 then str (chr cp)
        else if cp < 0x800 then
          implode [chr (0xC0 + cp div 64), cont cp]
        else if cp < 0x10000 then
          implode [chr (0xE0 + cp div 4096), cont (cp div 64), cont cp]
        else
          implode [chr (0xF0 + cp div 262144), cont (cp div 4096),
                   cont (cp div 64), cont cp]
      end

  fun isHigh u = u >= 0xD800 andalso u <= 0xDBFF
  fun isLow u = u >= 0xDC00 andalso u <= 0xDFFF

  local
    open CharParsec
    infix 1 >>= >>
    infix 1 <*
    infix 4 <*> <$>
    infixr 1 <|>
    infix 0 <?>

    (* RFC 8259 section 2 allows only these four whitespace characters.
     * CharParsec.spaces (and its brackets/braces/commaSep/parse, which use it)
     * follow Char.isSpace and would also accept vertical tab and form feed, so
     * the lexeme helpers are defined here over `ws` instead. *)
    val ws = skipMany (oneOf " \t\n\r")

    (* Every JSON token parser is a lexeme: it consumes trailing whitespace so
     * parsers compose under choice/commaSep/brackets. The public `parse` driver
     * handles leading whitespace and end-of-input. *)
    fun lex p = p <* ws

    fun sym c = lex (char c)
    fun brackets p = between (sym #"[") (sym #"]") p
    fun braces p = between (sym #"{") (sym #"}") p
    fun commaSep p = sepBy p (sym #",")

    val jnull = lex (string "null") >> return JNull

    val jbool =
        (lex (string "true")  >> return (JBool true))
        <|> (lex (string "false") >> return (JBool false))

    (* JSON number grammar (RFC 8259): minus? int frac? exp?
     *   int  = "0" | [1-9] DIGIT*            (no leading zeros)
     *   frac = "." DIGIT+
     *   exp  = ("e"|"E") ("+"|"-")? DIGIT+
     * We assemble the matched text, then hand integers to IntInf.fromString
     * (SML syntax, minus as `~`) and reals to `realOfParts`. Correctness comes
     * from the grammar above, not from the lenient Basis readers. A '.', 'e' or 'E' => JReal, else JInt.
     * Integers use `IntInf.fromString` (arbitrary precision): it never overflows,
     * so a large literal parses losslessly and identically on MLton and Poly/ML
     * instead of raising `Overflow` under MLton's fixed-width `int`. The `NONE`
     * arms are unreachable given the grammar but are handled totally, so no
     * unchecked `valOf` sits on the parse path.
     *)
    val nzDigit = sat (fn c => c >= #"1" andalso c <= #"9")

    val intPart =
        (string "0")
        <|> (nzDigit >>= (fn d =>
              many digit >>= (fn ds =>
                return (implode (d :: ds)))))

    val fracPart =
        (char #"." >> many1 digit >>= (fn ds => return ("." ^ implode ds)))
        <|> return ""

    val expPart =
        ((oneOf "eE" >>
          option "" ((oneOf "+-") >>= (fn c => return (str c))) >>= (fn sgn =>
          many1 digit >>= (fn ds =>
            return ("e" ^ sgn ^ capExponent ds)))))
        <|> return ""

    (* Translate a JSON sign string ("" or "-") to SML syntax ("" or "~"). *)
    fun smlSign s = if s = "-" then "~" else ""

    val jnumber =
        lex (option "" (char #"-" >> return "-") >>= (fn sgn =>
             intPart >>= (fn ip =>
             fracPart >>= (fn fp =>
             expPart  >>= (fn ep =>
               let
                 val sml = smlSign sgn
               in
                 if fp = "" andalso ep = ""
                 then (case IntInf.fromString (sml ^ ip) of
                           SOME n => return (JInt n)
                         | NONE => fail "invalid integer literal")
                 else (case realOfParts (sgn = "-", ip,
                                         if fp = "" then ""
                                         else String.extract (fp, 1, NONE), ep) of
                           SOME r => return (JReal r)
                           (* a literal beyond the range of `real` has no
                            * JSON form as a real *)
                         | NONE => fail "number out of range")
               end)))))

    (* JSON strings. We open the quote, read `many (escaped <|> normal)`, then an
     * explicit closing quote. Using an explicit close (not manyTill) avoids the
     * terminator-vs-content ambiguity, because `normal` already excludes the
     * quote. `normal` also excludes the backslash and U+0000..U+001F, the only
     * characters RFC 8259 section 7 requires to be escaped (DEL is allowed);
     * when `many` hits one it stops, and the close-quote parser then fails with
     * a clear error. Bytes 0x80..0xFF pass through unchanged, so UTF-8 input
     * stays UTF-8. Each piece is a string because one escape can yield up to
     * four bytes. *)
    val hexDigit = sat Char.isHexDigit

    val hex4 =
        count 4 hexDigit >>= (fn hs =>
          return (List.foldl (fn (c, acc) => acc * 16 + hexVal c) 0 hs))

    (* The part of \uXXXX after the `u`. A high surrogate must be followed by an
     * escaped low surrogate; the two combine into one code point. A surrogate
     * on its own is not a character and has no UTF-8 form, so it is an error. *)
    val unicodeEscape =
        hex4 >>= (fn u =>
          if isHigh u then
            option NONE (try (char #"\\" >> char #"u" >> hex4 >>= (fn v =>
                                return (SOME v)))) >>= (fn next =>
              case next of
                  SOME v =>
                    if isLow v
                    then return (utf8 (0x10000 + (u - 0xD800) * 1024
                                       + (v - 0xDC00)))
                    else fail "lone surrogate in \\u escape"
                | NONE => fail "lone surrogate in \\u escape")
          else if isLow u then fail "lone surrogate in \\u escape"
          else return (utf8 u))

    val normal =
        str <$> sat (fn c => c >= #" " andalso c <> #"\"" andalso c <> #"\\")

    val escaped =
        char #"\\" >>
        ((char #"\"" >> return "\"")
         <|> (char #"\\" >> return "\\")
         <|> (char #"/"  >> return "/")
         <|> (char #"b"  >> return "\b")
         <|> (char #"f"  >> return "\f")
         <|> (char #"n"  >> return "\n")
         <|> (char #"r"  >> return "\r")
         <|> (char #"t"  >> return "\t")
         <|> (char #"u"  >> unicodeEscape))

    (* Raw string parser (no JStr wrapper): used for both string values and
     * object keys. Eats trailing whitespace so it composes as a lexeme. *)
    val jstr =
        lex (char #"\"" >> many (escaped <|> normal) >>= (fn ss =>
             char #"\"" >> return (String.concat ss)))

    val jstring = JStr <$> jstr

    (* `value` and `member` are mutually recursive through arrays/objects, so we
     * tie the knot with `delay`. brackets/braces/commaSep are lexeme-aware
     * (each eats trailing whitespace), and all leaves are lexemes, so the whole
     * grammar composes cleanly. *)
    fun value () =
        choice [ jnull, jbool, jnumber, jstring,
                 JArr <$> brackets (commaSep (delay value)),
                 JObj <$> braces (commaSep (delay member)) ]

    and member () =
        jstr >>= (fn k =>
        lex (char #":") >>
        delay value >>= (fn v =>
          return (k, v)))
  in
    val parseJson : string -> json result =
        runParser (ws >> (delay value <* eof))
  end


  (* ---- member lists ---- *)

  exception DuplicateKey of string

  datatype dupPolicy = KeepAll | KeepFirst | KeepLast | RejectDup

  (* Stable merge sort. The run-splitting is by length, so equal elements
     keep their order. *)
  fun sortBy (cmp : 'a * 'a -> order) (xs : 'a list) : 'a list =
      let
        fun merge ([], ys, acc) = List.revAppend (acc, ys)
          | merge (xs, [], acc) = List.revAppend (acc, xs)
          | merge (xs as x :: xt, ys as y :: yt, acc) =
              if cmp (x, y) = GREATER then merge (xs, yt, y :: acc)
              else merge (xt, ys, x :: acc)
        fun sort (xs, n) =
            if n <= 1 then xs
            else
              let
                val h = n div 2
              in
                merge (sort (List.take (xs, h), h),
                       sort (List.drop (xs, h), n - h), [])
              end
      in
        sort (xs, List.length xs)
      end

  fun sortMembers (kvs : (string * 'a) list) : (string * 'a) list =
      sortBy (fn ((a, _), (b, _)) => String.compare (a, b)) kvs

  (* Index (from 0) of the first member whose key already occurred, with the
     marks saying which members are the first and the last of their key. *)
  fun dupScan (keys : string list)
      : {firstDup : int option, isFirst : bool vector, isLast : bool vector} =
      let
        val n = List.length keys
        val indexed = ListPair.zip (keys, List.tabulate (n, fn i => i))
        val sorted = sortBy (fn ((a, _), (b, _)) => String.compare (a, b)) indexed
        val first = Array.array (n, true)
        val last = Array.array (n, true)
        fun walk ((k1, i1) :: (rest as (k2, i2) :: _), dup) =
              if k1 = k2
              then (Array.update (last, i1, false);
                    Array.update (first, i2, false);
                    walk (rest, case dup of
                                    NONE => SOME i2
                                  | SOME d => SOME (Int.min (d, i2))))
              else walk (rest, dup)
          | walk (_, dup) = dup
        val dup = walk (sorted, NONE)
      in
        {firstDup = dup, isFirst = Array.vector first, isLast = Array.vector last}
      end

  (* Raised with the index of the offending member. *)
  exception DupAt of int

  fun dedupCore (policy : dupPolicy) (kvs : (string * 'a) list) : (string * 'a) list =
      case (policy, kvs) of
          (KeepAll, _) => kvs
        | (_, []) => kvs
        | (_, [_]) => kvs
        | _ =>
            let
              val {firstDup, isFirst, isLast} = dupScan (List.map #1 kvs)
              fun pick marks =
                  let
                    fun go (_, [], acc) = List.rev acc
                      | go (i, kv :: rest, acc) =
                          go (i + 1, rest,
                              if Vector.sub (marks, i) then kv :: acc else acc)
                  in
                    go (0, kvs, [])
                  end
            in
              case (firstDup, policy) of
                  (NONE, _) => kvs
                | (SOME i, RejectDup) => raise DupAt i
                | (SOME _, KeepFirst) => pick isFirst
                | (SOME _, _) => pick isLast
            end

  fun dedupMembers policy kvs =
      dedupCore policy kvs
      handle DupAt i => raise DuplicateKey (#1 (List.nth (kvs, i)))

  (* ---- parsing without sml-parsec types ----
   * A hand-written scanner over the source string for the same grammar as
   * the combinator parser above. Numbers go through the same text-to-number
   * steps (`capExponent`, `realOfParts`), so both parsers return the same
   * value for the same document. *)

  type parseError = {line : int, col : int, offset : int, msg : string}

  datatype 'a parseResult = Parsed of 'a | ParseFailed of parseError

  fun parseErrorToString ({line, col, msg, ...} : parseError) =
      "parse error at line " ^ Int.toString line ^ ", column "
      ^ Int.toString col ^ ": " ^ msg

  type parseOptions = { maxDepth : int option
                      , duplicateKeys : dupPolicy
                      , allowBom : bool
                      , validateUtf8 : bool }

  val defaultParseOptions : parseOptions =
      { maxDepth = SOME 512, duplicateKeys = KeepAll
      , allowBom = false, validateUtf8 = false }

  (* offset of the failure, message *)
  exception Stop of int * string

  fun parseTextWith (opts : parseOptions) (s : string) : json parseResult =
      let
        val n = String.size s
        val {maxDepth, duplicateKeys, allowBom, validateUtf8} = opts
        val limit = case maxDepth of NONE => NONE | SOME d => SOME (Int.max (0, d))

        fun stop (i, msg) = raise Stop (i, msg)
        fun at i = String.sub (s, i)
        fun isWs c = c = #" " orelse c = #"\t" orelse c = #"\n" orelse c = #"\r"
        fun ws i = if i < n andalso isWs (at i) then ws (i + 1) else i
        fun isDigit c = c >= #"0" andalso c <= #"9"
        fun digits i = if i < n andalso isDigit (at i) then digits (i + 1) else i

        fun literal (i, word, v) =
            let
              val len = String.size word
            in
              if i + len <= n andalso String.substring (s, i, len) = word
              then (v, i + len)
              else stop (i, "invalid literal (expected " ^ word ^ ")")
            end

        (* minus? int frac? exp?, as in the grammar comment above *)
        fun number i0 =
            let
              val neg = at i0 = #"-"
              val i1 = if neg then i0 + 1 else i0
              val i2 =
                  if i1 >= n orelse not (isDigit (at i1))
                  then stop (i1, "expected a digit")
                  else if at i1 = #"0" then
                    (if i1 + 1 < n andalso isDigit (at (i1 + 1))
                     then stop (i1, "leading zero in number")
                     else i1 + 1)
                  else digits (i1 + 1)
              val i3 =
                  if i2 < n andalso at i2 = #"." then
                    let val j = digits (i2 + 1)
                    in if j = i2 + 1 then stop (j, "expected a digit after '.'")
                       else j
                    end
                  else i2
              val (i4, ep) =
                  if i3 < n andalso (at i3 = #"e" orelse at i3 = #"E") then
                    let
                      val j = i3 + 1
                      val (sgn, j1) =
                          if j < n andalso (at j = #"+" orelse at j = #"-")
                          then (String.str (at j), j + 1) else ("", j)
                      val j2 = digits j1
                    in
                      if j2 = j1 then stop (j1, "expected a digit in exponent")
                      else (j2, "e" ^ sgn
                                ^ capExponent (String.explode
                                                 (String.substring (s, j1, j2 - j1))))
                    end
                  else (i3, "")
              val sml = if neg then "~" else ""
            in
              if i3 = i2 andalso i4 = i3
              then (case IntInf.fromString (sml ^ String.substring (s, i1, i2 - i1)) of
                        SOME k => (JInt k, i4)
                      | NONE => stop (i0, "invalid integer literal"))
              else (case realOfParts (neg, String.substring (s, i1, i2 - i1),
                                      if i3 = i2 then ""
                                      else String.substring (s, i2 + 1, i3 - i2 - 1),
                                      ep) of
                        SOME r => (JReal r, i4)
                      | NONE => stop (i0, "number out of range"))
            end

        (* One well-formed UTF-8 sequence starting at the byte >= 0x80 at `i`;
           returns the index after it. *)
        fun utf8Seq i =
            let
              val b0 = Char.ord (at i)
              fun bad () = stop (i, "invalid UTF-8 in string")
              fun inRange (j, lo, hi) =
                  j < n andalso
                  let val b = Char.ord (at j) in b >= lo andalso b <= hi end
              fun tail (j, 0) = j
                | tail (j, k) = if inRange (j, 0x80, 0xBF) then tail (j + 1, k - 1)
                                else bad ()
              fun lead (lo, hi, more) =
                  if inRange (i + 1, lo, hi) then tail (i + 2, more) else bad ()
            in
              if b0 >= 0xC2 andalso b0 <= 0xDF then lead (0x80, 0xBF, 0)
              else if b0 = 0xE0 then lead (0xA0, 0xBF, 1)
              else if b0 = 0xED then lead (0x80, 0x9F, 1)
              else if b0 >= 0xE1 andalso b0 <= 0xEF then lead (0x80, 0xBF, 1)
              else if b0 = 0xF0 then lead (0x90, 0xBF, 2)
              else if b0 >= 0xF1 andalso b0 <= 0xF3 then lead (0x80, 0xBF, 2)
              else if b0 = 0xF4 then lead (0x80, 0x8F, 2)
              else bad ()
            end

        fun hex4 i =
            if i + 4 <= n andalso Char.isHexDigit (at i)
               andalso Char.isHexDigit (at (i + 1))
               andalso Char.isHexDigit (at (i + 2))
               andalso Char.isHexDigit (at (i + 3))
            then ((hexVal (at i) * 16 + hexVal (at (i + 1))) * 16
                  + hexVal (at (i + 2))) * 16 + hexVal (at (i + 3))
            else stop (i, "expected four hex digits after \\u")

        val lone = "lone surrogate in \\u escape"

        (* The string whose opening quote is at `open_ - 1`. `start` is where
           the current run of unescaped bytes began; runs are copied whole. *)
        fun string open_ =
            let
              fun flush (start, i, acc) =
                  if i = start then acc
                  else String.substring (s, start, i - start) :: acc
              fun run (i, start, acc) =
                  if i >= n then stop (i, "unterminated string")
                  else
                    let
                      val c = at i
                    in
                      if c = #"\"" then
                        (case flush (start, i, acc) of
                             [] => ("", i + 1)
                           | [piece] => (piece, i + 1)
                           | pieces => (String.concat (List.rev pieces), i + 1))
                      else if c = #"\\" then escape (i + 1, flush (start, i, acc))
                      else if c < #" " then
                        stop (i, "unescaped control character in string")
                      else if validateUtf8 andalso c >= #"\128" then
                        run (utf8Seq i, start, acc)
                      else run (i + 1, start, acc)
                    end
              and escape (i, acc) =
                  if i >= n then stop (i, "unterminated string")
                  else
                    let
                      fun one piece = run (i + 1, i + 1, piece :: acc)
                    in
                      case at i of
                          #"\"" => one "\""
                        | #"\\" => one "\\"
                        | #"/" => one "/"
                        | #"b" => one "\b"
                        | #"f" => one "\f"
                        | #"n" => one "\n"
                        | #"r" => one "\r"
                        | #"t" => one "\t"
                        | #"u" =>
                            let
                              val u = hex4 (i + 1)
                              val j = i + 5
                            in
                              if isHigh u then
                                if j + 1 < n andalso at j = #"\\"
                                   andalso at (j + 1) = #"u"
                                then
                                  let val v = hex4 (j + 2)
                                  in
                                    if isLow v
                                    then run (j + 6, j + 6,
                                              utf8 (0x10000 + (u - 0xD800) * 1024
                                                    + (v - 0xDC00)) :: acc)
                                    else stop (i - 1, lone)
                                  end
                                else stop (i - 1, lone)
                              else if isLow u then stop (i - 1, lone)
                              else run (j, j, utf8 u :: acc)
                            end
                        | _ => stop (i - 1, "invalid escape in string")
                    end
            in
              run (open_, open_, [])
            end

        fun enter (i, depth) =
            case limit of
                SOME d =>
                  if depth >= d
                  then stop (i, "nesting deeper than " ^ Int.toString d)
                  else ()
              | NONE => ()

        (* `i` is at the first byte of a value (whitespace already skipped);
           `depth` counts the containers around it. Returns the value and the
           index after it. Elements are read in a loop, so only nesting
           recurses. *)
        fun value (i, depth) =
            if i >= n then stop (i, "expected JSON value")
            else
              case at i of
                  #"n" => literal (i, "null", JNull)
                | #"t" => literal (i, "true", JBool true)
                | #"f" => literal (i, "false", JBool false)
                | #"\"" => let val (x, j) = string (i + 1) in (JStr x, j) end
                | #"[" => (enter (i, depth); array (ws (i + 1), depth + 1))
                | #"{" => (enter (i, depth); object (ws (i + 1), depth + 1))
                | c => if c = #"-" orelse isDigit c then number i
                       else stop (i, "expected JSON value")

        and array (i, depth) =
            if i < n andalso at i = #"]" then (JArr [], i + 1)
            else
              let
                fun elements (i, acc) =
                    let
                      val (v, j) = value (i, depth)
                      val k = ws j
                    in
                      if k >= n then stop (k, "expected ',' or ']'")
                      else if at k = #"," then elements (ws (k + 1), v :: acc)
                      else if at k = #"]" then (JArr (List.rev (v :: acc)), k + 1)
                      else stop (k, "expected ',' or ']'")
                    end
              in
                elements (i, [])
              end

        and object (i, depth) =
            if i < n andalso at i = #"}" then (JObj [], i + 1)
            else
              let
                (* members carry the offset of their key for RejectDup *)
                fun finish (acc, next) =
                    let
                      val members = List.rev acc
                    in
                      case duplicateKeys of
                          KeepAll =>
                            (JObj (List.map (fn (k, (v, _)) => (k, v)) members), next)
                        | policy =>
                            (JObj (List.map (fn (k, (v, _)) => (k, v))
                                            (dedupCore policy members)), next)
                            handle DupAt ix =>
                              let val (k, (_, off)) = List.nth (members, ix)
                              in stop (off, "duplicate key \"" ^ String.toString k ^ "\"")
                              end
                    end
                fun members (i, acc) =
                    if i >= n orelse at i <> #"\""
                    then stop (i, "expected a string key")
                    else
                      let
                        val (key, j) = string (i + 1)
                        val k = ws j
                        val () = if k < n andalso at k = #":" then ()
                                 else stop (k, "expected ':'")
                        val (v, m) = value (ws (k + 1), depth)
                        val e = ws m
                        val acc = (key, (v, i)) :: acc
                      in
                        if e >= n then stop (e, "expected ',' or '}'")
                        else if at e = #"," then members (ws (e + 1), acc)
                        else if at e = #"}" then finish (acc, e + 1)
                        else stop (e, "expected ',' or '}'")
                      end
              in
                members (i, [])
              end

        val start =
            if allowBom andalso n >= 3 andalso String.substring (s, 0, 3) = "\239\187\191"
            then 3 else 0

        (* line and column of an offset, counted the way sml-parsec counts *)
        fun locate off =
            let
              fun go (i, line, col) =
                  if i >= off then (line, col)
                  else if at i = #"\n" then go (i + 1, line + 1, 1)
                  else go (i + 1, line, col + 1)
            in
              go (0, 1, 1)
            end
      in
        (let
           val (v, i) = value (ws start, 0)
           val j = ws i
         in
           if j < n then stop (j, "unexpected text after the JSON value")
           else Parsed v
         end)
        handle Stop (off, msg) =>
          let val (line, col) = locate off
          in ParseFailed {line = line, col = col, offset = off, msg = msg} end
      end

  val parseText = parseTextWith defaultParseOptions

  (* Narrow a `JInt` to a machine `int`; `NONE` if it is not an integer or is
     outside the portable signed 32-bit range. The bound is a fixed literal
     (not this compiler's `Int` range) so the result is identical on MLton
     (32-bit default `int`) and Poly/ML (63-bit): a value both can hold. *)
  fun asInt (JInt n) =
        if n >= ~2147483648 andalso n <= 2147483647
        then SOME (IntInf.toInt n) else NONE
    | asInt _ = NONE
end
