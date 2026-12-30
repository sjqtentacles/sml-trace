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
     * We assemble the matched text, then hand an SML-syntax string (minus as
     * `~`) to IntInf/Real.fromString. Correctness comes from the grammar above,
     * not from the lenient Basis readers. A '.', 'e' or 'E' => JReal, else JInt.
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

    (* Poly/ML 5.7.1 raises Overflow from Real.fromString when the exponent does
     * not fit an `int`. Leading zeros are dropped and longer exponents capped at
     * nine digits, which is already far outside the range of `real`, so the
     * result (zero, or infinity, rejected below) is unchanged. *)
    fun capExponent ds =
        let
          fun strip (#"0" :: (rest as _ :: _)) = strip rest
            | strip cs = cs
          val cs = strip ds
        in
          if List.length cs > 9 then "999999999" else implode cs
        end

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
                 else (case realFromString (sml ^ ip ^ fp ^ ep) of
                           SOME r =>
                             (* a literal beyond the range of `real` reads as
                              * infinity, which has no JSON form *)
                             if Real.isFinite r then return (JReal r)
                             else fail "number out of range"
                         | NONE => fail "invalid number literal")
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

    fun hexVal c =
        if c >= #"0" andalso c <= #"9" then ord c - ord #"0"
        else if c >= #"a" andalso c <= #"f" then ord c - ord #"a" + 10
        else (* A-F *) ord c - ord #"A" + 10

    val hex4 =
        count 4 hexDigit >>= (fn hs =>
          return (List.foldl (fn (c, acc) => acc * 16 + hexVal c) 0 hs))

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

  (* Narrow a `JInt` to a machine `int`; `NONE` if it is not an integer or is
     outside the portable signed 32-bit range. The bound is a fixed literal
     (not this compiler's `Int` range) so the result is identical on MLton
     (32-bit default `int`) and Poly/ML (63-bit): a value both can hold. *)
  fun asInt (JInt n) =
        if n >= ~2147483648 andalso n <= 2147483647
        then SOME (IntInf.toInt n) else NONE
    | asInt _ = NONE
end
