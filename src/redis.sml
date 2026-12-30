(* redis.sml

   Implementation of REDIS: a pure RESP (REdis Serialization Protocol) codec
   and command builders. No sockets and no I/O -- `encode`/`decode` move bytes
   between `string` and the `resp` datatype, so the whole thing is
   deterministic and identical under MLton and Poly/ML.

   Encoding assembles bytes through the vendored sml-buffer (`Buffer.build`),
   which avoids the O(n^2) cost of repeated `^` when serializing deep arrays.

   Decoding is a recursive-descent parser over the input string indexed by an
   absolute cursor. Each helper returns `(value, nextIndex) option`, where NONE
   uniformly signals "truncated or malformed". The public `decode` parses one
   value from the front and reports the number of bytes it consumed. *)

structure Redis :> REDIS =
struct
  datatype resp =
      Simple of string
    | Error  of string
    | Int    of IntInf.int
    | Bulk   of string option
    | Array  of resp list option

  exception Encode of string

  (* ---- encoding ---- *)

  (* A line payload ends at the first CRLF, so CR and LF inside it would split
     the frame (and let a payload smuggle in extra ones). *)
  fun lineText s =
    if CharVector.exists (fn c => c = #"\r" orelse c = #"\n") s
    then raise Encode "CR or LF in a line payload"
    else s

  (* RESP integers use a leading '-' for negatives, unlike SML's Int.toString
     which prints '~'. Reformat by hand.

     `intStr` is for machine-int length/count fields (bounded by the input
     size, so it never overflows). `intStrInf` renders an arbitrary-precision
     integer reply value, which can legitimately exceed 2^31 on the wire. *)
  fun intStr i =
    if i < 0 then "-" ^ Int.toString (~i) else Int.toString i
  fun intStrInf (i : IntInf.int) =
    if i < 0 then "-" ^ IntInf.toString (~i) else IntInf.toString i

  fun crlf b = Buffer.addString b "\r\n"

  fun encodeInto b r =
    case r of
        Simple s => (Buffer.addChar b #"+"; Buffer.addString b (lineText s); crlf b)
      | Error s  => (Buffer.addChar b #"-"; Buffer.addString b (lineText s); crlf b)
      | Int i    => (Buffer.addChar b #":"; Buffer.addString b (intStrInf i); crlf b)
      | Bulk NONE => Buffer.addString b "$-1\r\n"
      | Bulk (SOME s) =>
          (Buffer.addChar b #"$"; Buffer.addString b (intStr (size s)); crlf b;
           Buffer.addString b s; crlf b)
      | Array NONE => Buffer.addString b "*-1\r\n"
      | Array (SOME xs) =>
          (Buffer.addChar b #"*"; Buffer.addString b (intStr (length xs)); crlf b;
           List.app (encodeInto b) xs)

  fun encode r = Buffer.build (fn b => encodeInto b r)

  fun cmd args =
    encode (Array (SOME (List.map (fn s => Bulk (SOME s)) args)))

  (* ---- decoding ---- *)

  (* Locate the CRLF at or after index `i`; returns the index of the '\r'.
     NONE means no complete line terminator is present yet (truncated). *)
  fun findCrlf (s, i) =
    let
      val n = size s
      fun loop k =
        if k + 1 >= n then NONE
        else if String.sub (s, k) = #"\r" andalso String.sub (s, k + 1) = #"\n"
        then SOME k
        else loop (k + 1)
    in
      loop i
    end

  (* Read the line starting at `i` (up to the next CRLF). Returns the line
     contents and the index just past the CRLF. *)
  fun readLine (s, i) =
    case findCrlf (s, i) of
        NONE => NONE
      | SOME j => SOME (String.substring (s, i, j - i), j + 2)

  (* Is `line` a strict signed decimal numeral? (Int.scan would otherwise
     accept a numeric prefix such as "12x".) RESP writes the sign as '-';
     IntInf.fromString / Int.fromString want SML's '~', so we translate. *)
  fun numeralOk line =
    let
      val n = size line
      fun digits k = k >= n orelse (Char.isDigit (String.sub (line, k)) andalso digits (k + 1))
    in
      n > 0 andalso
      (case String.sub (line, 0) of
           #"-" => n >= 2 andalso digits 1
         | #"+" => n >= 2 andalso digits 1
         | _    => digits 0)
    end

  (* Rewrite a RESP-signed numeral into SML syntax ('-' -> '~', drop '+'). *)
  fun toSmlNumeral line =
    if String.isPrefix "-" line then "~" ^ String.extract (line, 1, NONE)
    else if String.isPrefix "+" line then String.extract (line, 1, NONE)
    else line

  (* Parse a RESP integer reply value. These are 64-bit (and occasionally
     larger) on the wire, so the result is an arbitrary-precision `IntInf.int`:
     `IntInf.fromString` never overflows, so decoding is lossless and identical
     under MLton (32-bit `int`) and Poly/ML (63-bit `int`). *)
  fun parseIntLineInf line =
    if numeralOk line then IntInf.fromString (toSmlNumeral line) else NONE

  (* Parse a RESP length / element-count field. Unlike a reply value this must
     be a machine `int` (it indexes into the byte string), but it is bounded by
     the buffer size in practice. We still parse through `IntInf` and range-check
     against the FIXED 32-bit signed range -- the width that MLton's default
     `int` is guaranteed to hold -- so an absurd length fails gracefully as
     "malformed" (NONE) on every compiler rather than raising Overflow on
     MLton. (We use the fixed literal, not `Int.maxInt`, so the bound is the
     same regardless of the host compiler's actual `int` width.) A length is
     unsigned; the one exception is the exact text "-1", which marks a null. *)
  val lenMax : IntInf.int = 2147483647
  fun parseIntLine line =
    if line = "-1" then SOME ~1
    else if not (CharVector.all Char.isDigit line) then NONE
    else
      case parseIntLineInf line of
          NONE => NONE
        | SOME n => if n <= lenMax then SOME (IntInf.toInt n) else NONE

  (* Parse one value starting at absolute index `i`; returns (value, next). *)
  fun parseAt s i =
    if i >= size s then NONE
    else
      (case String.sub (s, i) of
           #"+" =>
             (case readLine (s, i + 1) of
                  SOME (line, j) => SOME (Simple line, j)
                | NONE => NONE)
         | #"-" =>
             (case readLine (s, i + 1) of
                  SOME (line, j) => SOME (Error line, j)
                | NONE => NONE)
         | #":" =>
             (case readLine (s, i + 1) of
                  SOME (line, j) =>
                    (case parseIntLineInf line of
                         SOME v => SOME (Int v, j)
                       | NONE => NONE)
                | NONE => NONE)
         | #"$" => parseBulk s (i + 1)
         | #"*" => parseArray s (i + 1)
         | _ => NONE)

  and parseBulk s i =
    (case readLine (s, i) of
         NONE => NONE
       | SOME (line, j) =>
           (case parseIntLine line of
                NONE => NONE
              | SOME len =>
                  if len < 0 then SOME (Bulk NONE, j)
                  else
                    (* need `len` payload bytes then a trailing CRLF *)
                    if len > size s - j - 2 then NONE
                    else if String.sub (s, j + len) = #"\r"
                         andalso String.sub (s, j + len + 1) = #"\n"
                    then SOME (Bulk (SOME (String.substring (s, j, len))), j + len + 2)
                    else NONE))

  and parseArray s i =
    (case readLine (s, i) of
         NONE => NONE
       | SOME (line, j) =>
           (case parseIntLine line of
                NONE => NONE
              | SOME count =>
                  if count < 0 then SOME (Array NONE, j)
                  else
                    let
                      fun loop (k, 0, acc) = SOME (Array (SOME (rev acc)), k)
                        | loop (k, m, acc) =
                            (case parseAt s k of
                                 NONE => NONE
                               | SOME (v, k') => loop (k', m - 1, v :: acc))
                    in
                      loop (j, count, [])
                    end))

  fun decode s =
    case parseAt s 0 of
        NONE => NONE
      | SOME (v, n) => SOME (v, n)

  (* ==================================================================
     RESP3 (additive): a separate datatype plus encode3/decode3, sharing
     the line helpers above. The original `resp` codec is untouched.
     ================================================================== *)

  datatype value3 =
      Null
    | Boolean of bool
    | Double of real
    | BigNumber of string
    | Verbatim of string * string
    | Map of (value3 * value3) list
    | Set of value3 list
    | Push of value3 list
    | SimpleString of string
    | SimpleError of string
    | Integer of IntInf.int
    | BlobString of string option
    | Array3 of value3 list option

  (* ---- decimal text -> real ----

     Done on integers rather than with `Real.fromString`, which is not reliable
     across compiler versions: some raise Overflow on a huge exponent, and some
     builds of Poly/ML return half the value for text just below a power of two
     (2.220446049250313e-16). *)

  (* r * 2^e by exact power-of-two steps. *)
  fun scale2 (r : real, e) =
    if e >= 32 then scale2 (r * 4294967296.0, e - 32)
    else if e >= 1 then scale2 (r * 2.0, e - 1)
    else if e <= ~32 then scale2 (r / 4294967296.0, e + 32)
    else if e <= ~1 then scale2 (r / 2.0, e + 1)
    else r

  (* The real nearest to n/d for n, d > 0, ties to even: take a quotient of at
     least 55 bits, fold a nonzero remainder into its lowest bit, and round once
     at the last bit a double can hold (2^-1074 or higher). *)
  fun ratioToReal (n : IntInf.int, d : IntInf.int) : real =
    let
      val k = 55 - (IntInf.log2 n - IntInf.log2 d)
      val (n, d) = if k >= 0 then (IntInf.<< (n, Word.fromInt k), d)
                   else (n, IntInf.<< (d, Word.fromInt (~k)))
      val (q, r) = IntInf.quotRem (n, d)
      val q = if r = 0 then q else IntInf.orb (q, 1)
      val last = Int.max (IntInf.log2 q - 52 - k, ~1074)
      val drop = last + k
    in
      if last > 971 then Real.posInf
      else if drop > 64 then 0.0
      else
        let
          val unit = IntInf.<< (1, Word.fromInt drop)
          val (m, low) = IntInf.quotRem (q, unit)
          val m = case IntInf.compare (2 * low, unit) of
                      LESS    => m
                    | GREATER => m + 1
                    | EQUAL   => m + IntInf.andb (m, 1)
        in
          scale2 (Real.fromLargeInt m, last)
        end
    end

  (* `mant` is digits[.[digits]]; `exp` is SML integer text, or "" for none. *)
  fun decimalToReal (mant, exp) =
    let
      val (whole, frac) =
        case String.fields (fn c => c = #".") mant of
            [w, f] => (w, f)
          | _ => (mant, "")
      val digits =
        Substring.string (Substring.dropl (fn c => c = #"0")
                            (Substring.full (whole ^ frac)))
      val e = (if exp = "" then 0 else valOf (IntInf.fromString exp))
              - IntInf.fromInt (size frac)
      (* the value lies in [10^(top-1), 10^top) *)
      val top = e + IntInf.fromInt (size digits)
    in
      if digits = "" orelse top < ~330 then 0.0
      else if top > 310 then Real.posInf
      else
        let
          val m = valOf (IntInf.fromString digits)
          val e = IntInf.toInt e
        in
          if e >= 0 then ratioToReal (m * IntInf.pow (10, e), 1)
          else ratioToReal (m, IntInf.pow (10, ~e))
        end
    end

  (* ---- RESP3 Double formatting (deterministic across compilers) ----

     `Real.fmt (StringCvt.SCI n)` is byte-identical under MLton and Poly/ML,
     so it is the basis for a fixed format. RESP3 emits integral doubles with no
     decimal point and uses 'inf'/'-inf'/'nan' for non-finite values. *)

  fun dashSign s =
    if String.isPrefix "~" s then "-" ^ String.extract (s, 1, NONE) else s

  (* Drop trailing '0' digits, then a now-dangling '.', from a decimal text. *)
  fun stripTrailingZeros s =
    let
      val n = size s
      fun lastNonZero k =
        if k >= 0 andalso String.sub (s, k) = #"0" then lastNonZero (k - 1) else k
      val k = lastNonZero (n - 1)
      val k = if k >= 0 andalso String.sub (s, k) = #"." then k - 1 else k
    in
      String.substring (s, 0, k + 1)
    end

  (* A positive non-integral value, with the fewest of 15, 16 or 17 significant
     digits that read back as exactly `r` (17 always do), less trailing zeros. *)
  fun fractionToString r =
    let
      fun sci n =
        let
          (* "d.dddE~x" -> "d.ddd" and "~x" *)
          val (mant, exp) =
            case String.fields (fn c => c = #"E")
                   (Real.fmt (StringCvt.SCI (SOME (n - 1))) r) of
                [m, e] => (m, e)
              | _ => raise Fail "Redis.doubleToString"
        in
          if n >= 17 orelse Real.== (decimalToReal (mant, exp), r)
          then (stripTrailingZeros mant, exp)
          else sci (n + 1)
        end
      val (mant, exp) = sci 15
      val digits = String.translate (fn #"." => "" | c => String.str c) mant
      val e = valOf (Int.fromString exp)
      fun zeros n = CharVector.tabulate (n, fn _ => #"0")
    in
      if e < ~4 then mant ^ "e" ^ dashSign exp
      else if e < 0 then "0." ^ zeros (~e - 1) ^ digits
      else
        (* not integral, so there are digits after the point *)
        String.substring (digits, 0, e + 1) ^ "." ^ String.extract (digits, e + 1, NONE)
    end

  fun doubleToString r =
    if Real.isNan r then "nan"
    else if Real.== (r, Real.posInf) then "inf"
    else if Real.== (r, Real.negInf) then "-inf"
    else if Real.== (r, 0.0) then (if Real.signBit r then "-0" else "0")
    else if Real.== (r, Real.realFloor r) then
      (* integral value -> no decimal point; through IntInf because Poly/ML's
         `StringCvt.FIX` can drop a final digit of a large value. `r` is already
         an integer, so truncation is exact; TO_NEAREST is not on Poly/ML, which
         adds 0.5 first and so changes odd values above 2^52. *)
      intStrInf (Real.toLargeInt IEEEReal.TO_ZERO r)
    else
      if r < 0.0 then "-" ^ fractionToString (Real.~ r) else fractionToString r

  (* ---- RESP3 encoding ---- *)

  fun verbatimTagOk fmt = size fmt = 3 andalso not (Char.contains fmt #":")

  fun encode3Into b v =
    case v of
        Null            => Buffer.addString b "_\r\n"
      | Boolean true    => Buffer.addString b "#t\r\n"
      | Boolean false   => Buffer.addString b "#f\r\n"
      | Double r        =>
          (Buffer.addChar b #","; Buffer.addString b (doubleToString r); crlf b)
      | BigNumber s     =>
          if numeralOk s
          then (Buffer.addChar b #"("; Buffer.addString b s; crlf b)
          else raise Encode "BigNumber is not a decimal numeral"
      | Verbatim (fmt, content) =>
          let
            val () =
              if verbatimTagOk fmt then ()
              else raise Encode "Verbatim format is not 3 bytes without ':'"
            val body = fmt ^ ":" ^ content
          in Buffer.addChar b #"="; Buffer.addString b (intStr (size body)); crlf b;
             Buffer.addString b body; crlf b
          end
      | Map pairs =>
          (Buffer.addChar b #"%"; Buffer.addString b (intStr (length pairs)); crlf b;
           List.app (fn (k, v) => (encode3Into b k; encode3Into b v)) pairs)
      | Set xs =>
          (Buffer.addChar b #"~"; Buffer.addString b (intStr (length xs)); crlf b;
           List.app (encode3Into b) xs)
      | Push xs =>
          (Buffer.addChar b #">"; Buffer.addString b (intStr (length xs)); crlf b;
           List.app (encode3Into b) xs)
      | SimpleString s =>
          (Buffer.addChar b #"+"; Buffer.addString b (lineText s); crlf b)
      | SimpleError s  =>
          (Buffer.addChar b #"-"; Buffer.addString b (lineText s); crlf b)
      | Integer i      => (Buffer.addChar b #":"; Buffer.addString b (intStrInf i); crlf b)
      | BlobString NONE => Buffer.addString b "$-1\r\n"
      | BlobString (SOME s) =>
          (Buffer.addChar b #"$"; Buffer.addString b (intStr (size s)); crlf b;
           Buffer.addString b s; crlf b)
      | Array3 NONE => Buffer.addString b "*-1\r\n"
      | Array3 (SOME xs) =>
          (Buffer.addChar b #"*"; Buffer.addString b (intStr (length xs)); crlf b;
           List.app (encode3Into b) xs)

  fun encode3 v = Buffer.build (fn b => encode3Into b v)

  (* ---- RESP3 decoding ---- *)

  (* Index of the first non-digit of `line` at or after `k`. *)
  fun skipDigits (line, k) =
    if k < size line andalso Char.isDigit (String.sub (line, k))
    then skipDigits (line, k + 1) else k

  (* Split an unsigned decimal `digits[.[digits]][(e|E)[+|-]digits]` starting at
     `i0` into its mantissa text, whether the exponent is negative, and the
     exponent digits ("" if absent). NONE unless the whole line matches. *)
  fun splitDecimal (line, i0) =
    let
      val n = size line
      val i1 = skipDigits (line, i0)
      val i2 =
        if i1 < n andalso String.sub (line, i1) = #"."
        then skipDigits (line, i1 + 1) else i1
      val mant = String.substring (line, i0, i2 - i0)
    in
      if i1 = i0 then NONE
      else if i2 = n then SOME (mant, false, "")
      else if Char.toLower (String.sub (line, i2)) <> #"e" then NONE
      else
        let
          val sign = if i2 + 1 < n then String.sub (line, i2 + 1) else #" "
          val i3 = if sign = #"-" orelse sign = #"+" then i2 + 2 else i2 + 1
        in
          if i3 < n andalso skipDigits (line, i3) = n
          then SOME (mant, sign = #"-", String.extract (line, i3, NONE))
          else NONE
        end
    end

  (* Parse a RESP3 Double payload line: 'inf', '+inf', '-inf', 'nan' ('-nan'
     too, which printf-style servers can emit) or a decimal numeral. The line is
     checked first because `Real.fromString` skips leading spaces, accepts '~'
     and stops at the first character it does not understand. *)
  fun parseDouble line =
    if line = "inf" orelse line = "+inf" then SOME Real.posInf
    else if line = "-inf" then SOME Real.negInf
    else if line = "nan" orelse line = "-nan" then SOME (Real.posInf - Real.posInf)
    else
      let
        val neg = String.isPrefix "-" line
        val start = if neg orelse String.isPrefix "+" line then 1 else 0
        fun signed r = if neg then Real.~ r else r
      in
        case splitDecimal (line, start) of
            NONE => NONE
          | SOME (mant, expNeg, exp) =>
              SOME (signed (decimalToReal (mant, if expNeg then "~" ^ exp else exp)))
      end

  (* Split a verbatim body "fmt:content" at its first ':'. *)
  fun splitColon body =
    let
      val n = size body
      fun loop k =
        if k >= n then NONE
        else if String.sub (body, k) = #":"
        then SOME (String.substring (body, 0, k), String.extract (body, k + 1, NONE))
        else loop (k + 1)
    in
      loop 0
    end

  fun parseV3 s i =
    if i >= size s then NONE
    else
      (case String.sub (s, i) of
           #"_" => (case readLine (s, i + 1) of
                        SOME ("", j) => SOME (Null, j)
                      | _ => NONE)
         | #"#" => (case readLine (s, i + 1) of
                        SOME ("t", j) => SOME (Boolean true, j)
                      | SOME ("f", j) => SOME (Boolean false, j)
                      | _ => NONE)
         | #"," => (case readLine (s, i + 1) of
                        NONE => NONE
                      | SOME (line, j) =>
                          (case parseDouble line of
                               SOME r => SOME (Double r, j)
                             | NONE => NONE))
         | #"(" => (case readLine (s, i + 1) of
                        NONE => NONE
                      | SOME (line, j) =>
                          if numeralOk line then SOME (BigNumber line, j) else NONE)
         | #"=" => parseVerbatim s (i + 1)
         | #"%" => parseMap s (i + 1)
         | #"~" => parseSeq s (i + 1) Set
         | #">" => parseSeq s (i + 1) Push
         | #"+" => (case readLine (s, i + 1) of
                        SOME (line, j) => SOME (SimpleString line, j)
                      | NONE => NONE)
         | #"-" => (case readLine (s, i + 1) of
                        SOME (line, j) => SOME (SimpleError line, j)
                      | NONE => NONE)
         | #":" => (case readLine (s, i + 1) of
                        SOME (line, j) =>
                          (case parseIntLineInf line of
                               SOME v => SOME (Integer v, j)
                             | NONE => NONE)
                      | NONE => NONE)
         | #"$" => parseBlob s (i + 1)
         | #"*" => parseArr3 s (i + 1)
         | _ => NONE)

  and parseVerbatim s i =
    (case readLine (s, i) of
         NONE => NONE
       | SOME (line, j) =>
           (case parseIntLine line of
                NONE => NONE
              | SOME len =>
                  if len < 0 then NONE
                  else if len > size s - j - 2 then NONE
                  else if String.sub (s, j + len) = #"\r"
                       andalso String.sub (s, j + len + 1) = #"\n"
                  then (case splitColon (String.substring (s, j, len)) of
                            SOME (fmt, content) =>
                              if verbatimTagOk fmt
                              then SOME (Verbatim (fmt, content), j + len + 2)
                              else NONE
                          | NONE => NONE)
                  else NONE))

  and parseMap s i =
    (case readLine (s, i) of
         NONE => NONE
       | SOME (line, j) =>
           (case parseIntLine line of
                NONE => NONE
              | SOME count =>
                  if count < 0 then NONE
                  else
                    let
                      fun loop (k, 0, acc) = SOME (Map (rev acc), k)
                        | loop (k, m, acc) =
                            (case parseV3 s k of
                                 NONE => NONE
                               | SOME (key, k1) =>
                                   (case parseV3 s k1 of
                                        NONE => NONE
                                      | SOME (v, k2) => loop (k2, m - 1, (key, v) :: acc)))
                    in
                      loop (j, count, [])
                    end))

  and parseSeq s i con =
    (case readLine (s, i) of
         NONE => NONE
       | SOME (line, j) =>
           (case parseIntLine line of
                NONE => NONE
              | SOME count =>
                  if count < 0 then NONE
                  else
                    let
                      fun loop (k, 0, acc) = SOME (con (rev acc), k)
                        | loop (k, m, acc) =
                            (case parseV3 s k of
                                 NONE => NONE
                               | SOME (v, k') => loop (k', m - 1, v :: acc))
                    in
                      loop (j, count, [])
                    end))

  and parseBlob s i =
    (case readLine (s, i) of
         NONE => NONE
       | SOME (line, j) =>
           (case parseIntLine line of
                NONE => NONE
              | SOME len =>
                  if len < 0 then SOME (BlobString NONE, j)
                  else if len > size s - j - 2 then NONE
                  else if String.sub (s, j + len) = #"\r"
                       andalso String.sub (s, j + len + 1) = #"\n"
                  then SOME (BlobString (SOME (String.substring (s, j, len))), j + len + 2)
                  else NONE))

  and parseArr3 s i =
    (case readLine (s, i) of
         NONE => NONE
       | SOME (line, j) =>
           (case parseIntLine line of
                NONE => NONE
              | SOME count =>
                  if count < 0 then SOME (Array3 NONE, j)
                  else
                    let
                      fun loop (k, 0, acc) = SOME (Array3 (SOME (rev acc)), k)
                        | loop (k, m, acc) =
                            (case parseV3 s k of
                                 NONE => NONE
                               | SOME (v, k') => loop (k', m - 1, v :: acc))
                    in
                      loop (j, count, [])
                    end))

  fun decode3 s = parseV3 s 0

  (* ---- typed command builders (standard RESP2 array-of-bulk requests) ---- *)

  fun set (key, value)       = cmd ["SET", key, value]
  fun get key                = cmd ["GET", key]
  fun hget (key, field)      = cmd ["HGET", key, field]
  fun hset (key, field, value) = cmd ["HSET", key, field, value]
  fun pipeline cmds          = Buffer.concat cmds
end
