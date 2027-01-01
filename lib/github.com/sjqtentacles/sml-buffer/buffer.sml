(* buffer.sml

   Implementation of BUFFER backed by a CharArray that doubles on demand.
   The mutable state is the backing array plus the live length; the array
   may be larger than `len` (the slack is reused on `clear`). *)

structure Buffer :> BUFFER =
struct
  type buffer = { arr : CharArray.array ref, len : int ref }

  val minCap = 16

  fun new hint =
    let val cap = if hint < minCap then minCap else hint
    in { arr = ref (CharArray.array (cap, #"\000")), len = ref 0 } end

  fun empty () = new minCap

  fun length ({ len, ... } : buffer) = !len
  fun isEmpty b = length b = 0
  fun capacity ({ arr, ... } : buffer) = CharArray.length (!arr)

  (* Ensure the backing array can hold at least `need` total bytes. Raises Size
     when no CharArray can be that long. *)
  fun ensure ({ arr, len } : buffer) need =
    let
      val cap = CharArray.length (!arr)
    in
      if need <= cap then ()
      else if need > CharArray.maxLen then raise Size
      else
        let
          (* double, but stop at maxLen (where c * 2 could also overflow int) *)
          fun grow c =
            if c >= need then c
            else if c > CharArray.maxLen div 2 then CharArray.maxLen
            else grow (c * 2)
          val newCap = grow (if cap < minCap then minCap else cap)
          val dst = CharArray.array (newCap, #"\000")
          fun copy i =
            if i >= !len then ()
            else (CharArray.update (dst, i, CharArray.sub (!arr, i)); copy (i + 1))
        in
          copy 0;
          arr := dst
        end
    end

  (* Ensure room for `n` >= 0 more bytes; the sum is checked before it is made. *)
  fun ensureMore (b as { len, ... } : buffer) n =
    if n > CharArray.maxLen - !len then raise Size else ensure b (!len + n)

  fun addChar (b as { arr, len } : buffer) c =
    (ensureMore b 1;
     CharArray.update (!arr, !len, c);
     len := !len + 1)

  fun addSubstring (b as { arr, len } : buffer) ss =
    let
      val n = Substring.size ss
    in
      if n = 0 then ()
      else
        let
          val () = ensureMore b n
          fun loop i =
            if i >= n then ()
            else (CharArray.update (!arr, !len + i, Substring.sub (ss, i));
                  loop (i + 1))
        in
          loop 0;
          len := !len + n
        end
    end

  fun addString b s = addSubstring b (Substring.full s)

  fun addBuffer dst (src as { len, ... } : buffer) =
    let
      (* read the length once: dst and src may be the same buffer *)
      val n = !len
      fun loop i =
        if i >= n then () else (addChar dst (sub src i); loop (i + 1))
    in
      loop 0
    end

  and sub ({ arr, len } : buffer) i =
    if i < 0 orelse i >= !len then raise Subscript
    else CharArray.sub (!arr, i)

  fun contents ({ arr, len } : buffer) =
    CharArraySlice.vector (CharArraySlice.slice (!arr, 0, SOME (!len)))

  fun contentsSlice ({ arr, len } : buffer) start n =
    if start < 0 orelse n < 0 orelse n > !len - start then raise Subscript
    else CharArraySlice.vector (CharArraySlice.slice (!arr, start, SOME n))

  fun last ({ arr, len } : buffer) =
    if !len = 0 then NONE else SOME (CharArray.sub (!arr, !len - 1))

  fun update ({ arr, len } : buffer) i c =
    if i < 0 orelse i >= !len then raise Subscript
    else CharArray.update (!arr, i, c)

  fun clear ({ len, ... } : buffer) = len := 0

  fun truncate ({ len, ... } : buffer) n =
    if n < 0 then len := 0
    else if n < !len then len := n
    else ()

  fun reserve b n = ensure b n

  fun addChars b c n =
    if n <= 0 then ()
    else (ensureMore b n;
          let
            val { arr, len } = b
            fun loop i =
              if i >= n then ()
              else (CharArray.update (!arr, !len + i, c); loop (i + 1))
          in
            loop 0;
            len := !len + n
          end)

  fun addInt b i = addString b (Int.toString i)

  fun addLine b s = (addString b s; addChar b #"\n")

  (* Both traversals stop at the length on entry, so a callback that appends does
     not extend its own loop, and at the current length if it truncates. *)
  fun appChars f ({ arr, len } : buffer) =
    let
      val n = !len
      fun loop i = if i >= n orelse i >= !len then () else (f (CharArray.sub (!arr, i)); loop (i + 1))
    in loop 0 end

  fun foldChars f acc ({ arr, len } : buffer) =
    let
      val n = !len
      fun loop (i, a) =
        if i >= n orelse i >= !len then a
        else loop (i + 1, f (CharArray.sub (!arr, i), a))
    in loop (0, acc) end

  fun build f =
    let val b = empty () in f b; contents b end

  fun concat strs =
    build (fn b => List.app (addString b) strs)

  fun concatWith sep strs =
    case strs of
        [] => ""
      | first :: rest =>
          build (fn b =>
            (addString b first;
             List.app (fn s => (addString b sep; addString b s)) rest))

  (* ---- Bytes ---------------------------------------------------------- *)

  fun addWord8 b w = addChar b (Byte.byteToChar w)

  fun addBytesSlice (b as { arr, len } : buffer) sl =
    let
      val n = Word8VectorSlice.length sl
    in
      if n = 0 then ()
      else
        let
          val () = ensureMore b n
          val a = !arr
          val base = !len
        in
          Word8VectorSlice.appi
            (fn (i, w) => CharArray.update (a, base + i, Byte.byteToChar w)) sl;
          len := base + n
        end
    end

  fun addBytes b v = addBytesSlice b (Word8VectorSlice.full v)

  (* The byte of `w` that starts at bit `sh`. *)
  fun byte16 (w, sh) = Byte.byteToChar (Word8.fromLarge (Word.toLarge (Word.>> (w, sh))))
  fun byte32 (w, sh) = Byte.byteToChar (Word8.fromLarge (Word32.toLarge (Word32.>> (w, sh))))
  fun byte64 (w, sh) = Byte.byteToChar (Word8.fromLarge (Word64.toLarge (Word64.>> (w, sh))))

  (* Reserve first, so a refused append writes nothing. *)
  fun addWord16BE b w =
    (ensureMore b 2; addChar b (byte16 (w, 0w8)); addChar b (byte16 (w, 0w0)))
  fun addWord16LE b w =
    (ensureMore b 2; addChar b (byte16 (w, 0w0)); addChar b (byte16 (w, 0w8)))

  val shiftsBE32 = [0w24, 0w16, 0w8, 0w0] : word list
  val shiftsLE32 = List.rev shiftsBE32
  val shiftsBE64 = [0w56, 0w48, 0w40, 0w32, 0w24, 0w16, 0w8, 0w0] : word list
  val shiftsLE64 = List.rev shiftsBE64

  fun addWord32BE b w = (ensureMore b 4; List.app (fn sh => addChar b (byte32 (w, sh))) shiftsBE32)
  fun addWord32LE b w = (ensureMore b 4; List.app (fn sh => addChar b (byte32 (w, sh))) shiftsLE32)
  fun addWord64BE b w = (ensureMore b 8; List.app (fn sh => addChar b (byte64 (w, sh))) shiftsBE64)
  fun addWord64LE b w = (ensureMore b 8; List.app (fn sh => addChar b (byte64 (w, sh))) shiftsLE64)

  fun patch32 shifts ({ arr, len } : buffer) pos w =
    if pos < 0 orelse pos > !len orelse !len - pos < 4 then raise Subscript
    else
      let
        val a = !arr
        fun loop (_, []) = ()
          | loop (i, sh :: rest) =
              (CharArray.update (a, i, byte32 (w, sh)); loop (i + 1, rest))
      in
        loop (pos, shifts)
      end

  fun patchWord32BE b pos w = patch32 shiftsBE32 b pos w
  fun patchWord32LE b pos w = patch32 shiftsLE32 b pos w

  fun toBytes b = Byte.stringToBytes (contents b)

  fun fromBytes v =
    let val b = new (Word8Vector.length v) in addBytes b v; b end

  (* ---- Text ----------------------------------------------------------- *)

  fun addBool b x = addString b (if x then "true" else "false")

  (* Append a Basis rendering, writing its leading `~` (if any) as `-`. *)
  fun addSigned b s =
    if String.size s > 0 andalso String.sub (s, 0) = #"~"
    then (ensureMore b (String.size s);
          addChar b #"-";
          addSubstring b (Substring.extract (s, 1, NONE)))
    else addString b s

  fun addIntDec b i = addSigned b (Int.toString i)

  fun addIntFmt b radix i = addSigned b (Int.fmt radix i)

  fun addIntPadded b ({ width, pad } : { width : int, pad : char }) i =
    let
      val s = Int.toString i
      val total = String.size s
      val neg = i < 0
      val digits = if neg then Substring.extract (s, 1, NONE) else Substring.full s
      (* compare before subtracting: `width` may be any int *)
      val fill = if width <= total then 0 else width - total
    in
      (* reserve the whole rendering first, so a refused append writes nothing *)
      if fill > CharArray.maxLen - total then raise Size else ensureMore b (fill + total);
      if pad = #"0"
      then (if neg then addChar b #"-" else (); addChars b pad fill)
      else (addChars b pad fill; if neg then addChar b #"-" else ());
      addSubstring b digits
    end

  val hexDigits = "0123456789abcdef"

  fun addHexByte b w =
    let val n = Word8.toInt w
    in
      ensureMore b 2;
      addChar b (String.sub (hexDigits, n div 16));
      addChar b (String.sub (hexDigits, n mod 16))
    end

  (* The digits come from exact integer arithmetic, not Real.fmt, whose result
     differs between compilers for long renderings. A finite real is exactly
     m * 2^e for integers m and e, so r * 10^d = m * 10^d * 2^e can be rounded
     to an integer exactly (ties to even). When e < 0 the value has at most -e
     decimals, so any decimals asked for beyond that are zeros and never enter
     the arithmetic: its size is bounded whatever `decimals` is. *)
  fun addRealFixed b decimals r =
    if decimals < 0 then raise Size
    else if Real.isNan r then addString b "nan"
    else if not (Real.isFinite r)
    then addString b (if Real.signBit r then "-inf" else "inf")
    else
      let
        val neg = Real.signBit r
        val { man, exp } = Real.toManExp (Real.abs r)
        (* man is in [0.5, 1) (or is 0) and a real has at most 53 significant
           bits, so man * 2^53 is a whole number below 2^53. It is converted in
           two halves that each fit a 32-bit int: Real.toLargeInt TO_NEAREST on
           Poly/ML 5.9.2 was seen to return such a value off by one. *)
        val x = man * 9007199254740992.0            (* 2^53 *)
        val hi = Real.floor (x / 67108864.0)        (* 2^26 *)
        val lo = Real.floor (x - Real.fromInt hi * 67108864.0)
        val m = IntInf.fromInt hi * 67108864 + IntInf.fromInt lo
        val e = exp - 53
        fun pow (base, k) = IntInf.pow (IntInf.fromInt base, k)
        val kept = if e >= 0 then 0 else Int.min (decimals, ~e)
        val scaled =
          if e >= 0 then m * pow (2, e)
          else
            let
              val den = pow (2, ~e)
              val (q, rest) = IntInf.quotRem (m * pow (10, kept), den)
              val twice = rest + rest
            in
              if twice > den orelse (twice = den andalso IntInf.rem (q, 2) = 1)
              then q + 1 else q
            end
        val digits = StringCvt.padLeft #"0" (kept + 1) (IntInf.toString scaled)
        val whole = String.size digits - kept
        (* everything except the `decimals` digits after the point *)
        val head = whole + (if neg then 1 else 0) + (if decimals > 0 then 1 else 0)
      in
        (* reserve the whole rendering first, so a refused append writes nothing *)
        if decimals > CharArray.maxLen - head then raise Size
        else ensureMore b (head + decimals);
        if neg then addChar b #"-" else ();
        addSubstring b (Substring.substring (digits, 0, whole));
        if decimals > 0
        then (addChar b #".";
              addSubstring b (Substring.extract (digits, whole, NONE));
              addChars b #"0" (decimals - kept))
        else ()
      end

  fun addUtf8 b cp =
    let
      fun byte w = Char.chr (Word.toInt w)
      (* a continuation byte carrying the six bits of `cp` that start at `sh` *)
      fun cont sh = byte (Word.orb (0wx80, Word.andb (Word.>> (cp, sh), 0wx3F)))
    in
      if cp < 0wx80 then addChar b (byte cp)
      else if cp < 0wx800 then
        (ensureMore b 2;
         addChar b (byte (Word.orb (0wxC0, Word.>> (cp, 0w6))));
         addChar b (cont 0w0))
      else if cp < 0wx10000 then
        if cp >= 0wxD800 andalso cp <= 0wxDFFF then raise Chr
        else
          (ensureMore b 3;
           addChar b (byte (Word.orb (0wxE0, Word.>> (cp, 0w12))));
           addChar b (cont 0w6);
           addChar b (cont 0w0))
      else if cp <= 0wx10FFFF then
        (ensureMore b 4;
         addChar b (byte (Word.orb (0wxF0, Word.>> (cp, 0w18))));
         addChar b (cont 0w12);
         addChar b (cont 0w6);
         addChar b (cont 0w0))
      else raise Chr
    end

  (* Reserve first, so a refused append writes nothing. *)
  fun addList b cs = (ensureMore b (List.length cs); List.app (addChar b) cs)

  fun addSeparated b sep f xs =
    case xs of
        [] => ()
      | first :: rest =>
          (f first; List.app (fn x => (addString b sep; f x)) rest)

  fun addTranslated b f s = CharVector.app (fn c => addString b (f c)) s

  (* ---- Construction and comparison ------------------------------------ *)

  fun fromString s =
    let val b = new (String.size s) in addString b s; b end

  fun clone ({ arr, len } : buffer) =
    let
      val n = !len
      val src = !arr
      val b as { arr = dst, len = dlen } = new n
      fun loop i =
        if i >= n then ()
        else (CharArray.update (!dst, i, CharArray.sub (src, i)); loop (i + 1))
    in
      loop 0;
      dlen := n;
      b
    end

  fun compare ({ arr = a1, len = l1 } : buffer, { arr = a2, len = l2 } : buffer) =
    let
      val (x, n1) = (!a1, !l1)
      val (y, n2) = (!a2, !l2)
      fun loop i =
        if i >= n1 then (if i >= n2 then EQUAL else LESS)
        else if i >= n2 then GREATER
        else
          case Char.compare (CharArray.sub (x, i), CharArray.sub (y, i)) of
              EQUAL => loop (i + 1)
            | other => other
    in
      loop 0
    end

  fun equal (b1 : buffer, b2 : buffer) =
    !(#len b1) = !(#len b2) andalso compare (b1, b2) = EQUAL

  (* ---- Editing in place ----------------------------------------------- *)

  fun replaceRange (b as { arr, len } : buffer) start count s =
    if start < 0 orelse count < 0 orelse start > !len orelse count > !len - start
    then raise Subscript
    else
      let
        val n = String.size s
        val delta = n - count
        val () = if delta > 0 then ensureMore b delta else ()
        val a = !arr
        val l = !len
        val tail = start + count
        (* move the tail [tail, l) by delta; the direction of each loop keeps
           it from overwriting bytes it has yet to read *)
        fun up i =
          if i < tail then ()
          else (CharArray.update (a, i + delta, CharArray.sub (a, i)); up (i - 1))
        fun down i =
          if i >= l then ()
          else (CharArray.update (a, i + delta, CharArray.sub (a, i)); down (i + 1))
        fun fill i =
          if i >= n then ()
          else (CharArray.update (a, start + i, String.sub (s, i)); fill (i + 1))
      in
        if delta > 0 then up (l - 1) else if delta < 0 then down tail else ();
        fill 0;
        len := l + delta
      end

  fun insert b pos s = replaceRange b pos 0 s

  fun deleteRange b start count = replaceRange b start count ""

  fun reverse ({ arr, len } : buffer) =
    let
      val a = !arr
      fun loop (i, j) =
        if i >= j then ()
        else
          let val c = CharArray.sub (a, i)
          in
            CharArray.update (a, i, CharArray.sub (a, j));
            CharArray.update (a, j, c);
            loop (i + 1, j - 1)
          end
    in
      loop (0, !len - 1)
    end

  fun mapInPlace f ({ arr, len } : buffer) =
    let
      val n = !len
      fun loop i =
        if i >= n orelse i >= !len then ()
        else
          let val c = f (CharArray.sub (!arr, i))
          in
            (* the callback may have shortened the buffer *)
            if i < !len then CharArray.update (!arr, i, c) else ();
            loop (i + 1)
          end
    in
      loop 0
    end

  fun shrinkToFit ({ arr, len } : buffer) =
    let
      val n = !len
      val target = if n < minCap then minCap else n
      val src = !arr
    in
      if CharArray.length src <= target then ()
      else
        let
          val dst = CharArray.array (target, #"\000")
          fun loop i =
            if i >= n then ()
            else (CharArray.update (dst, i, CharArray.sub (src, i)); loop (i + 1))
        in
          loop 0;
          arr := dst
        end
    end

  (* ---- Search and indexed traversal ----------------------------------- *)

  fun indexOfChar ({ arr, len } : buffer) from c =
    if from < 0 orelse from > !len then raise Subscript
    else
      let
        val a = !arr
        val n = !len
        fun loop i =
          if i >= n then NONE
          else if CharArray.sub (a, i) = c then SOME i
          else loop (i + 1)
      in
        loop from
      end

  (* Does `s` occur at index `at`? The caller guarantees it fits. *)
  fun matchesAt (a, at, s) =
    let
      val m = String.size s
      fun loop j =
        j >= m orelse (CharArray.sub (a, at + j) = String.sub (s, j) andalso loop (j + 1))
    in
      loop 0
    end

  fun indexOfString ({ arr, len } : buffer) from s =
    if from < 0 orelse from > !len then raise Subscript
    else
      let
        val a = !arr
        val stop = !len - String.size s   (* last index at which `s` fits *)
        fun loop i =
          if i > stop then NONE
          else if matchesAt (a, i, s) then SOME i
          else loop (i + 1)
      in
        loop from
      end

  fun lastIndexOfChar ({ arr, len } : buffer) c =
    let
      val a = !arr
      fun loop i =
        if i < 0 then NONE
        else if CharArray.sub (a, i) = c then SOME i
        else loop (i - 1)
    in
      loop (!len - 1)
    end

  fun startsWith ({ arr, len } : buffer) s =
    String.size s <= !len andalso matchesAt (!arr, 0, s)

  fun endsWith ({ arr, len } : buffer) s =
    String.size s <= !len andalso matchesAt (!arr, !len - String.size s, s)

  fun appi f ({ arr, len } : buffer) =
    let
      val n = !len
      fun loop i =
        if i >= n orelse i >= !len then ()
        else (f (i, CharArray.sub (!arr, i)); loop (i + 1))
    in loop 0 end

  fun foldi f acc ({ arr, len } : buffer) =
    let
      val n = !len
      fun loop (i, a) =
        if i >= n orelse i >= !len then a
        else loop (i + 1, f (i, CharArray.sub (!arr, i), a))
    in loop (0, acc) end
end
