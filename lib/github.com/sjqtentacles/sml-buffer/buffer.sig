(* buffer.sig

   A growable, mutable byte/char buffer for assembling strings without the
   O(n^2) cost of repeated `^` concatenation. Backed by a doubling char
   array; `contents` materializes the accumulated bytes as a string.

   This is the workhorse for building HTTP responses, serialized messages,
   and any other place a server emits a stream of small fragments. *)

signature BUFFER =
sig
  type buffer

  (* Create an empty buffer. The hint is an initial capacity in bytes; it is
     only an optimization (a non-positive hint is clamped to a small default). *)
  val new       : int -> buffer
  val empty     : unit -> buffer

  (* Current number of bytes held. *)
  val length    : buffer -> int
  val isEmpty   : buffer -> bool
  (* Current allocated capacity in bytes (>= length). *)
  val capacity  : buffer -> int

  (* Append operations (all mutate the buffer in place). They, and `reserve`,
     raise Size if the result would exceed CharArray.maxLen. *)
  val addChar   : buffer -> char -> unit
  val addString : buffer -> string -> unit
  val addSubstring : buffer -> substring -> unit
  (* Append the contents of another buffer (the source is not modified, unless it is
     the destination itself, which doubles its contents). *)
  val addBuffer : buffer -> buffer -> unit
  (* Append the char `c` repeated `n` times (n <= 0 appends nothing). *)
  val addChars  : buffer -> char -> int -> unit
  (* Append the decimal rendering of an int (e.g. ~12 -> "~12"). *)
  val addInt    : buffer -> int -> unit
  (* Append a string followed by a newline. *)
  val addLine   : buffer -> string -> unit

  (* Materialize. `contents` returns all accumulated bytes; `sub` reads a
     single byte (raises Subscript if out of range); `last` is the final byte
     (NONE when empty). *)
  val contents  : buffer -> string
  val sub       : buffer -> int -> char
  val last      : buffer -> char option
  (* Materialize a sub-range [start, start+len) as a string. Raises Subscript
     if the range is out of bounds. *)
  val contentsSlice : buffer -> int -> int -> string

  (* Overwrite the byte at index i in place (raises Subscript if out of range;
     does not change the length). *)
  val update    : buffer -> int -> char -> unit

  (* Iterate over the live bytes in order. Bytes the callback appends to the
     same buffer are not visited. *)
  val appChars  : (char -> unit) -> buffer -> unit
  val foldChars : (char * 'a -> 'a) -> 'a -> buffer -> 'a

  (* Reset to empty, keeping the allocated capacity for reuse. *)
  val clear     : buffer -> unit
  (* Drop everything past the first `n` bytes (n >= length is a no-op; n < 0
     clears). Keeps the allocated capacity. *)
  val truncate  : buffer -> int -> unit
  (* Ensure capacity for at least `n` total bytes (never shrinks). *)
  val reserve   : buffer -> int -> unit

  (* Build a string by running a function that appends into a fresh buffer.
     `build (fn b => ...)` is the idiomatic entry point. *)
  val build     : (buffer -> unit) -> string

  (* Concatenate a list of strings via a single buffer pass. *)
  val concat    : string list -> string
  val concatWith : string -> string list -> string

  (* ---- Bytes ----------------------------------------------------------

     The buffer holds 8-bit units, so a `char` and a `Word8.word` are the same
     stored byte. Like the other appends, these raise Size if the result would
     exceed CharArray.maxLen, and then leave the buffer unchanged. *)

  val addWord8      : buffer -> Word8.word -> unit
  val addBytes      : buffer -> Word8Vector.vector -> unit
  val addBytesSlice : buffer -> Word8VectorSlice.slice -> unit
  (* Fixed-width unsigned integers, big-endian (BE, most significant byte
     first) or little-endian (LE). The 16-bit forms write the low 16 bits of
     the word and ignore the rest. *)
  val addWord16BE   : buffer -> word -> unit
  val addWord16LE   : buffer -> word -> unit
  val addWord32BE   : buffer -> Word32.word -> unit
  val addWord32LE   : buffer -> Word32.word -> unit
  val addWord64BE   : buffer -> Word64.word -> unit
  val addWord64LE   : buffer -> Word64.word -> unit
  (* Overwrite the four bytes at [pos, pos+4) with a 32-bit value, e.g. to
     back-fill a length prefix. Raises Subscript unless all four bytes are
     inside the live range; the length does not change. *)
  val patchWord32BE : buffer -> int -> Word32.word -> unit
  val patchWord32LE : buffer -> int -> Word32.word -> unit
  (* The live bytes as a byte vector, and a fresh buffer holding a copy of one. *)
  val toBytes       : buffer -> Word8Vector.vector
  val fromBytes     : Word8Vector.vector -> buffer

  (* ---- Text -----------------------------------------------------------

     Unlike `addInt`, which writes SML's `~`, every numeric append below writes
     a negative sign as `-`, as HTTP, JSON and most text formats expect. *)

  (* "true" or "false". *)
  val addBool       : buffer -> bool -> unit
  (* Decimal, e.g. ~12 -> "-12". *)
  val addIntDec     : buffer -> int -> unit
  (* In the given radix, digits as Int.fmt writes them (hex in upper case),
     e.g. HEX ~255 -> "-FF". *)
  val addIntFmt     : buffer -> StringCvt.radix -> int -> unit
  (* Decimal, left-padded with `pad` to at least `width` chars (the sign counts
     towards the width; a rendering wider than `width` is written whole). When
     `pad` is #"0" the padding goes between the sign and the digits ("-007");
     with any other pad it goes before the sign ("  -7"). *)
  val addIntPadded  : buffer -> {width : int, pad : char} -> int -> unit
  (* Two lower-case hex digits, e.g. 0wxAB -> "ab". *)
  val addHexByte    : buffer -> Word8.word -> unit
  (* `addRealFixed b d r`: fixed-point with exactly `d` decimals (d = 0 writes
     no point), e.g. 2 ~3.14159 -> "-3.14". The digits are those of the exact
     binary value of `r`, rounded to `d` decimals with ties to the even digit
     (0.125 -> "0.12", 2.5 -> "2"), the same on every compiler and for any `d`.
     Negative zero and negative values that round to zero keep their sign
     ("-0.0"). Non-finite values are written as "nan", "inf" and "-inf", which
     JSON does not accept: test with Real.isFinite first when writing JSON.
     Raises Size if d < 0. *)
  val addRealFixed  : buffer -> int -> real -> unit
  (* One Unicode code point as UTF-8 (1 to 4 bytes). Raises Chr for a
     surrogate (0xD800-0xDFFF) or a value above 0x10FFFF; nothing is appended
     then. *)
  val addUtf8       : buffer -> word -> unit
  val addList       : buffer -> char list -> unit
  (* `addSeparated b sep f xs` calls `f` on each element in order, appending
     `sep` between consecutive elements; `f` normally appends to `b`. This and
     `addTranslated` append piece by piece as the callback returns, so if one
     piece is refused with Size the earlier pieces stay. *)
  val addSeparated  : buffer -> string -> ('a -> unit) -> 'a list -> unit
  (* Append `f c` for each char of the string, e.g. for escaping; the
     counterpart of String.translate without the intermediate string. *)
  val addTranslated : buffer -> (char -> string) -> string -> unit

  (* ---- Construction and comparison ------------------------------------ *)

  (* A fresh buffer holding the string. *)
  val fromString    : string -> buffer
  (* An independent copy: later changes to either do not affect the other. *)
  val clone         : buffer -> buffer
  (* Same live bytes (capacity is ignored). *)
  val equal         : buffer * buffer -> bool
  (* Lexicographic by byte, as String.compare on the two `contents`. *)
  val compare       : buffer * buffer -> order

  (* ---- Editing in place -----------------------------------------------

     Positions are byte indices into the live range. Each function raises
     Subscript on a position or range outside it and then changes nothing. *)

  (* Insert the string before index `pos` (0 <= pos <= length; pos = length
     appends). *)
  val insert        : buffer -> int -> string -> unit
  (* `deleteRange b start count` removes [start, start+count). *)
  val deleteRange   : buffer -> int -> int -> unit
  (* `replaceRange b start count s` replaces [start, start+count) by `s`,
     which may be shorter or longer than `count`. *)
  val replaceRange  : buffer -> int -> int -> string -> unit
  (* Reverse the live bytes. *)
  val reverse       : buffer -> unit
  (* Replace each live byte by its image. Like the traversals, it works on the
     length on entry and stops early if the callback shortens the buffer. *)
  val mapInPlace    : (char -> char) -> buffer -> unit
  (* Reallocate so that capacity = max (length, 16), releasing the slack that
     `clear` and `truncate` keep. Contents are unchanged. *)
  val shrinkToFit   : buffer -> unit

  (* ---- Search and indexed traversal ----------------------------------- *)

  (* First index >= `from` holding the char. `from` must be in
     [0, length] (else Subscript); from = length finds nothing. *)
  val indexOfChar   : buffer -> int -> char -> int option
  (* First index >= `from` at which the string occurs; the empty string occurs
     at `from`. Same bounds on `from` as indexOfChar. *)
  val indexOfString : buffer -> int -> string -> int option
  val lastIndexOfChar : buffer -> char -> int option
  (* The empty string is a prefix and a suffix of every buffer. *)
  val startsWith    : buffer -> string -> bool
  val endsWith      : buffer -> string -> bool
  (* As appChars / foldChars, with the byte's index. *)
  val appi          : (int * char -> unit) -> buffer -> unit
  val foldi         : (int * char * 'a -> 'a) -> 'a -> buffer -> 'a
end
