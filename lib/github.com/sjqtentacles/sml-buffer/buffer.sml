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
end
