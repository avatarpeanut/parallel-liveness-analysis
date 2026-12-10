(* A matrix of bits: `rows` bitsets over the universe 0..bits-1, stored in one
 * flat Word64 array. Row r occupies words r*words .. r*words + words-1, where
 * words = ceil(bits / 64). Bit b of row r is bit (b mod 64) of word
 * r*words + b div 64.
 *
 * Invariant: bits at positions >= `bits` (padding in the last word of a row)
 * are always zero, because rows are only ever built with set/or_row. This lets
 * rows be compared word by word.
 *
 * Plain SML Basis only, so it compiles with MLton or MaPLe. *)
structure BitMatrix:
sig
  type t = {rows: int, bits: int, words: int, data: Word64.word array}

  val create: {rows: int, bits: int} -> t  (* all zero *)

  val set: t * int * int -> unit  (* set (m, row, bit) *)
  val mem: t * int * int -> bool

  (* dst row |= src row (same universe size) *)
  val or_row: t * int * t * int -> unit

  val clear_row: t * int -> unit
  val row_equal: t * int * t * int -> bool

  (* transfer (dst, dr, use, ur, out, orow, def, df):
   * dst[dr] := use[ur] | (out[orow] & ~def[df]); returns true iff dst[dr]
   * changed. All matrices share the same universe size. *)
  val transfer: t * int * t * int * t * int * t * int -> bool

  (* Word-range variants, for working on a slice [wlo, whi) of each row.
   * Slices owned by different workers touch disjoint words. *)
  val or_row_range: t * int * t * int * int * int -> unit  (* dst,dr,src,sr,wlo,whi *)
  val transfer_range: t * int * t * int * t * int * t * int * int * int -> bool
  val range_nonzero: t * int * int * int -> bool  (* (m, row, wlo, whi) *)

  val row_count: t * int -> int  (* number of set bits in a row *)
  val total_count: t -> int
  val row_to_list: t * int -> int list  (* ascending *)

  val equal: t * t -> bool
end =
struct

  type t = {rows: int, bits: int, words: int, data: Word64.word array}

  val zero: Word64.word = 0w0
  val one: Word64.word = 0w1

  fun create {rows, bits} =
    let
      val words = (bits + 63) div 64
    in
      {rows = rows, bits = bits, words = words, data = Array.array (rows * words, zero)}
    end

  fun bit_mask (b: int) : Word64.word = Word64.<< (one, Word.fromInt (b mod 64))

  fun set ({words, data, ...}: t, r, b) =
    let
      val i = r * words + b div 64
    in
      Array.update (data, i, Word64.orb (Array.sub (data, i), bit_mask b))
    end

  fun mem ({words, data, ...}: t, r, b) =
    Word64.andb (Array.sub (data, r * words + b div 64), bit_mask b) <> zero

  fun or_row (dst: t, dr, src: t, sr) =
    let
      val w = #words dst
      val dbase = dr * w
      val sbase = sr * w
      val d = #data dst
      val s = #data src
      fun go i =
        if i >= w then ()
        else
          ( Array.update (d, dbase + i, Word64.orb (Array.sub (d, dbase + i), Array.sub (s, sbase + i)))
          ; go (i + 1)
          )
    in
      go 0
    end

  fun clear_row ({words, data, ...}: t, r) =
    let
      val base = r * words
      fun go i = if i >= words then () else (Array.update (data, base + i, zero); go (i + 1))
    in
      go 0
    end

  fun row_equal (a: t, ra, b: t, rb) =
    let
      val w = #words a
      val ab = ra * w
      val bb = rb * w
      fun go i =
        i >= w orelse (Array.sub (#data a, ab + i) = Array.sub (#data b, bb + i) andalso go (i + 1))
    in
      go 0
    end

  fun transfer (dst: t, dr, use: t, ur, out: t, orow, def: t, df) =
    let
      val w = #words dst
      val db = dr * w
      val ub = ur * w
      val ob = orow * w
      val fb = df * w
      fun go (i, changed) =
        if i >= w then changed
        else
          let
            val nw =
              Word64.orb (Array.sub (#data use, ub + i),
                Word64.andb (Array.sub (#data out, ob + i),
                  Word64.notb (Array.sub (#data def, fb + i))))
            val old = Array.sub (#data dst, db + i)
          in
            if nw = old then go (i + 1, changed)
            else (Array.update (#data dst, db + i, nw); go (i + 1, true))
          end
    in
      go (0, false)
    end

  fun or_row_range (dst: t, dr, src: t, sr, wlo, whi) =
    let
      val w = #words dst
      val dbase = dr * w
      val sbase = sr * w
      val d = #data dst
      val sd = #data src
      fun go i =
        if i >= whi then ()
        else
          ( Array.update (d, dbase + i, Word64.orb (Array.sub (d, dbase + i), Array.sub (sd, sbase + i)))
          ; go (i + 1)
          )
    in
      go wlo
    end

  fun transfer_range (dst: t, dr, use: t, ur, out: t, orow, def: t, df, wlo, whi) =
    let
      val w = #words dst
      val db = dr * w
      val ub = ur * w
      val ob = orow * w
      val fb = df * w
      fun go (i, changed) =
        if i >= whi then changed
        else
          let
            val nw =
              Word64.orb (Array.sub (#data use, ub + i),
                Word64.andb (Array.sub (#data out, ob + i),
                  Word64.notb (Array.sub (#data def, fb + i))))
            val old = Array.sub (#data dst, db + i)
          in
            if nw = old then go (i + 1, changed)
            else (Array.update (#data dst, db + i, nw); go (i + 1, true))
          end
    in
      go (wlo, false)
    end

  fun range_nonzero ({words, data, ...}: t, r, wlo, whi) =
    let
      val base = r * words
      fun go i = i < whi andalso (Array.sub (data, base + i) <> zero orelse go (i + 1))
    in
      go wlo
    end

  fun popcount (w: Word64.word) : int =
    let
      fun go (x, c) =
        if x = zero then c else go (Word64.andb (x, Word64.- (x, one)), c + 1)
    in
      go (w, 0)
    end

  fun row_count ({words, data, ...}: t, r) =
    let
      val base = r * words
      fun go (i, c) = if i >= words then c else go (i + 1, c + popcount (Array.sub (data, base + i)))
    in
      go (0, 0)
    end

  fun total_count ({data, ...}: t) =
    Array.foldl (fn (w, c) => c + popcount w) 0 data

  fun row_to_list ({words, data, ...}: t, r) =
    let
      val base = r * words
      fun bits_of (w, wi) acc =
        let
          fun go (k, acc) =
            if k < 0 then acc
            else
              go (k - 1, if Word64.andb (w, bit_mask k) <> zero then (wi * 64 + k) :: acc else acc)
        in
          go (63, acc)
        end
      fun words_from (wi, acc) =
        if wi < 0 then acc
        else
          let
            val w = Array.sub (data, base + wi)
          in
            words_from (wi - 1, if w = zero then acc else bits_of (w, wi) acc)
          end
    in
      words_from (words - 1, [])
    end

  fun equal (a: t, b: t) =
    #rows a = #rows b andalso #bits a = #bits b
    andalso
    let
      val n = Array.length (#data a)
      fun go i =
        i >= n orelse (Array.sub (#data a, i) = Array.sub (#data b, i) andalso go (i + 1))
    in
      go 0
    end

end
