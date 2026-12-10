(* A liveness problem in bit form: the CFG plus USE and DEF as bit matrices
 * (one row per block, one bit per variable), and a result type holding LIVE_IN
 * and LIVE_OUT as bit matrices. Includes a bit-based equation checker that
 * scales to large inputs, and conversion to LivenessSpec's list form so any
 * result can be compared against the reference oracle. *)
structure LiveProblem:
sig
  type t = {g: Cfg.t, use: BitMatrix.t, def: BitMatrix.t}
  type result = {live_in: BitMatrix.t, live_out: BitMatrix.t}

  val build: Cfg.t -> t
  val empty_result: t -> result

  (* NONE = the result satisfies both dataflow equations at every block.
   * (Necessary but not sufficient: the least fixed point is what we want.) *)
  val check_equations: t * result -> string option

  val to_solution: result -> LivenessSpec.solution
  val equal: result * result -> bool

  (* Total number of set bits in LIVE_IN and LIVE_OUT (a cheap checksum). *)
  val checksum: result -> int
end =
struct

  type t = {g: Cfg.t, use: BitMatrix.t, def: BitMatrix.t}
  type result = {live_in: BitMatrix.t, live_out: BitMatrix.t}

  fun for (lo, hi) f =
    let fun go i = if i >= hi then () else (f i; go (i + 1))
    in go lo
    end

  fun fill (m: BitMatrix.t, off: int array, ids: int array, n) =
    for (0, n) (fn b =>
      for (Array.sub (off, b), Array.sub (off, b + 1)) (fn k =>
        BitMatrix.set (m, b, Array.sub (ids, k))))

  fun build (g: Cfg.t) : t =
    let
      val n = #n g
      val v = #v g
      val use = BitMatrix.create {rows = n, bits = v}
      val def = BitMatrix.create {rows = n, bits = v}
    in
      fill (use, #use_off g, #use_ids g, n);
      fill (def, #def_off g, #def_ids g, n);
      {g = g, use = use, def = def}
    end

  fun empty_result ({g, ...}: t) : result =
    { live_in = BitMatrix.create {rows = #n g, bits = #v g}
    , live_out = BitMatrix.create {rows = #n g, bits = #v g}
    }

  fun check_equations ({g, use, def}: t, {live_in, live_out}: result) : string option =
    let
      val n = #n g
      val scratch_out = BitMatrix.create {rows = 1, bits = #v g}
      val scratch_in = BitMatrix.create {rows = 1, bits = #v g}
      exception Bad of string
      fun check b =
        ( BitMatrix.clear_row (scratch_out, 0)
        ; for (Array.sub (#succ_off g, b), Array.sub (#succ_off g, b + 1)) (fn k =>
            BitMatrix.or_row (scratch_out, 0, live_in, Array.sub (#succ_ids g, k)))
        ; if not (BitMatrix.row_equal (scratch_out, 0, live_out, b)) then
            raise Bad ("LIVE_OUT of block " ^ Int.toString b ^ " is not the union of its successors' LIVE_IN")
          else ()
        ; ignore (BitMatrix.transfer (scratch_in, 0, use, b, live_out, b, def, b))
        ; if not (BitMatrix.row_equal (scratch_in, 0, live_in, b)) then
            raise Bad ("LIVE_IN of block " ^ Int.toString b ^ " is not USE | (OUT - DEF)")
          else ()
        )
    in
      (for (0, n) check; NONE) handle Bad m => SOME m
    end

  fun to_solution ({live_in, live_out}: result) : LivenessSpec.solution =
    let
      val n = #rows live_in
    in
      { live_in = Array.tabulate (n, fn b => BitMatrix.row_to_list (live_in, b))
      , live_out = Array.tabulate (n, fn b => BitMatrix.row_to_list (live_out, b))
      }
    end

  fun equal (a: result, b: result) =
    BitMatrix.equal (#live_in a, #live_in b) andalso BitMatrix.equal (#live_out a, #live_out b)

  fun checksum ({live_in, live_out}: result) =
    BitMatrix.total_count live_in + BitMatrix.total_count live_out

end