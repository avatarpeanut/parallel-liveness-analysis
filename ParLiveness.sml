(* Bulk-synchronous block-parallel liveness.
 *
 * Blocks are laid out in DFS postorder (successors first) and cut into
 * `chunks` contiguous pieces. One ROUND processes all chunks in parallel;
 * inside a chunk the blocks are evaluated one after another in that order, so
 * facts flow quickly through a chunk (like the sequential baseline), and cross
 * chunk facts flow one round later:
 *   OUT[b] |= IN[s]  for each successor s     (monotone: sets only grow)
 *   IN[b]   = USE[b] | (OUT[b] & ~DEF[b])
 * Each chunk reports whether anything in it changed. The flags are combined by
 * a parallel reduce (OR), Bellman-Ford style: stop after the first round in
 * which nothing changed anywhere.
 *
 * Races: a chunk may read an IN row of another chunk while that chunk is
 * updating it. Rows are arrays of 64-bit words, each word read/written
 * atomically, and every word only ever gains bits, so a racy read returns a
 * subset of the true final value and a superset of the previous one. That keeps
 * the iteration sound (we never invent a live bit) and it still converges to
 * the least fixed point. A round with no change at all performed no writes, so
 * its reads were consistent, which makes the termination test exact.
 *
 * `stale_sim` runs the chunks of a round in reverse index order. Run
 * sequentially (e.g. under MLton) that means every chunk sees the previous
 * round's values of earlier chunks, which is a pessimistic bound on the number
 * of rounds a real parallel run can need. With real parallelism it only
 * permutes the order tasks are created in. *)
structure ParLiveness:
sig
  type prepared
  val prepare: LiveProblem.t -> prepared

  type config = {chunks: int, stale_sim: bool}

  type stats = {rounds: int, evals: int}

  val solve: config -> prepared -> LiveProblem.result * stats
end =
struct

  type prepared = {p: LiveProblem.t, order: int array}

  type config = {chunks: int, stale_sim: bool}
  type stats = {rounds: int, evals: int}

  fun prepare (p: LiveProblem.t) : prepared =
    {p = p, order = SeqLiveness.postorder (#g p)}

  fun solve ({chunks, stale_sim}: config) ({p, order}: prepared) : LiveProblem.result * stats =
    let
      val {g, use, def} = p
      val n = #n g
      val res = LiveProblem.empty_result p
      val {live_in, live_out} = res
      val so = #succ_off g
      val sids = #succ_ids g

      val nchunks = Int.max (1, Int.min (chunks, n))
      (* chunk c covers positions [lo c, lo (c+1)) *)
      fun lo c = (c * n) div nchunks

      (* evaluate block b; true iff its LIVE_IN changed *)
      fun eval b =
        let
          val stop = Array.sub (so, b + 1)
          fun gather k =
            if k >= stop then ()
            else (BitMatrix.or_row (live_out, b, live_in, Array.sub (sids, k)); gather (k + 1))
        in
          gather (Array.sub (so, b));
          BitMatrix.transfer (live_in, b, use, b, live_out, b, def, b)
        end

      (* one sequential sweep over a chunk, in order; true iff anything changed *)
      fun sweep c =
        let
          val hi = lo (c + 1)
          fun go (i, changed) =
            if i >= hi then changed
            else go (i + 1, eval (Array.sub (order, i)) orelse changed)
        in
          go (lo c, false)
        end

      fun round () =
        SeqBasis.reduce 1 (fn (a, b) => a orelse b) false (0, nchunks)
          (fn k => sweep (if stale_sim then nchunks - 1 - k else k))

      fun loop rounds =
        if round () then loop (rounds + 1) else rounds + 1
    in
      if n = 0 then (res, {rounds = 0, evals = 0})
      else
        let
          val rounds = loop 0
        in
          (res, {rounds = rounds, evals = rounds * n})
        end
    end

end
