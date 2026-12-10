(* Variable-partitioned liveness (variable-level parallelism).
 *
 * Liveness of different variables is independent, so cut the bit columns into
 * `parts` slices of whole 64-bit words and run the sequential worklist solver
 * on each slice, all slices in parallel. Slices write disjoint words of the
 * shared LIVE_IN / LIVE_OUT matrices, so there are no races and no
 * synchronisation beyond the final join; and since each slice runs the exact
 * sequential algorithm, there are no extra "rounds" and the total work is
 * about the same as one sequential run.
 *
 * Each slice repeatedly sweeps the blocks in postorder (successors first),
 * evaluating only blocks marked dirty, and marks predecessors dirty when a
 * block's LIVE_IN changes. A predecessor that lies ahead in the sweep is
 * handled in the same sweep; one behind it (a back edge) triggers another
 * sweep. Sweeping in postorder keeps re-evaluations low, where a plain FIFO
 * queue seeded this way re-evaluates blocks many times.
 *
 * Seeding: a slice starts with only the blocks whose USE row is non-zero in
 * that slice (all others have LIVE_IN = LIVE_OUT = empty until a successor's
 * LIVE_IN becomes non-empty, which marks them dirty). This is exact and avoids
 * touching blocks the slice has nothing to say about. With parts = 1 this is
 * the sequential baseline plus seeding, which is the fair thing to compare
 * the parallel version against.
 *
 * `unit_words` is the granularity of the cut (8 words = one 64-byte cache
 * line); slice boundaries are multiples of it. *)
structure VarLiveness:
sig
  type prepared
  val prepare: LiveProblem.t -> prepared

  type config = {parts: int, unit_words: int}
  type stats = {parts: int, evals: int}

  val solve: config -> prepared -> LiveProblem.result * stats
end =
struct

  type prepared = {p: LiveProblem.t, order: int array, pos: int array}
  type config = {parts: int, unit_words: int}
  type stats = {parts: int, evals: int}

  fun prepare (p: LiveProblem.t) : prepared =
    let
      val order = SeqLiveness.postorder (#g p)
      val pos = Array.array (Array.length order, 0)
    in
      Array.appi (fn (i, b) => Array.update (pos, b, i)) order;
      {p = p, order = order, pos = pos}
    end

  fun solve ({parts, unit_words}: config) ({p, order, pos}: prepared) : LiveProblem.result * stats =
    let
      val {g, use, def} = p
      val n = #n g
      val res = LiveProblem.empty_result p
      val {live_in, live_out} = res
      val words = #words live_in
      val so = #succ_off g
      val sids = #succ_ids g
      val po = #pred_off g
      val pids = #pred_ids g

      val unit = Int.max (1, unit_words)
      val units = (words + unit - 1) div unit
      val nparts = Int.max (1, Int.min (parts, units))
      (* part k covers units [ulo k, ulo (k+1)) *)
      fun ulo k = (k * units) div nparts
      fun wlo k = ulo k * unit
      fun whi k = Int.min (words, ulo (k + 1) * unit)

      val evals = Array.array (nparts, 0)

      fun solve_part k =
        let
          val lo = wlo k
          val hi = whi k
          val dirty = Array.array (n, false)
          val again = ref false   (* a block behind the sweep position was marked *)
          val count = ref 0

          (* evaluate block b (at sweep position i); mark predecessors dirty if
           * LIVE_IN changed *)
          fun eval (b, i) =
            let
              val stop = Array.sub (so, b + 1)
              fun gather j =
                if j >= stop then ()
                else
                  ( BitMatrix.or_row_range (live_out, b, live_in, Array.sub (sids, j), lo, hi)
                  ; gather (j + 1)
                  )
              val _ = gather (Array.sub (so, b))
              val changed = BitMatrix.transfer_range (live_in, b, use, b, live_out, b, def, b, lo, hi)
              val pstop = Array.sub (po, b + 1)
              fun mark j =
                if j >= pstop then ()
                else
                  let
                    val q = Array.sub (pids, j)
                  in
                    Array.update (dirty, q, true);
                    if Array.sub (pos, q) <= i then again := true else ();
                    mark (j + 1)
                  end
            in
              count := !count + 1;
              if changed then mark (Array.sub (po, b)) else ()
            end

          (* seed: blocks whose USE is non-empty in this slice *)
          fun seed i =
            if i >= n then ()
            else
              ( (let val b = Array.sub (order, i)
                 in if BitMatrix.range_nonzero (use, b, lo, hi) then Array.update (dirty, b, true) else ()
                 end)
              ; seed (i + 1)
              )

          (* one sweep in postorder (successors first), evaluating dirty blocks *)
          fun sweep i =
            if i >= n then ()
            else
              let
                val b = Array.sub (order, i)
              in
                if Array.sub (dirty, b) then (Array.update (dirty, b, false); eval (b, i)) else ();
                sweep (i + 1)
              end

          fun loop () =
            ( again := false
            ; sweep 0
            ; if !again then loop () else ()
            )
        in
          seed 0;
          loop ();
          Array.update (evals, k, !count)
        end
    in
      if n = 0 then (res, {parts = nparts, evals = 0})
      else
        ( ForkJoin.parfor 1 (0, nparts) solve_part
        ; (res, {parts = nparts, evals = Array.foldl (op +) 0 evals})
        )
    end

end
