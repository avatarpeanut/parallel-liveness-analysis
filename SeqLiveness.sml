(* Sequential baseline: a worklist solver, successor-first.
 *
 * Blocks are queued initially in DFS postorder over successor edges (so a
 * block's successors tend to be processed before it, which is the efficient
 * order for a backward problem). Evaluating a block recomputes
 *   OUT[b] |= IN[s] for each successor s        (OUT only grows; IN only grows)
 *   IN[b]   = USE[b] | (OUT[b] & ~DEF[b])
 * and, if IN[b] changed, re-queues b's predecessors. Starting from all-empty
 * sets and only ever growing them yields the LEAST fixed point.
 *
 * `prepare` (order + queue storage) is separate from `solve` so benchmarks can
 * report analysis time apart from setup. *)
structure SeqLiveness:
sig
  type prepared
  val prepare: LiveProblem.t -> prepared

  (* Returns the result and the number of block evaluations performed. *)
  val solve: prepared -> LiveProblem.result * int

  (* Block order used for the initial queue (successors before predecessors). *)
  val postorder: Cfg.t -> int array
end =
struct

  type prepared = {p: LiveProblem.t, order: int array}

  (* Iterative DFS over successors from every unvisited block, recording
   * postorder. *)
  fun postorder (g: Cfg.t) : int array =
    let
      val n = #n g
      val visited = Array.array (n, false)
      val next_edge = Array.tabulate (n, fn b => Array.sub (#succ_off g, b))
      val order = Array.array (n, 0)
      val count = ref 0
      val stack = Array.array (n, 0)
      fun run root =
        let
          val sp = ref 0
          fun push b = (Array.update (visited, b, true); Array.update (stack, !sp, b); sp := !sp + 1)
          fun loop () =
            if !sp = 0 then ()
            else
              let
                val b = Array.sub (stack, !sp - 1)
                val e = Array.sub (next_edge, b)
              in
                if e >= Array.sub (#succ_off g, b + 1) then
                  ( Array.update (order, !count, b)
                  ; count := !count + 1
                  ; sp := !sp - 1
                  ; loop ()
                  )
                else
                  let
                    val s = Array.sub (#succ_ids g, e)
                  in
                    Array.update (next_edge, b, e + 1);
                    if Array.sub (visited, s) then () else push s;
                    loop ()
                  end
              end
        in
          push root;
          loop ()
        end
      fun roots b = if b >= n then () else ((if Array.sub (visited, b) then () else run b); roots (b + 1))
    in
      roots 0;
      order
    end

  fun prepare (p: LiveProblem.t) : prepared = {p = p, order = postorder (#g p)}

  fun solve ({p, order}: prepared) : LiveProblem.result * int =
    let
      val {g, use, def} = p
      val n = #n g
      val res = LiveProblem.empty_result p
      val {live_in, live_out} = res
      (* circular FIFO of capacity n; each block is in it at most once *)
      val queue = Array.array (Int.max (n, 1), 0)
      val inq = Array.array (n, false)
      val head = ref 0
      val size = ref 0
      fun enqueue b =
        if Array.sub (inq, b) then ()
        else
          ( Array.update (inq, b, true)
          ; Array.update (queue, (!head + !size) mod n, b)
          ; size := !size + 1
          )
      val evals = ref 0
      fun eval b =
        let
          val so = #succ_off g
          val sids = #succ_ids g
          fun gather k =
            if k >= Array.sub (so, b + 1) then ()
            else (BitMatrix.or_row (live_out, b, live_in, Array.sub (sids, k)); gather (k + 1))
          val _ = gather (Array.sub (so, b))
          val changed = BitMatrix.transfer (live_in, b, use, b, live_out, b, def, b)
          val po = #pred_off g
          val pids = #pred_ids g
          fun requeue k =
            if k >= Array.sub (po, b + 1) then ()
            else (enqueue (Array.sub (pids, k)); requeue (k + 1))
        in
          evals := !evals + 1;
          if changed then requeue (Array.sub (po, b)) else ()
        end
      fun loop () =
        if !size = 0 then ()
        else
          let
            val b = Array.sub (queue, !head)
          in
            head := (!head + 1) mod n;
            size := !size - 1;
            Array.update (inq, b, false);
            eval b;
            loop ()
          end
    in
      if n = 0 then (res, 0)
      else (Array.app enqueue order; loop (); (res, !evals))
    end

end