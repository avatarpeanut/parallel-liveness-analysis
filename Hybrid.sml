(* Hybrid dispatch: pick block-parallel or variable-parallel from the input's
 * shape alone (blocks, variables), before running either solver.
 *
 * Rule, read off our own sweep (30 procs, mean of 20 runs):
 *   vars/block   winner                 example
 *   0.01         block   4.2x           1,024 vars /  98K blocks
 *   0.08         variable 2.8x          8,192 vars /  98K blocks
 *   ~1           variable 3.5-6.1x      17K-29K vars / 20K blocks (more with --relabel)
 * We only have one point below the crossover (0.010) and four above it
 * (0.082 and up), not a curve, so THRESHOLD is a guess placed between them,
 * not a fitted value. A real version would want inputs nearer the boundary.
 *
 * Variable level also only pays for --relabel when it's the one being run
 * (relabelling costs a pass over the program), so the dispatcher relabels
 * only on the branch that uses it. *)
structure Hybrid:
sig
  datatype choice = Block | Variable

  val get_threshold: unit -> real
  val set_threshold: real -> unit  (* lets a benchmark sweep the cutoff without editing source *)

  val choose: Cfg.t -> choice
  val run: Cfg.t -> choice * LiveProblem.result
end =
struct
  datatype choice = Block | Variable

  (* vars/block; see note above. Between the two points we have below the
   * crossover (0.010, block wins) and the lowest point above it (0.082,
   * variable wins) -- not a fitted value. *)
  val threshold = ref 0.05

  fun get_threshold () = !threshold
  fun set_threshold r = threshold := r

  fun choose (g: Cfg.t) : choice =
    let
      val blocks = Cfg.num_blocks g
      val vars = Cfg.num_vars g
      val ratio = Real.fromInt vars / Real.fromInt (Int.max (blocks, 1))
    in
      if ratio < !threshold then Block else Variable
    end

  fun run (g: Cfg.t) : choice * LiveProblem.result =
    case choose g of
      Block =>
        let
          val p = LiveProblem.build g
          val prep = ParLiveness.prepare p
          val procs = Concurrency.numberOfProcessors
          val (res, _) = ParLiveness.solve {chunks = 4 * procs, stale_sim = false} prep
        in
          (Block, res)
        end
    | Variable =>
        let
          val (g2, _) = Relabel.relabel g
          val p = LiveProblem.build g2
          val prep = VarLiveness.prepare p
          val procs = Concurrency.numberOfProcessors
          val (res, _) = VarLiveness.solve {parts = 4 * procs, unit_words = 8} prep
        in
          (Variable, res)
        end
end
