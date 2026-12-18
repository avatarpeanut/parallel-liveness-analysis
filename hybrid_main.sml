(* Hybrid dispatch benchmark: look at blocks/vars, pick ONE solver (block- or
 * variable-parallel, see Hybrid.sml), and compare it against the sequential
 * baseline. This does not run both parallel solvers and keep the faster one
 * at runtime -- it decides from the input's shape alone, before running
 * either, which is the thing being tested: can a cheap static look decide as
 * well as actually racing both?
 *
 * Usage (MaPLe):  ./hybrid @mpl procs 8 -- <file.cfg> [--repeat K] [--chunks C]
 *                 [--parts K] [--unit W] [--threshold R]
 *   --repeat K     timed runs after one warmup run (default 10)
 *   --chunks C     chunks for the block-parallel branch (default 4*procs)
 *   --parts K      slices for the variable-parallel branch (default 4*procs)
 *   --unit W       slice granularity in 64-bit words (default 8)
 *   --threshold R  override Hybrid's vars/block cutoff for this run, so the
 *                  crossover can be swept without editing the source *)

fun die msg = (print (msg ^ "\n"); OS.Process.exit OS.Process.failure)

val procs = Concurrency.numberOfProcessors

val (file, repeat, chunks_opt, parts_opt, unit_w, threshold_opt) =
  let
    fun parse (args, file, rep, ch, pt, un, th) =
      case args of
        [] => (file, rep, ch, pt, un, th)
      | "--repeat" :: k :: rest =>
          (case Int.fromString k of
             SOME x => parse (rest, file, x, ch, pt, un, th)
           | NONE => die "bad --repeat")
      | "--chunks" :: c :: rest =>
          (case Int.fromString c of
             SOME x => parse (rest, file, rep, SOME x, pt, un, th)
           | NONE => die "bad --chunks")
      | "--parts" :: c :: rest =>
          (case Int.fromString c of
             SOME x => parse (rest, file, rep, ch, SOME x, un, th)
           | NONE => die "bad --parts")
      | "--unit" :: c :: rest =>
          (case Int.fromString c of
             SOME x => parse (rest, file, rep, ch, pt, x, th)
           | NONE => die "bad --unit")
      | "--threshold" :: r :: rest =>
          (case Real.fromString r of
             SOME x => parse (rest, file, rep, ch, pt, un, SOME x)
           | NONE => die "bad --threshold")
      | f :: rest => parse (rest, SOME f, rep, ch, pt, un, th)
  in
    case parse (CommandLine.arguments (), NONE, 10, NONE, NONE, 8, NONE) of
      (SOME f, rep, ch, pt, un, th) => (f, rep, ch, pt, un, th)
    | _ => die "Usage: ./hybrid <file.cfg> [--repeat K] [--chunks C] [--parts K] [--unit W] [--threshold R]"
  end

val chunks = case chunks_opt of SOME c => c | NONE => 4 * procs
val parts = case parts_opt of SOME p => p | NONE => 4 * procs
val _ = case threshold_opt of SOME r => Hybrid.set_threshold r | NONE => ()

fun secs (t: Time.time) = Real.fmt (StringCvt.FIX (SOME 4)) (Time.toReal t)

fun timed f =
  let
    val t = Timer.startRealTimer ()
    val x = f ()
  in
    (x, Timer.checkRealTimer t)
  end

fun mean (ts: Time.time list) =
  Time.fromReal (Time.toReal (List.foldl Time.+ Time.zeroTime ts) / Real.fromInt (List.length ts))

fun best (ts: Time.time list) =
  List.foldl (fn (t, b) => if Time.< (t, b) then t else b) (List.hd ts) ts

(* ---- parse + decide ---- *)

val (g, t_parse) = timed (fn () => Cfg.parse_file file handle Cfg.Parse m => die ("parse error: " ^ m))
val blocks = Cfg.num_blocks g
val vars = Cfg.num_vars g
val ratio = Real.fromInt vars / Real.fromInt (Int.max (blocks, 1))
val choice = Hybrid.choose g
val choice_name = case choice of Hybrid.Block => "block" | Hybrid.Variable => "variable"

val _ = print ("file      " ^ file ^ "\n")
val _ = print ("blocks    " ^ Int.toString blocks ^ "  vars " ^ Int.toString vars
               ^ "  ratio " ^ Real.fmt (StringCvt.FIX (SOME 3)) ratio ^ "\n")
val _ = print ("procs     " ^ Int.toString procs ^ "  repeat " ^ Int.toString repeat ^ "\n")
val _ = print ("decision  " ^ choice_name ^ " (threshold "
               ^ Real.fmt (StringCvt.FIX (SOME 3)) (Hybrid.get_threshold ()) ^ ")\n")

(* ---- sequential baseline, for correctness + speedup ---- *)

val (p, t_build) = timed (fn () => LiveProblem.build g)
val (sprep, t_sorder) = timed (fn () => SeqLiveness.prepare p)
val (seq_res, _) = SeqLiveness.solve sprep
val seq_times = List.tabulate (repeat, fn _ => #2 (timed (fn () => SeqLiveness.solve sprep)))
val ms = mean seq_times

(* ---- run only the chosen branch ---- *)

val (hres, t_setup, hyb_times, hyb_evals_desc) =
  case choice of
    Hybrid.Block =>
      let
        val (hprep, t_hsetup) = timed (fn () => ParLiveness.prepare p)
        val cfg = {chunks = chunks, stale_sim = false}
        val (res0, stats0) = ParLiveness.solve cfg hprep
        val times = List.tabulate (repeat, fn _ => #2 (timed (fn () => ParLiveness.solve cfg hprep)))
        val desc = Int.toString (#rounds stats0) ^ " rounds, " ^ Int.toString (#evals stats0) ^ " evals"
      in
        (res0, t_hsetup, times, desc)
      end
  | Hybrid.Variable =>
      let
        val ((g2, _), t_relabel) = timed (fn () => Relabel.relabel g)
        val (p2, t_build2) = timed (fn () => LiveProblem.build g2)
        val (hprep, t_vorder) = timed (fn () => VarLiveness.prepare p2)
        val cfg = {parts = parts, unit_words = unit_w}
        val (res0, stats0) = VarLiveness.solve cfg hprep
        val times = List.tabulate (repeat, fn _ => #2 (timed (fn () => VarLiveness.solve cfg hprep)))
        val setup = Time.+ (t_relabel, Time.+ (t_build2, t_vorder))
        val desc = Int.toString (#parts stats0) ^ " slices, " ^ Int.toString (#evals stats0) ^ " slice-evals"
      in
        (res0, setup, times, desc)
      end

val mh = mean hyb_times

(* Correctness: the variable branch runs on a relabelled copy, so compare by
 * live-bit checksum (exact iff both satisfy the equations and have the same
 * count); the block branch runs on the original numbering, so compare the
 * results directly. *)
val _ =
  case choice of
    Hybrid.Block =>
      if LiveProblem.equal (seq_res, hres) then print "check     chosen solver result == baseline result\n"
      else die "check     MISMATCH between chosen solver and baseline"
  | Hybrid.Variable =>
      if LiveProblem.checksum hres = LiveProblem.checksum seq_res then
        print "check     chosen solver (relabelled) has the same live-bit count as the baseline\n"
      else die "check     MISMATCH: relabelled result has a different live-bit count"

val _ = print ("seq       analysis mean " ^ secs ms ^ " s  best " ^ secs (best seq_times) ^ " s\n")
val _ = print ("hybrid    analysis mean " ^ secs mh ^ " s  best " ^ secs (best hyb_times)
               ^ " s  (" ^ choice_name ^ ", " ^ hyb_evals_desc ^ ")\n")
val _ = print ("speedup   " ^ Real.fmt (StringCvt.FIX (SOME 2)) (Time.toReal ms / Time.toReal mh)
               ^ "x (mean seq / mean hybrid)\n")

val e2e_seq = Time.+ (Time.+ (t_parse, t_build), Time.+ (t_sorder, ms))
val e2e_hyb = Time.+ (Time.+ (t_parse, t_setup), mh)
val _ = print ("end2end   seq " ^ secs e2e_seq ^ " s   hybrid " ^ secs e2e_hyb ^ " s\n")
