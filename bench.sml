(* Benchmark: sequential baseline vs bulk-synchronous block-parallel vs
 * variable-partitioned.
 *
 * Usage (MaPLe):  ./bench @mpl procs 8 -- <file.cfg> [--chunks C] [--parts K] [--repeat K] [--stale]
 *   --parts K   number of variable slices for the variable-partitioned solver
 *               (default: 4 * procs)
 *   --relabel   renumber variables by first use before the variable-partitioned
 *               solver (see Relabel.sml); the sequential and block-parallel
 *               solvers still use the original numbering
 *   --unit W    slice granularity in 64-bit words (default 8 = one cache line;
 *               use 1 or 2 for inputs with few variables, so they can split
 *               into more slices)
 *   --chunks C  number of contiguous block chunks per round (default: 4 * procs)
 *   --repeat K  timed runs per solver after one warmup run (default 10)
 *   --stale     pessimistic scheduling (see ParLiveness); mainly for sequential
 *               round-count studies
 * Prints analysis-only times (bitsets/order already built) and end-to-end
 * times (parse + bitset build + order + analysis) for both solvers, and
 * verifies the parallel result equals the baseline's. *)

fun die msg = (print (msg ^ "\n"); OS.Process.exit OS.Process.failure)

val procs = Concurrency.numberOfProcessors
val do_relabel = List.exists (fn a => a = "--relabel") (CommandLine.arguments ())

val (file, chunks, parts_opt, unit_w, repeat, stale) =
  let
    fun parse (args, file, ch, pt, un, rep, st) =
      case args of
        [] => (file, ch, pt, un, rep, st)
      | "--chunks" :: c :: rest =>
          (case Int.fromString c of
             SOME x => parse (rest, file, SOME x, pt, un, rep, st)
           | NONE => die "bad --chunks")
      | "--parts" :: c :: rest =>
          (case Int.fromString c of
             SOME x => parse (rest, file, ch, SOME x, un, rep, st)
           | NONE => die "bad --parts")
      | "--repeat" :: k :: rest =>
          (case Int.fromString k of
             SOME x => parse (rest, file, ch, pt, un, x, st)
           | NONE => die "bad --repeat")
      | "--unit" :: c :: rest =>
          (case Int.fromString c of
             SOME x => parse (rest, file, ch, pt, x, rep, st)
           | NONE => die "bad --unit")
      | "--relabel" :: rest => parse (rest, file, ch, pt, un, rep, st)
      | "--stale" :: rest => parse (rest, file, ch, pt, un, rep, true)
      | f :: rest => parse (rest, SOME f, ch, pt, un, rep, st)
  in
    case parse (CommandLine.arguments (), NONE, NONE, NONE, 8, 10, false) of
      (SOME f, ch, pt, un, r, s) =>
        (f, (case ch of SOME c => c | NONE => 4 * procs), (case pt of SOME c => c | NONE => 4 * procs), un, r, s)
    | _ => die "Usage: ./bench <file.cfg> [--chunks C] [--parts K] [--unit W] [--relabel] [--repeat K] [--stale]"
  end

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

val cfg = {chunks = chunks, stale_sim = stale}

val (g, t_parse) = timed (fn () => Cfg.parse_file file handle Cfg.Parse m => die ("parse error: " ^ m))
val (p, t_build) = timed (fn () => LiveProblem.build g)
val (sprep, t_sorder) = timed (fn () => SeqLiveness.prepare p)
val (pprep, t_porder) = timed (fn () => ParLiveness.prepare p)

val _ = print ("file      " ^ file ^ "\n")
val _ = print ("blocks    " ^ Int.toString (Cfg.num_blocks g) ^ "  vars " ^ Int.toString (Cfg.num_vars g)
               ^ "  edges " ^ Int.toString (Cfg.num_edges g) ^ "\n")
val _ = print ("procs     " ^ Int.toString procs ^ "  chunks " ^ Int.toString chunks
               ^ (if stale then "  (stale-sim)" else "") ^ "  repeat " ^ Int.toString repeat ^ "\n")

(* warmup + correctness *)
val (seq_res, seq_evals) = SeqLiveness.solve sprep
val (par_res, par_stats) = ParLiveness.solve cfg pprep
val _ =
  if LiveProblem.equal (seq_res, par_res) then print "check     parallel result == baseline result\n"
  else die "check     MISMATCH between parallel and baseline results"
val _ =
  case LiveProblem.check_equations (p, par_res) of
    NONE => print "check     parallel result satisfies the equations\n"
  | SOME m => die ("check     FAILED: " ^ m)

val seq_times = List.tabulate (repeat, fn _ => #2 (timed (fn () => SeqLiveness.solve sprep)))
val par_times = List.tabulate (repeat, fn _ => #2 (timed (fn () => ParLiveness.solve cfg pprep)))

val ms = mean seq_times
val mp = mean par_times
val _ = print ("seq       analysis mean " ^ secs ms ^ " s  best " ^ secs (best seq_times)
               ^ " s  (" ^ Int.toString seq_evals ^ " evals)\n")
val _ = print ("par       analysis mean " ^ secs mp ^ " s  best " ^ secs (best par_times)
               ^ " s  (" ^ Int.toString (#rounds par_stats) ^ " rounds, "
               ^ Int.toString (#evals par_stats) ^ " evals)\n")
val _ = print ("speedup   " ^ Real.fmt (StringCvt.FIX (SOME 2)) (Time.toReal ms / Time.toReal mp)
               ^ "x (mean seq / mean par)\n")

(* end-to-end: parse + build bitsets + order + analysis *)
val e2e_seq = Time.+ (Time.+ (t_parse, t_build), Time.+ (t_sorder, ms))
val e2e_par = Time.+ (Time.+ (t_parse, t_build), Time.+ (t_porder, mp))
val _ = print ("end2end   seq " ^ secs e2e_seq ^ " s   par " ^ secs e2e_par
               ^ " s   (parse " ^ secs t_parse ^ " + bitsets " ^ secs t_build ^ " + order + analysis)\n")

(* ---- variable-partitioned solver ---- *)
(* with --relabel the variable solver works on a copy of the problem whose
 * variables are renumbered by first use; the renumbering time is counted as
 * part of its setup *)
val ((pv, relabel_ok), t_relabel) =
  timed (fn () =>
    if do_relabel then
      let val (g2, _) = Relabel.relabel g in (LiveProblem.build g2, true) end
    else (p, false))
val (vprep, t_vorder) = timed (fn () => VarLiveness.prepare pv)
val vcfg_par = {parts = parts_opt, unit_words = unit_w}
val vcfg_one = {parts = 1, unit_words = unit_w}
val _ = if relabel_ok then print ("relabel   variables renumbered by first use (" ^ secs t_relabel ^ " s incl. rebuilding bitsets)\n") else ()

val (var_res, var_stats) = VarLiveness.solve vcfg_par vprep
(* A relabelled result cannot be compared bit for bit with the baseline's, but
 * it is exactly right if it satisfies both equations (so it contains the least
 * fixed point) and has the same number of live bits as the baseline (so it
 * cannot contain more). *)
val _ =
  if relabel_ok then
    (if LiveProblem.checksum var_res = LiveProblem.checksum seq_res
     then print "check     variable-partitioned (relabelled) has the same live-bit count as the baseline\n"
     else die "check     MISMATCH: relabelled result has a different live-bit count")
  else if LiveProblem.equal (seq_res, var_res) then print "check     variable-partitioned result == baseline result\n"
  else die "check     MISMATCH between variable-partitioned and baseline results"
val _ =
  case LiveProblem.check_equations (pv, var_res) of
    NONE => print "check     variable-partitioned result satisfies the equations\n"
  | SOME m => die ("check     FAILED: " ^ m)

val one_times = List.tabulate (repeat, fn _ => #2 (timed (fn () => VarLiveness.solve vcfg_one vprep)))
val var_times = List.tabulate (repeat, fn _ => #2 (timed (fn () => VarLiveness.solve vcfg_par vprep)))
val m1 = mean one_times
val mv = mean var_times
val (_, one_stats) = VarLiveness.solve vcfg_one vprep

fun ratio (a: Time.time, b: Time.time) = Real.fmt (StringCvt.FIX (SOME 2)) (Time.toReal a / Time.toReal b)

val _ = print ("seeded    analysis mean " ^ secs m1 ^ " s  best " ^ secs (best one_times)
               ^ " s  (sequential, seeded worklist; " ^ Int.toString (#evals one_stats) ^ " evals)\n")
val _ = print ("var       analysis mean " ^ secs mv ^ " s  best " ^ secs (best var_times)
               ^ " s  (" ^ Int.toString (#parts var_stats) ^ " slices, "
               ^ Int.toString (#evals var_stats) ^ " slice-evals)\n")
val _ = print ("speedup   var vs seq " ^ ratio (ms, mv) ^ "x   var vs seeded-seq " ^ ratio (m1, mv)
               ^ "x   seeded-seq vs seq " ^ ratio (ms, m1) ^ "x\n")
val _ = print ("end2end   var " ^ secs (Time.+ (Time.+ (t_parse, t_build), Time.+ (t_relabel, Time.+ (t_vorder, mv)))) ^ " s\n")
