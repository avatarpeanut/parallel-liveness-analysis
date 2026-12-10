(* Benchmark: sequential baseline vs bulk-synchronous block-parallel.
 *
 * Usage (MaPLe):  ./bench @mpl procs 8 -- <file.cfg> [--chunks C] [--repeat K] [--stale]
 *   --chunks C  number of contiguous block chunks per round (default: 4 * procs)
 *   --repeat K  timed runs per solver after one warmup run (default 10)
 *   --stale     pessimistic scheduling (see ParLiveness); mainly for sequential
 *               round-count studies
 * Prints analysis-only times (bitsets/order already built) and end-to-end
 * times (parse + bitset build + order + analysis) for both solvers, and
 * verifies the parallel result equals the baseline's. *)

fun die msg = (print (msg ^ "\n"); OS.Process.exit OS.Process.failure)

val procs = Concurrency.numberOfProcessors

val (file, chunks, repeat, stale) =
  let
    fun parse (args, file, ch, rep, st) =
      case args of
        [] => (file, ch, rep, st)
      | "--chunks" :: c :: rest =>
          (case Int.fromString c of
             SOME x => parse (rest, file, SOME x, rep, st)
           | NONE => die "bad --chunks")
      | "--repeat" :: k :: rest =>
          (case Int.fromString k of
             SOME x => parse (rest, file, ch, x, st)
           | NONE => die "bad --repeat")
      | "--stale" :: rest => parse (rest, file, ch, rep, true)
      | f :: rest => parse (rest, SOME f, ch, rep, st)
  in
    case parse (CommandLine.arguments (), NONE, NONE, 10, false) of
      (SOME f, ch, r, s) => (f, (case ch of SOME c => c | NONE => 4 * procs), r, s)
    | _ => die "Usage: ./bench <file.cfg> [--chunks C] [--repeat K] [--stale]"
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
