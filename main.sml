(* Driver: parse a CFG, run the sequential baseline, report timings.
 *
 * Usage: ./main <file.cfg> [--repeat K] [--check] [--oracle]
 *   --repeat K  run the analysis K times (default 1); report each time and the mean
 *   --check     verify the result satisfies both dataflow equations
 *   --oracle    also compare against the per-variable reference oracle
 *               (slow; use on small/medium inputs)
 *
 * Times are wall-clock seconds: "setup" = building bitsets + block order,
 * "analysis" = the solver only. *)

fun die msg = (print (msg ^ "\n"); OS.Process.exit OS.Process.failure)

val (file, repeat, do_check, do_oracle) =
  let
    fun parse (args, file, rep, chk, orc) =
      case args of
        [] => (file, rep, chk, orc)
      | "--repeat" :: k :: rest =>
          (case Int.fromString k of
             SOME r => parse (rest, file, r, chk, orc)
           | NONE => die "bad --repeat")
      | "--check" :: rest => parse (rest, file, rep, true, orc)
      | "--oracle" :: rest => parse (rest, file, rep, chk, true)
      | f :: rest => parse (rest, SOME f, rep, chk, orc)
  in
    case parse (CommandLine.arguments (), NONE, 1, false, false) of
      (SOME f, r, c, orc) => (f, r, c, orc)
    | _ => die "Usage: ./main <file.cfg> [--repeat K] [--check] [--oracle]"
  end

fun secs (t: Time.time) = Real.fmt (StringCvt.FIX (SOME 4)) (Time.toReal t)

fun timed f =
  let
    val t = Timer.startRealTimer ()
    val x = f ()
  in
    (x, Timer.checkRealTimer t)
  end

val (g, t_parse) =
  timed (fn () => Cfg.parse_file file handle Cfg.Parse m => die ("parse error: " ^ m))

val _ = print ("blocks    " ^ Int.toString (Cfg.num_blocks g) ^ "\n")
val _ = print ("variables " ^ Int.toString (Cfg.num_vars g) ^ "\n")
val _ = print ("edges     " ^ Int.toString (Cfg.num_edges g) ^ "\n")
val _ = print ("parse     " ^ secs t_parse ^ " s\n")

val (p, t_build) = timed (fn () => LiveProblem.build g)
val (prep, t_prep) = timed (fn () => SeqLiveness.prepare p)
val _ = print ("setup     " ^ secs (Time.+ (t_build, t_prep)) ^ " s (bitsets " ^ secs t_build
               ^ ", order " ^ secs t_prep ^ ")\n")

(* one untimed warmup run, then `repeat` timed runs *)
val _ = SeqLiveness.solve prep

val runs =
  List.tabulate (repeat, fn _ => timed (fn () => SeqLiveness.solve prep))

val _ =
  List.app
    (fn (((_, evals)), t) =>
       print ("analysis  " ^ secs t ^ " s  (" ^ Int.toString evals ^ " block evaluations)\n"))
    runs

val _ =
  if repeat > 1 then
    let
      val total = List.foldl (fn ((_, t), acc) => Time.+ (acc, t)) Time.zeroTime runs
      val mean = Time.fromReal (Time.toReal total / Real.fromInt repeat)
    in
      print ("mean      " ^ secs mean ^ " s over " ^ Int.toString repeat ^ " runs\n")
    end
  else ()

val ((res, _), _) = List.hd runs
val _ = print ("checksum  " ^ Int.toString (LiveProblem.checksum res) ^ " (live bits in IN+OUT)\n")

val _ =
  if do_check then
    (case LiveProblem.check_equations (p, res) of
       NONE => print "check     equations satisfied\n"
     | SOME m => die ("check     FAILED: " ^ m))
  else ()

val _ =
  if do_oracle then
    let
      val (ref_sol, t) = timed (fn () => LivenessSpec.oracle g)
    in
      if LivenessSpec.equal (LiveProblem.to_solution res, ref_sol) then
        print ("oracle    matches (oracle took " ^ secs t ^ " s)\n")
      else die "oracle    MISMATCH"
    end
  else ()