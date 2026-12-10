(* Scaling probe: how well does THIS machine + runtime scale a trivially
 * parallel, memory-bound job (xor-fold over a big array of Word64)?
 * If this also tops out at a few x, the limit is the hardware/runtime,
 * not our liveness algorithms.
 * Usage: ./probe @mpl procs P -- [--mwords M] [--repeat K]   (M = millions of words, default 16 = 128 MB) *)

val procs = Concurrency.numberOfProcessors

fun arg name default =
  let
    fun go (a :: b :: rest) = if a = name then (case Int.fromString b of SOME x => x | NONE => default) else go (b :: rest)
      | go _ = default
  in
    go (CommandLine.arguments ())
  end

val mwords = arg "--mwords" 16
val repeat = arg "--repeat" 10
val n = mwords * 1000000

fun timed f =
  let val t = Timer.startRealTimer ()
      val x = f ()
  in (x, Time.toReal (Timer.checkRealTimer t)) end

val a: Word64.word array = Array.array (n, 0w0)
val _ = ForkJoin.parfor 10000 (0, n) (fn i => Array.update (a, i, Word64.fromInt (i * 2654435761)))

fun par_fold () =
  SeqBasis.reduce 20000 Word64.xorb 0w0 (0, n) (fn i => Array.sub (a, i))

fun seq_fold () =
  let
    fun go (i, acc) = if i >= n then acc else go (i + 1, Word64.xorb (acc, Array.sub (a, i)))
  in
    go (0, 0w0)
  end

fun mean_time f =
  let
    val _ = f ()
    val ts = List.tabulate (repeat, fn _ => #2 (timed f))
  in
    List.foldl (op +) 0.0 ts / Real.fromInt repeat
  end

val (s, ts) = (seq_fold (), mean_time seq_fold)
val (p, tp) = (par_fold (), mean_time par_fold)
fun f4 x = Real.fmt (StringCvt.FIX (SOME 4)) x
val gb = Real.fromInt n * 8.0 / 1.0E9
val _ = print ("procs " ^ Int.toString procs ^ "  array " ^ Int.toString mwords ^ "M words\n")
val _ = print ("results agree: " ^ Bool.toString (s = p) ^ "\n")
val _ = print ("sequential fold  " ^ f4 ts ^ " s  (" ^ Real.fmt (StringCvt.FIX (SOME 2)) (gb / ts) ^ " GB/s)\n")
val _ = print ("parallel fold    " ^ f4 tp ^ " s  (" ^ Real.fmt (StringCvt.FIX (SOME 2)) (gb / tp) ^ " GB/s)\n")
val _ = print ("speedup          " ^ Real.fmt (StringCvt.FIX (SOME 2)) (ts / tp) ^ "x\n")
