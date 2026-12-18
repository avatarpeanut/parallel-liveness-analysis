(* Week 1 tests: parsing, the liveness specification, and a small set of
 * example CFGs with known answers. Run with `make test && ./test`.
 *
 * The expected answers for the examples below were computed by two independent
 * methods (an iterative fixed-point solver and a per-variable reachability
 * search), and are re-verified at run time against the equations and the
 * oracle in LivenessSpec. *)

val passed = ref 0
val failed = ref 0

fun check (name: string) (ok: bool) =
  if ok then passed := !passed + 1
  else (failed := !failed + 1; print ("FAIL: " ^ name ^ "\n"))

fun check_msg (name: string) (msg: string option) =
  case msg of
    NONE => check name true
  | SOME m => (check name false; print ("      " ^ m ^ "\n"))

fun lines (ls: string list) : string = String.concatWith "\n" ls ^ "\n"

fun parse_opt (text: string) : Cfg.t option =
  SOME (Cfg.parse_string text)
  handle Cfg.Parse m => (print ("      parse error: " ^ m ^ "\n"); NONE)

fun is_parse_error (text: string) : bool =
  (ignore (Cfg.parse_string text); false) handle Cfg.Parse _ => true

fun int_list (a: int array) : int list = Array.foldr (op ::) [] a

fun range n = List.tabulate (n, fn i => i)


(* ---------------------------------------------------------------------- *)
(* Example CFGs. Format per block: k succs u uses d defs (see SPEC.md).      *)
(* ---------------------------------------------------------------------- *)

type example =
  {name: string, text: string, live_in: int list list, live_out: int list list}

val examples: example list =
  [
  { name = "single_block"
    , text = lines ["1 2", "0 1 0 1 1"]
    , live_in = [[0]]
    , live_out = [[]]
    }
  , { name = "chain"
    , text = lines ["3 2", "1 1 0 1 0", "1 2 1 0 1 1", "0 1 1 0"]
    , live_in = [[], [0], [1]]
    , live_out = [[0], [1], []]
    }
  , { name = "diamond"
    , text = lines ["4 3", "2 1 2 1 0 1 2", "1 3 1 1 1 2", "1 3 0 1 1", "0 2 2 1 0"]
    , live_in = [[0, 1], [1], [2], [1, 2]]
    , live_out = [[1, 2], [1, 2], [1, 2], []]
    }
  , { name = "simple_loop"
    , text = lines ["3 3", "1 1 0 2 0 2", "2 1 2 1 0 1 1", "0 2 1 2 0"]
    , live_in = [[], [0, 2], [1, 2]]
    , live_out = [[0, 2], [0, 1, 2], []]
    }
  , { name = "spurious_loop"
    , text = lines ["3 2", "1 1 0 1 0", "2 1 2 1 0 0", "0 0 0"]
    , live_in = [[], [0], []]
    , live_out = [[0], [0], []]
    }
  , { name = "use_and_def"
    , text = lines ["2 1", "1 1 0 0", "0 1 0 1 0"]
    , live_in = [[0], [0]]
    , live_out = [[0], []]
    }
  , { name = "unreachable_and_isolated"
    , text = lines ["4 3", "1 1 0 1 0", "0 1 0 0", "1 1 1 1 1 2", "0 1 2 0"]
    , live_in = [[], [0], [0, 1], [2]]
    , live_out = [[0], [], [0], []]
    }
  , { name = "no_variables"
    , text = lines ["2 0", "1 1 0 0", "0 0 0"]
    , live_in = [[], []]
    , live_out = [[], []]
    }
  , { name = "empty_cfg"
    , text = lines ["0 0"]
    , live_in = []
    , live_out = []
    }
  , { name = "nested_loops"
    , text = lines ["6 4", "1 1 0 2 0 1", "2 2 5 1 0 1 2", "1 3 1 1 0", "2 2 4 1 2 1 1", "1 1 1 3 1 0", "0 2 0 3 0"]
    , live_in = [[3], [0, 1, 3], [1, 2, 3], [2, 3], [1, 3], [0, 3]]
    , live_out = [[0, 1, 3], [0, 1, 2, 3], [2, 3], [1, 2, 3], [0, 1, 3], []]
    }
  ]

fun preds_consistent (g: Cfg.t) : bool =
  let
    val blocks = range (Cfg.num_blocks g)
    val total_preds =
      List.foldl (fn (b, acc) => acc + List.length (Cfg.preds g b)) 0 blocks
  in
    List.all
      (fn u =>
         List.all (fn v => List.exists (fn x => x = u) (Cfg.preds g v)) (Cfg.succs g u))
      blocks
    andalso total_preds = Cfg.num_edges g
  end

fun lists_sorted_unique (g: Cfg.t) : bool =
  List.all
    (fn b =>
       List.all (fn l => l = Cfg.sort_unique l)
         [Cfg.succs g b, Cfg.preds g b, Cfg.uses g b, Cfg.defs g b])
    (range (Cfg.num_blocks g))

fun test_example ({name, text, live_in, live_out}: example) =
  case parse_opt text of
    NONE => check (name ^ ": parses") false
  | SOME g =>
      let
        val expected = LivenessSpec.solution_of_lists (live_in, live_out)
      in
        check (name ^ ": block count") (Cfg.num_blocks g = List.length live_in);
        check (name ^ ": adjacency lists sorted and duplicate-free") (lists_sorted_unique g);
        check (name ^ ": predecessors are the transpose of successors") (preds_consistent g);
        check (name ^ ": to_string / parse round trip")
          (Cfg.equal (g, Cfg.parse_string (Cfg.to_string g)));
        check_msg (name ^ ": expected answer satisfies the equations")
          (LivenessSpec.check_equations g expected);
        check (name ^ ": oracle matches expected answer")
          (LivenessSpec.equal (LivenessSpec.oracle g, expected))
      end

val _ = List.app test_example examples


(* ---------------------------------------------------------------------- *)
(* Parser details                                                          *)
(* ---------------------------------------------------------------------- *)

(* Comments, blank lines, CRLF, odd spacing; unsorted and duplicated ids. *)
val _ =
  let
    val text =
      "# header comment\r\n" ^ "2 3   # two blocks, three variables\r\n" ^ "\r\n"
      ^ "3 1 1 1   2 2 0   0      # block 0: dup successors, unsorted uses\r\n"
      ^ "0   1 1\t2 0 2 0 \n"
    (* block 1 above: no successors; use {1}; defs listed as "0 2 0 2"? see below *)
  in
    (* Block 1 tokens: "0 1 1 2 0 2 0" -> k=0 | u=1 [1] | d=2 [0,2] | extra 0 *)
    check "normalization text with trailing token is rejected" (is_parse_error text)
  end

val _ =
  let
    val text =
      "# header comment\r\n" ^ "2 3   # two blocks, three variables\r\n" ^ "\r\n"
      ^ "3 1 1 1   2 2 0   0      # block 0: dup successors, unsorted uses\r\n"
      ^ "0   1 1\t2 0 2 \n"
  in
    case parse_opt text of
      NONE => check "normalization: parses" false
    | SOME g =>
        ( check "normalization: n and V" (Cfg.num_blocks g = 2 andalso Cfg.num_vars g = 3)
        ; check "normalization: duplicate successors collapse" (Cfg.succs g 0 = [1])
        ; check "normalization: uses sorted" (Cfg.uses g 0 = [0, 2])
        ; check "normalization: empty defs" (Cfg.defs g 0 = [])
        ; check "normalization: block 1 lists"
            (Cfg.succs g 1 = [] andalso Cfg.uses g 1 = [1] andalso Cfg.defs g 1 = [0, 2])
        ; check "normalization: predecessors" (Cfg.preds g 1 = [0] andalso Cfg.preds g 0 = [])
        ; check "normalization: edge count" (Cfg.num_edges g = 1)
        )
  end

(* Exact CSR arrays for the chain example. *)
val _ =
  case parse_opt (lines ["3 2", "1 1 0 1 0", "1 2 1 0 1 1", "0 1 1 0"]) of
    NONE => check "csr: parses" false
  | SOME g =>
      ( check "csr: succ_off" (int_list (#succ_off g) = [0, 1, 2, 2])
      ; check "csr: succ_ids" (int_list (#succ_ids g) = [1, 2])
      ; check "csr: pred_off" (int_list (#pred_off g) = [0, 0, 1, 2])
      ; check "csr: pred_ids" (int_list (#pred_ids g) = [0, 1])
      ; check "csr: use_off" (int_list (#use_off g) = [0, 0, 1, 2])
      ; check "csr: use_ids" (int_list (#use_ids g) = [0, 1])
      ; check "csr: def_off" (int_list (#def_off g) = [0, 1, 2, 2])
      ; check "csr: def_ids" (int_list (#def_ids g) = [0, 1])
      )

val error_cases: (string * string) list =
  [ ("empty input", "")
  , ("missing variable count", "3")
  , ("truncated block", lines ["2 1", "0 0 0", "0 0"])
  , ("successor out of range", lines ["2 1", "1 2 0 0", "0 0 0"])
  , ("use out of range", lines ["1 1", "0 1 1 0"])
  , ("def out of range", lines ["1 1", "0 0 1 5"])
  , ("negative number", lines ["1 1", "0 0 -1"])
  , ("non-numeric token", lines ["1 1", "0 0 x"])
  , ("malformed number", lines ["1 1", "0 0 0x1"])
  , ("trailing input", lines ["1 1", "0 0 0", "7"])
  , ("count larger than remaining input", lines ["1 1", "5 0 0 0"])
  ]

val _ = List.app (fn (name, text) => check ("parse error: " ^ name) (is_parse_error text))
  error_cases

(* Self-loops and edges to earlier blocks are legal. *)
val _ =
  case parse_opt (lines ["2 1", "2 0 1 0 0", "1 0 0 1 0"]) of
    NONE => check "self-loop: parses" false
  | SOME g =>
      check "self-loop and back edge" (Cfg.succs g 0 = [0, 1] andalso Cfg.preds g 0 = [0, 1])

(* A larger input exercises the parser on long inputs. *)
val _ =
  let
    val n = 20000
    fun block i =
      (if i + 1 < n then "1 " ^ Int.toString (i + 1) else "0") ^ " 1 " ^ Int.toString (i mod 5)
      ^ " 1 " ^ Int.toString ((i + 1) mod 5)
    val text = lines (("" ^ Int.toString n ^ " 5") :: List.tabulate (n, block))
  in
    case parse_opt text of
      NONE => check "large chain: parses" false
    | SOME g =>
        ( check "large chain: sizes" (Cfg.num_blocks g = n andalso Cfg.num_edges g = n - 1)
        ; check "large chain: round trip" (Cfg.equal (g, Cfg.parse_string (Cfg.to_string g)))
        )
  end


(* ---------------------------------------------------------------------- *)
(* Specification: why the equations alone are not enough                   *)
(* ---------------------------------------------------------------------- *)

(* Variable 1 is never used or defined, but because block 1 loops to itself,
 * claiming variable 1 is live around the loop still satisfies both equations.
 * Only the LEAST solution is correct, so checkers must also compare against a
 * trusted answer (the baseline or the oracle). *)
val _ =
  case parse_opt (lines ["3 2", "1 1 0 1 0", "2 1 2 1 0 0", "0 0 0"]) of
    NONE => check "spurious: parses" false
  | SOME g =>
      let
        val spurious =
          LivenessSpec.solution_of_lists ([[1], [0, 1], []], [[0, 1], [0, 1], []])
      in
        check_msg "spurious solution satisfies the equations"
          (LivenessSpec.check_equations g spurious);
        check "spurious solution differs from the least solution"
          (not (LivenessSpec.equal (spurious, LivenessSpec.oracle g)))
      end

(* The equation checker catches genuinely wrong answers. *)
val _ =
  case parse_opt (lines ["3 2", "1 1 0 1 0", "1 2 1 0 1 1", "0 1 1 0"]) of
    NONE => check "checker negatives: parses" false
  | SOME g =>
      let
        val good = LivenessSpec.oracle g
        val missing_var = LivenessSpec.solution_of_lists ([[], [], [1]], [[0], [1], []])
        val wrong_length = LivenessSpec.solution_of_lists ([[], []], [[0], []])
      in
        check_msg "checker accepts the oracle's answer" (LivenessSpec.check_equations g good);
        check "checker rejects a missing live variable"
          (Option.isSome (LivenessSpec.check_equations g missing_var));
        check "checker rejects wrong-length solution"
          (Option.isSome (LivenessSpec.check_equations g wrong_length))
      end


(* ---------------------------------------------------------------------- *)
(* Randomized: the oracle's answer must always satisfy the equations       *)
(* ---------------------------------------------------------------------- *)

val seed = ref 12345
fun rand (m: int) : int =
  (seed := (!seed * 75 + 74) mod 65537; (!seed div 3) mod m)

fun random_cfg_text () : string =
  let
    val n = 1 + rand 8
    val v = rand 6
    fun ids bound = if bound = 0 then [] else List.tabulate (rand 4, fn _ => rand bound)
    fun counted l = List.map Int.toString (List.length l :: l)
    fun block _ =
      String.concatWith " " (counted (ids n) @ counted (ids v) @ counted (ids v))
  in
    lines (String.concatWith " " [Int.toString n, Int.toString v] :: List.tabulate (n, block))
  end

val _ =
  let
    fun trial i =
      case parse_opt (random_cfg_text ()) of
        NONE => check ("random " ^ Int.toString i ^ ": parses") false
      | SOME g =>
          check_msg ("random " ^ Int.toString i ^ ": oracle satisfies the equations")
            (LivenessSpec.check_equations g (LivenessSpec.oracle g))
  in
    List.app trial (range 300)
  end


(* ---------------------------------------------------------------------- *)
(* Week 2: bitsets, the bit-form problem, and the sequential baseline      *)
(* ---------------------------------------------------------------------- *)

(* BitMatrix at word boundaries *)
val _ =
  let
    fun test_bits bits =
      let
        val name = "bitmatrix bits=" ^ Int.toString bits
        val m = BitMatrix.create {rows = 3, bits = bits}
        val picks = List.filter (fn b => b >= 0 andalso b < bits)
                      [0, 1, 62, 63, 64, 65, 127, 128, 129, bits - 1]
        val picks = Cfg.sort_unique picks
        val _ = List.app (fn b => BitMatrix.set (m, 1, b)) picks
        val words = (bits + 63) div 64
      in
        check (name ^ ": words") (#words m = words);
        check (name ^ ": mem true for set bits") (List.all (fn b => BitMatrix.mem (m, 1, b)) picks);
        check (name ^ ": mem false for others")
          (List.all (fn b => List.exists (fn p => p = b) picks orelse not (BitMatrix.mem (m, 1, b)))
             (range bits));
        check (name ^ ": other rows untouched")
          (BitMatrix.row_count (m, 0) = 0 andalso BitMatrix.row_count (m, 2) = 0);
        check (name ^ ": row_to_list") (BitMatrix.row_to_list (m, 1) = picks);
        check (name ^ ": row_count") (BitMatrix.row_count (m, 1) = List.length picks);
        check (name ^ ": total_count") (BitMatrix.total_count m = List.length picks);
        (* or_row *)
        BitMatrix.or_row (m, 2, m, 1);
        check (name ^ ": or_row copies") (BitMatrix.row_to_list (m, 2) = picks);
        check (name ^ ": row_equal") (BitMatrix.row_equal (m, 1, m, 2));
        check (name ^ ": row_equal differs") (not (BitMatrix.row_equal (m, 0, m, 1)) orelse picks = []);
        BitMatrix.clear_row (m, 2);
        check (name ^ ": clear_row") (BitMatrix.row_count (m, 2) = 0);
        (* transfer: dst = use | (out & ~def) *)
        let
          val use = BitMatrix.create {rows = 1, bits = bits}
          val out = BitMatrix.create {rows = 1, bits = bits}
          val def = BitMatrix.create {rows = 1, bits = bits}
          val dst = BitMatrix.create {rows = 1, bits = bits}
          val ids = range bits
          fun in_use b = b mod 5 = 0
          fun in_out b = b mod 3 <> 0
          fun in_def b = b mod 2 = 0
          val _ = List.app (fn b =>
            ( if in_use b then BitMatrix.set (use, 0, b) else ()
            ; if in_out b then BitMatrix.set (out, 0, b) else ()
            ; if in_def b then BitMatrix.set (def, 0, b) else ())) ids
          val expected = List.filter (fn b => in_use b orelse (in_out b andalso not (in_def b))) ids
          val changed1 = BitMatrix.transfer (dst, 0, use, 0, out, 0, def, 0)
          val changed2 = BitMatrix.transfer (dst, 0, use, 0, out, 0, def, 0)
        in
          check (name ^ ": transfer result") (BitMatrix.row_to_list (dst, 0) = expected);
          check (name ^ ": transfer reports change") (changed1 = (expected <> []));
          check (name ^ ": transfer idempotent, reports no change") (not changed2)
        end
      end
  in
    List.app test_bits [1, 2, 63, 64, 65, 127, 128, 129, 200]
  end

(* Problem/baseline helpers *)
fun solve_seq (g: Cfg.t) =
  let
    val p = LiveProblem.build g
    val (r, evals) = SeqLiveness.solve (SeqLiveness.prepare p)
  in
    (p, r, evals)
  end

fun test_seq_example ({name, text, live_in, live_out}: example) =
  case parse_opt text of
    NONE => ()
  | SOME g =>
      let
        val expected = LivenessSpec.solution_of_lists (live_in, live_out)
        val (p, r, _) = solve_seq g
      in
        check (name ^ ": baseline matches expected answer")
          (LivenessSpec.equal (LiveProblem.to_solution r, expected));
        check_msg (name ^ ": baseline satisfies bit equations") (LiveProblem.check_equations (p, r))
      end

val _ = List.app test_seq_example examples

(* postorder is a permutation, and on a DAG successors come first *)
val _ =
  let
    fun test (name, text) =
      case parse_opt text of
        NONE => ()
      | SOME g =>
          let
            val order = SeqLiveness.postorder g
            val n = Cfg.num_blocks g
            val sorted = Cfg.sort_unique (int_list order)
          in
            check (name ^ ": postorder is a permutation") (sorted = range n)
          end
  in
    List.app (fn {name, text, ...} => test (name, text)) examples
  end

(* Eval counts: a chain is solved with one evaluation per block *)
val _ =
  let
    val n = 50
    fun block i =
      if i = n - 1 then "0 1 0 1 0"
      else "1 " ^ Int.toString (i + 1) ^ " 1 0 1 0"
    val text = lines (("" ^ Int.toString n ^ " 1") :: List.tabulate (n, block))
  in
    case parse_opt text of
      NONE => ()
    | SOME g =>
        let
          val (p, r, evals) = solve_seq g
        in
          check "chain: one evaluation per block" (evals = n);
          check "chain: variable 0 live-in everywhere"
            (List.all (fn b => BitMatrix.mem (#live_in r, b, 0)) (range n));
          check_msg "chain: equations" (LiveProblem.check_equations (p, r))
        end
  end

(* Least fixed point: the spurious-loop example must come out empty-ish *)
val _ =
  case List.find (fn {name, ...} => name = "spurious_loop") examples of
    NONE => check "spurious_loop present" false
  | SOME {text, live_in, live_out, ...} =>
      (case parse_opt text of
         NONE => ()
       | SOME g =>
           let
             val (p, r, _) = solve_seq g
             val bad = LivenessSpec.solution_of_lists (live_in, live_out)
           in
             check "spurious_loop: baseline equals the least fixed point"
               (LivenessSpec.equal (LiveProblem.to_solution r, LivenessSpec.oracle g));
             check "spurious_loop: baseline matches expected" (LivenessSpec.equal (LiveProblem.to_solution r, bad))
           end)

(* Randomized: baseline == oracle, on small and on word-crossing sizes *)
fun random_cfg_text_sized (maxn: int) (maxv: int) : string =
  let
    val n = 1 + rand maxn
    val v = rand (maxv + 1)
    fun ids bound = if bound = 0 then [] else List.tabulate (rand 4, fn _ => rand bound)
    fun counted l = List.map Int.toString (List.length l :: l)
    fun block _ =
      String.concatWith " " (counted (ids n) @ counted (ids v) @ counted (ids v))
  in
    lines (String.concatWith " " [Int.toString n, Int.toString v] :: List.tabulate (n, block))
  end

val _ =
  let
    fun trial (maxn, maxv, i) =
      case parse_opt (random_cfg_text_sized maxn maxv) of
        NONE => check ("seq random " ^ Int.toString i ^ ": parses") false
      | SOME g =>
          let
            val (p, r, _) = solve_seq g
            val tag = "seq random(" ^ Int.toString maxn ^ "," ^ Int.toString maxv ^ ") " ^ Int.toString i
          in
            check (tag ^ ": equals oracle")
              (LivenessSpec.equal (LiveProblem.to_solution r, LivenessSpec.oracle g));
            check_msg (tag ^ ": bit equations") (LiveProblem.check_equations (p, r))
          end
  in
    List.app (fn i => trial (8, 6, i)) (range 200);
    List.app (fn i => trial (30, 140, i)) (range 100)
  end

(* The bit equation checker rejects wrong answers (mutation checks) *)
val _ =
  case parse_opt (lines ["3 2", "1 1 0 1 0", "1 2 1 0 1 1", "0 1 1 0"]) of
    NONE => ()
  | SOME g =>
      let
        val (p, r, _) = solve_seq g
        val {live_in, live_out} = r
        val ok = (LiveProblem.check_equations (p, r) = NONE)
        (* add a spurious bit to LIVE_IN *)
        val r1 = {live_in = BitMatrix.create {rows = 3, bits = 2}, live_out = live_out}
        val _ = BitMatrix.or_row (#live_in r1, 0, live_in, 0)
        val _ = BitMatrix.or_row (#live_in r1, 1, live_in, 1)
        val _ = BitMatrix.or_row (#live_in r1, 2, live_in, 2)
        val _ = BitMatrix.set (#live_in r1, 0, 1)
        (* all-empty result is not a fixed point here *)
        val r2 = LiveProblem.empty_result p
      in
        check "mutation: baseline result passes" ok;
        check "mutation: extra live-in bit rejected" (LiveProblem.check_equations (p, r1) <> NONE);
        check "mutation: empty result rejected" (LiveProblem.check_equations (p, r2) <> NONE);
        check "LiveProblem.equal distinguishes" (not (LiveProblem.equal (r, r1)));
        check "LiveProblem.equal reflexive" (LiveProblem.equal (r, r));
        check "checksum counts bits" (LiveProblem.checksum r = BitMatrix.total_count live_in + BitMatrix.total_count live_out)
      end

(* ---------------------------------------------------------------------- *)
(* Week 3: bulk-synchronous block-parallel solver                          *)
(* ---------------------------------------------------------------------- *)

fun solve_par (chunks: int) (stale: bool) (p: LiveProblem.t) =
  ParLiveness.solve {chunks = chunks, stale_sim = stale} (ParLiveness.prepare p)

val _ =
  let
    val configs = [(1, false), (2, false), (3, true), (7, false), (7, true), (100, true), (100, false)]
    fun one (tag, g) =
      let
        val p = LiveProblem.build g
        val (seq_r, _) = SeqLiveness.solve (SeqLiveness.prepare p)
        val oracle = LivenessSpec.oracle g
      in
        List.app
          (fn (c, st) =>
             let
               val (r, {rounds, evals}) = solve_par c st p
               val t = tag ^ " chunks=" ^ Int.toString c ^ (if st then " stale" else "")
             in
               check (t ^ ": par == baseline") (LiveProblem.equal (r, seq_r));
               check (t ^ ": par == oracle") (LivenessSpec.equal (LiveProblem.to_solution r, oracle));
               check_msg (t ^ ": par equations") (LiveProblem.check_equations (p, r));
               check (t ^ ": at least one round, evals = rounds * blocks")
                 (Cfg.num_blocks g = 0 orelse (rounds >= 1 andalso evals = rounds * Cfg.num_blocks g))
             end)
          configs
      end
  in
    List.app (fn {name, text, ...} =>
                case parse_opt text of NONE => () | SOME g => one ("par " ^ name, g)) examples;
    List.app (fn i =>
                case parse_opt (random_cfg_text_sized 8 6) of
                  NONE => () | SOME g => one ("par rand" ^ Int.toString i, g)) (range 100);
    List.app (fn i =>
                case parse_opt (random_cfg_text_sized 40 140) of
                  NONE => () | SOME g => one ("par randwide" ^ Int.toString i, g)) (range 60)
  end

(* A long chain split into many chunks still converges, and the pessimistic
 * schedule needs about one round per chunk to carry a fact along it. *)
val _ =
  let
    val n = 64
    fun block i =
      if i = n - 1 then "0 1 0 0"
      else "1 " ^ Int.toString (i + 1) ^ " 0 0"
    val text = lines (("" ^ Int.toString n ^ " 1") :: List.tabulate (n, block))
  in
    case parse_opt text of
      NONE => ()
    | SOME g =>
        let
          val p = LiveProblem.build g
          val (r1, {rounds = fresh, ...}) = solve_par 8 false p
          val (r2, {rounds = stale, ...}) = solve_par 8 true p
          val (seq_r, _) = SeqLiveness.solve (SeqLiveness.prepare p)
        in
          check "chain64: fresh schedule converges to baseline" (LiveProblem.equal (r1, seq_r));
          check "chain64: stale schedule converges to baseline" (LiveProblem.equal (r2, seq_r));
          check "chain64: sequential order needs few rounds" (fresh <= 2);
          check "chain64: stale schedule needs more rounds than fresh" (stale > fresh)
        end
  end

(* ---------------------------------------------------------------------- *)
(* Week 3b: variable-partitioned solver                                    *)
(* ---------------------------------------------------------------------- *)

val _ =
  let
    (* unit_words = 1 so that even small graphs split into several slices *)
    val configs = [(1, 1), (2, 1), (3, 1), (5, 1), (100, 1), (2, 8), (4, 8)]
    fun one (tag, g) =
      let
        val p = LiveProblem.build g
        val (seq_r, _) = SeqLiveness.solve (SeqLiveness.prepare p)
        val oracle = LivenessSpec.oracle g
        val prep = VarLiveness.prepare p
      in
        List.app
          (fn (k, u) =>
             let
               val (r, {parts, evals}) = VarLiveness.solve {parts = k, unit_words = u} prep
               val t = tag ^ " parts=" ^ Int.toString k ^ " unit=" ^ Int.toString u
             in
               check (t ^ ": var == baseline") (LiveProblem.equal (r, seq_r));
               check (t ^ ": var == oracle") (LivenessSpec.equal (LiveProblem.to_solution r, oracle));
               check_msg (t ^ ": var equations") (LiveProblem.check_equations (p, r));
               check (t ^ ": parts within bounds") (parts >= 1 andalso parts <= Int.max (1, k));
               check (t ^ ": evals nonnegative") (evals >= 0)
             end)
          configs
      end
  in
    List.app (fn {name, text, ...} =>
                case parse_opt text of NONE => () | SOME g => one ("var " ^ name, g)) examples;
    List.app (fn i =>
                case parse_opt (random_cfg_text_sized 8 6) of
                  NONE => () | SOME g => one ("var rand" ^ Int.toString i, g)) (range 100);
    List.app (fn i =>
                case parse_opt (random_cfg_text_sized 40 300) of
                  NONE => () | SOME g => one ("var randwide" ^ Int.toString i, g)) (range 60)
  end

(* seeding is exact and cheaper: on a chain where only the last block uses
 * variable 0, one evaluation per block is needed, and a graph with no uses
 * needs none *)
val _ =
  let
    val n = 30
    fun block i =
      if i = n - 1 then "0 1 0 0" else "1 " ^ Int.toString (i + 1) ^ " 0 0"
    val text = lines (("" ^ Int.toString n ^ " 1") :: List.tabulate (n, block))
    val no_use = lines ["3 2", "1 1 0 1 0", "1 2 0 1 1", "0 0 1 0"]
  in
    (case parse_opt text of
       NONE => ()
     | SOME g =>
         let
           val (_, {evals, ...}) =
             VarLiveness.solve {parts = 1, unit_words = 8} (VarLiveness.prepare (LiveProblem.build g))
         in
           check "seeded chain: one evaluation per block" (evals = n)
         end);
    (case parse_opt no_use of
       NONE => ()
     | SOME g =>
         let
           val (r, {evals, ...}) =
             VarLiveness.solve {parts = 1, unit_words = 8} (VarLiveness.prepare (LiveProblem.build g))
         in
           check "no uses: no evaluations" (evals = 0);
           check "no uses: everything empty" (LiveProblem.checksum r = 0)
         end)
  end

(* ---------------------------------------------------------------------- *)
(* Variable relabelling                                                    *)
(* ---------------------------------------------------------------------- *)

val _ =
  let
    fun one (tag, g) =
      let
        val nv = Cfg.num_vars g
        val (g2, perm) = Relabel.relabel g
        val inv = Array.array (nv, 0)
        val _ = Array.appi (fn (old, nw) => Array.update (inv, nw, old)) perm
        val p2 = LiveProblem.build g2
        val oracle = LivenessSpec.oracle g
      in
        check (tag ^ ": relabel perm is a permutation")
          (Cfg.sort_unique (int_list perm) = range nv);
        check (tag ^ ": relabel keeps the block structure")
          (#succ_ids g2 = #succ_ids g andalso #use_off g2 = #use_off g andalso #def_off g2 = #def_off g);
        List.app
          (fn (k, u) =>
             let
               val (r, _) = VarLiveness.solve {parts = k, unit_words = u} (VarLiveness.prepare p2)
               val back = LiveProblem.to_solution r
               fun unmap sets = Array.tabulate (Array.length sets, fn b => Relabel.unpermute_list inv (Array.sub (sets, b)))
               val mapped = {live_in = unmap (#live_in back), live_out = unmap (#live_out back)}
               val t = tag ^ " relabelled parts=" ^ Int.toString k
             in
               check (t ^ ": mapped back == oracle") (LivenessSpec.equal (mapped, oracle));
               check_msg (t ^ ": equations") (LiveProblem.check_equations (p2, r));
               check (t ^ ": same live-bit count")
                 (LiveProblem.checksum r = LiveProblem.checksum (#1 (SeqLiveness.solve (SeqLiveness.prepare (LiveProblem.build g)))))
             end)
          [(1, 1), (3, 1), (100, 1), (4, 8)]
      end
  in
    List.app (fn {name, text, ...} =>
                case parse_opt text of NONE => () | SOME g => one ("relabel " ^ name, g)) examples;
    List.app (fn i =>
                case parse_opt (random_cfg_text_sized 8 6) of
                  NONE => () | SOME g => one ("relabel rand" ^ Int.toString i, g)) (range 80);
    List.app (fn i =>
                case parse_opt (random_cfg_text_sized 40 300) of
                  NONE => () | SOME g => one ("relabel randwide" ^ Int.toString i, g)) (range 40)
  end

(* ---------------------------------------------------------------------- *)

val _ =
  ( print ("passed " ^ Int.toString (!passed) ^ ", failed " ^ Int.toString (!failed) ^ "\n")
  ; if !failed > 0 then OS.Process.exit OS.Process.failure else ()
  )
