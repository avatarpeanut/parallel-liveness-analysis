(* The liveness specification, executable.
 *
 * A solution assigns every block two sets of variables (sorted, duplicate-free
 * int lists). The *required* answer is the LEAST solution of
 *
 *     OUT[B] = union of IN[S] over successors S of B
 *     IN[B]  = USE[B] union (OUT[B] - DEF[B])
 *
 * where USE[B] holds the upward-exposed uses of B (variables read before any
 * write in B).
 *
 * Two independent tools live here:
 *   - check_equations: verifies a candidate satisfies the equations. This is
 *     necessary but NOT sufficient, because a solution containing spurious
 *     variables around a loop can satisfy the equations too (see test.sml).
 *   - oracle: computes the least solution by a per-variable backward
 *     reachability search, which is a different algorithm from the bitset
 *     worklist we will benchmark. Use it to validate results on small graphs. *)
structure LivenessSpec :
sig
  type sets = int list array
  type solution = {live_in: sets, live_out: sets}

  val check_equations: Cfg.t -> solution -> string option  (* NONE = ok *)
  val oracle: Cfg.t -> solution

  val solution_of_lists: int list list * int list list -> solution
  val equal: solution * solution -> bool
  val to_string: solution -> string
end =
struct

  type sets = int list array
  type solution = {live_in: sets, live_out: sets}

  fun for (lo, hi) f =
    let fun go i = if i >= hi then () else (f i; go (i + 1))
    in go lo
    end

  fun union (xs: int list, ys: int list) : int list =
    case (xs, ys) of
      ([], _) => ys
    | (_, []) => xs
    | (x :: xr, y :: yr) =>
        if x = y then x :: union (xr, yr)
        else if x < y then x :: union (xr, ys)
        else y :: union (xs, yr)

  fun diff (xs: int list, ys: int list) : int list =
    case (xs, ys) of
      ([], _) => []
    | (_, []) => xs
    | (x :: xr, y :: yr) =>
        if x = y then diff (xr, yr)
        else if x < y then x :: diff (xr, ys)
        else diff (xs, yr)

  fun set_str (l: int list) : string =
    "{" ^ String.concatWith "," (List.map Int.toString l) ^ "}"

  fun check_equations (g: Cfg.t) ({live_in, live_out}: solution) : string option =
    let
      val n = Cfg.num_blocks g
      fun check b =
        let
          val expected_out =
            List.foldl (fn (s, acc) => union (acc, Array.sub (live_in, s))) []
              (Cfg.succs g b)
          val expected_in =
            union (Cfg.uses g b, diff (Array.sub (live_out, b), Cfg.defs g b))
        in
          if Array.sub (live_out, b) <> expected_out then
            SOME ("block " ^ Int.toString b ^ ": OUT is " ^ set_str (Array.sub (live_out, b))
                  ^ " but the union of its successors' IN is " ^ set_str expected_out)
          else if Array.sub (live_in, b) <> expected_in then
            SOME ("block " ^ Int.toString b ^ ": IN is " ^ set_str (Array.sub (live_in, b))
                  ^ " but USE u (OUT - DEF) is " ^ set_str expected_in)
          else
            NONE
        end
      fun go b =
        if b >= n then NONE
        else
          case check b of
            NONE => go (b + 1)
          | some => some
    in
      if Array.length live_in <> n orelse Array.length live_out <> n then
        SOME "solution arrays do not have one entry per block"
      else
        go 0
    end

  (* For each variable x separately: x is live-in at every block that uses x,
   * and the liveness spreads backward to a predecessor p (making x live-out at
   * p) and on through p (making x live-in at p) unless p defines x. *)
  fun oracle (g: Cfg.t) : solution =
    let
      val n = Cfg.num_blocks g
      val nv = Cfg.num_vars g
      val live_in = Array.array (n, [])
      val live_out = Array.array (n, [])
      val use_sets = Array.tabulate (n, Cfg.uses g)
      val def_sets = Array.tabulate (n, Cfg.defs g)
      fun mem x l = List.exists (fn y => y = x) l

      fun one_var x =
        let
          val lin = Array.array (n, false)
          val lout = Array.array (n, false)
          val stack = ref []
          fun mark_in b =
            if Array.sub (lin, b) then ()
            else (Array.update (lin, b, true); stack := b :: !stack)
          val _ = for (0, n) (fn b =>
            if mem x (Array.sub (use_sets, b)) then mark_in b else ())
          fun drain () =
            case !stack of
              [] => ()
            | b :: rest =>
                ( stack := rest
                ; List.app
                    (fn p =>
                       ( Array.update (lout, p, true)
                       ; if mem x (Array.sub (def_sets, p)) then () else mark_in p
                       ))
                    (Cfg.preds g b)
                ; drain ()
                )
        in
          drain ();
          for (0, n) (fn b =>
            ( if Array.sub (lin, b) then
                Array.update (live_in, b, x :: Array.sub (live_in, b))
              else ()
            ; if Array.sub (lout, b) then
                Array.update (live_out, b, x :: Array.sub (live_out, b))
              else ()
            ))
        end

      (* Variables in descending order, so each list ends up ascending. *)
      fun go x = if x < 0 then () else (one_var x; go (x - 1))
    in
      go (nv - 1);
      {live_in = live_in, live_out = live_out}
    end

  fun solution_of_lists (li, lo) : solution =
    {live_in = Array.fromList li, live_out = Array.fromList lo}

  fun sets_equal (a: sets, b: sets) : bool =
    Array.length a = Array.length b
    andalso
    let
      fun go i =
        i >= Array.length a orelse (Array.sub (a, i) = Array.sub (b, i) andalso go (i + 1))
    in
      go 0
    end

  fun equal ({live_in = i1, live_out = o1}: solution, {live_in = i2, live_out = o2}: solution) =
    sets_equal (i1, i2) andalso sets_equal (o1, o2)

  fun to_string ({live_in, live_out}: solution) : string =
    String.concat
      (List.tabulate (Array.length live_in, fn b =>
         "block " ^ Int.toString b ^ ": IN " ^ set_str (Array.sub (live_in, b))
         ^ "  OUT " ^ set_str (Array.sub (live_out, b)) ^ "\n"))

end