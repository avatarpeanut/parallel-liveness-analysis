(* Renumber variables so that variables first used at nearby program points get
 * nearby numbers. A variable's key is the smallest postorder position of a block
 * that uses it (variables never used go last). Slices of consecutive variables
 * then have live ranges in one region of the program instead of everywhere.
 *
 * This is a pure relabelling: the solution for the relabelled graph is the
 * original solution with variable ids permuted, so correctness is unchanged.
 * `relabel g` returns the new graph and `perm`, where perm.(old) = new. *)
structure Relabel:
sig
  val relabel: Cfg.t -> Cfg.t * int array
  val unpermute_list: int array -> int list -> int list  (* new ids -> old ids, sorted *)
end =
struct
  fun relabel (g: Cfg.t) : Cfg.t * int array =
    let
      val n = #n g
      val v = #v g
      val order = SeqLiveness.postorder g
      val pos = Array.array (n, 0)
      val _ = Array.appi (fn (i, b) => Array.update (pos, b, i)) order
      val inf = n
      val key = Array.array (v, inf)
      val _ =
        Array.appi
          (fn (b, _) =>
             let
               fun go k =
                 if k >= Array.sub (#use_off g, b + 1) then ()
                 else
                   let val x = Array.sub (#use_ids g, k)
                   in
                     if Array.sub (pos, b) < Array.sub (key, x) then Array.update (key, x, Array.sub (pos, b)) else ();
                     go (k + 1)
                   end
             in go (Array.sub (#use_off g, b)) end)
          (Array.array (n, ()))
      (* counting sort of variables by key (stable in old id) *)
      val cnt = Array.array (n + 2, 0)
      val _ = Array.app (fn k => Array.update (cnt, k + 1, Array.sub (cnt, k + 1) + 1)) key
      val _ = let fun go i = if i > n + 1 then () else (Array.update (cnt, i, Array.sub (cnt, i) + Array.sub (cnt, i - 1)); go (i + 1)) in go 1 end
      val perm = Array.array (v, 0)
      val _ = Array.appi (fn (x, k) =>
                  let val p = Array.sub (cnt, k)
                  in Array.update (perm, x, p); Array.update (cnt, k, p + 1) end) key
      fun mapped ids = Array.tabulate (Array.length ids, fn i => Array.sub (perm, Array.sub (ids, i)))
    in
      ( { n = n, v = v
        , succ_off = #succ_off g, succ_ids = #succ_ids g
        , pred_off = #pred_off g, pred_ids = #pred_ids g
        , use_off = #use_off g, use_ids = mapped (#use_ids g)
        , def_off = #def_off g, def_ids = mapped (#def_ids g) }
      , perm )
    end

  fun unpermute_list (inv: int array) (l: int list) : int list =
    Cfg.sort_unique (List.map (fn x => Array.sub (inv, x)) l)
end
