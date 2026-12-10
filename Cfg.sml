(* Control-flow graph for liveness analysis, plus a parser for the text format
 * described in SPEC.md.
 *
 * Representation: blocks are numbered 0..n-1 and variables 0..v-1. Successors,
 * predecessors, upward-exposed uses (USE) and definitions (DEF) are all stored
 * in CSR form: for block b, its elements are
 *     ids[off[b]], ids[off[b]+1], ..., ids[off[b+1]-1]
 * and every list is sorted ascending and duplicate-free (a set).
 *
 * This file uses only the SML Basis Library, so it can be tested without any
 * parallel libraries. *)
structure Cfg :>
sig
  exception Parse of string

  type t =
    { n: int
    , v: int
    , succ_off: int array
    , succ_ids: int array
    , pred_off: int array
    , pred_ids: int array
    , use_off: int array
    , use_ids: int array
    , def_off: int array
    , def_ids: int array
    }

  val num_blocks: t -> int
  val num_vars: t -> int
  val num_edges: t -> int

  (* Convenience accessors (allocate a list; meant for tests and small inputs). *)
  val succs: t -> int -> int list
  val preds: t -> int -> int list
  val uses: t -> int -> int list
  val defs: t -> int -> int list

  (* Sort ascending and remove duplicates. *)
  val sort_unique: int list -> int list

  (* Raises Parse with a descriptive message on malformed input. *)
  val parse_string: string -> t
  val parse_file: string -> t

  val to_string: t -> string
  val equal: t * t -> bool
end =
struct

  exception Parse of string

  type t =
    { n: int
    , v: int
    , succ_off: int array
    , succ_ids: int array
    , pred_off: int array
    , pred_ids: int array
    , use_off: int array
    , use_ids: int array
    , def_off: int array
    , def_ids: int array
    }

  fun for (lo, hi) f =
    let fun go i = if i >= hi then () else (f i; go (i + 1))
    in go lo
    end

  fun num_blocks (g: t) = #n g
  fun num_vars (g: t) = #v g
  fun num_edges (g: t) = Array.length (#succ_ids g)

  fun slice_list (off: int array, ids: int array) (b: int) : int list =
    let
      val lo = Array.sub (off, b)
      fun go i acc =
        if i < lo then acc else go (i - 1) (Array.sub (ids, i) :: acc)
    in
      go (Array.sub (off, b + 1) - 1) []
    end

  fun succs (g: t) b = slice_list (#succ_off g, #succ_ids g) b
  fun preds (g: t) b = slice_list (#pred_off g, #pred_ids g) b
  fun uses (g: t) b = slice_list (#use_off g, #use_ids g) b
  fun defs (g: t) b = slice_list (#def_off g, #def_ids g) b


  (* ---------------- sets as sorted lists ---------------- *)

  fun merge ([], ys) = ys
    | merge (xs, []) = xs
    | merge (x :: xs, y :: ys) =
        if x <= y then x :: merge (xs, y :: ys) else y :: merge (x :: xs, ys)

  fun sort_ints (l: int list) : int list =
    case l of
      [] => []
    | [_] => l
    | _ =>
        let
          val half = List.length l div 2
        in
          merge (sort_ints (List.take (l, half)), sort_ints (List.drop (l, half)))
        end

  fun dedup (l: int list) : int list =
    case l of
      x :: (rest as (y :: _)) => if x = y then dedup rest else x :: dedup rest
    | _ => l

  fun sort_unique l = dedup (sort_ints l)


  (* ---------------- CSR construction ---------------- *)

  fun csr_of_lists (ls: int list array) : int array * int array =
    let
      val n = Array.length ls
      val off = Array.array (n + 1, 0)
      val _ = for (0, n) (fn i =>
        Array.update (off, i + 1, Array.sub (off, i) + List.length (Array.sub (ls, i))))
      val data = Array.array (Array.sub (off, n), 0)
      val _ = for (0, n) (fn i =>
        ignore (List.foldl
          (fn (x, j) => (Array.update (data, j, x); j + 1))
          (Array.sub (off, i))
          (Array.sub (ls, i))))
    in
      (off, data)
    end

  (* Build predecessor CSR from successor CSR. Because blocks are visited in
   * increasing order, each predecessor list comes out sorted. *)
  fun transpose (n: int) (off: int array, dst: int array) : int array * int array =
    let
      val m = Array.length dst
      val cnt = Array.array (n + 1, 0)
      val _ = for (0, m) (fn e =>
        let val d = Array.sub (dst, e)
        in Array.update (cnt, d + 1, Array.sub (cnt, d + 1) + 1)
        end)
      val _ = for (0, n) (fn i =>
        Array.update (cnt, i + 1, Array.sub (cnt, i + 1) + Array.sub (cnt, i)))
      val poff = Array.tabulate (n + 1, fn i => Array.sub (cnt, i))
      val next = Array.tabulate (n, fn i => Array.sub (cnt, i))
      val pids = Array.array (m, 0)
      val _ = for (0, n) (fn u =>
        for (Array.sub (off, u), Array.sub (off, u + 1)) (fn e =>
          let
            val d = Array.sub (dst, e)
            val p = Array.sub (next, d)
          in
            Array.update (pids, p, u);
            Array.update (next, d, p + 1)
          end))
    in
      (poff, pids)
    end


  (* ---------------- parsing ---------------- *)

  (* Calls f on every non-negative integer token. Tokens are separated by
   * whitespace; '#' starts a comment running to the end of the line. *)
  fun scan_tokens (s: string) (f: int -> unit) : unit =
    let
      val len = String.size s
      fun skip_line i =
        if i >= len orelse String.sub (s, i) = #"\n" then i else skip_line (i + 1)
      fun number j acc =
        if j < len andalso Char.isDigit (String.sub (s, j)) then
          number (j + 1) (acc * 10 + (Char.ord (String.sub (s, j)) - Char.ord #"0"))
        else
          (j, acc)
      fun go i =
        if i >= len then
          ()
        else
          let
            val c = String.sub (s, i)
          in
            if Char.isSpace c then
              go (i + 1)
            else if c = #"#" then
              go (skip_line i)
            else if Char.isDigit c then
              let
                val (j, value) = number i 0
              in
                if j < len andalso not (Char.isSpace (String.sub (s, j))) then
                  raise Parse ("malformed number at character " ^ Int.toString i)
                else
                  (f value; go j)
              end
            else
              raise Parse
                ("unexpected character '" ^ String.str c ^ "' at character "
                 ^ Int.toString i ^ " (only non-negative integers are allowed)")
          end
    in
      go 0
    end

  fun tokenize (s: string) : int array =
    let
      val count = ref 0
      val _ = scan_tokens s (fn _ => count := !count + 1)
      val toks = Array.array (!count, 0)
      val k = ref 0
      val _ = scan_tokens s (fn x => (Array.update (toks, !k, x); k := !k + 1))
    in
      toks
    end

  fun parse_string (s: string) : t =
    let
      val toks = tokenize s
      val ntok = Array.length toks
      val pos = ref 0

      fun next (what: string) : int =
        if !pos >= ntok then
          raise Parse ("unexpected end of input while reading " ^ what)
        else
          let val x = Array.sub (toks, !pos) in pos := !pos + 1; x end

      val n = next "the number of blocks"
      val v = next "the number of variables"

      (* Read a count-prefixed list of ids that must all be < bound. *)
      fun read_list (what: string) (bound: int) (blk: int) : int list =
        let
          val where_ = " of block " ^ Int.toString blk
          val k = next ("the " ^ what ^ " count" ^ where_)
          fun loop j acc =
            if j >= k then
              acc
            else
              let
                val x = next ("a " ^ what ^ " id" ^ where_)
              in
                if x >= bound then
                  raise Parse
                    (what ^ " id " ^ Int.toString x ^ where_ ^ " is out of range (must be < "
                     ^ Int.toString bound ^ ")")
                else
                  loop (j + 1) (x :: acc)
              end
        in
          sort_unique (loop 0 [])
        end

      val succ_lists = Array.array (n, [])
      val use_lists = Array.array (n, [])
      val def_lists = Array.array (n, [])
      val _ = for (0, n) (fn b =>
        ( Array.update (succ_lists, b, read_list "successor" n b)
        ; Array.update (use_lists, b, read_list "use" v b)
        ; Array.update (def_lists, b, read_list "def" v b)
        ))

      val _ =
        if !pos <> ntok then
          raise Parse
            ("unexpected extra input after block " ^ Int.toString (n - 1) ^ " ("
             ^ Int.toString (ntok - !pos) ^ " extra numbers)")
        else
          ()

      val (succ_off, succ_ids) = csr_of_lists succ_lists
      val (pred_off, pred_ids) = transpose n (succ_off, succ_ids)
      val (use_off, use_ids) = csr_of_lists use_lists
      val (def_off, def_ids) = csr_of_lists def_lists
    in
      { n = n
      , v = v
      , succ_off = succ_off
      , succ_ids = succ_ids
      , pred_off = pred_off
      , pred_ids = pred_ids
      , use_off = use_off
      , use_ids = use_ids
      , def_off = def_off
      , def_ids = def_ids
      }
    end

  fun parse_file (path: string) : t =
    let
      val ins = TextIO.openIn path
      val contents = TextIO.inputAll ins
      val _ = TextIO.closeIn ins
    in
      parse_string contents
    end
    handle IO.Io _ => raise Parse ("cannot read file " ^ path)


  (* ---------------- output ---------------- *)

  fun to_string (g: t) : string =
    let
      fun counted (l: int list) = List.length l :: l
      fun line b =
        String.concatWith " "
          (List.map Int.toString (counted (succs g b) @ counted (uses g b) @ counted (defs g b)))
        ^ "\n"
    in
      String.concat
        (Int.toString (#n g) ^ " " ^ Int.toString (#v g) ^ "\n"
         :: List.tabulate (#n g, line))
    end

  fun arr_eq (a: int array, b: int array) : bool =
    Array.length a = Array.length b
    andalso
    let
      fun go i =
        i >= Array.length a orelse (Array.sub (a, i) = Array.sub (b, i) andalso go (i + 1))
    in
      go 0
    end

  fun equal (g1: t, g2: t) : bool =
    #n g1 = #n g2 andalso #v g1 = #v g2
    andalso arr_eq (#succ_off g1, #succ_off g2)
    andalso arr_eq (#succ_ids g1, #succ_ids g2)
    andalso arr_eq (#pred_off g1, #pred_off g2)
    andalso arr_eq (#pred_ids g1, #pred_ids g2)
    andalso arr_eq (#use_off g1, #use_off g2)
    andalso arr_eq (#use_ids g1, #use_ids g2)
    andalso arr_eq (#def_off g1, #def_off g2)
    andalso arr_eq (#def_ids g1, #def_ids g2)

end