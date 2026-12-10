# Parallel Liveness Analysis: input format and specification (week 1)

## Problem
Given a control-flow graph (CFG) of basic blocks, compute for every block B the
sets `LIVE_IN[B]` and `LIVE_OUT[B]` of variables that may still be read.

* Blocks are numbered `0 .. n-1`; variables are numbered `0 .. V-1`.
* `USE[B]` = variables read in B *before* any write to them in B (upward-exposed uses).
* `DEF[B]` = variables written in B. A variable may be in both `USE` and `DEF`
  (e.g. `x := x + 1`).
* Required output: the **least** solution (iterating from empty sets) of

      OUT[B] = union of IN[S]  over successors S of B
      IN[B]  = USE[B]  union  (OUT[B] - DEF[B])

  The equations alone are not enough: around a loop, a spurious extra variable
  can satisfy them too (see `spurious_loop` in `test.sml`), so results are
  always compared against a trusted answer as well.

## Input file format (`*.cfg`)
Whitespace-separated non-negative integers (by convention one block per line).
`#` starts a comment that runs to the end of the line.

    n V
    k s_1 .. s_k   u t_1 .. t_u   d e_1 .. e_d      (one line per block 0..n-1)

* `k s_1..s_k`: successor count and block ids (each `< n`)
* `u t_1..t_u`: upward-exposed-use count and variable ids (each `< V`)
* `d e_1..e_d`: definition count and variable ids (each `< V`)

Example `2 1 2 1 0 2 3 4` = successors {1,2}, use {0}, defs {3,4}.

Rules: ids within a list may appear in any order and may repeat (the parser
sorts and de-duplicates, so each list is a set); self-loops and back edges are
allowed; blocks with no successors are exits; blocks unreachable from block 0
are still analyzed. Anything else (out-of-range ids, truncated or extra input,
non-numeric or negative tokens) is rejected with `Cfg.Parse`.

## In memory
`Cfg.t` stores successors, predecessors, USE and DEF in CSR form (`*_off`,
`*_ids` arrays), each list sorted ascending. Bitsets (`ceil(V/64)` `Word64`s per
block) will be built from these in week 2.

## Checking (levels from the proposal)
* (a) `LivenessSpec.check_equations` - every block satisfies the equations.
* (b) comparison with the sequential baseline (week 2).
* (c) `LivenessSpec.oracle` - independent per-variable backward reachability.

## Files
`Cfg.sml` parser/data structure, `LivenessSpec.sml` equation checker + oracle,
`test.sml` tests, `main.sml` driver, `examples/*.cfg` example inputs,
`gen_examples.py` regenerates the examples and cross-checks the expected answers
with two independent solvers.