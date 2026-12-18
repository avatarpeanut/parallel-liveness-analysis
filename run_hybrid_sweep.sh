#!/bin/bash
# Hybrid-dispatch sweep. Usage (on crunchy, after `make hybrid`):
#   ./run_hybrid_sweep.sh smoke     # one quick run (repeat 1) to check everything works
#   ./run_hybrid_sweep.sh decide    # at 30 procs, one run per input: confirms the dispatcher's
#                                   # pick matches the known winner, and times it against sequential
#   ./run_hybrid_sweep.sh crossover # sweeps --threshold on the two inputs nearest the crossover
#                                   # (alloca_mixed_v1024 and alloca_mixed_v8192), to see where a
#                                   # REAL (not guessed) threshold should sit
# Environment: REPEAT (default 20), HYBRID (default ./hybrid), NUMA (default "numactl --interleave=all")
#
# Run detached so a dropped connection doesn't kill it:
#   nohup ./run_hybrid_sweep.sh decide > results_hybrid.txt 2>&1 &
#   tail -f results_hybrid.txt

HYBRID=${HYBRID:-./hybrid}
NUMA=${NUMA-"numactl --interleave=all"}
REPEAT=${REPEAT:-20}

run() {  # run <input> <procs> [extra args...]
  local f=$1 p=$2; shift 2
  echo "### $f procs=$p $*"
  $NUMA $HYBRID @mpl procs $p -- inputs/$f.cfg --repeat $REPEAT "$@"
}

echo "# started $(date)   host $(hostname)   repeat $REPEAT   numa '$NUMA'"
uptime

case "$1" in
  smoke)
    REPEAT=1
    run ssa_loops 8
    ;;
  decide)
    # one input per known crossover region; confirms dispatch + checks correctness + times it
    for f in alloca_mixed_v1024 alloca_mixed_v8192 ssa_chain ssa_loops ssa_mixed; do
      run $f 30
    done
    ;;
  crossover)
    # these two bracket our guessed threshold (0.010 picks block, 0.082 picks variable);
    # forcing both inputs through BOTH branches at several thresholds shows which side of
    # 0.05 the real crossover is actually on
    for f in alloca_mixed_v1024 alloca_mixed_v8192; do
      for t in 0.01 0.02 0.05 0.08 0.10 0.20; do
        run $f 30 --threshold $t
      done
    done
    ;;
  *)
    echo "usage: $0 smoke|decide|crossover"; exit 1 ;;
esac
echo "# finished $(date)"
