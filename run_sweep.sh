#!/bin/bash
# Final benchmark sweep. Usage:
#   ./run_sweep.sh smoke          # one quick run (repeat 1) to check everything works
#   ./run_sweep.sh full           # the real sweep (writes to the terminal; use nohup, see below)
#   ./run_sweep.sh relabel        # same sweep, variable solver on first-use-renumbered variables (--relabel)
# Environment: REPEAT (default 20), BENCH (default ./bench), NUMA (default "numactl --interleave=all")
#
# Run it detached so a dropped connection does not kill it:
#   nohup ./run_sweep.sh full > results3.txt 2>&1 &
#   tail -f results3.txt        # Ctrl-C stops the tail, not the sweep

BENCH=${BENCH:-./bench}
NUMA=${NUMA-"numactl --interleave=all"}
REPEAT=${REPEAT:-20}

EXTRA=""
run() {  # run <input> <procs> <unit>
  local f=$1 p=$2 u=$3
  echo "### $f procs=$p unit=$u"
  $NUMA $BENCH @mpl procs $p -- inputs/$f.cfg --chunks $((2*p)) --parts $((2*p)) --unit $u --repeat $REPEAT $EXTRA
}

echo "# started $(date)   host $(hostname)   repeat $REPEAT   numa '$NUMA'"
uptime

case "$1" in
  smoke)
    REPEAT=1
    run ssa_loops 8 1
    ;;
  full)
    for f in ssa_chain ssa_loops ssa_mixed alloca_mixed_v8192 alloca_mixed_v1024; do
      for p in 1 8 30 60; do run $f $p 1; done
    done
    # extra: coarser slices on the wide input
    for p in 8 30 60; do run alloca_mixed_v8192 $p 8; done
    ;;
  relabel)
    EXTRA="--relabel"
    for f in ssa_chain ssa_loops ssa_mixed alloca_mixed_v8192 alloca_mixed_v1024; do
      for p in 1 8 30 60; do run $f $p 1; done
    done
    ;;
  smoke-relabel)
    REPEAT=1; EXTRA="--relabel"
    run ssa_loops 8 1
    ;;
  *)
    echo "usage: $0 smoke|smoke-relabel|full|relabel"; exit 1 ;;
esac
echo "# finished $(date)"
