# Parallel liveness analysis (MaPLe / SML)

## Build (on any crunchy)

```
tar xzf inputs.tar.gz
tar xzf lib.tar.gz
make test && ./test       # expect: passed 13699, failed 0
make bench                # block-parallel vs variable-partitioned vs sequential
make hybrid                # picks one solver per input from its block/variable ratio
```

## Run one input

```
./bench @mpl procs 30 -- inputs/ssa_mixed.cfg --repeat 20
./hybrid @mpl procs 30 -- inputs/ssa_mixed.cfg --repeat 20
```

## Full sweep

```
nohup ./run_sweep.sh full > results3.txt 2>&1 &
nohup ./run_sweep.sh relabel > results4.txt 2>&1 &
nohup ./run_hybrid_sweep.sh decide > results_hybrid.txt 2>&1 &
```

Check progress: `tail -n 3 results3.txt` (done when the last line is `# finished ...`).

## Tables and figures

```
python3 parse_results.py results3.txt out --relabeled results4.txt --procs 30
```

Output goes to `out/`.