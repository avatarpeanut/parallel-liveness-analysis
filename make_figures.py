import csv, os, sys
import matplotlib; matplotlib.use("Agg")
import matplotlib.pyplot as plt

src = sys.argv[1] if len(sys.argv) > 1 else "out"
out = os.path.join(src, "plain"); os.makedirs(out, exist_ok=True)
ORDER = ["ssa_chain", "ssa_loops", "ssa_mixed", "alloca_mixed_v8192", "alloca_mixed_v1024"]
NAMES = ["ssa_chain", "ssa_loops", "ssa_mixed", "8192 vars", "1024 vars"]

def grouped(labels, series, fname, ylabel="speedup (x)"):
    fig, ax = plt.subplots()
    n, w = len(series), 0.8 / len(series)
    for j, (lab, vals) in enumerate(series):
        xs = [i + (j - (n - 1) / 2) * w for i in range(len(labels))]
        bars = ax.bar(xs, vals, w, label=lab)
        ax.bar_label(bars, fmt="%.1f")
    ax.set_xticks(range(len(labels))); ax.set_xticklabels(labels)
    ax.set_ylabel(ylabel); ax.legend()
    fig.savefig(os.path.join(out, fname)); plt.close(fig)

grouped(["split by blocks", "split by variables"],
        [("default memory", [1.28, 3.38]), ("memory spread out", [4.40, 7.43])], "fig9_numa_plain.png")

rows = {(r["input"], r["procs"]): r for r in csv.DictReader(open(os.path.join(src, "results.csv"))) if r["unit"] in ("1", "")}
g = lambda n, k: float(rows[(n, "30")][k])
grouped(NAMES, [("split by blocks", [g(n, "par_speedup") for n in ORDER]),
                ("split by variables", [g(n, "var_speedup") for n in ORDER])], "fig2_head_to_head_plain.png")

ren = {}
for line in open(os.path.join(src, "table_relabel.md")):
    c = [x.strip() for x in line.strip().strip("|").split("|")]
    if len(c) == 6 and c[1] == "30": ren[c[0]] = float(c[5].rstrip("x"))
grouped(NAMES, [("split by variables", [g(n, "var_speedup") for n in ORDER]),
                ("+ renumbered", [ren[n] for n in ORDER])], "fig8_relabel_plain.png")
print("wrote", out)