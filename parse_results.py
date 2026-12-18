#!/usr/bin/env python3
"""Usage: parse_results.py results.txt OUTDIR [--relabeled results_relabel.txt] [--probe probe.txt] [--procs 30]
Writes results.csv, table_means.md, table_inputs.md, table_relabel.md and plain matplotlib figures fig1..fig8."""
import re, sys, os, csv, statistics
from collections import defaultdict
import matplotlib; matplotlib.use("Agg")
import matplotlib.pyplot as plt

INPUTS = ["ssa_chain", "ssa_loops", "ssa_mixed", "alloca_mixed_v8192", "alloca_mixed_v1024"]
PROCS = [1, 8, 30, 60]
PROBE = {1: 0.72, 8: 6.30, 30: 7.87, 60: 4.55}     # machine-ceiling probe, used when --probe is not given

def parse(path):
    rows, cur = [], None
    pats = [(r"procs\s+\d+\s+chunks (\d+)\s+repeat (\d+)", ("chunks", "repeat"), int),
            (r"blocks\s+(\d+)\s+vars (\d+)\s+edges (\d+)", ("blocks", "vars", "edges"), int),
            (r"seq\s+analysis mean ([\d.]+) s\s+best ([\d.]+) s\s+\((\d+) evals\)", ("seq_mean", "seq_best", "seq_evals"), float),
            (r"par\s+analysis mean ([\d.]+) s\s+best ([\d.]+) s\s+\((\d+) rounds, (\d+) evals\)", ("par_mean", "par_best", "par_rounds", "par_evals"), float),
            (r"seeded\s+analysis mean ([\d.]+) s\s+best ([\d.]+) s.*?(\d+) evals", ("seeded_mean", "seeded_best", "seeded_evals"), float),
            (r"var\s+analysis mean ([\d.]+) s\s+best ([\d.]+) s\s+\((\d+) slices, (\d+) slice-evals\)", ("var_mean", "var_best", "var_slices", "var_evals"), float),
            (r"end2end\s+seq [\d.]+ s\s+par [\d.]+ s\s+\(parse ([\d.]+) \+ bitsets ([\d.]+)", ("parse", "bitsets"), float)]
    for line in open(path):
        m = re.match(r"### (\S+?)(?:\.cfg)? procs=(\d+)(?: unit=(\d+))?", line)
        if m:
            cur = dict(input=os.path.basename(m[1]), procs=int(m[2]), unit=int(m[3] or 1)); rows.append(cur); continue
        if cur is None: continue
        if "MISMATCH" in line or "FAILED" in line: cur["bad"] = True
        for pat, keys, cast in pats:
            m = re.match(pat, line)
            if m:
                for k, v in zip(keys, m.groups()):
                    cur[k] = int(v) if k in ("chunks", "repeat", "blocks", "vars", "edges", "par_rounds", "par_evals", "seq_evals", "seeded_evals", "var_slices", "var_evals") else float(v)
                break
    for r in rows:
        for k in ("par", "var"):
            if k + "_mean" in r: r[k + "_speedup"] = r["seq_mean"] / r[k + "_mean"]
        if "par_evals" in r: r["par_work"] = r["par_evals"] / r["seq_evals"]
        if "var_evals" in r and "seeded_evals" in r: r["var_work"] = r["var_evals"] / r["seeded_evals"]
    return [r for r in rows if "seq_mean" in r]

def parse_probe(path):
    out, p = {}, None
    for line in open(path):
        m = re.match(r"procs (\d+)\s+array", line); p = int(m[1]) if m else p
        m = re.match(r"speedup\s+([\d.]+)x", line)
        if m and p is not None: out[p] = float(m[1])
    return out

def save(fig, out, name):
    fig.tight_layout(); fig.savefig(os.path.join(out, name)); plt.close(fig); print("wrote", name)

def lines(out, name, series, ylabel, title="", log=False, ref=None):
    fig, ax = plt.subplots()
    for lab, (xs, ys) in series.items(): ax.plot(xs, ys, marker="o", label=lab)
    ax.set_xscale("log"); ax.set_xticks(PROCS); ax.set_xticklabels(PROCS); ax.minorticks_off()
    if log: ax.set_yscale("log")
    if ref is not None: ax.axhline(ref, ls="--", color="gray")
    ax.set_xlabel("processors"); ax.set_ylabel(ylabel); ax.set_title(title); ax.legend()
    save(fig, out, name)

def bars(out, name, labels, series, ylabel, title=""):
    fig, ax = plt.subplots(); w = 0.8 / len(series)
    for j, (lab, vals) in enumerate(series):
        b = ax.bar([i + (j - (len(series) - 1) / 2) * w for i in range(len(labels))], vals, w, label=lab)
        ax.bar_label(b, fmt="%.1f")
    ax.set_xticks(range(len(labels))); ax.set_xticklabels(labels); ax.set_ylabel(ylabel); ax.set_title(title); ax.legend()
    save(fig, out, name)

def md_table(path, header, rows):
    open(path, "w").write("\n".join(["| " + " | ".join(header) + " |", "|" + "---|" * len(header)] + ["| " + " | ".join(map(str, r)) + " |" for r in rows]) + "\n")

def main():
    a = sys.argv[1:]
    if len(a) < 2: print(__doc__); sys.exit(1)
    arg = lambda f: a[a.index(f) + 1] if f in a else None
    path, out, focus = a[0], a[1], int(arg("--procs") or 30)
    os.makedirs(out, exist_ok=True)
    rows = parse(path)
    bad = [(r["input"], r["procs"]) for r in rows if r.get("bad")]
    if bad: print("WARNING: failed checks in", bad)

    cols = ["input", "procs", "unit", "blocks", "vars", "chunks", "repeat", "seq_mean", "par_mean", "par_rounds", "par_speedup",
            "var_mean", "var_slices", "var_speedup", "parse", "bitsets"]
    with open(os.path.join(out, "results.csv"), "w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=cols, extrasaction="ignore"); w.writeheader(); w.writerows(rows)
    nan = float("nan")
    md_table(os.path.join(out, "table_means.md"), ["input", "procs", "seq (s)", "block (s)", "speedup", "variable (s)", "speedup"],
             [(r["input"] + ("" if r["unit"] == 1 else " (unit=%d)" % r["unit"]), r["procs"], "%.3f" % r["seq_mean"], "%.3f" % r.get("par_mean", nan),
               "%.2fx" % r.get("par_speedup", nan), "%.3f" % r.get("var_mean", nan), "%.2fx" % r.get("var_speedup", nan)) for r in rows])
    first = {}
    for r in rows: first.setdefault(r["input"], r)
    md_table(os.path.join(out, "table_inputs.md"), ["input", "blocks", "variables", "edges"],
             [(n, *("{:,}".format(first[n].get(k, 0)) for k in ("blocks", "vars", "edges"))) for n in INPUTS if n in first])

    by = defaultdict(dict)
    for r in rows:
        if r["unit"] == 1 and r["input"] in INPUTS: by[r["input"]][r["procs"]] = r
    def series(key):
        return {n: ([p for p in PROCS if key in by[n].get(p, {})], [by[n][p][key] for p in PROCS if key in by[n].get(p, {})]) for n in INPUTS if n in by}
    names = [n for n in INPUTS if focus in by.get(n, {})]
    ok = lambda s: {k: v for k, v in s.items() if v[0]}

    for k, t in (("par", "Block-parallel"), ("var", "Variable-partitioned")):
        lines(out, "fig1_speedup_%s.png" % k, ok(series(k + "_speedup")), "speedup (x)", t, ref=1)
    bars(out, "fig2_head_to_head.png", names, [("block", [by[n][focus]["par_speedup"] for n in names]),
         ("variable", [by[n][focus]["var_speedup"] for n in names])], "speedup (x)", "%d processors" % focus)

    probe = parse_probe(arg("--probe")) if arg("--probe") else PROBE
    med = {k: [statistics.median([by[n][p][k + "_speedup"] for n in by if k + "_speedup" in by[n].get(p, {})]) for p in PROCS] for k in ("par", "var")}
    lines(out, "fig3_machine_ceiling.png", {"machine ceiling": (PROCS, [probe.get(p, nan) for p in PROCS]),
          "block (median)": (PROCS, med["par"]), "variable (median)": (PROCS, med["var"])}, "speedup (x)")
    lines(out, "fig4_rounds.png", ok(series("par_rounds")), "rounds", "Block-parallel rounds")
    fig, axes = plt.subplots(1, 2, sharey=True)
    for ax, k, t in zip(axes, ("par_work", "var_work"), ("Block", "Variable")):
        for n, (xs, ys) in ok(series(k)).items(): ax.plot(xs, ys, marker="o", label=n)
        ax.set_xscale("log"); ax.set_yscale("log"); ax.set_xticks(PROCS); ax.set_xticklabels(PROCS); ax.set_title(t); ax.set_xlabel("processors")
    axes[0].set_ylabel("work / sequential"); axes[1].legend(); save(fig, out, "fig5_work_inflation.png")

    ne = [n for n in names if "parse" in by[n][focus]]
    if ne:
        fig, ax = plt.subplots(); left = [0] * len(ne)
        for lab, vals in (("read file", [by[n][focus]["parse"] for n in ne]), ("bitsets", [by[n][focus]["bitsets"] for n in ne]),
                          ("analysis", [by[n][focus]["var_mean"] for n in ne])):
            ax.barh(ne, vals, left=left, label=lab); left = [l + v for l, v in zip(left, vals)]
        ax.set_xlabel("seconds"); ax.legend(); save(fig, out, "fig6_end_to_end.png")

    wide = {(r["procs"], r["unit"]): r for r in rows if r["input"] == "alloca_mixed_v8192" and "var_mean" in r}
    ps = sorted({p for p, u in wide if u == 8 and (p, 1) in wide})
    if ps:
        bars(out, "fig7_slice_granularity.png", [str(p) for p in ps], [("unit 1", [wide[p, 1]["var_speedup"] for p in ps]),
             ("unit 8", [wide[p, 8]["var_speedup"] for p in ps])], "speedup (x)", "8192 variables, by processors")

    if arg("--relabeled"):
        rel = defaultdict(dict)
        for r in parse(arg("--relabeled")):
            if r["unit"] == 1 and r["input"] in INPUTS: rel[r["input"]][r["procs"]] = r
        nr = [n for n in names if focus in rel.get(n, {})]
        bars(out, "fig8_relabel.png", nr, [("block", [by[n][focus]["par_speedup"] for n in nr]), ("variable", [by[n][focus]["var_speedup"] for n in nr]),
             ("variable, renumbered", [rel[n][focus]["var_speedup"] for n in nr])], "speedup (x)", "%d processors" % focus)
        md_table(os.path.join(out, "table_relabel.md"), ["input", "procs", "var (s)", "speedup", "renumbered (s)", "speedup"],
                 [(n, p, "%.3f" % by[n][p]["var_mean"], "%.2fx" % by[n][p]["var_speedup"], "%.3f" % rel[n][p]["var_mean"], "%.2fx" % rel[n][p]["var_speedup"])
                  for n in INPUTS for p in PROCS if p in by.get(n, {}) and p in rel.get(n, {})])

main()