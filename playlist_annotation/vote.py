"""Majority vote over saved search runs (aggregate scores only). python3 vote.py RUN1 RUN2 RUN3 ..."""
import csv, json, os, sys
import numpy as np
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import run_experiment as X
runs = sys.argv[1:]; P = [{int(k): set(v) for k, v in json.load(open(f"{X.RUNS}{r}/pred_search.json")).items()} for r in runs]
rows = [r for r in csv.DictReader(open(X.D + "eval_search.csv")) if all(int(r["id"]) in p for p in P)]
def preds(min_votes): return {r["id"]: {k for k in X.K if sum(k in p[int(r["id"])] for p in P) >= min_votes} for r in rows}
need = len(runs) // 2 + 1
Y, V = X.matrices(rows, preds(need)); F, *_ = X.f1s(Y, V)
print(f"vote {'+'.join(runs)} (>= {need} of {len(runs)}), n={len(rows)}: mean F1 {np.nanmean(F):.3f}  " + " ".join(f"{k} {f:.2f}" for k, f in zip(X.K, F)))
for r, p in zip(runs, P):
    S = X.matrices(rows, {q["id"]: p[int(q["id"])] for q in rows})[1]; print(f"  single {r}: {np.nanmean(X.f1s(Y, S)[0]):.3f}")
