"""Per-category F1 of saved runs on the titles they all share (aggregate scores only).
python3 compare_final.py search|check RUN1 RUN2 ...   (last line: paired bootstrap of RUN2 - RUN3)"""
import csv, json, os, sys
import numpy as np
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import run_experiment as X
w, runs = sys.argv[1], sys.argv[2:]
P = [{int(k): set(v) for k, v in json.load(open(f"{X.RUNS}{r}/pred_{w}.json")).items()} for r in runs]
allr = list(csv.DictReader(open(f"{X.D}eval_{w}.csv")))
def score(rows, p): return X.matrices(rows, {r["id"]: p[int(r["id"])] for r in rows})
rows = [r for r in allr if all(int(r["id"]) in p for p in P)]
print(f"{w}: {len(rows)} shared titles"); print(f"{'':18}" + " ".join(f"{k:>7}" for k in ["mean"] + X.K))
for r, p in zip(runs, P):
    F = X.f1s(*score(rows, p))[0]; print(f"{r:18}" + " ".join(f"{v:7.3f}" for v in [np.nanmean(F)] + list(F)))
both = [r for r in allr if int(r["id"]) in P[1] and int(r["id"]) in P[2]]
Y, A = score(both, P[1]); B = score(both, P[2])[1]
d = np.nanmean(X.f1s(Y, A)[0]) - np.nanmean(X.f1s(Y, B)[0]); l, h = X.boot(Y, A, B)
print(f"{runs[1]} - {runs[2]} on {len(both)} titles: {d:+.4f} ({l:+.3f} to {h:+.3f})")
