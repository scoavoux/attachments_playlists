"""Take some categories from a second run and the rest from a first run; prints aggregate scores only.
python3 merge_second.py FIRST SECOND cat1,cat2,..."""
import csv, json, os, sys
import numpy as np
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import run_experiment as X
a, b = [{int(k): set(v) for k, v in json.load(open(f"{X.RUNS}{r}/pred_search.json")).items()} for r in sys.argv[1:3]]
cats = set(sys.argv[3].split(","))
rows = [r for r in csv.DictReader(open(X.D + "eval_search.csv")) if int(r["id"]) in a and int(r["id"]) in b]
mix = {r["id"]: (a[int(r["id"])] - cats) | (b[int(r["id"])] & cats) for r in rows}
for n, P in (("first", {r["id"]: a[int(r["id"])] for r in rows}), ("merged", mix)):
    Y, M = X.matrices(rows, P); F, *_ = X.f1s(Y, M)
    print(f"{n:7} n={len(rows)} mean F1 {np.nanmean(F):.3f}  " + " ".join(f"{k} {f:.3f}" for k, f in zip(X.K, F)))
