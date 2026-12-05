"""Search / check split of the hand-coded titles (one row per distinct normalised title; run once, then frozen).
search (2/3): errors may be read, prompts are tuned on it. check (1/3): scored only, titles and errors never read."""
import csv, os, random
OUT = "data/annotation/split.csv"
if os.path.exists(OUT):
    raise SystemExit("split already exists: " + OUT)
t = sorted({r["title_norm"] for r in csv.DictReader(open("data/annotation/dev_set.csv")) if r["wave"] != "gold_period_only"})
p = sorted({r["title_norm"] for r in csv.DictReader(open("data/annotation/dev_set.csv"))} - set(t))   # period-only titles
with open(OUT, "w", newline="") as f:
    w = csv.writer(f); w.writerow(["title_norm", "set"])
    for seed, s in ((1, t), (2, p)):
        random.Random(seed).shuffle(s); k = len(s) * 2 // 3
        w.writerows([(x, "search") for x in s[:k]] + [(x, "check") for x in s[k:]])
