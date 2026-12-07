"""Like run_experiment.py (same arguments), but each title comes with its --knn K (default 5) most similar hand-coded SEARCH titles
and their codes. Never the title itself (nor the same normalised title). Use with a prompt that explains the field "exemples"."""
import csv, json, os, re, sys
import numpy as np
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import run_experiment as X
from collections import Counter

pool = [r for r in csv.DictReader(open(X.D + "eval_search.csv")) if all(r[k] != "" for k in X.K)]
norm = lambda s: " ".join(re.sub(r"\s+", " ", s.lower()).split())
def grams(t):
    c = Counter()
    for w in norm(t).split():
        w = f" {w} "
        for n in (2, 3, 4): c.update(w[i:i + n] for i in range(len(w) - n + 1))
    return c
docs = [grams(r["title"]) for r in pool]
df = Counter(g for d in docs for g in d); idf = {g: np.log(len(docs) / c) + 1 for g, c in df.items()}
def vec(c):
    v = {g: (1 + np.log(n)) * idf[g] for g, n in c.items() if g in idf}
    z = np.sqrt(sum(x * x for x in v.values())) or 1.0
    return {g: x / z for g, x in v.items()}
index = {}
for i, d in enumerate(docs):
    for g, x in vec(d).items(): index.setdefault(g, []).append((i, x))
def sims(t):
    s = np.zeros(len(pool))
    for g, x in vec(grams(t)).items():
        for i, y in index[g]: s[i] += x * y
    return s
print(f"examples pool: {len(pool)} fully coded search titles")

def neighbours(r):
    s = sims(r["title"])
    out, seen = [], set()
    for i in np.argsort(-s):
        p = pool[i]
        if s[i] < .15 or len(out) == X.ARGS.knn: break
        if p["title_norm"] == r["title_norm"] or p["id"] == r["id"] or norm(p["title"]) in seen: continue
        seen.add(norm(p["title"])); out.append({"titre": p["title"], "categories": [k for k in X.K if p[k] == "1"]})
    return out

def user_message(batch, artists):
    """The user message for a list of rows (ids 1..n, local to the request); also used by mistral_batch.py."""
    lines = []
    for i, r in enumerate(batch, 1):
        e = {"id": i, "titre": r["title"]}
        if artists and r["artists"] != "[]": e["artistes"] = json.loads(r["artists"])
        n = neighbours(r)
        if n: e["exemples"] = n
        lines.append(json.dumps(e, ensure_ascii=False))
    return "\n".join(lines)

class KNN(X.Runner):
    def label(self, batch, depth=0):
        text, got, n = self.call(user_message(batch, self.a.artists)), {}, {}
        if text:
            try:
                for x in json.loads(text)["labels"]:
                    n[x["id"]] = n.get(x["id"], 0) + 1; got[x["id"]] = {c for c in x["categories"] if c in X.K}
            except (ValueError, KeyError, TypeError): got = {}
        res = {r["id"]: got[i] for i, r in enumerate(batch, 1) if n.get(i) == 1}
        left = [r for r in batch if r["id"] not in res]
        if left:
            with X.lock: self.problems += len(left)
            if depth < 2: res.update(self.label(left, depth + 1) if len(left) < len(batch) else
                                     {k: v for h in (left[:len(left) // 2], left[len(left) // 2:]) if h for k, v in self.label(h, depth + 1).items()})
        return res

if __name__ == "__main__":
    X.Runner = KNN
    if "--knn" not in sys.argv: sys.argv += ["--knn", "5"]      # logged in results.csv
    X.main()
