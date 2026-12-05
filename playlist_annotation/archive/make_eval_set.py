"""One row per distinct title for the experiments: data/annotation/eval_search.csv and eval_check.csv.
Codes: the gold's if the title is in it, else the majority of the round-1 codings (tie = blank, not scored).
artists: up to 5 most frequent artists of the playlist (round 1 only; empty when unknown). Run after build_dev_set.R.
NEVER open eval_check.csv: run_experiment.py reads it and reports scores only."""
import collections, csv, json

D = "data/annotation/"; K = "genre artist period context moment top event person mood".split()
sets = {r["title_norm"]: r["set"] for r in csv.DictReader(open(D + "split.csv"))}
artists = {}
for line in open(D + "deezer_api/round1_tracks.jsonl", errors="replace"):
    r = json.loads(line)
    if r["status"] == "ok":
        artists[r["id"]] = [a for a, _ in collections.Counter(t[2] for t in r["tracks"] if t[2]).most_common(5)]
rows = collections.defaultdict(list)
for r in csv.DictReader(open(D + "dev_set.csv")):
    if r["wave"] != "gold_period_only":
        rows[r["title_norm"]].append(r)
out = {"search": [], "check": []}
for t, rs in rows.items():
    gold = [r for r in rs if r["source"] == "gold"]
    e = {"id": 0, "title": rs[0]["title"].strip(), "title_norm": t, "source": "gold" if gold else "round1",
         "artists": json.dumps(next((artists[r["playlist_id"]] for r in rs if r["playlist_id"] in artists), []), ensure_ascii=False)}
    for k in K:
        c = collections.Counter(r[k] for r in (gold or rs) if r[k] in ("0", "1"))
        e[k] = "" if not c or c["0"] == c["1"] else c.most_common(1)[0][0]
    out[sets[t]].append(e)
for s, es in out.items():
    es.sort(key=lambda e: e["title_norm"])
    for i, e in enumerate(es): e["id"] = i + 1
    with open(f"{D}eval_{s}.csv", "w", newline="") as f:
        w = csv.DictWriter(f, list(es[0])); w.writeheader(); w.writerows(es)
    print(s, len(es), {k: sum(e[k] == "1" for e in es) for k in K}, "| with artists:", sum(e["artists"] != "[]" for e in es))
