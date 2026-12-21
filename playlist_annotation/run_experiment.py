"""Run one annotation strategy on the hand-coded titles and score it.

  python3 playlist_annotation/run_experiment.py NAME --model M --prompt FILE [--batch 25] [--effort none|low|medium|high]
          [--artists] [--n 300] [--rep 1] [--compare OTHER_NAME] [--set search|check|SET] [--offline] [--force]

Default: the SEARCH set; writes runs/NAME/pred_search.json, runs/NAME/errors.csv (to read) and adds a line to runs/results.csv.
--set check (or --check): the held-back set; prints and logs SCORES ONLY (runs/check_log.csv). Never read its titles, errors or answers.
--set SET: any other eval_SET.csv (the validation set); no errors file, as for check.
--offline: answers from the cache only, no API key and no network (to reproduce a run); titles not in the cache stay unanswered.
--force: overwrite runs/NAME/pred_SET.json (refused otherwise, so a run is never lost by reusing its name).
In pred_SET.json, titles the model did not answer (after two retries) are null, not missing.
--compare: paired bootstrap of the difference in mean F1 with another run on the same set.
--n: a fixed random subset of the search titles, for cheap first looks.
Answers are cached (runs/cache.sqlite): the same call is never paid twice. The run refuses to start, and stops, when the total
spent on the key reaches --budget (default $60; the key itself is capped at $70).
Titles quoted in the prompt between « » are examples: they are left out of the scores.
Key: OPENROUTER_API_KEY in the environment (e.g. an Onyxia secret), else in ~/.Renviron (never printed)."""
import argparse, concurrent.futures as cf, csv, hashlib, json, os, random, re, sqlite3, sys, threading, time, urllib.error, urllib.request
import numpy as np

D = "data/annotation/"; RUNS = D + "runs/"; K = "genre artist period context moment top event person mood".split()
URL = "https://openrouter.ai/api/v1/"
SCHEMA = {"type": "json_schema", "json_schema": {"name": "labels", "strict": True, "schema": {
    "type": "object", "additionalProperties": False, "required": ["labels"], "properties": {"labels": {"type": "array", "items": {
        "type": "object", "additionalProperties": False, "required": ["id", "categories"], "properties": {
            "id": {"type": "integer"}, "categories": {"type": "array", "items": {"type": "string", "enum": K}}}}}}}}}

def env_key(name):
    """An API key: the environment first (Onyxia secrets, or an exported variable), then ~/.Renviron (the last
    definition wins, as in R; a value is quoted or stops at a space or a #). Never printed."""
    v = os.environ.get(name, "").strip()
    if v: return v
    f, found = os.path.expanduser("~/.Renviron"), None
    if os.path.isfile(f):
        with open(f, encoding="utf-8", errors="replace") as fh:
            for line in fh:
                m = re.match(r"""\s*(?:export\s+)?%s\s*=\s*(?:"([^"]*)"|'([^']*)'|([^\s#"']*))""" % re.escape(name), line)
                if m:
                    val = next((g for g in m.groups() if g is not None), "").strip()
                    if val: found = val
    if found: return found
    sys.exit(name + " is neither in the environment nor in ~/.Renviron")

def api_key(): return env_key("OPENROUTER_API_KEY")

KEY, OFFLINE, ARGS = None, False, None; lock = threading.Lock()

def http(path, body=None, timeout=300):
    global KEY
    if KEY is None: KEY = api_key()
    req = urllib.request.Request(URL + path, data=json.dumps(body).encode() if body else None,
                                 headers={"Authorization": "Bearer " + KEY, "Content-Type": "application/json"})
    with urllib.request.urlopen(req, timeout=timeout) as r:
        return json.loads(r.read())

def spent():
    return http("key", timeout=30)["data"]["usage"]

class Budget(Exception): pass

class Runner:
    def __init__(self, a, system):
        self.a, self.system, self.cost, self.paid, self.out_tokens, self.problems, self.error = a, system, 0.0, 0.0, 0, 0, ""
        self.db = sqlite3.connect(RUNS + "cache.sqlite", check_same_thread=False)
        self.db.execute("CREATE TABLE IF NOT EXISTS c (k TEXT PRIMARY KEY, text TEXT, cost REAL, out INTEGER)")
        self.start = None          # total spent on the key: asked at the first call not in the cache

    def call(self, user):
        a = self.a
        body = {"model": a.model, "messages": [{"role": "system", "content": self.system}, {"role": "user", "content": user}],
                "response_format": SCHEMA, "usage": {"include": True}, "max_tokens": 16000,
                "provider": {"data_collection": "deny", "require_parameters": True}}
        if a.effort: body["reasoning"] = {"enabled": False} if a.effort == "none" else {"effort": a.effort}
        if a.temperature is not None: body["temperature"] = a.temperature
        k = hashlib.sha256((json.dumps(body, sort_keys=True) + f"|rep{a.rep}").encode()).hexdigest()
        with lock: hit = self.db.execute("SELECT text, cost, out FROM c WHERE k=?", (k,)).fetchone()
        if hit:
            with lock: self.cost += hit[1]; self.out_tokens += hit[2]
            return hit[0]
        if OFFLINE: return None               # not in the cache: unanswered
        with lock:
            if self.start is None:
                # OpenRouter's usage figure lags: take the larger of its total and our own
                self.start = max(spent(), self.db.execute("SELECT coalesce(sum(cost), 0) FROM c").fetchone()[0])
        for attempt in range(6):
            if self.start + self.paid >= a.budget: raise Budget(f"budget of ${a.budget} reached")
            try:
                d = http("chat/completions", body)
                if d.get("error"): raise RuntimeError(json.dumps(d["error"])[:300])
                text, u = d["choices"][0]["message"].get("content") or "", d.get("usage") or {}
                c, o = float(u.get("cost") or 0), int(u.get("completion_tokens") or 0)
                with lock:
                    self.cost += c; self.paid += c; self.out_tokens += o
                    json.loads(text)          # only valid JSON is cached
                    self.db.execute("INSERT OR REPLACE INTO c VALUES (?,?,?,?)", (k, text, c, o)); self.db.commit()
                return text
            except urllib.error.HTTPError as e:
                self.error = f"HTTP {e.code}: {e.read()[:300].decode(errors='replace')}"
                if e.code in (400, 401, 402, 403, 404): raise Budget(self.error)   # no point retrying
            except Budget: raise
            except Exception as e: self.error = f"{type(e).__name__}: {str(e)[:300]}"
            time.sleep(min(60, 3 * 2 ** attempt))
        return None

    def message(self, batch):
        """The user message: one JSON line per title, ids local to the request (1..n). run_knn.py adds the examples."""
        lines = []
        for i, r in enumerate(batch, 1):
            e = {"id": i, "titre": r["title"]}
            if self.a.artists and r["artists"] != "[]": e["artistes"] = json.loads(r["artists"])
            lines.append(json.dumps(e, ensure_ascii=False))
        return "\n".join(lines)

    def label(self, batch, depth=0):
        """{row id: set of categories}. Titles not answered exactly once are asked again."""
        got = parse_labels(self.call(self.message(batch)))
        res = {r["id"]: got[i] for i, r in enumerate(batch, 1) if i in got}
        left = [r for r in batch if r["id"] not in res]
        if left:
            with lock: self.problems += len(left)
            if depth < 2: res.update(self.label(left, depth + 1) if len(left) < len(batch) else
                                     {k: v for h in (left[:len(left) // 2], left[len(left) // 2:]) if h for k, v in self.label(h, depth + 1).items()})
        return res

def parse_labels(text):
    """{local id: set of categories} for the ids answered exactly once; {} if the answer does not parse."""
    if not text: return {}
    n, got = {}, {}
    try:
        for x in json.loads(text)["labels"]:
            n[x["id"]] = n.get(x["id"], 0) + 1; got[x["id"]] = {c for c in x["categories"] if c in K}
    except (ValueError, KeyError, TypeError): return {}
    return {i: v for i, v in got.items() if n[i] == 1}

def matrices(rows, pred):
    Y = np.array([[int(r[k]) if r[k] else -1 for k in K] for r in rows]); P = np.array([[int(k in pred[r["id"]]) for k in K] for r in rows])
    return Y, P

def f1s(Y, P):
    tp = ((Y == 1) & (P == 1)).sum(0); fp = ((Y == 0) & (P == 1)).sum(0); fn = ((Y == 1) & (P == 0)).sum(0)
    return np.where(2 * tp + fp + fn > 0, 2 * tp / np.maximum(2 * tp + fp + fn, 1), np.nan), tp, fp, fn

def boot(Y, P, Q=None, n=1000):
    g = np.random.default_rng(1); v = []
    for _ in range(n):
        i = g.integers(0, len(Y), len(Y)); s = np.nanmean(f1s(Y[i], P[i])[0]); v.append(s - np.nanmean(f1s(Y[i], Q[i])[0]) if Q is not None else s)
    return np.percentile(v, [2.5, 97.5])

def main():
    p = argparse.ArgumentParser(); p.add_argument("name"); p.add_argument("--model", required=True); p.add_argument("--prompt", required=True)
    p.add_argument("--batch", type=int, default=25); p.add_argument("--effort", default=""); p.add_argument("--temperature", type=float)
    p.add_argument("--artists", action="store_true"); p.add_argument("--n", type=int); p.add_argument("--rep", type=int, default=1)
    p.add_argument("--compare"); p.add_argument("--check", action="store_true"); p.add_argument("--budget", type=float, default=60)
    p.add_argument("--workers", type=int, default=12); p.add_argument("--set", default="search"); p.add_argument("--knn", type=int, default=0)
    p.add_argument("--offline", action="store_true"); p.add_argument("--force", action="store_true")
    global OFFLINE, ARGS; a = ARGS = p.parse_args(); a.budget = min(a.budget, 65); OFFLINE = a.offline
    which = "check" if a.check else a.set; a.check = which != "search"      # every set but search: scores only
    if os.path.exists(f"{RUNS}{a.name}/pred_{which}.json") and not a.force: sys.exit(f"{RUNS}{a.name}/pred_{which}.json exists: use another name, or --force")
    os.makedirs(RUNS + a.name, exist_ok=True)
    system = open(a.prompt).read(); rows = list(csv.DictReader(open(f"{D}eval_{which}.csv")))
    if a.n and not a.check: rows = random.Random(7).sample(rows, a.n)
    order = random.Random(3).sample(rows, len(rows)); R = Runner(a, system); t0 = time.time(); pred, stop = {}, ""
    with cf.ThreadPoolExecutor(a.workers) as ex:
        fs = [ex.submit(R.label, order[i:i + a.batch]) for i in range(0, len(order), a.batch)]
        for f in cf.as_completed(fs):
            try: pred.update(f.result())
            except Budget as e:
                stop = str(e)
                for g in fs: g.cancel()
            except cf.CancelledError: pass
    if stop: print("STOPPED:", stop)
    if a.offline and len(pred) < len(rows): print(f"offline: {len(rows) - len(pred)} titles not in the cache")
    if len(pred) < .98 * len(rows): sys.exit(f"Only {len(pred)} of {len(rows)} titles labelled; not scored. Last error: {R.error}")
    ex_titles = {" ".join(x.lower().split()) for x in re.findall(r"«\s*(.+?)\s*»", system)}
    rows = [r for r in rows if r["title_norm"] not in ex_titles]
    with open(f"{RUNS}{a.name}/pred_{which}.json", "w") as f: json.dump({r["id"]: sorted(pred[r["id"]]) if r["id"] in pred else None for r in rows}, f)
    rows = [r for r in rows if r["id"] in pred]
    Y, P = matrices(rows, pred); F, tp, fp, fn = f1s(Y, P); m = float(np.nanmean(F)); lo, hi = boot(Y, P)
    print(f"{a.name} [{which}, {len(rows)} titles] mean F1 {m:.3f} ({lo:.3f}-{hi:.3f})  cost ${R.cost:.2f} (paid now ${R.paid:.2f}; key total ${(R.start or 0) + R.paid:.2f})  "
          f"{time.time() - t0:.0f}s  asked again: {R.problems}")
    print(f"{'':8} {'F1':>5} {'prec':>5} {'rec':>5} {'pred/true':>9} {'n':>4}")
    for j, k in enumerate(K):
        pr, rc = tp[j] / max(tp[j] + fp[j], 1), tp[j] / max(tp[j] + fn[j], 1)
        print(f"{k:8} {F[j]:5.3f} {pr:5.2f} {rc:5.2f} {(tp[j] + fp[j]) / max(tp[j] + fn[j], 1):9.2f} {tp[j] + fn[j]:4d}")
    cmp = ""
    if a.compare:
        q = {int(k): set(v) for k, v in json.load(open(f"{RUNS}{a.compare}/pred_{which}.json")).items() if v is not None}
        both = [r for r in rows if int(r["id"]) in q]; Y2, P2 = matrices(both, pred); Q2 = matrices(both, {r["id"]: q[int(r["id"])] for r in both})[1]
        d = np.nanmean(f1s(Y2, P2)[0]) - np.nanmean(f1s(Y2, Q2)[0]); l, h = boot(Y2, P2, Q2); cmp = f"{d:+.3f} ({l:+.3f} to {h:+.3f}) vs {a.compare}"
        print("difference in mean F1:", cmp, "| beyond noise" if l > 0 or h < 0 else "| within noise")
    line = dict(time=time.strftime("%F %T"), name=a.name, set=which, model=a.model, prompt=a.prompt, prompt_sha=hashlib.sha256(system.encode()).hexdigest()[:10],
                batch=a.batch, effort=a.effort, artists=a.artists, n=len(rows), rep=a.rep, mean_f1=f"{m:.4f}",
                script=os.path.basename(sys.argv[0]), knn=a.knn, ci_low=f"{lo:.4f}", ci_high=f"{hi:.4f}",
                cost=f"{R.cost:.3f}", paid=f"{R.paid:.3f}", compare=cmp, **{k: f"{F[j]:.3f}" for j, k in enumerate(K)})
    for f in [RUNS + "results.csv"] + ([RUNS + "check_log.csv"] if a.check else []):
        old = list(csv.DictReader(open(f))) if os.path.exists(f) else []
        cols = list(dict.fromkeys([c for r in old[:1] for c in r] + list(line)))      # new columns are added to the header
        with open(f, "w", newline="") as h:
            w = csv.DictWriter(h, cols, restval=""); w.writeheader(); w.writerows(old + [line])
    with open(f"{RUNS}{a.name}/prompt.txt", "w") as f: f.write(system)
    if not a.check:
        with open(f"{RUNS}{a.name}/errors.csv", "w", newline="") as f:
            w = csv.writer(f); w.writerow(["category", "error", "title", "human", "model", "source", "artists"])
            for j, k in enumerate(K):
                for i, r in enumerate(rows):
                    if Y[i, j] >= 0 and Y[i, j] != P[i, j]:
                        w.writerow([k, "missed" if Y[i, j] else "false_positive", r["title"], "+".join(c for c in K if r[c] == "1"), "+".join(c for c in K if c in pred[r["id"]]), r["source"], r["artists"]])

if __name__ == "__main__":
    main()
