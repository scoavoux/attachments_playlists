"""Annotate playlist titles with Mistral's Batch API (half the price of live calls; results within 24 h).

Same requests as the validated strategy large_v9 (run_knn.py: prompt v9, 50 titles per request, the 10 most similar
hand-coded search titles as examples, top-5 artists, reasoning effort low), sent directly to Mistral, not through OpenRouter.

  python3 playlist_annotation/mistral_batch.py check                     # the key works and the model exists (free)
  python3 playlist_annotation/mistral_batch.py prepare INPUT.csv DIR [--n 5] [--retry]
  python3 playlist_annotation/mistral_batch.py submit DIR
  python3 playlist_annotation/mistral_batch.py status DIR
  python3 playlist_annotation/mistral_batch.py fetch DIR

INPUT.csv: id, title, title_norm, artists (a JSON list), as in data/annotation/eval_*.csv; the production input is the
target annotation_production_input (data/annotation/production/annotation_input_control.csv, ids "pl" + playlist id). Ids must not reuse the ids of
eval_search.csv unless the input is a validation set (run_knn.py drops an example whose id equals the title's id).
prepare writes DIR/requests.jsonl (one line per request of 50 titles) and DIR/chunks.json (request -> title ids).
prepare shuffles the titles (fixed seed) before cutting them into requests, as run_experiment.py does for validation.
fetch writes DIR/pred.json ({id: [categories]}; titles not answered exactly once are null) and DIR/usage.json, then
DIR/pred_merged.json for the root DIR (round 0 overlaid by retry1, retry2... in order).
prepare --retry DIR: a new round, 10 titles per request, in DIR/retry1, retry2..., for the titles still null in the merged
predictions (titles absent from round 0, e.g. after --n, are never queued). fetch DIR/retryK fetches that round.
Run from code/. Key: MISTRAL_API_KEY in ~/.Renviron (never printed)."""
import argparse, csv, json, os, random, re, sys, time, urllib.error, urllib.request, uuid
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import run_experiment as X

URL = "https://api.mistral.ai/v1/"
MODEL, PROMPT, BATCH, KNN, EFFORT = "mistral-large-4-0", "playlist_annotation/prompts/joint/v9.txt", 50, 10, "low"

def key():
    for line in open(os.path.expanduser("~/.Renviron")):
        m = re.match(r"\s*MISTRAL_API_KEY\s*=\s*[\"']?([^\"'\s]+)", line)
        if m: return m.group(1)
    sys.exit("MISTRAL_API_KEY is not in ~/.Renviron")

def http(path, body=None, data=None, ctype="application/json", method=None, raw=False):
    if body is not None: data = json.dumps(body).encode()
    req = urllib.request.Request(URL + path, data=data, method=method,
                                 headers={"Authorization": "Bearer " + key(), "Content-Type": ctype, "Accept": "application/json"})
    try:
        with urllib.request.urlopen(req, timeout=600) as r:
            out = r.read()
    except urllib.error.HTTPError as e:
        sys.exit(f"HTTP {e.code} on {path}: {e.read()[:500].decode(errors='replace')}")
    return out if raw else json.loads(out)

def upload(path):
    b = uuid.uuid4().hex
    data = (f"--{b}\r\nContent-Disposition: form-data; name=\"purpose\"\r\n\r\nbatch\r\n"
            f"--{b}\r\nContent-Disposition: form-data; name=\"file\"; filename=\"{os.path.basename(path)}\"\r\n"
            f"Content-Type: application/jsonl\r\n\r\n").encode() + open(path, "rb").read() + f"\r\n--{b}--\r\n".encode()
    return http("files", data=data, ctype=f"multipart/form-data; boundary={b}")

def check(a):
    ids = {m["id"] for m in http("models")["data"]}
    print("key accepted;", len(ids), "models;", MODEL, "available" if MODEL in ids else "NOT available")

def prepare(a):
    X.ARGS = argparse.Namespace(knn=KNN)
    import run_knn as N                  # builds the example index from eval_search.csv
    rows = list(csv.DictReader(open(a.input)))
    if len({r["id"] for r in rows}) != len(rows): sys.exit("duplicate ids in " + a.input)
    if a.retry:
        root = a.dir.rstrip("/")
        if re.fullmatch(r"retry\d+", os.path.basename(root)): sys.exit("--retry takes the root DIR, not a retry round")
        pred = merged(root)
        rows = [r for r in rows if r["id"] in pred and pred[r["id"]] is None]
        if not rows: sys.exit("no null title left")
        k = 1
        while os.path.exists(os.path.join(root, f"retry{k}")): k += 1
        a.dir, size = os.path.join(root, f"retry{k}"), 10
    else:
        size = BATCH
        if a.n: rows = random.Random(7).sample(rows, min(a.n, len(rows)))
    rows = random.Random(3).sample(rows, len(rows))      # validation batches were shuffled (run_experiment.py)
    if os.path.exists(os.path.join(a.dir, "requests.jsonl")): sys.exit(f"{a.dir}/requests.jsonl exists: use another DIR")
    os.makedirs(a.dir, exist_ok=True)
    system = open(PROMPT).read(); chunks = {}
    with open(os.path.join(a.dir, "requests.jsonl"), "w") as f:
        for j in range(0, len(rows), size):
            b = rows[j:j + size]; cid = f"r{j // size:06d}"; chunks[cid] = [r["id"] for r in b]
            body = {"model": MODEL, "messages": [{"role": "system", "content": system},
                                                 {"role": "user", "content": N.user_message(b, True)}],
                    "response_format": X.SCHEMA, "max_tokens": 16000, "reasoning_effort": EFFORT}
            f.write(json.dumps({"custom_id": cid, "body": body}, ensure_ascii=False) + "\n")
    json.dump(chunks, open(os.path.join(a.dir, "chunks.json"), "w"))
    json.dump({"input": a.input, "model": MODEL, "prompt": PROMPT, "batch": size, "knn": KNN, "effort": EFFORT,
               "titles": len(rows), "requests": len(chunks), "time": time.strftime("%F %T")}, open(os.path.join(a.dir, "meta.json"), "w"))
    print(f"{len(rows)} titles in {len(chunks)} requests -> {a.dir}/requests.jsonl")

def submit(a):
    if os.path.exists(os.path.join(a.dir, "job.json")): sys.exit(f"{a.dir} already submitted (job.json): status / fetch it")
    f = upload(os.path.join(a.dir, "requests.jsonl")); print("uploaded file", f["id"])
    job = http("batch/jobs", {"input_files": [f["id"]], "model": MODEL, "endpoint": "/v1/chat/completions",
                              "metadata": {"project": "playlists", "dir": os.path.basename(a.dir.rstrip("/"))}})
    json.dump(job, open(os.path.join(a.dir, "job.json"), "w")); print("job", job["id"], job.get("status"))

def status(a):
    job = http("batch/jobs/" + json.load(open(os.path.join(a.dir, "job.json")))["id"])
    json.dump(job, open(os.path.join(a.dir, "job.json"), "w"))
    print(job.get("status"), {k: job.get(k) for k in ("total_requests", "succeeded_requests", "failed_requests")})
    return job

def merged(root):
    """Round 0 overlaid by every finished retry round, in order. Raises if a round was prepared but not fetched."""
    pred = json.load(open(os.path.join(root, "pred.json"))); k = 1
    while os.path.exists(os.path.join(root, f"retry{k}")):
        f = os.path.join(root, f"retry{k}", "pred.json")
        if not os.path.exists(f): sys.exit(f"{root}/retry{k} is not fetched yet")
        pred.update({i: v for i, v in json.load(open(f)).items() if v is not None and i in pred}); k += 1
    return pred

def answer_text(c):
    """With reasoning on, Mistral's API returns a list of parts (thinking, then text): keep the text parts only."""
    if isinstance(c, list): return "".join(p.get("text", "") for p in c if isinstance(p, dict) and p.get("type") == "text")
    return c

def fetch(a):
    job = status(a)
    if job.get("status") not in ("SUCCESS", "FAILED", "TIMEOUT_EXCEEDED", "CANCELLED"): sys.exit("not finished yet")
    chunks = json.load(open(os.path.join(a.dir, "chunks.json"))); pred = {i: None for c in chunks.values() for i in c}
    usage = {"prompt_tokens": 0, "completion_tokens": 0, "failed_requests": 0}
    for fid in [job.get("output_file"), job.get("error_file")]:
        if not fid: continue
        for line in http(f"files/{fid}/content", raw=True).decode().splitlines():
            x = json.loads(line); body = (x.get("response") or {}).get("body") or {}
            if not body.get("choices"): usage["failed_requests"] += 1; continue
            u = body.get("usage") or {}
            usage["prompt_tokens"] += u.get("prompt_tokens", 0); usage["completion_tokens"] += u.get("completion_tokens", 0)
            try: got = X.parse_labels(answer_text(body["choices"][0]["message"]["content"]))
            except (KeyError, IndexError, TypeError): got = {}
            for i, rid in enumerate(chunks[x["custom_id"]], 1):
                if i in got: pred[rid] = sorted(got[i])
    json.dump(pred, open(os.path.join(a.dir, "pred.json"), "w")); json.dump(usage, open(os.path.join(a.dir, "usage.json"), "w"))
    miss = sum(v is None for v in pred.values())
    print(f"{len(pred) - miss} of {len(pred)} titles labelled in this round; {miss} null; usage {usage}")
    d = a.dir.rstrip("/"); root = os.path.dirname(d) if re.fullmatch(r"retry\d+", os.path.basename(d)) else d
    pred = merged(root); json.dump(pred, open(os.path.join(root, "pred_merged.json"), "w"))
    miss = sum(v is None for v in pred.values())
    print(f"merged: {len(pred) - miss} of {len(pred)} titles labelled; {miss} null (prepare --retry {root} for them) -> {root}/pred_merged.json")

if __name__ == "__main__":
    p = argparse.ArgumentParser(); s = p.add_subparsers(dest="cmd", required=True)
    s.add_parser("check")
    q = s.add_parser("prepare"); q.add_argument("input"); q.add_argument("dir"); q.add_argument("--n", type=int); q.add_argument("--retry", action="store_true")
    for c in ("submit", "status", "fetch"): s.add_parser(c).add_argument("dir")
    a = p.parse_args(); {"check": check, "prepare": prepare, "submit": submit, "status": status, "fetch": fetch}[a.cmd](a)
