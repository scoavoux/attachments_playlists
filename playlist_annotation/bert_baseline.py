"""Fine-tune BERT-type models on the hand-coded SEARCH titles, 10-fold cross-validation.
Run it on the SSP Cloud, in the same service as the R code but with a GPU, from the code folder of this repo:

  pip install -q transformers sentencepiece protobuf
  python3 playlist_annotation/bert_baseline.py --quick      about a minute: one fold, one epoch, to check that everything works
  python3 playlist_annotation/bert_baseline.py              the full comparison (three models)
  python3 playlist_annotation/bert_baseline.py --models FacebookAI/xlm-roberta-large --predict SET
                                                            final scoring: also predict eval_SET.csv (the validation set)

Reads s3://scoavoux/records_w3/playlists_annotations_gold/eval_search.csv and writes pred_<model>.json to .../bert/ on S3, with the
AWS_* variables the service already has. --data FILE reads a local file instead and writes next to it. NEVER give it eval_check.csv.

Same folds as baselines.py, so every title is predicted by a model that never saw it. The decision thresholds of a fold come from the other folds.
The model reads the title and, when known, the playlist's main artists, as the LLM does (--no-artists to leave them out).
Search predictions (CV) also go to .../predictions/search/bert_<model>.json, the file the appendix figure reads.
With --predict SET: each of the 10 fold models also scores every title of eval_SET.csv; a title's score is the mean over the 10 models and the
cut-offs are those chosen on the cross-validated search scores (no extra training). Writes .../predictions/SET/bert_<model>.json."""
import argparse, csv, datetime, hashlib, hmac, io, json, os, sys, time, urllib.request
import numpy as np

K = "genre artist period context moment top event person mood".split()
MODELS = ["cardiffnlp/twitter-xlm-roberta-base", "almanach/camembertv2-base", "FacebookAI/xlm-roberta-large"]

BUCKET, FOLDER = "scoavoux", "records_w3/playlists_annotations_gold"

def s3(method, key, body=b""):
    """GET or PUT one object, with the AWS_* variables of the service (no extra package needed)."""
    e = os.environ; host, region = e["AWS_S3_ENDPOINT"], e.get("AWS_DEFAULT_REGION") or "us-east-1"
    now = datetime.datetime.now(datetime.timezone.utc); stamp, day = now.strftime("%Y%m%dT%H%M%SZ"), now.strftime("%Y%m%d"); path = f"/{BUCKET}/{key}"
    h = {"host": host, "x-amz-content-sha256": hashlib.sha256(body).hexdigest(), "x-amz-date": stamp}
    if e.get("AWS_SESSION_TOKEN"): h["x-amz-security-token"] = e["AWS_SESSION_TOKEN"]
    names = ";".join(sorted(h)); canon = "\n".join([method, path, "", *[f"{k}:{h[k]}" for k in sorted(h)], "", names, h["x-amz-content-sha256"]])
    scope = f"{day}/{region}/s3/aws4_request"; text = "\n".join(["AWS4-HMAC-SHA256", stamp, scope, hashlib.sha256(canon.encode()).hexdigest()])
    k = ("AWS4" + e["AWS_SECRET_ACCESS_KEY"]).encode()
    for part in (day, region, "s3", "aws4_request"): k = hmac.new(k, part.encode(), hashlib.sha256).digest()
    sig = hmac.new(k, text.encode(), hashlib.sha256).hexdigest()
    h["Authorization"] = f"AWS4-HMAC-SHA256 Credential={e['AWS_ACCESS_KEY_ID']}/{scope}, SignedHeaders={names}, Signature={sig}"
    with urllib.request.urlopen(urllib.request.Request(f"https://{host}{path}", data=body if method == "PUT" else None, headers=h, method=method), timeout=120) as resp: return resp.read()

def folds(n, k=10, seed=5):                      # identical to baselines.py
    f = np.arange(n) % k; np.random.default_rng(seed).shuffle(f); return f

def f1s(Y, P):
    tp = ((Y == 1) & P).sum(0); fp = ((Y == 0) & P).sum(0); fn = ((Y == 1) & ~P).sum(0)
    return 2 * tp / np.maximum(2 * tp + fp + fn, 1)

def cutoffs(S, Y):
    """Per category, the score cut-off with the best F1."""
    T = np.zeros(S.shape[1])
    for j in range(S.shape[1]):
        ok = Y[:, j] >= 0; s, y = S[ok, j], Y[ok, j]; o = np.argsort(-s); tp = np.cumsum(y[o])
        b = int(np.argmax(2 * tp / (np.arange(1, len(y) + 1) + y.sum()))); T[j] = (s[o][b] + s[o][min(b + 1, len(y) - 1)]) / 2
    return T

def train_predict(name, A, B, Y, tr, te, a):
    import torch
    from transformers import AutoModelForSequenceClassification, AutoTokenizer, get_linear_schedule_with_warmup
    torch.manual_seed(a.seed); dev = "cuda"; tok = AutoTokenizer.from_pretrained(name)
    model = AutoModelForSequenceClassification.from_pretrained(name, num_labels=len(K)).float().to(dev)
    def batch(i):
        pair = [B[j] for j in i]; x = tok([A[j] for j in i], pair if any(pair) else None, truncation=True, max_length=64, padding=True, return_tensors="pt")
        return {k: v.to(dev) for k, v in x.items()}
    amp = lambda: torch.autocast("cuda", dtype=torch.bfloat16 if torch.cuda.is_bf16_supported() else torch.float16)
    scaler = torch.amp.GradScaler("cuda", enabled=not torch.cuda.is_bf16_supported())
    steps = a.epochs * (len(tr) // a.batch + 1); opt = torch.optim.AdamW(model.parameters(), lr=a.lr if "large" not in name else a.lr / 2, weight_decay=.01)
    sch = get_linear_schedule_with_warmup(opt, steps // 10, steps); g = np.random.default_rng(a.seed)
    for _ in range(a.epochs):
        model.train(); o = g.permutation(tr)
        for i in range(0, len(o), a.batch):
            b = o[i:i + a.batch]; y = torch.tensor(Y[b], dtype=torch.float32, device=dev); m = (y >= 0).float()      # unknown codes are ignored
            with amp(): z = model(**batch(b)).logits
            loss = (torch.nn.functional.binary_cross_entropy_with_logits(z.float(), y.clamp(min=0), reduction="none") * m).sum() / m.sum()
            opt.zero_grad(); scaler.scale(loss).backward(); scaler.unscale_(opt); torch.nn.utils.clip_grad_norm_(model.parameters(), 1.0)
            scaler.step(opt); scaler.update(); sch.step()
    model.eval(); out = []
    with torch.no_grad(), amp():
        for i in range(0, len(te), 128): out.append(model(**batch(te[i:i + 128])).logits.float().cpu().numpy())
    del model; torch.cuda.empty_cache(); return np.vstack(out)

def main():
    p = argparse.ArgumentParser();     p.add_argument("--data", help="local file instead of S3"); p.add_argument("--models", nargs="+", default=MODELS);
    p.add_argument("--epochs", type=int, default=8); p.add_argument("--lr", type=float, default=3e-5); p.add_argument("--batch", type=int, default=16); p.add_argument("--seed", type=int, default=1)
    p.add_argument("--no-artists", action="store_true"); p.add_argument("--predict", help="validation set: also predict eval_SET.csv"); p.add_argument("--predict-data", help="local file for --predict"); p.add_argument("--quick", action="store_true"); p.add_argument("--dry-run", action="store_true", help="random scores instead of a model: tests the rest of the script without a GPU")
    a = p.parse_args()
    if a.data and "check" in os.path.basename(a.data): sys.exit("The check titles are held back: use eval_search.csv.")
    if a.predict in ("search", "check") or (a.predict_data and "check" in os.path.basename(a.predict_data)):
        sys.exit("--predict takes the validation set (search is scored by CV; the check titles are held back).")
    if not a.dry_run:
        import torch
        if not torch.cuda.is_available(): sys.exit("No GPU found. Start a GPU service first.")
        print("GPU:", torch.cuda.get_device_name(0))
    text = open(a.data, encoding="utf-8", newline="").read() if a.data else s3("GET", f"{FOLDER}/eval_search.csv").decode()
    rows = list(csv.DictReader(io.StringIO(text, newline=""))); Y = np.array([[int(r[k]) if r[k] else -1 for k in K] for r in rows])
    n = len(rows); new = []
    if a.predict:
        t2 = open(a.predict_data, encoding="utf-8", newline="").read() if a.predict_data else s3("GET", f"{FOLDER}/eval_{a.predict}.csv").decode()
        new = list(csv.DictReader(io.StringIO(t2, newline="")))
    allr = rows + new; Y = np.vstack([Y, -np.ones((len(new), len(K)), int)]); tgt = np.arange(n, len(allr))
    Yd = np.vstack([Y[:n], [[int(r[k]) if r.get(k) else 0 for k in K] for r in new]]) if new else Y      # dry run only: fake scores follow the codes
    A = [r["title"] for r in allr]; B = ["" if a.no_artists else ", ".join(json.loads(r["artists"])[:5]) for r in allr]; f = np.concatenate([folds(n), -np.ones(len(new), int)])
    if a.quick: a.models, a.epochs = a.models[:1], 1
    for name in a.models:
        t0 = time.time(); S = np.zeros(Y.shape); done = range(1 if a.quick else 10)
        for o in done:
            tr, te = np.where((f != o) & (f >= 0))[0], np.concatenate([np.where(f == o)[0], tgt])
            Z = np.random.default_rng(o).normal(size=(len(te), len(K))) + 3 * Yd[te].clip(min=0) if a.dry_run else train_predict(name, A, B, Y, tr, te, a)
            S[te[:len(te) - len(tgt)]] = Z[:len(te) - len(tgt)]; S[tgt] += Z[len(te) - len(tgt):] / 10
            print(f"{name}: fold {o + 1} of 10, {time.time() - t0:.0f}s", flush=True)
        if a.quick: print("Quick test passed: the full run should work."); return
        P = np.zeros(Y.shape, bool)
        for o in range(10): P[f == o] = S[f == o] > cutoffs(S[(f != o) & (f >= 0)], Y[(f != o) & (f >= 0)])
        if a.predict: P[tgt] = S[tgt] > cutoffs(S[:n], Y[:n])
        Ys, Ps = Y[:n], P[:n]; F = f1s(Ys, Ps); short = name.split("/")[-1] + ("_no-artists" if a.no_artists else "") + ("_DRYRUN" if a.dry_run else "")
        def put(w, idx, rs):
            out = json.dumps({r["id"]: [k for j, k in enumerate(K) if P[i, j]] for i, r in zip(idx, rs)})
            if a.data: where = os.path.join(os.path.dirname(os.path.abspath(a.data)), f"pred_{w}_bert_{short}.json"); open(where, "w").write(out)
            else: where = f"{FOLDER}/predictions/{w}/bert_{short}.json"; s3("PUT", where, out.encode())
            return where
        where = put("search", range(n), rows)
        print(f"{short} [{n} titles, 10-fold CV] mean F1 {F.mean():.3f}  " + " ".join(f"{k} {v:.2f}" for k, v in zip(K, F)) + f"  -> {where}", flush=True)
        if a.predict:
            where = put(a.predict, tgt, new); Yn = Y[tgt]
            Yn = np.array([[int(r[k]) if r.get(k) else -1 for k in K] for r in new])
            msg = f"{short}: predicted {len(new)} titles of {a.predict} -> {where}"
            if (Yn >= 0).any(): Fn = f1s(Yn, P[tgt]); msg += f"  mean F1 {Fn.mean():.3f}  " + " ".join(f"{k} {v:.2f}" for k, v in zip(K, Fn))
            print(msg, flush=True)

if __name__ == "__main__": main()
