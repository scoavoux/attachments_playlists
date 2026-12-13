"""Fine-tune BERT-type models on the hand-coded SEARCH titles, 10-fold cross-validation. Needs a GPU.
Run from targets (R/annotation_strategies.R, annotation_compute["bert"] = TRUE) on the R service with a GPU, or by hand:

  pip install -q transformers sentencepiece protobuf
  python3 playlist_annotation/bert_baseline.py --data data/annotation/eval_search.csv --quick     about a minute: one fold, one epoch
  python3 playlist_annotation/bert_baseline.py --data data/annotation/eval_search.csv            the full comparison (three models)
  python3 playlist_annotation/bert_baseline.py --data data/annotation/eval_search.csv --models FacebookAI/xlm-roberta-large \
          --predict-data data/annotation/eval_SET.csv [eval_SET2.csv ...]    final scoring: also predict the validation sets

Writes data/annotation/runs/bert_<model>/pred_search.json (CV) and, with --predict-data, pred_SET.json for each file
(one final model predicts them all). NEVER give it eval_check.csv.

Same folds as baselines.py, so every search title is predicted by a model that never saw it. The decision thresholds of a fold come
from the other folds. The model reads the title and, when known, the playlist's main artists, as the LLM does (--no-artists to
leave them out). With --predict-data, as in baselines.py: one more model is trained on all search titles and predicts the new
titles, with the cut-offs chosen on the cross-validated search scores (scores of single models, as the final one).

Fine-tuning a large model sometimes collapses (the same scores for every title; 3 of 10 XLM-R large folds on 2026-12-13). After each
training, the model must fit its own TRAINING titles (mean F1 at the best cut-offs >= MIN_FIT); otherwise it is trained again with
another seed. The titles to predict play no part in that decision. A model that passes at once gives the same result as before."""
import argparse, csv, json, os, sys, time
import numpy as np

K = "genre artist period context moment top event person mood".split()
MODELS = ["cardiffnlp/twitter-xlm-roberta-base", "almanach/camembertv2-base", "FacebookAI/xlm-roberta-large"]
MIN_FIT, MAX_TRIES = 0.75, 6

def folds(n, k=10, seed=5):                      # identical to baselines.py
    f = np.arange(n) % k; np.random.default_rng(seed).shuffle(f); return f

def f1s(Y, P):
    """NaN when a category has no positive and no prediction (as run_experiment.py)."""
    tp = ((Y == 1) & P).sum(0); fp = ((Y == 0) & P).sum(0); fn = ((Y == 1) & ~P).sum(0)
    return np.where(2 * tp + fp + fn > 0, 2 * tp / np.maximum(2 * tp + fp + fn, 1), np.nan)

def cutoffs(S, Y):
    """Per category, the score cut-off with the best F1."""
    T = np.zeros(S.shape[1])
    for j in range(S.shape[1]):
        ok = Y[:, j] >= 0; s, y = S[ok, j], Y[ok, j]; o = np.argsort(-s); tp = np.cumsum(y[o])
        b = int(np.argmax(2 * tp / (np.arange(1, len(y) + 1) + y.sum()))); T[j] = (s[o][b] + s[o][min(b + 1, len(y) - 1)]) / 2
    return T

def train_checked(name, A, B, Y, tr, te, a):
    """Scores of te, from the first training (seeds a.seed, a.seed + 1000, ...) that fits its own training titles."""
    for t in range(MAX_TRIES):
        out, fit = train_predict(name, A, B, Y, tr, te, a, a.seed + 1000 * t)
        f = np.nanmean(f1s(Y[tr], fit > cutoffs(fit, Y[tr]))) if np.isfinite(out).all() and np.isfinite(fit).all() else 0.0
        print(f"  training {t + 1}: mean F1 on its own training titles {f:.3f}", flush=True)
        if a.quick or f >= MIN_FIT: return out
        print(f"  collapsed (below {MIN_FIT}): training again with another seed", flush=True)
    sys.exit(f"{name}: {MAX_TRIES} trainings in a row collapsed. Nothing written for this model.")

def train_predict(name, A, B, Y, tr, te, a, seed):
    """Train on tr; return the scores of te and of tr."""
    import torch
    from transformers import AutoModelForSequenceClassification, AutoTokenizer, get_linear_schedule_with_warmup
    torch.manual_seed(seed); dev = "cuda"; tok = AutoTokenizer.from_pretrained(name)
    model = AutoModelForSequenceClassification.from_pretrained(name, num_labels=len(K)).float().to(dev)
    def batch(i):
        pair = [B[j] for j in i]; x = tok([A[j] for j in i], pair if any(pair) else None, truncation=True, max_length=64, padding=True, return_tensors="pt")
        return {k: v.to(dev) for k, v in x.items()}
    amp = lambda: torch.autocast("cuda", dtype=torch.bfloat16 if torch.cuda.is_bf16_supported() else torch.float16)
    scaler = torch.amp.GradScaler("cuda", enabled=not torch.cuda.is_bf16_supported())
    steps = a.epochs * (len(tr) // a.batch + 1); opt = torch.optim.AdamW(model.parameters(), lr=a.lr if "large" not in name else a.lr / 2, weight_decay=.01)
    sch = get_linear_schedule_with_warmup(opt, steps // 10, steps); g = np.random.default_rng(seed)
    for _ in range(a.epochs):
        model.train(); o = g.permutation(tr)
        for i in range(0, len(o), a.batch):
            b = o[i:i + a.batch]; y = torch.tensor(Y[b], dtype=torch.float32, device=dev); m = (y >= 0).float()      # unknown codes are ignored
            with amp(): z = model(**batch(b)).logits
            loss = (torch.nn.functional.binary_cross_entropy_with_logits(z.float(), y.clamp(min=0), reduction="none") * m).sum() / m.sum()
            opt.zero_grad(); scaler.scale(loss).backward(); scaler.unscale_(opt); torch.nn.utils.clip_grad_norm_(model.parameters(), 1.0)
            scaler.step(opt); scaler.update(); sch.step()
    model.eval()
    def scores(ids):
        with torch.no_grad(), amp(): return np.vstack([model(**batch(ids[i:i + 128])).logits.float().cpu().numpy() for i in range(0, len(ids), 128)])
    out = scores(te), scores(tr)
    del model; torch.cuda.empty_cache(); return out

def main():
    p = argparse.ArgumentParser(); p.add_argument("--data", required=True, help="eval_search.csv"); p.add_argument("--models", nargs="+", default=MODELS)
    p.add_argument("--epochs", type=int, default=8); p.add_argument("--lr", type=float, default=3e-5); p.add_argument("--batch", type=int, default=16); p.add_argument("--seed", type=int, default=1)
    p.add_argument("--no-artists", action="store_true"); p.add_argument("--predict-data", nargs="+", default=[], help="eval_SET.csv of validation sets: also predict them")
    p.add_argument("--out", default="data/annotation/runs"); p.add_argument("--quick", action="store_true")
    p.add_argument("--dry-run", action="store_true", help="random scores instead of a model: tests the rest of the script without a GPU")
    a = p.parse_args()
    for f in [a.data] + a.predict_data:
        if "check" in os.path.basename(f): sys.exit("The check titles are held back.")
    if any(os.path.basename(f) == "eval_search.csv" for f in a.predict_data): sys.exit("Search is scored by CV.")
    if not a.dry_run:
        import torch
        if not torch.cuda.is_available(): sys.exit("No GPU found. Start a GPU service first.")
        print("GPU:", torch.cuda.get_device_name(0))
    read = lambda f: list(csv.DictReader(open(f, encoding="utf-8", newline="")))
    rows = read(a.data); n = len(rows)
    parts = [(os.path.basename(f)[5:-4], read(f)) for f in a.predict_data]      # (set name, rows), predicted together
    new = [r for _, rs in parts for r in rs]
    Y = np.array([[int(r[k]) if r[k] else -1 for k in K] for r in rows]); allr = rows + new; tgt = np.arange(n, len(allr))
    Yd = np.vstack([Y, [[int(r[k]) if r.get(k) else 0 for k in K] for r in new]]) if new else Y      # dry run only: fake scores follow the codes
    A = [r["title"] for r in allr]; B = ["" if a.no_artists else ", ".join(json.loads(r["artists"])[:5]) for r in allr]; f = folds(n)
    Yall = np.vstack([Y, -np.ones((len(new), len(K)), int)])
    if a.quick: a.models, a.epochs = a.models[:1], 1
    def run(name, tr, te, seed):
        return np.random.default_rng(seed).normal(size=(len(te), len(K))) + 3 * Yd[te].clip(min=0) if a.dry_run else train_checked(name, A, B, Yall, tr, te, a)
    for name in a.models:
        t0 = time.time(); S = np.zeros(Y.shape)
        for o in range(1 if a.quick else 10):
            S[f == o] = run(name, np.where(f != o)[0], np.where(f == o)[0], o)
            print(f"{name}: fold {o + 1} of 10, {time.time() - t0:.0f}s", flush=True)
        if a.quick: print("Quick test passed: the full run should work."); return
        P = np.zeros(Y.shape, bool)
        for o in range(10): P[f == o] = S[f == o] > cutoffs(S[f != o], Y[f != o])
        F = f1s(Y, P); short = name.split("/")[-1] + ("_no-artists" if a.no_artists else "") + ("_DRYRUN" if a.dry_run else "")
        d = os.path.join(a.out, "bert_" + short); os.makedirs(d, exist_ok=True)
        def put(which, Q, rs):
            where = os.path.join(d, f"pred_{which}.json")
            with open(where, "w") as h: json.dump({r["id"]: [k for j, k in enumerate(K) if Q[i, j]] for i, r in enumerate(rs)}, h)
            return where
        where = put("search", P, rows)
        print(f"{short} [{n} titles, 10-fold CV] mean F1 {np.nanmean(F):.3f}  " + " ".join(f"{k} {v:.2f}" for k, v in zip(K, F)) + f"  -> {where}", flush=True)
        if new:
            Pall = run(name, np.arange(n), tgt, 99) > cutoffs(S, Y); i0 = 0
            for w, rs in parts:
                Pn = Pall[i0:i0 + len(rs)]; i0 += len(rs)
                msg = f"{short}: trained on all {n} search titles, predicted {len(rs)} titles of {w} -> {put(w, Pn, rs)}"
                Yn = np.array([[int(r[k]) if r.get(k) else -1 for k in K] for r in rs])
                if (Yn >= 0).any(): Fn = f1s(Yn, Pn); msg += f"  mean F1 {np.nanmean(Fn):.3f}  " + " ".join(f"{k} {v:.2f}" for k, v in zip(K, Fn))
                print(msg, flush=True)

if __name__ == "__main__": main()
