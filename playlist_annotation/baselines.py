"""Simple supervised baselines on the hand-coded SEARCH titles, by 10-fold cross-validation (no LLM, no check titles).

  python3 playlist_annotation/baselines.py tfidf                      logistic regression on words and letter groups
  python3 playlist_annotation/baselines.py emb  baai/bge-m3           logistic regression on sentence embeddings (OpenRouter, cached)
  python3 playlist_annotation/baselines.py both baai/bge-m3           both sets of features
  ... --predict SET                                                   final scoring: train on all search titles, predict eval_SET.csv

With --predict, penalty and thresholds are chosen by 10-fold CV on the search titles, then one model is fitted on all of them and
predicts every title of eval_SET.csv (writes runs/base_*/pred_SET.json). Run from targets (R/annotation_strategies.R).

One regression per category. Penalty and decision thresholds are chosen inside the training folds only. Every title is predicted by models that never
saw it. Like the LLM, the models know whether the title names one of the playlist's main artists.
Writes runs/base_*/pred_search.json, the format of run_experiment.py, so compare_final.py can score them next to the LLM runs."""
import csv, hashlib, json, os, re, sys, time
from collections import Counter
from concurrent.futures import ProcessPoolExecutor
os.environ.setdefault("OPENBLAS_NUM_THREADS", "1"); os.environ.setdefault("OMP_NUM_THREADS", "1")
import numpy as np, scipy.sparse as sp
from scipy.optimize import minimize
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import run_experiment as X

FOLDS, INNER, SEED = 10, 3, 5
LAMBDAS = [1e-5, 3e-5, 1e-4, 3e-4, 1e-3]
norm = lambda s: " ".join(s.lower().split())

def load():
    rows = list(csv.DictReader(open(X.D + "eval_search.csv")))
    Y = np.array([[int(r[k]) if r[k] else -1 for k in X.K] for r in rows])
    return rows, Y

def folds(n, k, seed):
    """Fold number of each title; bert_baseline.py uses the same folds."""
    f = np.arange(n) % k; np.random.default_rng(seed).shuffle(f); return f

def names_artist(r):
    t = f" {re.sub(r'[^\w]+', ' ', norm(r['title']))} "
    return any(len(a) > 2 and f" {a} " in t for a in (re.sub(r"[^\w]+", " ", norm(x)).strip() for x in json.loads(r["artists"])))

def grams(t):
    t = norm(t); c = Counter("w:" + w for w in re.findall(r"\w+|[^\w\s]", t))
    for w in t.split():
        w = f" {w} "
        for n in (2, 3, 4, 5): c.update(w[i:i + n] for i in range(len(w) - n + 1))
    return c

def tfidf(docs, train):
    """Vocabulary and weights come from the training titles only."""
    df = Counter(g for i in train for g in docs[i]); voc = {g: j for j, g in enumerate(g for g, c in df.items() if c > 1)}
    idf = np.array([np.log((1 + len(train)) / (1 + df[g])) + 1 for g in voc]); I, J, V = [], [], []
    for i, d in enumerate(docs):
        for g, c in d.items():
            if g in voc: I.append(i); J.append(voc[g]); V.append((1 + np.log(c)) * idf[voc[g]])
    M = sp.csr_matrix((V, (I, J)), shape=(len(docs), len(voc))); z = np.sqrt(np.asarray(M.multiply(M).sum(1)).ravel())
    return sp.diags(1 / np.maximum(z, 1e-9)) @ M

def fit(A, Y, lam):
    """Nine L2 logistic regressions at once; unknown codes (-1) are ignored."""
    n, d, k = A.shape[0], A.shape[1], Y.shape[1]; S = np.where(Y == 1, 1.0, -1.0); mask = (Y >= 0).astype(float); m = np.maximum(mask.sum(0), 1)
    def f(w):
        W = w.reshape(d + 1, k); Z = S * (A @ W[:d] + W[d]); L = (np.logaddexp(0, -Z) * mask / m).sum() + lam / 2 * (W[:d] ** 2).sum()
        G = -S * mask / m / (1 + np.exp(np.clip(Z, -50, 50))); g = np.empty((d + 1, k)); g[:d] = A.T @ G + lam * W[:d]; g[d] = G.sum(0)
        return L, g.ravel()
    return minimize(f, np.zeros((d + 1) * k), jac=True, method="L-BFGS-B", options={"maxiter": 200}).x.reshape(d + 1, k)

def score(A, W): return A @ W[:-1] + W[-1]

def thresholds(S, Y):
    """Per category, the cut-off with the best F1; returns (cut-offs, F1s)."""
    T, F = np.zeros(S.shape[1]), np.zeros(S.shape[1])
    for j in range(S.shape[1]):
        ok = Y[:, j] >= 0; s, y = S[ok, j], Y[ok, j]; o = np.argsort(-s); tp = np.cumsum(y[o]); f = 2 * tp / (np.arange(1, len(y) + 1) + y.sum())
        b = int(np.argmax(f)); F[j] = f[b]; T[j] = (s[o][b] + s[o][min(b + 1, len(y) - 1)]) / 2
    return T, F

def features(kind, docs, E, art, train):
    P = [sp.csr_matrix(art)]
    if kind in ("tfidf", "both"): P.append(tfidf(docs, train))
    if kind in ("emb", "both"): P.append(sp.csr_matrix(E) if kind == "both" else E)
    return np.hstack([art, E]) if kind == "emb" else sp.hstack(P).tocsr()

def select_fit(kind, docs, E, art, Y, tr, te, k, seed):
    """Penalty and thresholds by k-fold CV inside tr, then one model on all of tr predicts te."""
    inner = folds(len(tr), k, seed); S = {l: np.zeros((len(tr), Y.shape[1])) for l in LAMBDAS}
    for v in range(k):
        a_, b_ = tr[inner != v], tr[inner == v]; A = features(kind, docs, E, art, a_)
        for l in LAMBDAS: S[l][inner == v] = score(A[b_], fit(A[a_], Y[a_], l))
    best = max(LAMBDAS, key=lambda l: thresholds(S[l], Y[tr])[1].mean()); T = thresholds(S[best], Y[tr])[0]
    A = features(kind, docs, E, art, tr); return score(A[te], fit(A[tr], Y[tr], best)) > T, best

def one_fold(a):
    kind, docs, E, art, Y, f, o = a; tr, te = np.where(f != o)[0], np.where(f == o)[0]
    P, best = select_fit(kind, docs, E, art, Y, tr, te, INNER, SEED + 1 + o); return te, P, best

def embed(rows, model):
    """Cached by model and by the exact list of titles, so a changed eval file never gets another file's vectors."""
    h = hashlib.sha256("\n".join(r["title"] for r in rows).encode()).hexdigest()[:10]
    p = f"{X.RUNS}emb_{model.replace('/', '_')}_{h}.npy"
    if os.path.exists(p): return shorten(np.load(p))
    out, cost = [], 0.0
    for i in range(0, len(rows), 100):
        for attempt in range(4):
            try: d = X.http("embeddings", {"model": model, "input": [r["title"] for r in rows[i:i + 100]], "provider": {"data_collection": "deny"}}, timeout=30); break
            except Exception as e: d = {"error": str(e)[:200]}; time.sleep(2)
        if "data" not in d: sys.exit(f"embedding failed: {json.dumps(d)[:300]}")
        out += [x["embedding"] for x in sorted(d["data"], key=lambda x: x["index"])]; cost += float((d.get("usage") or {}).get("cost") or 0)
    E = np.array(out, dtype=np.float32); E /= np.linalg.norm(E, axis=1, keepdims=True); np.save(p, E); print(f"embedded {len(E)} titles with {model}: ${cost:.4f}")
    return shorten(E)

def shorten(E, d=1024):
    """First 1,024 dimensions (Qwen embeddings are trained to allow it), rescaled to length 1."""
    E = E[:, :d].astype(float); return E / np.linalg.norm(E, axis=1, keepdims=True)

def save(name, rows, P, w="search"):
    os.makedirs(X.RUNS + name, exist_ok=True)
    with open(f"{X.RUNS}{name}/pred_{w}.json", "w") as f: json.dump({r["id"]: [k for j, k in enumerate(X.K) if P[i, j]] for i, r in enumerate(rows)}, f)

def report(name, Y, P, secs):
    F, tp, fp, fn = X.f1s(Y, P.astype(int)); lo, hi = X.boot(Y, P.astype(int))
    print(f"{name} [{len(Y)} titles{'' if ' on ' in name else f', {FOLDS}-fold CV'}] mean F1 {np.nanmean(F):.3f} ({lo:.3f}-{hi:.3f})  {secs:.0f}s  " + " ".join(f"{k} {v:.2f}" for k, v in zip(X.K, F)))

def predict_set(kind, model, w):
    """Final scoring: fit on all search titles, predict eval_<w>.csv."""
    if w in ("search", "check"): sys.exit("--predict takes the validation set (search is scored by CV; the check titles are held back).")
    t0 = time.time(); rows, Y = load(); new = list(csv.DictReader(open(f"{X.D}eval_{w}.csv"))); allr = rows + new
    docs = [grams(r["title"]) for r in allr]; E = np.vstack([embed(rows, model), embed(new, model)]) if kind != "tfidf" else None
    art = np.array([[float(names_artist(r))] for r in allr]); Yall = np.vstack([Y, -np.ones((len(new), Y.shape[1]), int)])
    P, best = select_fit(kind, docs, E, art, Yall, np.arange(len(rows)), np.arange(len(rows), len(allr)), FOLDS, SEED)
    name = "base_" + kind + ("_" + model.split("/")[-1] if model else ""); save(name, new, P, w)
    print(f"{name}: trained on {len(rows)} search titles (penalty {best}), predicted {len(new)} titles of {w} -> {X.RUNS}{name}/pred_{w}.json  {time.time() - t0:.0f}s")
    Yn = np.array([[int(r[k]) if r.get(k) else -1 for k in X.K] for r in new])
    if (Yn >= 0).any(): report(name + f" on {w}", Yn, P, time.time() - t0)

if __name__ == "__main__":
    a = [x for x in sys.argv[1:] if x != "--predict"]
    if "--predict" in sys.argv: w = sys.argv[sys.argv.index("--predict") + 1]; a.remove(w); predict_set(a[0], a[1] if len(a) > 1 else "", w); sys.exit()
    kind = a[0]; model = a[1] if len(a) > 1 else ""; t0 = time.time(); rows, Y = load()
    docs = [grams(r["title"]) for r in rows]; E = embed(rows, model) if kind != "tfidf" else None
    art = np.array([[float(names_artist(r))] for r in rows]); f = folds(len(rows), FOLDS, SEED); P = np.zeros(Y.shape, bool); L = []
    with ProcessPoolExecutor(4) as ex:
        for te, p, l in ex.map(one_fold, [(kind, docs, E, art, Y, f, o) for o in range(FOLDS)]): P[te] = p; L.append(l)
    name = "base_" + kind + ("_" + model.split("/")[-1] if model else ""); save(name, rows, P); report(name, Y, P, time.time() - t0); print("penalties chosen:", dict(Counter(L)))
