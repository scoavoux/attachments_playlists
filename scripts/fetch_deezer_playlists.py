"""Fetch playlist metadata (and tracklists) from the public Deezer API.

  python3 scripts/fetch_deezer_playlists.py IDS.csv OUT.jsonl [--meta-only] [--max N]

IDS.csv needs a column `playlist_id` (fetched in file order: put the most played first).
OUT.jsonl gets one line per playlist and is the checkpoint: rerun the same command to resume.

Rate: Deezer's soft limit is 50 calls per 5 s. A sliding window shared by all threads starts at most
45 calls per 5 s, retries included; a quota error (code 4) pauses every thread.
Privacy: the creator's name and id are not stored, only the account type (known editorial/brand account or "user").
"""
import argparse, collections, concurrent.futures as cf, csv, json, os, threading, time, urllib.request

UA = "Mozilla/5.0 (generic research client)"
MAX_CALLS, WINDOW = 45, 5.0
HERE = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))

lock, starts, pause_until = threading.Lock(), collections.deque(), [0.0]

def wait_turn():
    while True:
        with lock:
            now = time.monotonic()
            while starts and now - starts[0] >= WINDOW:
                starts.popleft()
            if now >= pause_until[0] and len(starts) < MAX_CALLS:
                starts.append(now)
                return
            delay = max(pause_until[0] - now, (WINDOW - (now - starts[0])) if len(starts) >= MAX_CALLS else 0, 0.01)
        time.sleep(delay)

def call(path):
    """JSON answer, or None after repeated network/quota failures (the id is then retried on the next run)."""
    for attempt in range(6):
        wait_turn()
        try:
            req = urllib.request.Request("https://api.deezer.com/" + path, headers={"User-Agent": UA})
            with urllib.request.urlopen(req, timeout=60) as r:
                d = json.loads(r.read())
        except Exception:
            time.sleep(2 * (attempt + 1))
            continue
        if isinstance(d, dict) and (d.get("error") or {}).get("code") in (4, 700):  # quota, service busy
            with lock:
                pause_until[0] = time.monotonic() + WINDOW + 1
            continue
        return d
    return None

def load_accounts():
    f = os.path.join(HERE, "data/editorial/deezer_editorial_playlists.csv")
    if not os.path.exists(f):
        raise SystemExit("Missing " + f + " (needed to recognise editorial accounts)")
    with open(f, newline="") as h:
        return {r["creator_id"]: r["account_type"] for r in csv.DictReader(h)}

def fetch(pid, meta_only, accounts):
    try: return fetch1(pid, meta_only, accounts)
    except (AttributeError, KeyError, TypeError, ValueError): return None   # unexpected answer: retried on the next run

def fetch1(pid, meta_only, accounts):
    d = call(f"playlist/{pid}?limit={1 if meta_only else 2000}")
    if d is None:
        return None
    if d.get("error"):
        return {"id": pid, "status": "error", "code": d["error"].get("code"), "type": d["error"].get("type")}
    out = {"id": pid, "status": "ok", **{k: d.get(k) for k in
           ("title", "description", "is_loved_track", "public", "collaborative", "nb_tracks", "fans", "creation_date", "mod_date")}}
    out["account_type"] = accounts.get(str((d.get("creator") or {}).get("id")), "user")
    if not meta_only:
        out["tracks"] = [[t["id"], (t.get("artist") or {}).get("id"), (t.get("artist") or {}).get("name")]
                         for t in (d.get("tracks") or {}).get("data", [])]
    return out

def main():
    p = argparse.ArgumentParser()
    p.add_argument("ids"); p.add_argument("out")
    p.add_argument("--meta-only", action="store_true"); p.add_argument("--max", type=int)
    a = p.parse_args()
    accounts = load_accounts()
    with open(a.ids, newline="") as h:
        ids = list(dict.fromkeys(r["playlist_id"].strip() for r in csv.DictReader(h)))
    ids = [i for i in ids if i.isdigit()]
    done = set()
    if os.path.exists(a.out) and os.path.getsize(a.out):   # drop a last line cut by an interruption (fetched again)
        with open(a.out, "rb+") as b:
            end = b.seek(0, os.SEEK_END); pos = end
            while pos > 0:   # read back from the end until the last newline
                start = max(0, pos - 65536); b.seek(start); k = b.read(pos - start).rfind(b"\n")
                if k >= 0: pos = start + k + 1; break
                pos = start
            if pos < end: b.truncate(pos)
    if os.path.exists(a.out):
        with open(a.out, errors="replace") as h:   # a line may be cut mid-character
            for line in h:
                try: done.add(json.loads(line)["id"])
                except ValueError: pass   # line cut by an interruption: fetched again
    todo = [i for i in ids if i not in done][:a.max]
    print(f"{len(ids)} ids, {len(done)} already fetched, {len(todo)} to do", flush=True)
    t0, n, count = time.time(), 0, collections.Counter()
    with open(a.out, "a") as h, cf.ThreadPoolExecutor(24) as ex:
        for k in range(0, len(todo), 500):   # chunks: bounded memory
            for fut in cf.as_completed([ex.submit(fetch, i, a.meta_only, accounts) for i in todo[k:k + 500]]):
                r = fut.result(); n += 1
                count["failed (retry on next run)" if r is None else r["status"]] += 1
                if r is not None:
                    h.write(json.dumps(r, ensure_ascii=False) + "\n")
            h.flush()
            print(f"{n}/{len(todo)} {dict(count)} {n / (time.time() - t0):.1f}/s", flush=True)

if __name__ == "__main__":
    main()
