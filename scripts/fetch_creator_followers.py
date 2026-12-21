"""Number of followers of the creator of each playlist, from the public Deezer API.

  python3 scripts/fetch_creator_followers.py IDS.csv OUT.jsonl SALT_FILE

Two calls: /playlist/{id}?limit=1 gives the creator, /user/{creator}/followers?limit=1 gives the total number of
followers (the API caps it at about 5,000; /user/{id} itself has no count). Used to tell institutional curators from
ordinary users among the "user" creators of the playlists played from (calibrated on hand-coded creators).
Privacy: the creator id is used in memory only (one call per creator, cached for the run); neither the id, the name
nor any follower is stored. Each line holds
  id, status, creator_key (salted hash of the creator id), followers, user_status
user_status = "ok", or the API error type (hidden or deleted profile: treated as an ordinary user downstream).
The salt is read from SALT_FILE (created if absent): delete it once the run is complete.
OUT.jsonl is the checkpoint: rerun the same command to resume (with the same salt).
"""
import concurrent.futures as cf, collections, csv, hashlib, json, os, secrets, sys, threading, time
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from fetch_deezer_playlists import call

cache, cache_lock = {}, threading.Lock()

def followers(cid):
    with cache_lock:
        if cid in cache: return cache[cid]
    g = call(f"user/{cid}/followers?limit=1")
    if g is None: return None                      # network failure: the playlist is retried on the next run
    r = ("error:" + str(g["error"].get("type")), None) if g.get("error") else ("ok", g.get("total"))
    with cache_lock: cache[cid] = r
    return r

def fetch(pid, salt):
    try:
        d = call(f"playlist/{pid}?limit=1")
        if d is None: return None
        if d.get("error"):
            return {"id": pid, "status": "error", "type": d["error"].get("type")}
        cid = (d.get("creator") or {}).get("id")
        if cid is None:
            return {"id": pid, "status": "ok", "creator_key": None, "followers": None, "user_status": "no creator"}
        f = followers(cid)
        if f is None: return None
        return {"id": pid, "status": "ok", "creator_key": hashlib.sha256((salt + str(cid)).encode()).hexdigest()[:16],
                "followers": f[1], "user_status": f[0]}
    except (AttributeError, KeyError, TypeError, ValueError):
        return None

def main():
    ids_file, out, salt_file = sys.argv[1:4]
    if not os.path.exists(salt_file):
        with open(salt_file, "w") as h: h.write(secrets.token_hex(32))
    salt = open(salt_file).read().strip()
    with open(ids_file, newline="") as h:
        ids = [i for i in dict.fromkeys(r["playlist_id"].strip() for r in csv.DictReader(h)) if i.isdigit()]
    done = set()
    if os.path.exists(out):
        with open(out, errors="replace") as h:
            for line in h:
                try: done.add(json.loads(line)["id"])
                except ValueError: pass
    todo = [i for i in ids if i not in done]
    if len(sys.argv) > 4: todo = todo[:int(sys.argv[4])]
    print(f"{len(ids)} ids, {len(done)} already fetched, {len(todo)} to do", flush=True)
    t0, n, count = time.time(), 0, collections.Counter()
    with open(out, "a") as h, cf.ThreadPoolExecutor(24) as ex:
        for k in range(0, len(todo), 500):
            for fut in cf.as_completed([ex.submit(fetch, i, salt) for i in todo[k:k + 500]]):
                r = fut.result(); n += 1
                count["failed (retry on next run)" if r is None else r["status"]] += 1
                if r is not None: h.write(json.dumps(r) + "\n")
            h.flush()
            print(f"{time.strftime('%H:%M')} {n}/{len(todo)} {dict(count)} {n / (time.time() - t0):.1f}/s, {len(cache)} creators", flush=True)

if __name__ == "__main__":
    main()
