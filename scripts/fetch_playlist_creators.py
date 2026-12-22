"""Creator key of playlists, from the public Deezer API (one call per playlist, /playlist/{id}?limit=1).

  python3 scripts/fetch_playlist_creators.py IDS.csv OUT.jsonl SALT_FILE

Used to tell curators (many played playlists, large audiences) from ordinary users among the "user" creators of
the playlists the samples played from. Only playlist ids are sent to the API (never a creator id).
Privacy: neither the creator's id nor the name is stored. Each line holds
  id, status, fans, creator_key (salted hash of the creator id), name_deezer (the name contains "deezer" or "editor").
The salt is read from SALT_FILE (created if absent): delete that file once the run is complete, the keys then cannot
be linked back to accounts. OUT.jsonl is the checkpoint: rerun the same command to resume (with the same salt).
"""
import concurrent.futures as cf, collections, csv, hashlib, json, os, re, secrets, sys, time
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from fetch_deezer_playlists import call

def fetch(pid, salt):
    try:
        d = call(f"playlist/{pid}?limit=1")
        if d is None: return None
        if d.get("error"):
            return {"id": pid, "status": "error", "type": d["error"].get("type")}
        c = d.get("creator") or {}
        key = hashlib.sha256((salt + str(c.get("id"))).encode()).hexdigest()[:16] if c.get("id") is not None else None
        return {"id": pid, "status": "ok", "fans": d.get("fans"), "creator_key": key,
                "name_deezer": bool(re.search(r"deezer|editor", c.get("name") or "", re.I))}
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
            print(f"{n}/{len(todo)} {dict(count)} {n / (time.time() - t0):.1f}/s", flush=True)

if __name__ == "__main__":
    main()
