"""Followee count of playlist creators (Deezer public API).

Input: creator_followers.jsonl (one line per playlist: id, creator_key, followers).
For each creator with more than MIN followers, takes one of their playlists, asks
/playlist/{id} for the creator id, then /user/{id}/followings?limit=1 for the total.
The creator id stays in memory: it is never written or printed.
Output (jsonl, also the checkpoint): playlist id, creator_key, followings, status.

Usage: python3 scripts/fetch_creator_followings.py FOLLOWERS.jsonl OUT.jsonl [min_followers=10]
"""
import json, os, sys, time, collections, concurrent.futures as cf
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from fetch_deezer_playlists import call

src, out = sys.argv[1], sys.argv[2]
mn = int(sys.argv[3]) if len(sys.argv) > 3 else 10
todo = {}
for l in open(src):
    d = json.loads(l)
    if d.get("creator_key") and (d.get("followers") or 0) > mn:
        todo.setdefault(d["creator_key"], d["id"])
done = set()
if os.path.exists(out):
    done = {json.loads(l)["creator_key"] for l in open(out) if '"status": "failed"' not in l}
rows = [(k, p) for k, p in todo.items() if k not in done]
print(f"{len(todo)} creators, {len(rows)} to fetch", flush=True)

def f(kp):
    k, pid = kp
    o = {"id": pid, "creator_key": k, "followings": None, "status": "playlist_error"}
    d = call(f"playlist/{pid}?limit=1")
    if d is None:
        o["status"] = "failed"; return o
    cid = (d.get("creator") or {}).get("id") if not d.get("error") else None
    if cid is None: return o
    g = call(f"user/{cid}/followings?limit=1")
    if g is None: o["status"] = "failed"
    elif g.get("error"): o["status"] = "error:" + str(g["error"].get("type"))
    else: o.update(followings=g.get("total"), status="ok")
    return o

c = collections.Counter(); t0 = time.time()
with open(out, "a") as h, cf.ThreadPoolExecutor(12) as ex:
    for i, o in enumerate(ex.map(f, rows), 1):
        h.write(json.dumps(o) + "\n"); c[o["status"]] += 1
        if i % 500 == 0 or i == len(rows):
            h.flush(); print(time.strftime("%H:%M"), f"{i}/{len(rows)}", dict(c), f"{i/(time.time()-t0):.1f}/s", flush=True)
