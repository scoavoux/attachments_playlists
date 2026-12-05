"""Round-1 titles that are exactly the name of an artist filling at least half of the playlist: coded artist, not person.
Adds them to data/annotation/corrections.csv (reason "tracklist"); prints counts only, so check titles are not read.
Run once after fetching the tracklists (scripts/fetch_deezer_playlists.py), then build_dev_set.R."""
import collections, csv, json, re, unicodedata

D = "data/annotation/"
def norm(s):
    s = "".join(c for c in unicodedata.normalize("NFKD", s.lower()) if not unicodedata.combining(c))
    s = re.sub(r"^\W*(100 ?%|best of|the best of|top|playlist|#)\W*", "", s)
    return re.sub(r"[^\w]+", " ", s).strip()

tracks = {}
for line in open(D + "deezer_api/round1_tracks.jsonl", errors="replace"):
    r = json.loads(line)
    if r["status"] == "ok" and r["tracks"]:
        tracks[r["id"]] = [norm(t[2] or "") for t in r["tracks"]]

kept = [r for r in csv.DictReader(open(D + "corrections.csv")) if r["reason"] != "tracklist"]
done = {(r["title_norm"], r["category"]) for r in kept}
new, n = [], collections.Counter()
sets = {r["title_norm"]: r["set"] for r in csv.DictReader(open(D + "split.csv"))}
for r in csv.DictReader(open(D + "dev_set.csv")):
    t, a = norm(r["title"]), tracks.get(r["playlist_id"], [])
    if r["source"] == "round1" and len(t) >= 3 and a and a.count(t) / len(a) >= .5:
        for cat, v in (("artist", "1"), ("person", "0")):
            k = (r["title_norm"], cat)
            if r[cat] != v and k not in done:
                done.add(k); new.append({"title_norm": k[0], "category": cat, "value": v, "reason": "tracklist"}); n[sets[k[0]], cat] += 1
with open(D + "corrections.csv", "w", newline="") as f:
    w = csv.DictWriter(f, ["title_norm", "category", "value", "reason"]); w.writeheader(); w.writerows(kept + new)
print("codes corrected:", dict(n))
