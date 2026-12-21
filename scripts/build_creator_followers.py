"""Creator file of the played-from playlists of other users: one row per playlist.

Merges the outputs of fetch_creator_followers.py and fetch_creator_followings.py.
Columns: playlist_id, creator_key (salted hash, salt deleted), profile (visible / hidden:
the API returns an error for a hidden or deleted profile), followers (empty when hidden;
the API caps it at about 5,000), followees (empty when not fetched: hidden profile, or
too few followers for the rule to need it).
The file goes to S3 (records_w3/playlists_played/creator_followers.csv); the pipeline
reads it there (R/analyse_played_types.R, read_creator_types()).

Usage: python3 scripts/build_creator_followers.py FOLLOWERS.jsonl FOLLOWINGS.jsonl OUT.csv
"""
import csv, json, sys

fol, fing, out = sys.argv[1:4]
followees = {}
for l in open(fing):
    d = json.loads(l)
    if d["status"] == "ok":
        followees[d["creator_key"]] = d["followings"]
n = 0
with open(out, "w", newline="") as h:
    w = csv.writer(h)
    w.writerow(["playlist_id", "creator_key", "profile", "followers", "followees"])
    for l in open(fol):
        d = json.loads(l)
        if d["status"] != "ok" or not d.get("creator_key"):
            continue
        vis = d.get("user_status") == "ok"
        w.writerow([d["id"], d["creator_key"], "visible" if vis else "hidden",
                    d["followers"] if vis else "", followees.get(d["creator_key"], "") if vis else ""])
        n += 1
print(n, "playlists")
