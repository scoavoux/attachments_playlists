"""Add official Deezer accounts found after the November 2026 scrape to the editorial file
(notes/editorial_coverage_audit.md, option A, decided 2026-12-22): their own public playlists (loved-tracks list
excluded, full pagination), with the columns and rules of the original scrape (deezer_scrape/collect.py).
About 12 calls to the public Deezer API. Refuses to run if one of the accounts is already in the file.

Usage: python3 scripts/add_editorial_accounts.py deezer_editorial_playlists.csv   (rewrites the file in place)
"""
import csv, json, sys, time, urllib.request

NEW = {3076673384: "deezer_brand_account",          # Deezer Trending
       4344423262: "deezer_brand_account",          # Deezer Eurovision
       140885001:  "deezer_partner",                # Les Victoires de la Musique - Deezer Partner
       905825021:  "deezer_editor_other_country",   # Deezer Germany
       649184501:  "deezer_editor_other_country",   # Hörbuch Editor
       6871160561: "deezer_editor_other_country"}   # Deezer Next Brasil
n_calls = 0

def get(path):
    global n_calls
    for attempt in range(4):
        n_calls += 1
        try:
            d = json.loads(urllib.request.urlopen(urllib.request.Request(
                "https://api.deezer.com/" + path, headers={"User-Agent": "Mozilla/5.0 (generic research client)"}), timeout=30).read())
            if isinstance(d, dict) and "error" in d:
                raise RuntimeError(d["error"])
            time.sleep(0.2)
            return d
        except Exception as e:
            err = e; time.sleep(3 * (attempt + 1))
    raise RuntimeError(f"{path}: {err}")

def paged(path):
    out, idx = [], 0
    while True:
        d = get(f"{path}?limit=100&index={idx}")
        out += d.get("data", [])
        if not d.get("data") or "next" not in d:
            return out
        idx += 100

f = sys.argv[1]
rows = list(csv.DictReader(open(f, encoding="utf8"))); cols = list(rows[0].keys())
have = {r["id"] for r in rows}
if {r["creator_id"] for r in rows} & {str(u) for u in NEW}:
    sys.exit("one of the accounts is already in the file: nothing done")
for u, t in NEW.items():
    ud = get(f"user/{u}")
    own = [p for p in paged(f"user/{u}/playlists") if p["creator"]["id"] == u and not p.get("is_loved_track")]
    n = 0
    for p in own:
        if str(p["id"]) in have:
            continue
        rows.append(dict(id=p["id"], title=p["title"], creator_id=u, creator_name=ud.get("name"),
                         creator_country=ud.get("country"), account_type=t, nb_tracks=p["nb_tracks"], fans=p.get("fans"),
                         creation_date=p.get("creation_date"), source_route="user_playlists"))
        have.add(str(p["id"])); n += 1
    print(f"{ud.get('name')}: {t}, {n} playlists added")
rows.sort(key=lambda r: (r["account_type"], r["creator_name"], -int(r["fans"] or 0)))
with open(f, "w", newline="", encoding="utf8") as h:
    w = csv.DictWriter(h, cols); w.writeheader(); w.writerows(rows)
print(f"{len(rows)} rows; {n_calls} calls")
