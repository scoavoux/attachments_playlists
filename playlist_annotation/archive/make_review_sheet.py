"""Blind review sheet of doubtful human codes: data/annotation/review_codes.xlsx (title, category, empty code column), key in review_codes_key.csv.
Search titles only: every title of the check split is dropped. Prints counts only. Refuses to overwrite an existing sheet."""
import csv, json, os, random, sys
from collections import Counter
from openpyxl import Workbook
from openpyxl.styles import Font
from openpyxl.worksheet.datavalidation import DataValidation
D = "data/annotation/"; K = "genre artist period context moment top event person mood".split()
OUT = D + "review_codes.xlsx"
if os.path.exists(OUT): sys.exit(OUT + " exists: not overwritten")
read = lambda f: list(csv.DictReader(open(D + f)))
search = {r["title_norm"] for r in read("split.csv") if r["set"] == "search"} - {r["title_norm"] for r in read("eval_check.csv")}
rows = [r for r in read("eval_search.csv") if r["title_norm"] in search]; by_title = {r["title"]: r for r in rows}
RUNS = ["large_v4_k10_b50", "large_final_r2", "large_final_r3", "terra_v4_k10", "terra_final_r2", "terra_final_r3"]
P = [{int(k): set(v) for k, v in json.load(open(f"{D}runs/{r}/pred_search.json")).items()} for r in RUNS]
items, agree = {}, []
def add(norm, title, cat, code, why):
    if norm in search: items.setdefault((norm, cat), dict(title=title, title_norm=norm, category=cat, human_code=code, why=why))
for r in read("contested_codes.csv"): add(r["title_norm"], r["title"], r["category"], r["code_now"], "contested")
for r in read("gpt_errors/errors_coded.csv"):
    t = by_title.get(r["title"]); old = "1" if r["error"] == "missed" else "0"
    if r["cause"] == "human_code_wrong" and t and t[r["category"]] == old: add(t["title_norm"], t["title"], r["category"], old, "human_code_wrong")
for r in rows:
    i = int(r["id"])
    if not all(i in p for p in P): continue
    for k in K:
        if r[k] == "": continue
        v = [str(int(k in p[i])) for p in P]
        if all(x != r[k] for x in v): add(r["title_norm"], r["title"], k, r[k], "both_models_contradict")
        elif all(x == r[k] for x in v): agree.append((r, k))
# controls: one third of the sheet, same categories, half coded 1 and half coded 0 (on titles that have some category)
g = random.Random(11); n = len(items) // 2; want = Counter(k for _, k in items); controls = []
for c, m in want.items():
    q = round(n * m / len(items))
    for code in ("1", "0"):
        pool = [(r, k) for r, k in agree if k == c and r[k] == code and (r["title_norm"], k) not in items and (code == "1" or any(r[x] == "1" for x in K))]
        controls += g.sample(pool, min(len(pool), q // 2 + (q % 2 if code == "1" else 0)))
for r, k in controls: add(r["title_norm"], r["title"], k, r[k], "control_agreement")
L = list(items.values()); g.shuffle(L)
wb = Workbook(); ws = wb.active; ws.title = "review"; ws.append(["title", "category", "your code"])
for j, x in enumerate(L, 2):
    for c, v in ((1, x["title"]), (2, x["category"])):
        cell = ws.cell(j, c); cell.value = v; cell.data_type = "s"     # a title starting with = is text, not a formula
dv = DataValidation(type="list", formula1='"1,0,?"', allow_blank=True); ws.add_data_validation(dv); dv.add(f"C2:C{len(L) + 1}")
for c in ws[1]: c.font = Font(bold=True)
ws.column_dimensions["A"].width = 60; ws.column_dimensions["B"].width = 14; ws.column_dimensions["C"].width = 12; ws.freeze_panes = "A2"
wb.save(OUT)
with open(D + "review_codes_key.csv", "w", newline="") as f:
    w = csv.DictWriter(f, ["row", "title", "title_norm", "category", "human_code", "why"]); w.writeheader()
    for j, x in enumerate(L, 2): w.writerow(dict(row=j, **x))
print(len(L), "rows:", dict(Counter(x["why"] for x in L)), dict(Counter(x["category"] for x in L)))
print("check titles in sheet:", len({x["title_norm"] for x in L} & {r["title_norm"] for r in read("eval_check.csv")}))
