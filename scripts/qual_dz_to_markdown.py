"""Split the Records interview transcripts (Word exports from MAXQDA Reader)
into one Markdown file per interview, with metadata and speaker roles.

Inputs  (data/qual_DZ/): entretiens.docx (1-31), Entretiens2.docx (32-48),
         Entretiens3.docx (49-63), and the MAXQDA project (.mx22) for the
         document names (pseudonyms) and word counts.
Outputs (data/qual_DZ/interviews/): NN_Name.md, plus manifest.csv.

Turns are prefixed "interviewer:" or the interviewee's pseudonym (MAXQDA name).
Speaker attribution, in order of precedence:
  1. an explicit speaker label at the start of a paragraph ("N : ...",
     "ITW : ...", "JS : ...", "B. ...");
  2. a stand-alone "Intervieweuse" / "Interviewée" line (interviews 60, 61, 63),
     which sets the speaker of the following paragraphs;
  3. bold formatting: in these exports bold = interviewer (checked against the
     labels: holds in every labelled interview except 19 and 32).
Everything before the first speaker turn is the interview header (metadata
and pre-interview notes); it is kept verbatim in the Markdown file.

Usage: python3 code/scripts/qual_dz_to_markdown.py [data_dir]
"""

import collections
import csv
import re
import sqlite3
import sys
import unicodedata
from pathlib import Path

import docx

DATA = Path(sys.argv[1] if len(sys.argv) > 1 else "data/qual_DZ")
OUT = DATA / "interviews"
MX = DATA / "Records_Vague1_Vague2_02072024_complete_JSBWork.mx22"

# Start paragraph of each interview in each file (found from the "Entretien n"
# title lines; 26 is titled "27" in the source, 35/36 are titled
# "35_Emmanuel_par ...", 60 and 63 start at "itw_records_NN" lines; 33 does
# not exist).
BOUNDS = {
    "entretiens.docx": [(0, 1), (426, 2), (801, 3), (1241, 4), (1746, 5), (2045, 6), (2309, 7),
                        (2586, 8), (2951, 9), (3234, 10), (3629, 11), (3937, 12), (4275, 13),
                        (4642, 14), (4964, 15), (5243, 16), (5847, 17), (6075, 18), (6666, 19),
                        (6970, 20), (7325, 21), (7597, 22), (7975, 23), (8315, 24), (8568, 25),
                        (9132, 26), (9623, 27), (10343, 28), (11531, 29), (12749, 30), (13129, 31)],
    "Entretiens2.docx": [(0, 32), (873, 34), (1370, 35), (1916, 36), (2534, 37), (3013, 38),
                         (3559, 39), (4231, 40), (4944, 41), (5322, 42), (5981, 43), (6373, 44),
                         (6823, 45), (7356, 46), (7590, 47), (7851, 48)],
    "Entretiens3.docx": [(0, 49), (183, 50), (399, 51), (653, 52), (973, 53), (1200, 54),
                         (1389, 55), (1582, 56), (1848, 57), (2051, 58), (2273, 59), (2564, 60),
                         (3339, 61), (3959, 62), (4216, 63)],
}

# Interviews where bold does not track the interviewer: roles set by hand.
LABEL_OVERRIDES = {
    19: {"B": "interviewer", "R": "interviewer", "I": "interviewee"},
    32: {"B": "interviewer", "Brenda": "interviewer", "C": "interviewee", "Christian": "interviewee"},
}
# Interviewers' names / generic interviewer labels.
INTERVIEWER_NAMES = {"Noé", "Yann", "Brenda", "Robin", "Amélie", "Samuel", "Jean-Samuel", "JS",
                     "JSB", "Anne-Sylvie", "Marlies", "ITW"}
# Canonical interviewer names, searched for in the header (and first labels).
INTERVIEWERS = ["Jean-Samuel", "Anne-Sylvie", "Noé", "Yann", "Brenda", "Robin", "Amélie", "Samuel",
                "Marlies", "Candice"]

LABEL = re.compile(r"^\s*([A-ZÉÈ][\wÀ-ÿ.\-]{0,20}?)\s*\.?\s*[:：]\s*(.*)$", re.S)
LABEL_DOT = re.compile(r"^\s*(B|C|Brenda|Christian)\.\s+(.*)$", re.S)  # interview 32
ROLE_LINE = re.compile(r"^(Intervieweu?[rs]e?|Interview[ée]e?)\s*:?\s*$", re.I)
NOTE = re.compile(r"^[\[(].*[\])]\.?$", re.S)
HASH = re.compile(r"^[0-9a-f]{40,}$")
META_KEYS = {
    "date": "date", "durée": "duration", "durée enregistrement": "duration",
    "interviewer": "interviewer", "intervieweuse": "interviewer",
    "interviewé": "interviewee_transcript_name", "interviewée": "interviewee_transcript_name",
    "hashid": "hashid", "hashed_id": "hashid",
    "chansons": "songs", "morceaux écoutes": "songs",
}
KV = re.compile(r"^\s*([^:]{1,30}?)\s*:\s*(.*)$", re.S)


def norm_label(lab):
    return lab.rstrip(".").strip()


def bold_share(p):
    tot = b = 0
    for r in p.runs:
        n = len(r.text.strip())
        tot += n
        if r.bold:
            b += n
    return b / tot if tot else 0.0


def slug(name):
    name = re.sub(r"^(\d{2})\s*[-_ ]\s*", r"\1_", name.strip())
    return re.sub(r"\s+", "_", name)


def mx_documents():
    c = sqlite3.connect(f"file:{MX}?mode=ro", uri=True)
    rows = c.execute("SELECT Name, Words FROM Texts WHERE GroupID IN (1, 6)").fetchall()
    return {int(n[:2]): (slug(n), w) for n, w in rows}


def split_label(text, n):
    """Return (label, rest) if the paragraph starts with a speaker label."""
    m = LABEL_DOT.match(text) if n == 32 else LABEL.match(text)
    if not m:
        return None, text
    return norm_label(m.group(1)), m.group(2).strip()


def label_roles(paras, n):
    """Map speaker labels of one interview to roles."""
    counts = collections.Counter()
    bold = collections.Counter()
    for p in paras:
        lab, _ = split_label(p.text.strip(), n)
        if lab:
            counts[lab] += 1
            bold[lab] += bold_share(p) > 0.5
    if n in LABEL_OVERRIDES:
        roles = dict(LABEL_OVERRIDES[n])
    else:
        major = {l for l, c in counts.items() if c >= 20 and l.lower() not in META_KEYS}
        if not major:
            return {}
        roles = {lab: "interviewer" if bold[lab] / counts[lab] > 0.5 else "interviewee"
                 for lab in major}
    # Minor labels: a single name that is an interviewer's, or whose initial is a
    # major label (full name used once before switching to initials).
    for lab, c in counts.items():
        if lab in roles or " " in lab or lab.lower() in META_KEYS:
            continue
        if lab in INTERVIEWER_NAMES:
            roles[lab] = "interviewer"
        elif lab[0] in roles and len(lab) > 2 and lab[1:].islower():
            roles[lab] = roles[lab[0]]
    return roles


def is_header_line(t, n):
    """In unlabelled interviews: does this paragraph belong to the header?"""
    if re.match(r"^(Entre?t?ien|itw[ _]records|\d{2}_)", t, re.I):
        return True
    if re.match(r"^(Réalisé|Par |Skype|Webex|Zoom|Interview par|\d{6,8}_)", t):
        return True
    if HASH.match(t):
        return True
    m = KV.match(t)
    return bool(m and m.group(1).strip().lower() in set(META_KEYS) | {"sexe", "age", "âge", "profession"})


def parse_interview(paras, n):
    paras = [p for p in paras if p.text.strip()]
    roles = label_roles(paras, n)
    labelled = bool(roles)
    rolelines = sum(bool(ROLE_LINE.match(p.text.strip())) for p in paras) > 20
    bold_reliable = n not in LABEL_OVERRIDES

    header, turns = [], []
    first_labels = []
    started = False
    current = None
    for p in paras:
        t = re.sub(r"\s+", " ", p.text.replace("\xa0", " ")).strip()
        lab, rest = split_label(t, n)
        known = lab is not None and lab in roles
        if not started:
            if labelled:
                started = known
            elif rolelines:
                started = bool(ROLE_LINE.match(t))
            else:
                started = not is_header_line(t, n)
            if not started:
                header.append(t)
                continue
        if rolelines and ROLE_LINE.match(t):
            current = "interviewer" if re.match(r"intervieweu?[rs]", t, re.I) else "interviewee"
            continue
        if known:
            if len(first_labels) < 10:
                first_labels.append(lab)
            current = roles[lab]
            text = rest
        else:
            text = t
            if NOTE.match(t):
                turns.append(("note", text))
                continue
            if not rolelines and (not labelled or bold_reliable):
                current = "interviewer" if bold_share(p) > 0.5 else "interviewee"
        turns.append((current or "unknown", text))
    return header, turns, first_labels


def parse_meta(header, first_labels=()):
    meta = {}
    for i, t in enumerate(header):
        m = KV.match(t)
        if not m:
            continue
        key = META_KEYS.get(m.group(1).strip().lower())
        if not key or key in meta:
            continue
        val = m.group(2).strip()
        if key == "hashid" and not val and i + 1 < len(header) and HASH.match(header[i + 1]):
            val = header[i + 1]
        meta[key] = val
    # Interviewer: canonical names found in the interviewer field, else anywhere
    # in the header, else in the speaker labels of the first turns.
    for src in (meta.get("interviewer", ""), " ".join(header).replace("_", " "), " ".join(first_labels)):
        found = []
        for name in INTERVIEWERS:
            if re.search(rf"(?<![\w-]){name}(?![\w-])", src, re.I) and name not in found:
                found.append(name)
        if found:
            meta["interviewer"] = " & ".join(found)
            break
    if "date" not in meta:
        m = re.search(r"(\d{1,2}/\d{1,2}/\d{2,4}|\d{4}-\d{2}-\d{2}|\d{1,2}\s+\w+\s+\d{4})", " ".join(header))
        if m:
            meta["date"] = m.group(1)
    return meta


def yaml_str(v):
    v = str(v).replace('"', '\\"')
    return f'"{v}"'


def main():
    OUT.mkdir(exist_ok=True)
    docs = mx_documents()
    manifest = []
    for fname, bounds in BOUNDS.items():
        paras = docx.Document(DATA / fname).paragraphs
        for k, (start, n) in enumerate(bounds):
            end = bounds[k + 1][0] if k + 1 < len(bounds) else len(paras)
            header, turns, first_labels = parse_interview(paras[start:end], n)
            meta = parse_meta(header, first_labels)
            name, mx_words = docs[n]
            pseudo = name.split("_", 1)[1].replace("_", " ")
            front = {
                "id": f"{n:02d}",
                "pseudonym": pseudo,
                "wave": 1 if n <= 31 else 2,
                "interviewer": meta.get("interviewer", ""),
                "interviewee_transcript_name": meta.get("interviewee_transcript_name", ""),
                "date": meta.get("date", ""),
                "duration": meta.get("duration", ""),
                "hashid": meta.get("hashid", ""),
                "songs": meta.get("songs", ""),
                "source_file": fname,
                "source_paragraphs": f"{start}-{end - 1}",
                "maxqda_document": name,
            }
            lines = ["---"] + [f"{k_}: {yaml_str(v)}" if isinstance(v, str) else f"{k_}: {v}"
                               for k_, v in front.items()] + ["---", "",
                     f"# Entretien {n:02d} — {pseudo}", "", "## Header", ""]
            lines += [f"> {h}" for h in header] + ["", "## Transcript", ""]
            for role, text in turns:
                speaker = pseudo if role == "interviewee" else role
                lines += [text if role == "note" else f"{speaker}: {text}", ""]
            (OUT / f"{name}.md").write_text("\n".join(lines), encoding="utf-8")
            c = collections.Counter(r for r, _ in turns)
            w = collections.Counter()
            for r, t in turns:
                w[r] += len(t.split())
            manifest.append({
                **{k_: front[k_] for k_ in ("id", "pseudonym", "wave", "interviewer", "date",
                                            "source_file", "source_paragraphs")},
                "file": f"{name}.md", "header_lines": len(header),
                "turns_interviewer": c["interviewer"], "turns_interviewee": c["interviewee"],
                "turns_note": c["note"], "turns_unknown": c["unknown"],
                "words_interviewer": w["interviewer"], "words_interviewee": w["interviewee"],
                "words_total": sum(w.values()), "maxqda_words": mx_words,
            })
    with open(OUT / "manifest.csv", "w", newline="", encoding="utf-8") as fh:
        wr = csv.DictWriter(fh, fieldnames=list(manifest[0]))
        wr.writeheader()
        wr.writerows(manifest)
    print(f"wrote {len(manifest)} interviews to {OUT}")


if __name__ == "__main__":
    main()
