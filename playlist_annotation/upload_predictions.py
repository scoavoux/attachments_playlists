"""Upload the gold codes and the predictions of annotation strategies to S3, for the appendix figure (R/annotation_strategies.R).
python3 playlist_annotation/upload_predictions.py SET RUN1 RUN2 ...     (SET: search, or the final validation set)
Puts data/annotation/eval_SET.csv at records_w3/playlists_annotations_gold/eval_SET.csv and each
data/annotation/runs/RUN/pred_SET.json at records_w3/playlists_annotations_gold/predictions/SET/RUN.json.
Needs the AWS_* variables of ~/.Renviron in the environment. Prints counts only."""
import json, os, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from bert_baseline import s3, FOLDER

D = "data/annotation/"
w, runs = sys.argv[1], sys.argv[2:]
gold = open(f"{D}eval_{w}.csv", "rb").read()
s3("PUT", f"{FOLDER}/eval_{w}.csv", gold); print(f"eval_{w}.csv: {gold.count(b'\n') - 1} rows")
for r in runs:
    p = open(f"{D}runs/{r}/pred_{w}.json", "rb").read()
    s3("PUT", f"{FOLDER}/predictions/{w}/{r}.json", p); print(f"{r}: {len(json.loads(p))} titles")
