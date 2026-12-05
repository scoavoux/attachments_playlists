# Playlist-title annotation

Run through targets (`_targets.R`, sections "Hand-coded titles" and "annotation strategies"):

1. `annotation_input_files`: hand-made inputs from S3 `records_w3/playlists_annotations_gold/` (coding sheets, corrections, split, tracklists).
2. `annotation_dev_set`, `annotation_eval_files`: rules (`R/annotation_decisions.R`) and evaluation sets (`R/annotation_gold.R`).
3. `annotation_pred_<strategy>`: predictions, fetched from S3 `.../predictions/<set>/`; computed by the scripts here only when
   `annotation_compute` says so for that kind (`llm`: `run_knn.py`/`run_experiment.py`; `baseline`: `baselines.py`; `bert`: `bert_baseline.py`, GPU).
4. `annotation_strategy_scores`, `gg_annotation_strategies`: appendix figure.

Prompt tuning on the search set is done by hand with `run_knn.py`/`run_experiment.py` (writes `data/annotation/runs/`); only the
final strategies go into `annotation_strategies`. LLM answers are cached in `data/annotation/runs/cache.sqlite`, copied to S3
`.../llm_cache.sqlite` after each computed run; `--offline` replays a run from the cache without key or network.

Stays manual: exporting and filling the coding sheets, uploading them to `inputs/`, fetching tracklists (`scripts/fetch_deezer_playlists.py`).
Python: `pip install -r playlist_annotation/requirements.txt` (BERT also needs torch with CUDA).
Old pipeline (GPT-5.1, one prompt per category; the paper's categories until the switch): `annotation_functions.R`, `full_annotation.R`.
