# Archive: one-off and exploration code of the annotation rework (Dec 2026)

Not run by the pipeline; kept as a record of how the hand codes and the main strategy were made.
Paths inside may be stale (they assume `playlist_annotation/` and local files in `data/annotation/`).

- `build_dev_set.R`, `match_artists.py`, `make_eval_set.py`: replaced by `R/annotation_gold.R` (same output, checked identical on 2026-12-05).
- `make_split.py`: made the frozen search/check split (now the input `inputs/split.csv` on S3).
- `make_recode_sheet.R`, `make_review_sheet.py`: made the recode and review sheets Samuel filled (copies on S3 under `inputs/sheets/`).
- `drift_diagnostics.R`: coder and wave drift checks (notes/night_report.md).
- `vote.py`, `merge_second.py`, `compare_final.py`: votes, second passes and paired comparisons of runs (dead ends or superseded by `R/annotation_strategies.R`).
- `prompts/joint/`: prompts v1 to v8 and variants; the runs that used them are in `data/annotation/runs/results.csv` (local) and the answers in `llm_cache.sqlite` (S3).
