# attachments_playlists

R [`targets`](https://docs.ropensci.org/targets/) pipeline. Packages: `init.R`. Raw data are read from S3 and never
leave the server; outputs are aggregates.

## Samples

One pipeline, one `targets` store (local `_targets_pooled/`, S3 prefix `attachments_playlists_pooled`), three samples:

| Sample | Users | Use |
|---|---|---|
| `nonsharers` | survey respondents who declare a single user of their account | main sample |
| `respondents` | all survey respondents | appendix; sharers against non-sharers; frame of the validation samples |
| `control` | control group (not surveyed) | appendix on selection |

Everything heavy is computed **once for all the users of the three samples**: the stream extract and the passes
over the plays (targets without a sample suffix, or named `<name>_all`; files in `output/all/`). Their results are
per user, per user x song, or sums by *cell* of users (disjoint groups; a sample is a union of cells, see
`R/make_data.R`). Each sample then has its own cheap targets, `<name>_<sample>`, which filter or add up these
results and run the analysis (files in `output/<sample>/`). `sample_comparison` puts the numbers of the three
samples side by side (`output/all/num_sample_comparison.csv`).

```bash
Rscript -e 'targets::tar_make()'                                   # everything
Rscript -e 'targets::tar_make(ends_with("_nonsharers"))'           # one sample, and what it needs (the global targets; the annotation inputs of the two other samples, for the validation draws)
```

## Server settings

DuckDB reads its budget from the environment (they replace the values written in the code, which are sized for a
laptop). `init.sh` writes them to `~/.Renviron` when the server is created, for a container capped at 200 GiB and 30 CPUs:

```
DUCKDB_MEMORY_LIMIT=60GB
DUCKDB_THREADS=12
DUCKDB_TEMP_DIR=/tmp/duckdb_tmp
```

`output/all/timing_log.csv` records, for each pass over the plays, the seconds spent loading each bucket of
users and running the queries on it.

## Playlists played from (titles and tracklists)

After `streams_file` is built, on the server (one run covers the three samples):

```bash
Rscript scripts/list_missing_played_playlists.R
```

then `scripts/fetch_deezer_playlists.py` on the uploaded list (same output file as the earlier fetches: it is the
checkpoint).
