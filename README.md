# attachments_playlists

R [`targets`](https://docs.ropensci.org/targets/) pipeline. Packages: `init.R`. Raw data are read from S3 and never
leave the server; outputs are aggregates.

## Samples

The same pipeline runs on three samples, each a `targets` project of its own (`_targets.yaml`): local store
`_targets_<sample>/`, S3 store, output folder `output/<sample>/`, temporary folder `data/temp/<sample>/`.

| `TAR_PROJECT` | Users | Use |
|---|---|---|
| `nonsharers` | survey respondents who declare a single user of their account | main sample |
| `respondents` | all survey respondents | appendix; sharers against non-sharers; frame of the validation samples |
| `control` | control group (not surveyed) | appendix on selection |

`TAR_PROJECT` must be set: `_targets.R` stops without it.

```bash
TAR_PROJECT=respondents Rscript -e 'targets::tar_make()'
```

Order of a full run: `respondents` first (it draws the validation sample of the respondents' friends' playlists
and writes the inclusion probabilities the `nonsharers` estimates use), then `nonsharers`, then `control`. Each
project publishes its table of numbers to S3; `sample_comparison` (in any project) puts those that exist side by
side and warns when they were not built by the same commit or with the same parameters.

## Server settings

DuckDB reads its budget from the environment (they replace the values written in the code, which are sized for a
laptop). In `~/.Renviron` on the server, for a container capped at 200 GiB and 30 CPUs:

```
DUCKDB_MEMORY_LIMIT=60GB
DUCKDB_THREADS=12
DUCKDB_TEMP_DIR=/tmp/duckdb_tmp
```

`output/<sample>/timing_log.csv` records, for each pass over the plays, the seconds spent loading each bucket of
users and running the queries on it.

## Playlists played from (titles and tracklists)

After `streams_file` is built for a sample, on the server:

```bash
Rscript scripts/list_missing_played_playlists.R respondents
```

then `scripts/fetch_deezer_playlists.py` on the uploaded list (same output file as the earlier fetches: it is the
checkpoint).
