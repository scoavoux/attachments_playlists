library(targets)
library(tarchetypes)

# ONE pipeline for the three analysis samples (R/make_data.R; notes/sample_switch_plan.md):
#   "nonsharers"   MAIN sample: survey respondents who declare a single user of their account
#   "respondents"  all survey respondents (appendix, and sharers against non-sharers)
#   "control"      the control group (appendix on selection; main sample from 2026-11-30 to 2026-12-18)
# The three are built the same way (group file + survey + at least min_share_fr of plays from France).
# Design (2026-12-19): everything that is heavy is computed ONCE for all the users of the three samples (the stream
# extract and the passes over the plays): the "global targets" below. Their results are per user, per user x song,
# or sums by CELL of users (disjoint groups; a sample is a union of cells). The targets of a sample
# (<name>_<sample>, built by tar_map() at the end) filter or add up these results and run the analysis: they are
# cheap. Global targets that have a per-sample version are named <name>_all.
# Files: output/<sample>/ and data/temp/<sample>/ for a sample's targets, output/all/ and data/temp/all/ for the
# global ones (R/common_functions.R, with_sample()).
sample_params <- list(min_share_fr = 0.9,
                      # declared number of users of the account (survey): the values that make a non-sharer
                      sharing_var = "C_account_nUsers", single_user_values = "1")
# Socio-demographic analyses (survey variables): out of the paper, not run since the December changes. They only
# make sense for the samples with the survey (respondents, nonsharers).
# Account types of the editorial file (R/analyse_editorial.R) whose owners are left out of the samples (curators' work accounts)
editor_account_types <- c("deezer_editor_fr", "deezer_editor_other_country", "deezer_brand_account")
# Other users' playlists played from: their creator is an institution (not an individual) when the account has more
# than creator_min_followers followers and more than creator_min_ratio followers per account it follows
# (decision 2026-12-21; R/analyse_played_types.R, read_creator_types())
creator_min_followers <- 25
creator_min_ratio     <- 5
use_socdem    <- FALSE
s3_prefix     <- "attachments_playlists_pooled"   # one targets store (earlier stores: attachments_playlists_control, attachments_playlists)

tar_option_set(
  packages = c("paws", "tidyverse", "arrow", "DBI", "duckdb"),
  repository = "aws",
  repository_meta = "aws",
  format = "feather",
  resources = tar_resources(
    aws = tar_resources_aws(
      endpoint = Sys.getenv("S3_ENDPOINT"),
      bucket = "scoavoux",
      prefix = s3_prefix
    )
  )
)
# Large tables (folders of parquet files): written to and read from S3 by DuckDB, never on the local disk
# (R/s3_tables.R). Rule: intermediate data (one row per play, user, playlist...) are on S3, the default repository
# above. Results quoted in the paper (summaries, tables, figures, *_numbers) have repository = "local": they and the
# files they write in output/ stay on the server, to be exported in one go; on a new server they are missing, so
# they run again and write their files (a target on S3 would be skipped, and its file in output/ missing).
s3_tables_dir <- paste0("s3://scoavoux/", s3_prefix, "/tables")

tar_source("R")
dir.create(out_path(""), recursive = TRUE, showWarnings = FALSE)    # output/all
dir.create(temp_path(""), recursive = TRUE, showWarnings = FALSE)   # data/temp/all
clean_duckdb_tmp()   # spill folders of crashed runs, which would fill the disk


# Parameters ------
# Right-censoring at the end of the observation window (replays after a like,
# like at first sight): horizons in months, and the variant reported as the
# main estimate (see summarise_ltfs_censoring()). PI to confirm.
censoring_horizons     <- c(6, 12)
censoring_main_variant <- "fixed_horizon_12m"
censoring_main_horizon <- as.numeric(sub("^fixed_horizon_(\\d+)m$", "\\1", censoring_main_variant))   # for the figures
# Genre diversity of playlists: size window and minimum share of tracks with a genre
genre_div_min_tracks   <- 10L
genre_div_max_tracks   <- 200L
genre_div_min_coverage <- 0.8
# Classifier diagnostics: gold standards and model annotations (see
# R/classifier_diagnostics.R). Every (model, gold set) pair of the same domain
# is evaluated. To add a model: add an entry to classifier_models (e.g. a local
# directory of per-category title CSVs, type "local_title_csv_dir"); to add a
# gold standard (e.g. hand-coded editorial titles): add an entry to gold_sets
# (long CSV: title, cat, valeur).
gold_sets <- list(
  # kept on S3 (records_w3/playlists_annotations_gold/), not in the public repo; downloaded to data/ (gitignored)
  users_handcoded = list(file = "data/groundtruth_reconciliation.csv", domain = "users",
                         s3_key = "records_w3/playlists_annotations_gold/groundtruth_reconciliation.csv")
  # editorial_handcoded = list(file = "../editorial_annotation/gold/editorial_gold.csv", domain = "editorial")
)
classifier_models <- list(
  `gpt-5.1` = list(type = "s3_title_csv", path = "records_w3/playlists_annotations/", domain = "users"),
  `gpt-5.1 editorial` = list(type = "local_wide_csv", 
                             path = "data/editorial/editorial_annotated.csv", domain = "editorial")
)
# Hand-coded playlist titles (R/annotation_gold.R): hand-made inputs, kept on S3
# outside the targets store. The coding rules are R/annotation_decisions.R.
annotation_input_keys <- c(
  round1        = "records_w3/playlists_annotations_gold/Playlists annotation.xlsx",
  gold          = "records_w3/playlists_annotations_gold/groundtruth_reconciliation.csv",
  recode        = "records_w3/playlists_annotations_gold/inputs/recode_codes.csv",
  corrections   = "records_w3/playlists_annotations_gold/inputs/corrections_manual.csv",
  owner_group   = "records_w3/playlists_annotations_gold/inputs/round1_owner_group.csv",
  split         = "records_w3/playlists_annotations_gold/inputs/split.csv",
  round1_tracks = "records_w3/playlists_annotations_gold/inputs/round1_tracks.jsonl",
  # the gold's 1,000 all-9 titles before reconciliation: majority code + dissenting coder (JSB, AR, SC)
  coders        = "records_w3/playlists_annotations_gold/inputs/groundtruth_coders.csv",
  # titles of the played-from playlists, fetched from the Deezer API (scripts/fetch_deezer_playlists.py)
  played_titles = "records_w3/playlists_annotations_gold/inputs/played_playlists.jsonl.gz"
)
# Validation set (R/annotation_validation.R): drawn once, then frozen on S3
# (inputs/validation_sample.csv); every title double-coded blind, then reconciled.
annotation_validation_sizes <- c(personal = 1000, friends = 250, editorial = 200, pilot = 50)
annotation_validation_seed  <- 20261206
annotation_validation_sheets_r2 <- c("personal_ctl", "friends_ctl", "editorial")   # round-2 sheets
# round-3 sheets (respondents): own playlists of the non-sharers and of the sharers, other users' playlists; all
# proportional to plays. They correct the shares of plays; the strategies are NOT scored on them.
annotation_validation_sheets_r3 <- c("own_ns", "own_sh", "friends_resp")
# The round-3 sample is drawn once and frozen. Set to TRUE only when the respondents' input is complete: titles of
# the playlists they played from fetched (scripts/list_missing_played_playlists.R, then the API fetch) and the
# input rebuilt. Until then nothing is drawn; until its sheets are coded, the respondents' and non-sharers' shares
# of plays are corrected with the older simple random sample (own playlists) or not at all (other users').
# Drawn and frozen on S3 on 2026-12-20: FALSE since then, so that a lost S3 object gives an empty target, not a
# new draw under the same sample ids (the draw also refuses to run while round-3 sheets are on S3).
annotation_draw_round3 <- FALSE
# Annotation strategies (R/annotation_strategies.R), scored on the search set (tuning: annotation_strategy_scores)
# and on every validation sample (annotation_validation_scores, the numbers the paper reports).
# Predictions are FETCHED from S3 (records_w3/playlists_annotations_gold/predictions/)
# unless annotation_compute is TRUE for their kind: then they are computed
# (llm: paid API calls, minus those in the answer cache; baseline: a few
# minutes, embeddings paid; bert: GPU), uploaded, then fetched. "fixed"
# predictions are only fetched. id = file name, and the name the script writes.
annotation_compute  <- c(llm = FALSE, baseline = FALSE, bert = FALSE)
annotation_strategies <- tibble::tribble(
  ~id,                            ~label,                                              ~family,            ~kind,      ~args,
  "large_v9",                     "Mistral Large 4, few-shot (main)",                   "Main strategy",    "llm",      "run_knn.py --model mistralai/mistral-large-4-0 --prompt playlist_annotation/prompts/joint/v9.txt --batch 50 --effort low --artists --knn 10",
  "bert_xlm-roberta-large",       "XLM-RoBERTa large, fine-tuned",                     "Robustness check", "bert",     "--models FacebookAI/xlm-roberta-large",
  "bert_camembertv2-base",        "CamemBERT v2 base, fine-tuned",                     "Robustness check", "bert",     "--models almanach/camembertv2-base",
  "base_both_qwen3-embedding-8b", "Qwen3 embeddings + TF-IDF, logistic",               "Robustness check", "baseline", "both qwen/qwen3-embedding-8b",
  "base_emb_qwen3-embedding-8b",  "Qwen3 embeddings, logistic",                        "Robustness check", "baseline", "emb qwen/qwen3-embedding-8b",
  "base_emb_bge-m3",              "BGE-M3 embeddings, logistic",                       "Robustness check", "baseline", "emb baai/bge-m3",
  "base_tfidf",                   "Character n-gram TF-IDF, logistic",                 "Robustness check", "baseline", "tfidf"
) |>
  dplyr::mutate(target = gsub("[^A-Za-z0-9]+", "_", id),
                compute = unname(annotation_compute[kind] %in% TRUE),
                deps = rlang::syms(paste0("annotation_py_", kind)))
annotation_prediction_mapped <- tar_map(
  values = dplyr::select(annotation_strategies, id, kind, args, compute, deps, target),
  names = target, unlist = FALSE,
  tar_target(annotation_pred, annotation_prediction(id, kind, args, "search", compute, annotation_eval_files, deps, etags_predictions),
             format = "file", repository = "local")
)
annotation_prediction_targets <- list(
  annotation_prediction_mapped,
  tar_combine(annotation_strategy_files, annotation_prediction_mapped[["annotation_pred"]],
              command = c(!!!.x), format = "file", repository = "local")
)
# Detailed play context (R/analyse_like_dynamics.R). Column names in the RAW
# stream files are UNKNOWN (best guesses; PI to confirm): for each role, the
# first candidate present in a file is used, and make_streams_file() stops
# with the list of available columns if none is. Check first with
# tar_make(streams_schema) (parquet footers only) then tar_read(streams_schema).
stream_context_cols <- list(
  detail = c("context_name", "context_type", "context", "context_detail", "listen_context"),
  id     = c("context_id", "context_item_id")
)
# Source of a play from the detailed context (regular expressions, case
# insensitive, on the detailed context value; see assign_context_sources()).
# context_4 = reco_algo / edito has priority over the algorithmic / editorial
# rules. Own playlists and the favourites playlist are found by context_id.
# CHECK output/all/chk_context_mapping.csv after the first run and adjust.
context_source_rules <- list(
  # Values checked 2026-11-18 on the distinct values of streams$context_type
  # (174 values; counts in notes/numbers_provenance.md §8). context_4 has
  # priority for reco_algo / edito; own playlists and the favourites playlist
  # are found by context_id (most own-playlist plays are context_type
  # "playlist_page").
  favourites   = "^loved_page$|coups?.?de.?c|my_?likes",
  algorithmic  = "flow|mix|radio|autoplay|smart|reco|discover|similar|channel|daily|personali|livestream|blindtest",
  search       = "search|suggest_|songcatcher",
  # "Other library": album and artist pages, plus the user's own library pages
  # (profile, collection, history, recently played, downloads, offline shuffle)
  album_artist = "album|artist|discograph|top_?tracks?|profile_|collection|history|recently_played|downloads|offline|personalsong|player_default",
  editorial    = "editor|chart|tops_|selection|deezer_playlist|partner"
)
# NULL: a context_id equal to one of the user's playlists counts as a play of
# that playlist whatever the detailed context; or a regex the detailed context
# must match (e.g. "playlist|loved|favo") to guard against id collisions.
own_playlist_detail_pattern <- NULL
context_detail_max_levels   <- 40L   # detailed contexts kept as such in the tables, the rest lumped
hazard_max_rank             <- 20L   # like hazard by play rank 1..20, then 21+
# Share of plays going to liked songs (make_liked_listening()). Per-user
# shares: users with at least liked_listening_min_plays plays in the cell.
liked_listening_min_plays   <- 100
# Unlike ratio per user (R/analyse_unlikes.R): users with at least this number of songs liked while playing
unlike_min_clicked          <- 30
# Like routes (R/analyse_like_routes.R): a like made outside a play is dated by its neighbours in the Favourites
# list when they are at most this far apart (one panel each); a play counts as "around the like" within this
# distance of the two dates; "late" = likes more than a year after the user's first play, "all" = every like
like_main_sample            <- "dated_where_possible"   # or "all_removed", "all_kept" (the two bounds)
like_routes_windows         <- c("1 day", "7 days")   # widths in the tables (7 days: sensitivity, appendix)
like_routes_figure_window   <- "1 day"                # width drawn in the figure
like_routes_around          <- "1 day"                # decided 2026-12-18; other distances: table grid (appendix)
like_routes_sample          <- "late"
# Archiving regimes (R/analyse_regimes.R): EXPLORATORY, thresholds to discuss.
# Three-way typology (2026-11-19, agreed with the PI): shares of plays from the
# ARCHIVE (favourites + own playlists), the CATALOGUE (self-directed: album /
# artist pages, search, collection, profile, history, recently played, other
# people's playlists) and DELEGATED listening (algorithmic + editorial).
regime_params <- list(
  t_main = 0.4,          # main threshold: regime = family whose share >= t (argmax if several)
  t_grid = c(0.3, 0.35, 0.4, 0.45, 0.5, NA), # sensitivity grid; NA = plurality (argmax, no threshold)
  denom_main = "known",  # shares among plays of known family ("other" excluded) ...
  denoms = c("known", "all"), # ... and, for robustness, among all plays
  t2 = 0.7,              # archive -> big playlist: favourites share of archive plays >= t2 ...
  eff_big = 2,           # ... or effective number of playlists played < eff_big; archive -> distillation: all others
  n_min_plays_pl = 20,   # N of the feature "own playlists with >= N plays", whole window
  n_min_plays_pl_year = 10, # N, per calendar year
  min_plays = 1000,      # users with fewer plays (whole window) are "insufficient_data"
  min_plays_year = 500,  # same, per calendar year
  k = 3:5                # clusters for the data-driven check
)
# Three-way family of playlist-type contexts (R/analyse_regimes.R,
# make_context_family_mapping()): regex on the detailed context marking
# playlist-type contexts, and the context_4 values whose context_id is not
# interpretable (no match with any respondent's or editorial playlist, checked
# 2026-11-19): their non-matching playlist plays go to "other".
context_family_params <- list(
  playlist_ctx = "playlist",
  unknown_id_context_4 = c("ext", "other", "NA")
)
# Inscription (sorting) regimes (R/analyse_sorting.R): EXPLORATORY. Second
# typology next to the play-based regimes: Gaussian mixture (mclust) on what
# users inscribe (log counts) and how they split it into lists; renewal is a
# second axis, not in the mixture. Scope = users classified by the regimes.
sorting_params <- list(
  features = c("log_n_liked_songs", "log_n_saved_albums", "log_n_saved_artists", "log_n_followed_playlists",
               "log_n_own_playlists", "log_n_tracks_own_pl", "log_n_pl_ge_min",
               "share_largest_list", "log_eff_n_lists", "share_liked_in_own_pl"),
  G = 1:9,               # numbers of components tried (BIC)
  G_profiles = 3:7,      # other solutions also fitted and profiled (besides the BIC-best)
  model_names = NULL,    # mclust covariance models (NULL = all)
  prior = TRUE,          # conjugate prior (mclust::priorControl) against degenerate components
  hc_subset = 2000,      # users in the hierarchical initialisation
  n_boot = 20,           # stability: refits on subsamples
  boot_frac = 0.8,
  seed = 20261120,
  min_tracks_list = 10,  # own playlists "of substance": >= this many tracks
  first_activation_year = 2019, # playlist activations counted from this year on (2018 = left-censored)
  recent_from_year = 2022,      # own playlist "still played" if played in this year or later
  renewal_like_months = 0.5,    # renewal "active": share of active months with >= 1 like >= this ...
  renewal_new_pl = 1            # ... or >= this many new playlists per active year
)
# First names in `person` playlists (R/analyse_first_names.R; decided 2026-12-21): the INSEE national
# first-names file ("Fichier des prénoms", edition of 16 July 2026, births in France 1900-2025; page
# https://www.insee.fr/fr/statistiques/8595130), public open data downloaded by the target first_names_file to
# data/first_names/ (git-ignored, never committed). Lookup: names with >= min_births births in total and >= min_chars
# letters, minus a stop list of names that are common words in music titles and the kinship / self words (both
# documented in R/analyse_first_names.R).
# (If the server cannot reach insee.fr, the alternative is a frozen copy of the zip on S3, fetched like the other inputs.)
first_names_url  <- "https://www.insee.fr/fr/statistiques/fichier/8595130/prenoms-2025-nat_csv.zip"
first_names_dest <- "data/first_names/prenoms-2025-nat_csv.zip"
# md5 of the 2025 edition: a downloaded file with another md5 stops the run (INSEE replaced it); to accept a new
# edition, check it and put its md5 here (or NULL: no check)
first_names_md5  <- "526e0d878161879ec059e0d1b046e3ca"
first_names_params <- list(min_births = 2000, min_chars = 3,
                           stop_words = first_names_stop_default, never = first_names_never_default)
# Hook: CSV (hashed_id, regime_qual) mapping interviewees to panel ids, if it
# exists (unknown). Then add a target validate_regimes_interviews() to the sample's targets.
interviewee_map_file <- NULL

# Targets computed once, for all users ------
global_targets <- list(
  # User data ------
  tar_target(survey,               make_survey_data()),
  tar_target(volume_play_files,    list_volume_play_files(), format = "rds"),
  # Members of the control group and respondents of the group file: share of plays from France (streams_short
  # part- files, the same files as volume_play), declared sharing (survey), the samples they belong to and their cell
  tar_target(candidates,           make_candidates(volume_play_files$Key, sample_params, survey)),
  # ids only, the users of at least one sample: the stream extract and everything after it depend on it, not on the survey
  tar_target(users_base,           make_all_users(candidates)),
  # user_ids: what the extract and the per-user tables depend on (a change of a declared number of users moves
  # users between cells, not in or out of the extract); user_cells: for the passes whose results are kept by cell
  tar_target(user_ids,             dplyr::select(users_base, hashed_id)),
  # Curators' work accounts (owners of playlists of Deezer editor or brand accounts) are in no sample: they keep
  # their plays in the extract, in a cell of their own (R/make_data.R). users_all = users_base with that rule.
  # Plus the former curators identified by hand (no rule finds them; hashed ids on S3 only, never in the repository)
  tar_target(former_curators_file, { etags_fixed_inputs; fetch_s3_file("records_w3/playlists_editorial/former_curators.csv",
                                                       temp_path("former_curators.csv")) },
                                   format = "file", repository = "local"),
  tar_target(excluded_users,       add_former_curators(find_editor_accounts(playlists_raw_all, editorial_raw_file, editor_account_types),
                                                       former_curators_file)),
  tar_target(users_all,            exclude_users(users_base, excluded_users)),
  tar_target(user_cells,           dplyr::select(users_all, hashed_id, cell)),
  # ISEI: frozen snapshot (make_isei_data() needs an interactive Google login).
  # Re-read every run (cheap); downstream only reruns if the snapshot changed.
  tar_target(isei,                 read_isei_snapshot(), cue = tar_cue(mode = "always")),
  # Liked songs etc.
  tar_target(favorites,            make_favorites_data(users = user_ids)),
  tar_target(volume_play,          make_volume_play_data(volume_play_files$Key)),

  # ETags of the hand-made S3 inputs: the downloads below take it as an argument, so they rerun when S3 changes
  tar_target(s3_etags,             s3_etags_listing(), cue = tar_cue("always")),
  # (the etags_* targets: each download reruns only when its own files change on S3)
  tar_target(etags_fixed_inputs,   etags_of(s3_etags, c("records_w3/playlists_played/automatic_favourites_ids.csv",
                                                        "records_w3/playlists_played/creator_followers.csv",
                                                        "records_w3/playlists_played/creator_coding.csv",
                                                        "records_w3/playlists_editorial/deezer_editorial_playlists.csv",
                                                        "records_w3/playlists_editorial/editorial_annotated.csv",
                                                        "records_w3/playlists_editorial/former_curators.csv",
                                                        unlist(purrr::map(gold_sets, "s3_key")))),
                                   format = "rds", repository = "local"),
  tar_target(etags_annotation_inputs, etags_of(s3_etags, annotation_input_keys), format = "rds", repository = "local"),
  tar_target(etags_predictions,    etags_of(s3_etags, pattern = paste0("^", annotation_s3_folder, "/predictions/")), format = "rds", repository = "local"),
  tar_target(etags_production,     etags_of(s3_etags, pattern = annotation_production_pattern), format = "rds", repository = "local"),
  tar_target(automatic_favourites_file, { etags_fixed_inputs; fetch_s3_file("records_w3/playlists_played/automatic_favourites_ids.csv",
                                                      temp_path("automatic_favourites_ids.csv")) },
                                    format = "file", repository = "local"),
  # Creators of the other users' playlists played from: followers and followees of the account (Deezer API,
  # scripts/fetch_creator_followers.py and fetch_creator_followings.py; hashed creator key, no account id)
  tar_target(creator_followers_file, { etags_fixed_inputs; fetch_s3_file("records_w3/playlists_played/creator_followers.csv",
                                                      temp_path("creator_followers.csv")) },
                                    format = "file", repository = "local"),
  tar_target(creator_types,        read_creator_types(creator_followers_file, creator_min_followers, creator_min_ratio)),
  # The rule against 600 creators coded by hand (appendix): errors of the rule and of its neighbours
  # (output/all/meth_annot_creator_rule.csv). The coded sheet has account names: S3 only, never in the repo.
  tar_target(creator_coding_file,  { etags_fixed_inputs; fetch_s3_file("records_w3/playlists_played/creator_coding.csv",
                                                      temp_path("creator_coding.csv")) },
                                    format = "file", repository = "local"),
  tar_target(creator_rule_validation, validate_creator_rule(creator_coding_file, creator_followers_file,
                                                            creator_min_followers, creator_min_ratio),
             repository = "local"),
  tar_target(playlists_raw_all,    make_playlist_data(users = user_ids, automatic_favourites_file)),
  # GPT-5.1 labels (legacy): listing (with ETags) re-run every time; used by the classifier diagnostics only.
  tar_target(playlists_annotation_data_files, list_playlists_annotation_data_files(),
             format = "rds", cue = tar_cue(mode = "always")),
  # Production labels (Mistral batch, R/annotation_production.R), joined by playlist id in each sample
  tar_target(annotation_production_pred_file, fetch_production_pred_files(etags_production),
                                    format = "file", repository = "local"),
  tar_target(annotation_production_labels, read_production_labels(annotation_production_pred_file)),

  ## Streaming data ------
  tar_target(streaming_data_files, list_streaming_data_files(), format = "rds"),
  # Schema of the raw stream files (parquet footers only: cheap)
  tar_target(streams_schema,       make_streams_schema(streaming_data_files), format = "rds"),
  # One DuckDB pass over the 19 files on S3 -> plays of all users, with the
  # detailed context, on S3 (the target holds the address of the table)
  tar_target(streams_file,         make_streams_file(streaming_data_files, user_ids, streams_schema, stream_context_cols,
                                                     dir = file.path(s3_tables_dir, "streams")), format = "rds"),
  tar_target(stream_users,         { streams_file; read_stream_users(streams_file) }),

  # Likes: the favourites table (one row per user and song) and the plays not counted as listened that carry a
  # like click or concern a favourite (read by the like analyses only; notes/like_routes_plan.md section 8)
  tar_target(favourite_songs,      make_favourite_songs(favorites)),
  tar_target(nonlistened_file,     make_nonlistened_file(streaming_data_files, streams_file, favourite_songs, streams_schema,
                                                         stream_context_cols, dir = file.path(s3_tables_dir, "streams_nonlistened")),
             format = "rds"),
  # Observation window and plays by context, by cell; the end of the window is that of all users (date of the export)
  tar_target(streams_overview_all, make_streams_overview(streams_file, cells = user_cells), format = "rds"),
  tar_target(window_end,           window_end_all(streams_overview_all), format = "rds"),

  # Like at first sight: one row per user x song (~65M rows: parquet files on S3, not loaded in R)
  # Left-censoring: "fixed" logic only (notes/code_audit.md, bug 2).
  tar_target(favorites_replayed_file,     make_favorites_replayed_file(streams_file, "fixed",
                                                                       path = file.path(s3_tables_dir, "favorites_replayed_fixed"),
                                                                       horizons_months = censoring_horizons,
                                                                       nonlistened_file = nonlistened_file,
                                                                       favourite_songs = favourite_songs),
             format = "rds"),
  # Context of plays before/after the like ("the song leaves the algorithm"): counts by cell
  tar_target(context_around_like_all, make_context_around_like(streams_file, cells = user_cells)),

  # Classifier quality (R/classifier_diagnostics.R) ------
  tar_target(gold_files,            { etags_fixed_inputs; purrr::map_chr(gold_sets, function(g)
                                      if(!is.null(g$s3_key)) fetch_s3_file(g$s3_key, g$file) else g$file) },
                                    format = "file", repository = "local"),
  tar_target(gold_standards,        { gold_files; read_gold_standards(gold_files, gold_sets) }),
  # local annotation files of the models (tracked so that changes trigger a rebuild)
  tar_target(classifier_local_files, { editorial_annotated_file  # downloaded first (see below)
                                    unlist(purrr::map(Filter(function(m) m$type != "s3_title_csv", classifier_models),
                                                       function(m) if(dir.exists(m$path)) list.files(m$path, full.names = TRUE) else m$path)) },
                                    format = "file", repository = "local"),
  tar_target(classifier_annotations, { classifier_local_files
                                       read_model_annotations(classifier_models, playlists_annotation_data_files) }),
  tar_target(classifier_diagnostics, compute_classifier_diagnostics(classifier_annotations, gold_standards), repository = "local"),
  tar_target(classifier_diagnostics_legacy_file, "data/diagnostics_gpt5.1.csv",
                                    format = "file", repository = "local"),
  tar_target(classifier_diagnostics_legacy, read_classifier_diagnostics_legacy(classifier_diagnostics_legacy_file)),

  # Hand-coded titles, validation samples, strategies (R/annotation_*.R): the same for every sample ------
  tar_target(annotation_input_files, { etags_annotation_inputs; fetch_annotation_inputs(annotation_input_keys) },
                                    format = "file", repository = "local"),
  # one row per coding, rules applied; attributes: contested codes, number of tracklist corrections
  tar_target(annotation_dev_set,    build_annotation_dev_set(setNames(annotation_input_files, names(annotation_input_keys))),
                                    format = "rds"),
  tar_target(annotation_contested_file, write_annotation_contested(annotation_dev_set, "data/annotation/contested_codes.csv"),
                                    format = "file", repository = "local"),
  tar_target(annotation_intercoder, compute_intercoder_agreement(
                                      annotation_input_files[names(annotation_input_keys) == "coders"],
                                      annotation_input_files[names(annotation_input_keys) == "gold"])),
  # The validation samples are drawn once and frozen on S3: these targets fetch them. A draw (S3 object absent) uses
  # the sample each was designed for: the respondents for the first sample and for round 3, the control group for round 2.
  tar_target(annotation_validation_sample, draw_annotation_validation_sample(
                                      playlists_raw_respondents, played_playlists_respondents,
                                      annotation_input_files[names(annotation_input_keys) == "played_titles"], editorial_raw_file,
                                      annotation_input_files[names(annotation_input_keys) == "round1"],
                                      annotation_validation_sizes, annotation_validation_seed),
                                    format = "file", repository = "local"),
  tar_target(annotation_validation_sheets, write_annotation_validation_sheets(annotation_validation_sample),
                                    format = "file", repository = "local"),
  # validation eval sets (data/annotation/eval_validation_<sheet>.csv) from the finalized codes on S3 (checked at
  # every run: a newly finalized batch updates them); tracklist artists frozen on S3
  tar_target(annotation_validation_tracks, fetch_validation_tracks(annotation_validation_sample),
                                    format = "file", repository = "local"),
  # Round 2 (2026-12-07, R/annotation_control.R): 500 personal and 250 friends' titles of the control group (sheets
  # personal_ctl, friends_ctl), the 150 non-pilot editorial titles kept (sheet editorial)
  tar_target(annotation_validation_sample_round2, draw_annotation_validation_round2(
                                      annotation_production_input_control, annotation_validation_sample,
                                      annotation_input_files[names(annotation_input_keys) == "played_titles"]),
                                    format = "file", repository = "local"),
  tar_target(annotation_validation_sheets_round2, write_annotation_validation_sheets(annotation_validation_sample_round2),
                                    format = "file", repository = "local"),
  # Round 3 (2026-12-20, R/annotation_control.R): own playlists of the non-sharers (own_ns, 250) and of the sharers
  # (own_sh, 150), other users' playlists played by the respondents (friends_resp, 100), all proportional to plays;
  # drawn once from the respondents' input when annotation_draw_round3 is TRUE (nothing until then)
  tar_target(annotation_validation_sample_round3, draw_annotation_validation_round3(
                                      annotation_production_input_respondents, played_playlists_respondents,
                                      played_playlists_nonsharers, draw = annotation_draw_round3),
                                    format = "file", repository = "local", cue = tar_cue("always")),
  tar_target(annotation_validation_frame_round3, fetch_round3_frame(annotation_validation_sample_round3),
                                    format = "file", repository = "local"),
  tar_target(annotation_validation_sheets_round3, if(length(annotation_validation_sample_round3))
                                      write_annotation_validation_sheets(annotation_validation_sample_round3, coders = "coder1") else character(0),   # one coder
                                    format = "file", repository = "local"),
  tar_target(annotation_validation_final, fetch_validation_final(c("personal", "pilot", annotation_validation_sheets_r2,
                                                                   annotation_validation_sheets_r3)),
                                    format = "file", repository = "local", cue = tar_cue("always")),
  # Double coding by a second coder on a subsample (R/annotation_double_coding.R): the subsample (frozen on S3); the
  # agreement is computed per sample, on the sheets that correct its shares
  tar_target(annotation_double_coding_files, draw_double_coding_sample(
                                      annotation_validation_final[!sub("^validation_(.*)_coder1_final\\.csv$", "\\1", basename(annotation_validation_final)) %in%
                                                                  annotation_validation_sheets_r3]),   # round 3 is not double-coded
                                    format = "file", repository = "local"),
  tar_target(annotation_validation_eval_files, purrr::map_chr(seq_along(annotation_validation_final), function(i){
                                      sh <- sub("^validation_(.*)_coder1_final\\.csv$", "\\1", basename(annotation_validation_final[i]))   # names are lost when a file target is reloaded
                                      write_validation_eval_set(annotation_validation_final[i], annotation_validation_tracks,
                                                                if(sh %in% annotation_validation_sheets_r2) annotation_validation_sample_round2
                                                                else if(sh %in% annotation_validation_sheets_r3) annotation_validation_sample_round3
                                                                else annotation_validation_sample, sh) }),
                                    format = "file", repository = "local"),
  # data/annotation/eval_<set>.csv, one per set of the split (never open eval_check.csv)
  tar_target(annotation_eval_files, write_annotation_eval_sets(annotation_dev_set,
                                      annotation_input_files[names(annotation_input_keys) == "split"],
                                      annotation_input_files[names(annotation_input_keys) == "round1_tracks"]),
                                    format = "file", repository = "local"),
  # scripts (and prompts) each kind of strategy runs: a change reruns that kind only (when it is computed)
  tar_target(annotation_py_llm,     c("playlist_annotation/run_experiment.py", "playlist_annotation/run_knn.py",
                                      unique(na.omit(stringr::str_extract(annotation_strategies$args, "(?<=--prompt )\\S+")))),
                                    format = "file", repository = "local"),
  tar_target(annotation_py_baseline, c("playlist_annotation/run_experiment.py", "playlist_annotation/baselines.py"),
                                    format = "file", repository = "local"),
  tar_target(annotation_py_bert,    "playlist_annotation/bert_baseline.py", format = "file", repository = "local"),
  tar_target(annotation_py_fixed,   "none", format = "rds"),   # fixed predictions run no script
  annotation_prediction_targets,
  tar_target(annotation_strategy_scores, score_annotation_strategies(
                                      annotation_eval_files[basename(annotation_eval_files) == "eval_search.csv"],
                                      annotation_strategy_files, annotation_strategies)),
  # every validation sample scored separately and pooled (notes/validation_plan.md); predictions re-fetched from S3 at each run
  tar_target(annotation_validation_pred_files, fetch_validation_predictions(annotation_strategies),
                                    format = "file", repository = "local", cue = tar_cue("always")),
  tar_target(annotation_validation_scores, score_validation_samples(annotation_validation_eval_files,
                                    annotation_validation_pred_files, annotation_strategies)),
  tar_target(gg_annotation_strategies, plot_annotation_strategies(annotation_strategy_scores, "search"),
                                    repository = "local", format = "file"),
  tar_target(groundtruth_file,      { gold_files; gold_sets$users_handcoded$file },   # downloaded by gold_files
                                    format = "file", repository = "local"),
  tar_target(groundtruth_summary,   summarise_groundtruth(groundtruth_file)),
  # DSL correction of the shares with the hand-coded validation samples (R/annotation_dsl.R)
  tar_target(dsl_gold,              build_dsl_gold(annotation_validation_final,
                                                   c(annotation_validation_sample, annotation_validation_sample_round2,
                                                     annotation_validation_sample_round3))),
  tar_target(no_frame,              NULL, format = "rds"),   # frame of a sample that is its own frame (see sample_values)

  # First names (R/analyse_first_names.R): the INSEE file (downloaded, stops with a message on failure) and the lookup
  tar_target(first_names_file,      download_first_names(first_names_url, first_names_dest, md5 = first_names_md5),
                                    format = "file", repository = "local"),
  tar_target(first_names,           build_first_names_lookup(first_names_file, first_names_params$min_births,
                                                             first_names_params$min_chars, first_names_params$stop_words,
                                                             first_names_params$never, url = first_names_url),
                                    format = "rds", repository = "local"),
  # sensitivity: min_births 500 and 10,000, and no stop list (first_names_sensitivity_<sample>)
  tar_target(first_names_variants,  build_first_names_variants(first_names_file, first_names_params, url = first_names_url),
                                    format = "rds", repository = "local"),

  # Genre diversity of playlists (R/analyse_genre_diversity.R): per playlist, all users ------
  tar_target(playlist_genre_counts_dir, make_playlist_genre_counts(playlists_raw_all),   # ids only: annotation updates do not rerun it
                                    format = "file", repository = "local"),
  tar_target(playlist_genre_diversity, compute_playlist_genre_diversity(playlist_genre_counts_dir,
                                        # the smallest in-sample playlist has this many genred tracks (rarefied richness defined for all)
                                        rarefy_m = as.integer(ceiling(genre_div_min_tracks * genre_div_min_coverage)))),

  # Editorial playlists ------
  # Kept on S3 (records_w3/playlists_editorial/), not in the public repo; downloaded to data/editorial/ (gitignored)
  tar_target(editorial_raw_file,    { etags_fixed_inputs; fetch_s3_file("records_w3/playlists_editorial/deezer_editorial_playlists.csv",
                                                  "data/editorial/deezer_editorial_playlists.csv") },
                                    format = "file", repository = "local"),
  tar_target(editorial_annotated_file, { etags_fixed_inputs; fetch_s3_file("records_w3/playlists_editorial/editorial_annotated.csv",
                                                     "data/editorial/editorial_annotated.csv") },
                                    format = "file", repository = "local"),
  tar_target(editorial,             read_editorial_annotated(editorial_annotated_file)),
  tar_target(editorial_accounts,    count_editorial_accounts(editorial_raw_file)),
  tar_target(editorial_shares,      compute_editorial_shares(editorial)),
  tar_target(editorial_misc,        summarise_editorial_misc(editorial)),

  # Passes over the plays (bucket loop, R/analyze_favorites.R): once for all users ------
  # Context mapping: ONE definition (source and family of each context, detailed contexts kept as such), made on
  # the plays of all users; counts also by cell. CHECK output/all/chk_context_mapping.csv after a run.
  tar_target(context_mapping_all,   make_context_mapping(streams_file, playlists_raw_all, context_source_rules,
                                                         own_playlist_detail_pattern, context_detail_max_levels, cells = user_cells),
                                    format = "rds", repository = "local"),
  tar_target(context_family_map,    make_context_family_mapping(context_mapping_all, context_family_params), repository = "local"),
  # Playlists played from: own (per user), other (by cell and public playlist id)
  tar_target(played_playlists_all,  make_played_playlists(streams_file, context_family_map, playlists_raw_all,
                                                          editorial_raw_file, cells = user_cells),
                                    format = "rds"),
  # Like routes (R/analyse_like_routes.R): one row per favourite, all users
  tar_target(like_routes_file,      make_like_routes_file(streams_file, nonlistened_file, favourite_songs, context_family_map,
                                                          playlists_raw_all, editorial_raw_file, window_end),
                                    format = "file", repository = "local"),
  # Dynamics of the like: counts by cell
  tar_target(like_dynamics_all,     make_like_dynamics(streams_file, context_family_map, playlists_raw_all, editorial_raw_file,
                                                       window_end,
                                                       horizons_months = censoring_horizons,
                                                       max_rank = hazard_max_rank,
                                                       nonlistened_file = nonlistened_file,
                                                       favourite_songs = favourite_songs,
                                                       like_routes_file = like_routes_file, cells = user_cells),
                                    format = "rds"),
  # Share of listening going to liked songs: one row per user (uid of the extract) x variant x dimension
  tar_target(liked_listening_all,   make_liked_listening(streams_file, context_family_map, playlists_raw_all, editorial_raw_file, favorites,
                                                         window_end,
                                                         horizons_months = censoring_horizons,
                                                         nonlistened_file = nonlistened_file),
                                    format = "rds"),
  tar_target(playlist_membership_file, make_playlist_membership_file(playlists_raw_all),
                                    format = "file", repository = "local"),
  # Play profiles per user and year; realised family per context by cell
  tar_target(user_play_profiles_all, make_user_play_profiles(streams_file, context_family_map, playlists_raw_all,
                                                            playlist_membership_file, editorial_raw_file, cells = user_cells),
                                    format = "rds"),
  # One row per user and clicked song; catalogue evidence from all users
  tar_target(like_clicks_file,      make_like_clicks_file(streams_file, nonlistened_file, favourite_songs, playlist_membership_file),
                                    format = "file", repository = "local"),

  # Checks of the like data (R/check_like_sources.R): all users, counts only ------
  tar_target(check_fav_sources_out,   check_fav_sources(favorites, playlists_raw_all), repository = "local"),
  tar_target(check_missing_fav_out,   check_missing_fav_playlists(favorites, playlists_raw_all), repository = "local"),
  tar_target(check_click_sources_out, check_click_sources(streams_file, favorites, playlists_raw_all), repository = "local"),
  tar_target(check_nonlistened_out,   check_nonlistened_plays(streaming_data_files, user_ids, favorites), repository = "local")
)

# Targets of one sample ------
# st(): a target of a sample. Its command runs inside with_sample(), so the files it writes go to output/<sample>/.
# In tar_map() below, `sample` becomes the sample's name and every name defined here gets the suffix _<sample>;
# `frame_pi`, `frame_playlists` and `survey_s` become the targets of the sample's row in sample_values.
st <- function(name, command, ...)
  tar_target_raw(deparse(substitute(name)), bquote(with_sample(sample, .(substitute(command)))), ...)

# A sample that is a subpopulation of another one (non-sharers among respondents) is estimated as a domain of that
# frame: it uses the frame's inclusion probabilities, and the frame's own playlists are not "friends'" playlists.
sample_values <- tibble::tibble(
  sample          = sample_names,                                                       # nonsharers, respondents, control
  frame_pi        = rlang::syms(c("dsl_pi_respondents", "no_frame", "no_frame")),
  frame_playlists = rlang::syms(c("playlists_raw_respondents", "no_frame", "no_frame")),
  # the survey, for the samples that have one (the control group's targets do not depend on it)
  survey_s        = rlang::syms(c("survey", "survey", "no_frame")))

if(use_socdem) stop("use_socdem: not wired in the one-pass design (map these targets over the samples with a survey only, and pass their results to make_misc_numbers())")
socdem_sample_targets <- if(use_socdem) list(
  st(gg_nopl_socdem_ridge,  plot_noplaylists_socdem(users_playlists), repository = "local", format = "file"),
  st(gg_nopl_socdem_boxpl,  plot_noplaylists_socdem(users_playlists, .type = "boxplot"), repository = "local", format = "file"),
  st(gg_nopl_poisson,       plot_noplaylists_poisson(users_playlists), repository = "local", format = "file"),
  st(gg_nopl_negbin,        plot_noplaylists_poisson(users_playlists, family = "negbin"), repository = "local", format = "file"),
  st(gg_pl_ann_socdem,      plot_pl_annotations_bysocdem(users_playlists), repository = "local", format = "file"),
  st(gg_typepl_poisson,     plot_typeplaylists_poisson(users_playlists), repository = "local", format = "file"),
  st(gg_typepl_negbin,      plot_typeplaylists_poisson(users_playlists, family = "negbin"), repository = "local", format = "file"),
  st(tbl_poisson_negbin,    compare_poisson_negbin(users_playlists), repository = "local", format = "file"),
  st(playlists_socdem,      summarise_playlists_by_socdem(users_playlists)),
  st(gg_regimes_socdem,     plot_regimes_bysocdem(regimes_summary), repository = "local", format = "file")
) else list()

sample_targets <- tar_map(
  values = sample_values, names = sample, unlist = FALSE,
  # Users ------
  st(users,                make_sample_users(users_all, sample)),
  st(sample_candidates,    make_sample_candidates(candidates, sample, excluded_users)),
  st(user_groups,          make_user_groups(sample_candidates)),
  st(sample_numbers,       summarise_sample(sample_candidates, users, c(sample_params, list(sample = sample)),
                                            n_survey = if(is.null(survey_s)) NULL else nrow(survey_s))),
  st(cells,                sample_cells(sample, unique(users_all$cell)), format = "rds"),
  # Playlists: the sample's users' playlists, with the production labels
  st(playlists_raw,        of_users(playlists_raw_all, users)),
  st(playlists,            add_production_labels(annotation_production_labels, playlists_raw)),
  st(users_playlists,      make_users_playlists_data(users, playlists, isei, volume_play,
                                                     survey = survey_s)),
  st(gg_noplaylists,       plot_noplaylists(users_playlists), repository = "local", format = "file"),
  st(gg_pl_annotations,    plot_pl_annotations(users_playlists), repository = "local", format = "file"),

  # Like at first sight (the pairs of the sample's users in the table of all users) ------
  st(streams_overview,     subset_streams_overview(streams_overview_all, cells)),
  st(ltfs_summary,         summarise_like_at_first_sight(c(fixed = favorites_replayed_file), users = users),
                           repository = "local", format = "file"),
  st(gg_ltfsight,          plot_like_at_first_sight(favorites_replayed_file, window_end, censoring_main_horizon, .what = "raw", users = users),
                           repository = "local", format = "file"),
  # Right-censoring sensitivity: main estimate + variants (also writes sens_rq1_like_rank_censoring.csv)
  st(ltfs_censoring,       summarise_ltfs_censoring(favorites_replayed_file, window_end,
                                                    horizons_months = censoring_horizons,
                                                    main_variant = censoring_main_variant, users = users), repository = "local"),
  st(context_around_like,  subset_context_around_like(context_around_like_all, cells)),
  st(gg_context_around_like, plot_context_around_like(context_around_like), repository = "local", format = "file"),

  # Annotation input of the sample: every title to label (own playlists + user and editorial playlists played
  # from, with top-5 artists), and those without a label yet (the input of the next batch run)
  st(played_playlists,     subset_played_playlists(played_playlists_all, users, cells), format = "rds"),
  st(annotation_production_input, build_annotation_input(playlists_raw, played_playlists,
                                      annotation_input_files[names(annotation_input_keys) == "played_titles"], editorial_raw_file,
                                      automatic_favourites_file,
                                      dest = paste0("data/annotation/production/annotation_input_", sample, ".csv"),
                                      frame_playlists_raw = frame_playlists),
                           format = "file", repository = "local"),
  st(annotation_todo_file, write_annotation_todo(annotation_production_input, annotation_production_labels,
                                      dest = paste0("data/annotation/production/annotation_todo_", sample, ".csv")),
                           format = "file", repository = "local"),
  # Agreement with the second coder, on the sheets that correct this sample's shares (NULL until the filled sheet is on S3)
  st(annotation_double_coding_agreement, compute_double_coding_agreement(
                                      annotation_double_coding_files[grepl("\\.csv$", annotation_double_coding_files)],
                                      annotation_validation_final, sheets = unique(unlist(dsl_sheets_by_sample[[sample]]))),
                           format = "rds", cue = tar_cue("always")),

  # Genre diversity by playlist type ------
  st(genre_div,            summarise_genre_diversity_by_type(playlist_genre_diversity, playlists,
                                                             min_tracks = genre_div_min_tracks,
                                                             max_tracks = genre_div_max_tracks,
                                                             min_coverage = genre_div_min_coverage,
                                                             genre_counts_dir = playlist_genre_counts_dir),
                           format = "rds", repository = "local"),
  st(gg_genre_div,         plot_genre_diversity_by_type(genre_div), repository = "local", format = "file"),
  st(gg_genre_div_subsets, plot_genre_diversity_by_type(genre_div, by_subset = TRUE,
                             filename = out_path("sens_rq2_genre_diversity_single_label.png")),
                           repository = "local", format = "file"),
  st(editorial_vs_users,   compare_editorial_users(editorial_shares, desc_stats), repository = "local"),
  st(gg_editorial_vs_users, plot_editorial_vs_users(editorial_vs_users), repository = "local", format = "file"),

  # Playlist types (RQ2, R/analyse_playlist_types.R) ------
  st(type_shares_dsl,      dsl_playlist_shares(playlists, dsl_gold, sheets = dsl_sheets_by_sample[[sample]]$own), repository = "local"),
  st(types_table,          make_playlist_types_table(desc_stats, type_shares_dsl), repository = "local"),
  st(type_prevalence,      summarise_type_prevalence(playlists), format = "rds", repository = "local"),
  st(type_cooccurrence,    summarise_type_cooccurrence(playlists), repository = "local"),
  st(gg_type_cooccurrence, plot_type_cooccurrence(type_cooccurrence), repository = "local", format = "file"),
  st(type_prevalence_sim,  simulate_type_prevalence(playlists, dsl_gold, type_prevalence, sheets = dsl_sheets_by_sample[[sample]]$own),
                           format = "rds", repository = "local"),
  st(gg_type_prevalence,   plot_type_prevalence(type_prevalence_sim), repository = "local", format = "file"),
  st(liked_share,          summarise_liked_share_by_type(playlists, playlist_membership_file, favorites, like_clicks_file),
                           repository = "local"),
  st(gg_liked_share,       plot_liked_share_by_type(liked_share), repository = "local", format = "file"),
  st(played_scope,         summarise_played_playlists_scope(played_playlists, playlists, editorial), repository = "local"),
  # Share of plays by playlist type: own, friends' and editorial playlists, DSL-corrected (R/analyse_played_types.R).
  # dsl_pi: inclusion probabilities of the samples proportional to plays in this sample's plays; a subpopulation
  # sample uses its frame's (frame_pi)
  st(dsl_pi,               if(!is.null(frame_pi)) NULL else   # a subpopulation sample has no probabilities of its own
                             compute_dsl_frame_pi(played_playlists, annotation_production_input, annotation_production_labels,
                                                  dsl_gold, dsl_sheets_by_sample[[sample]], sample),
                           format = "rds", repository = "local"),
  st(played_type_shares,   summarise_played_type_shares(played_playlists, annotation_production_input,
                                                        annotation_production_labels, dsl_gold,
                                                        sheets = dsl_sheets_by_sample[[sample]], frame_pi = frame_pi,
                                                        round3_frame_file = annotation_validation_frame_round3,
                                                        creator_types = creator_types),
                           format = "rds", repository = "local"),
  st(gg_played_type_shares, plot_played_type_shares(played_type_shares), repository = "local", format = "file"),
  st(playlist_types_numbers, bind_rows(misc_playlist_types(types_table, type_prevalence, liked_share, played_scope,
                                                           type_prevalence_sim),
                                       misc_played_types(played_type_shares), misc_type_pairs(type_cooccurrence),
                                       misc_creator_rule(creator_rule_validation)), repository = "local"),

  # Supplementary materials (R/analyse_supplementary.R) ------
  st(desc_stats,           compute_descriptive_stats(playlists, users, users_playlists), format = "rds"),
  st(tbl_supp_desc,        write_descriptive_stats(desc_stats), repository = "local", format = "file"),

  # Like dynamics (R/analyse_like_dynamics.R): the sample's counts ------
  # the mapping of all users with the sample's counts (written to output/<sample>/chk_context_mapping.csv)
  st(context_mapping,      subset_context_mapping(context_mapping_all, cells), repository = "local"),
  st(context_family_table, make_context_family_mapping(context_mapping, context_family_params), repository = "local"),
  st(like_dynamics,        subset_like_dynamics(like_dynamics_all, cells), format = "rds"),
  # the three treatments of the likes made outside a play, side by side
  st(like_samples_comparison, summarise_like_samples(like_dynamics), repository = "local"),
  st(like_hazard,          summarise_like_hazard(like_dynamics, sample = like_main_sample), repository = "local"),
  st(gg_like_hazard,       plot_like_hazard(like_hazard, censoring_main_variant), repository = "local", format = "file"),
  st(never_liked_survival, summarise_never_liked_survival(like_dynamics, sample = like_main_sample), repository = "local"),
  st(gg_lasting_love,      plot_lasting_love(never_liked_survival, censoring_main_variant), repository = "local", format = "file"),
  st(first_play_like_rates, summarise_first_play_like_rates(like_dynamics), repository = "local"),
  st(replays_by_source,    summarise_replays_by_source(like_dynamics, sample = like_main_sample), repository = "local"),
  st(like_dynamics_numbers, bind_rows(misc_like_dynamics(like_hazard, never_liked_survival, first_play_like_rates,
                                                         replays_by_source, context_mapping,
                                                         main_variant = censoring_main_variant),
                                      misc_like_samples(like_samples_comparison, censoring_main_variant)),
                           repository = "local"),
  # Share of listening going to liked songs
  st(liked_listening,      subset_liked_listening(liked_listening_all, stream_users, users), format = "rds"),
  st(liked_listening_share, summarise_liked_listening(liked_listening, min_plays = liked_listening_min_plays), repository = "local"),
  st(like_click_coverage,  summarise_like_click_coverage(liked_listening), repository = "local"),
  st(liked_listening_numbers, bind_rows(misc_liked_listening(liked_listening_share, main_variant = censoring_main_variant),
                                        misc_like_click_coverage(like_click_coverage, main_variant = censoring_main_variant)),
                           repository = "local"),
  # How songs enter the favourites (R/analyse_like_routes.R; notes/like_routes_plan.md)
  st(like_routes,          make_like_routes(like_routes_file, users = users, favourite_songs = favourite_songs), format = "rds"),
  st(like_routes_summary,  summarise_like_routes(like_routes, windows = like_routes_windows, around = like_routes_around),
                           repository = "local"),
  st(gg_like_routes,       plot_like_routes(like_routes_summary, sample = like_routes_sample,
                                            window = like_routes_figure_window), repository = "local", format = "file"),
  st(like_routes_numbers,  misc_like_routes(like_routes_summary), repository = "local"),

  # Archiving regimes (R/analyse_regimes.R), EXPLORATORY ------
  st(user_play_profiles,   subset_user_play_profiles(user_play_profiles_all, users, cells), format = "rds"),
  st(context_family_plays, summarise_context_family_plays(user_play_profiles), repository = "local"),
  st(gg_plays_by_source,   plot_plays_by_source(context_family_plays), repository = "local", format = "file"),
  st(flow_numbers,         misc_flow(context_family_plays), repository = "local"),
  st(user_regimes,         make_user_regimes(user_play_profiles, playlists_raw, regime_params), format = "rds"),
  st(regimes_clusters,     cluster_regimes(user_regimes, ks = regime_params$k), format = "rds"),
  st(regimes_summary,      summarise_regimes(user_regimes, regimes_clusters, users_playlists, regime_params),
                           format = "rds", repository = "local"),
  # Unlikes (R/analyse_unlikes.R): clicks, favourites and reference rates of the sample; catalogue evidence from all users
  st(unlikes,              summarise_unlikes(like_clicks_file, favourite_songs, playlist_membership_file,
                                             window_end, min_clicked = unlike_min_clicked, users = users),
                           format = "rds", repository = "local"),
  st(unlikes_by_regime,    summarise_unlikes_by_regime(unlikes, user_regimes), repository = "local"),
  st(gg_regimes_features,  plot_regimes_features(user_regimes, regime_params, unlikes), repository = "local", format = "file"),
  st(gg_regimes_shares,    plot_regimes_shares(user_regimes, regime_params), repository = "local", format = "file"),
  st(gg_regimes_shares_ternary, plot_regimes_shares_ternary(user_regimes, regime_params), repository = "local", format = "file"),
  st(gg_regimes_archive_ternary, plot_regimes_archive_ternary(user_regimes, regime_params), repository = "local", format = "file"),
  st(regimes_numbers,      bind_rows(misc_regimes(regimes_summary, user_regimes, regime_params),
                                     misc_unlikes(unlikes, unlikes_by_regime)), repository = "local"),

  # Comparison of the samples (R/analyse_sample_comparison.R) ------
  # headline statistics: whole sample, groups of declared sharing (survey), strata common to the samples
  st(headline_by_group,    summarise_headline_by_group(users, user_groups, user_regimes, liked_listening, stream_users,
                                                       playlists, users_playlists, favourite_songs, played_playlists,
                                                       dsl_gold, dsl_sheets_by_sample[[sample]]$own, regime_params,
                                                       min_plays_liked = liked_listening_min_plays),
                           repository = "local"),
  # types of own playlists by declared number of users (NULL where no user declares several)
  # (step 1 of notes/person_sharing_test.md: models without the total number of playlists, pooled shares, contrasts
  # with the other types, cells, excess share; R/analyse_sharing.R)
  st(sharing_types,        if(sample != "respondents") NULL else analyse_sharing_types(playlists, users, user_groups, survey_s,
                                                                                         played_own = played_playlists$own),
                           format = "rds", repository = "local"),
  # the same comparison on hand codes (sheet personal as two domains, clustered by title; plays from own_ns / own_sh),
  # confusion counts, "at least one" under classifier error, content of the playlists: respondents only
  st(sharing_types_dsl,    if(sample != "respondents") NULL else
                             dsl_sharing_difference(playlists, dsl_gold, user_groups, played_playlists, annotation_production_input,
                                                    annotation_production_labels, annotation_validation_frame_round3,
                                                    sheets = dsl_sheets_by_sample[[sample]]),
                           format = "rds", repository = "local"),
  st(sharing_confusion,    if(sample != "respondents") NULL else
                             count_sharing_confusion(playlists, dsl_gold, user_groups,
                                                     sheets = c(dsl_sheets_by_sample[[sample]]$own, dsl_sheets_by_sample[[sample]]$own_plays)),
                           format = "rds", repository = "local"),
  st(type_prevalence_sim_by_sharing, if(sample != "respondents") NULL else
                             simulate_type_prevalence_by_group(playlists, dsl_gold, user_groups, sheets = dsl_sheets_by_sample[[sample]]$own),
                           format = "rds", repository = "local"),
  st(sharing_content,      if(sample != "respondents") NULL else
                             summarise_sharing_content(playlists, user_groups, playlist_membership_file, favorites, like_clicks_file,
                                                       genre_counts_dir = playlist_genre_counts_dir, genre_min_tracks = genre_div_min_tracks),
                           format = "rds", repository = "local"),
  # Recurring first names in `person` playlists (R/analyse_first_names.R): counts per account (no name, no title),
  # the sample's summary, the check on hand codes (counts), and against declared users (respondents only)
  st(first_name_accounts,  first_name_accounts_table(playlists, played_playlists$own, first_names)),
  st(first_names_summary,  summarise_first_names(first_name_accounts, first_names), repository = "local"),
  st(first_names_gold_check, first_names_gold_counts(playlists, dsl_gold, first_names,
                                                     sheets = c(dsl_sheets_by_sample[[sample]]$own, dsl_sheets_by_sample[[sample]]$own_plays)),
                           repository = "local"),
  st(first_names_sensitivity, analyse_first_names_sensitivity(playlists, played_playlists$own, dsl_gold,
                                                      c(list(main = first_names), first_names_variants),
                                                      sheets = c(dsl_sheets_by_sample[[sample]]$own, dsl_sheets_by_sample[[sample]]$own_plays)),
                           format = "rds", repository = "local"),
  st(first_names_sharing,  if(sample != "respondents") NULL else
                             analyse_first_names_sharing(first_name_accounts, users, user_groups, survey_s),
                           format = "rds", repository = "local"),
  socdem_sample_targets,

  # Every number quoted in the papers/slides (notes/numbers_provenance.md) ------
  st(misc_numbers,         make_misc_numbers(
                             desc_stats = desc_stats, ltfs_summary_file = ltfs_summary, ltfs_censoring = ltfs_censoring,
                             streams_overview = streams_overview, context_around_like = context_around_like,
                             poisson_negbin_files = NULL,
                             annotation_strategy_scores = annotation_strategy_scores,
                             annotation_validation_scores = annotation_validation_scores,
                             annotation_intercoder = annotation_intercoder, groundtruth_summary = groundtruth_summary,
                             editorial_shares = editorial_shares, editorial_accounts = editorial_accounts,
                             editorial_misc = editorial_misc, genre_div = genre_div, playlists_socdem = NULL,
                             like_dynamics_numbers = like_dynamics_numbers, liked_listening_numbers = liked_listening_numbers,
                             regimes_numbers = regimes_numbers, flow_numbers = flow_numbers, like_routes_numbers = like_routes_numbers,
                             playlist_types_numbers = playlist_types_numbers, sample_numbers = sample_numbers,
                             headline_numbers = misc_headline(headline_by_group),
                             double_coding_numbers = misc_double_coding(annotation_double_coding_agreement),
                             sharing_numbers = misc_sharing_types(sharing_types, sharing_types_dsl, sharing_confusion,
                                                                  type_prevalence_sim_by_sharing, sharing_content),
                             first_names_numbers = misc_first_names(first_names_summary, first_names_sharing,
                                                                    first_names_gold_check))),
  st(misc_numbers_csv,     write_misc_numbers(misc_numbers), repository = "local", format = "file")
)

list(
  global_targets,
  sample_targets,
  # the numbers of the three samples side by side (output/all/num_sample_comparison.csv)
  tar_combine(sample_comparison, sample_targets[["misc_numbers"]],
              command = compare_samples(list(!!!.x)), repository = "local"),
  # `person` playlists in the control group side by side with respondents, single users and sharers, within paying
  # offer and size of the collection; respondents who are also in the control sample (output/all/meth_sample_person_control_strata*.csv;
  # notes/person_sharing_test.md T5). Outside the samples' flows: the control flow stays independent of the survey.
  # Its figures to quote are in output/all/num_sharing_control.csv (name, value, description), not in misc_numbers.
  tar_target(sharing_control_strata, summarise_sharing_control_strata(playlists_control, playlists_respondents, users_all,
                                                                       user_groups_respondents),
             format = "rds", repository = "local")
)
