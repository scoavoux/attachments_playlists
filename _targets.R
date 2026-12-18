library(targets)
library(tarchetypes)

# Analysis sample (R/make_data.R, make_sample_candidates(); notes/sample_switch_plan.md). Decision 2026-12-18:
#   "nonsharers"   MAIN sample: survey respondents who declare a single user of their account
#   "respondents"  all survey respondents (appendix, and sharers against non-sharers)
#   "control"      the control group (appendix on selection; main sample from 2026-11-30 to 2026-12-18)
# The three are built the same way (group file + survey + at least min_share_fr of plays from France).
# The sample is the targets project: set the environment variable TAR_PROJECT before tar_make(), tar_read()...
#   Sys.setenv(TAR_PROJECT = "nonsharers"); targets::tar_make()
# Each project has its own S3 store (prefix below), local store (_targets_<sample>/, see _targets.yaml), output
# folder (output/<sample>/) and temporary folder (data/temp/<sample>/): running a sample never touches another's files.
sample_s3_prefixes <- c(control = "attachments_playlists_control", respondents = "attachments_playlists",
                        nonsharers = "attachments_playlists_nonsharers")
sample_name <- Sys.getenv("TAR_PROJECT")
if(!sample_name %in% names(sample_s3_prefixes))
  stop("Set the environment variable TAR_PROJECT to one of: ", paste(names(sample_s3_prefixes), collapse = ", "),
       " (the analysis sample; e.g. Sys.setenv(TAR_PROJECT = \"nonsharers\")). It is \"", sample_name, "\".")
sample_params <- list(sample = sample_name, min_share_fr = 0.9,
                      # declared number of users of the account (survey): the values that make a non-sharer
                      sharing_var = "C_account_nUsers", single_user_values = "1")
use_survey    <- sample_name %in% c("respondents", "nonsharers")
# Socio-demographic analyses (survey variables): out of the paper, not run since the December changes. Own switch.
use_socdem    <- FALSE
if(use_socdem && !use_survey) stop("the socio-demographic targets need a sample with the survey")
sample_prefix <- sample_s3_prefixes[[sample_name]]

tar_option_set(
  packages = c("paws", "tidyverse", "arrow", "DBI", "duckdb"),
  repository = "aws",
  repository_meta = "aws",
  format = "feather",
  resources = tar_resources(
    aws = tar_resources_aws(
      endpoint = Sys.getenv("S3_ENDPOINT"),
      bucket = "scoavoux",
      prefix = sample_prefix   # one targets store per analysis sample
    )
  )
)
# Large tables (folders of parquet files): written to and read from S3 by DuckDB, never on the local disk
# (R/s3_tables.R). Rule: intermediate data (one row per play, user, playlist...) are on S3, the default repository
# above. Results quoted in the paper (summaries, tables, figures, *_numbers) have repository = "local": they and the
# files they write in output/<sample>/ stay on the server, to be exported in one go; on a new server they are missing, so
# they run again and write their files (a target on S3 would be skipped, and its file in output/ missing).
s3_tables_dir <- paste0("s3://scoavoux/", sample_prefix, "/tables")

tar_source("R")
# Folders of this sample (the helpers out_path() and temp_path() of R/common_functions.R read them)
output_dir <- file.path("output", sample_name)
temp_dir   <- file.path("data/temp", sample_name)
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(temp_dir, recursive = TRUE, showWarnings = FALSE)
# the local store must be this sample's (a project missing from _targets.yaml would fall back to _targets/)
if(!identical(targets::tar_config_get("store"), paste0("_targets_", sample_name)))
  stop("the local targets store is ", targets::tar_config_get("store"), ", expected _targets_", sample_name, ": check _targets.yaml")
message(sprintf("Sample: %s | S3 store: %s | output: %s | local store: %s", sample_name, sample_prefix, output_dir,
                targets::tar_config_get("store")))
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
annotation_validation_sheets_r3 <- "friends_resp"                                  # round-3 sheet (respondents' friends)
# The round-3 sample is drawn once and frozen. Set to TRUE only when the respondents' input is complete: titles of
# the playlists they played from fetched (scripts/list_missing_played_playlists.R respondents, then the API fetch)
# and the input rebuilt. Until then nothing is drawn and the friends' stratum of the respondents is not corrected.
annotation_draw_round3 <- FALSE
# Validation sheets used to correct this sample's shares (R/annotation_dsl.R), and, for a sample that is a
# subpopulation of another one, the sample whose plays were the frame of the draws proportional to plays
dsl_sheets       <- dsl_sheets_by_sample[[sample_name]]
dsl_frame_sample <- c(control = NA, respondents = NA, nonsharers = "respondents")[[sample_name]]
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
# CHECK output/context_detail_mapping.csv after the first run and adjust.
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
# Parameters that must be the same in every sample for their numbers to be compared (hashed in the manifest each
# sample publishes; R/analyse_sample_comparison.R). Add any new analysis parameter here.
analysis_params <- list(
  sample = sample_params[setdiff(names(sample_params), "sample")],
  censoring_horizons = censoring_horizons, censoring_main_variant = censoring_main_variant,
  genre_div = c(genre_div_min_tracks, genre_div_max_tracks, genre_div_min_coverage),
  context_source_rules = context_source_rules, own_playlist_detail_pattern = own_playlist_detail_pattern,
  context_detail_max_levels = context_detail_max_levels, hazard_max_rank = hazard_max_rank,
  liked_listening_min_plays = liked_listening_min_plays, unlike_min_clicked = unlike_min_clicked,
  like = list(like_main_sample, like_routes_windows, like_routes_figure_window, like_routes_around, like_routes_sample),
  regime_params = regime_params, context_family_params = context_family_params,
  annotation_strategy_main = annotation_strategies$args[1])
# Hook: CSV (hashed_id, regime_qual) mapping interviewees to panel ids, if it
# exists (unknown). Then uncomment the target regimes_interview_check.
interviewee_map_file <- NULL

# Socio-demographic targets: survey variables (use_socdem, off).
socdem_targets <- if(use_socdem) list(
  tar_target(gg_nopl_socdem_ridge,  plot_noplaylists_socdem(users_playlists),
                                    repository = "local", format = "file"),
  tar_target(gg_nopl_socdem_boxpl,  plot_noplaylists_socdem(users_playlists, .type = "boxplot"),
                                    repository = "local", format = "file"),
  tar_target(gg_nopl_poisson,       plot_noplaylists_poisson(users_playlists),
                                    repository = "local", format = "file"),
  tar_target(gg_nopl_negbin,        plot_noplaylists_poisson(users_playlists, family = "negbin"),
                                    repository = "local", format = "file"),
  tar_target(gg_pl_ann_socdem,      plot_pl_annotations_bysocdem(users_playlists),
                                    repository = "local", format = "file"),
  tar_target(gg_typepl_poisson,     plot_typeplaylists_poisson(users_playlists),
                                    repository = "local", format = "file"),
  tar_target(gg_typepl_negbin,      plot_typeplaylists_poisson(users_playlists, family = "negbin"),
                                    repository = "local", format = "file"),
  tar_target(tbl_poisson_negbin,    compare_poisson_negbin(users_playlists),
                                    repository = "local", format = "file"),
  tar_target(playlists_socdem,      summarise_playlists_by_socdem(users_playlists)),
  tar_target(gg_regimes_socdem,     plot_regimes_bysocdem(regimes_summary),
                                    repository = "local", format = "file")
) else list()

# Every number quoted in the papers/slides (notes/numbers_provenance.md). Built
# with bquote so that the socio-demographic inputs are dependencies only in the
# socio-demographic run (use_socdem).
misc_numbers_target <- tar_target_raw("misc_numbers", bquote(make_misc_numbers(
  desc_stats = desc_stats,
  ltfs_summary_file = ltfs_summary,
  ltfs_censoring = ltfs_censoring,
  streams_overview = streams_overview,
  context_around_like = context_around_like,
  poisson_negbin_files = .(if(use_socdem) quote(tbl_poisson_negbin) else NULL),
  annotation_strategy_scores = annotation_strategy_scores,
  annotation_validation_scores = annotation_validation_scores,
  annotation_intercoder = annotation_intercoder,
  groundtruth_summary = groundtruth_summary,
  editorial_shares = editorial_shares,
  editorial_accounts = editorial_accounts,
  editorial_misc = editorial_misc,
  genre_div = genre_div,
  playlists_socdem = .(if(use_socdem) quote(playlists_socdem) else NULL),
  like_dynamics_numbers = like_dynamics_numbers,
  liked_listening_numbers = liked_listening_numbers,
  regimes_numbers = regimes_numbers,
  like_routes_numbers = like_routes_numbers,
  # sorting_numbers = sorting_numbers,   # mixture model removed (2026-12-17), see the targets below
  playlist_types_numbers = playlist_types_numbers,
  sample_numbers = sample_numbers,
  headline_numbers = misc_headline(headline_by_group),
  double_coding_numbers = misc_double_coding(annotation_double_coding_agreement),
  sharing_numbers = misc_sharing_types(sharing_types))))

list(
  # User data ------
  tar_target(survey,               make_survey_data()),
  # Members of the sample's base (control group, or respondents), their share of plays from France (streams_short
  # part- files, the same files as volume_play), their declared sharing (survey) and whether they are kept
  tar_target(sample_candidates,    make_sample_candidates(volume_play_files$Key, sample_params,
                                                          survey = if(use_survey) survey else NULL)),
  # ids only: the stream extract and everything after it depend on `users`, not on the survey
  tar_target(users,                make_sample_users(sample_candidates)),
  tar_target(user_groups,          make_user_groups(sample_candidates)),
  # Subpopulation sample (non-sharers): the users and playlists of its frame sample (all respondents), to keep the
  # strata of the annotation input the same as in the frame (R/annotation_control.R). NULL otherwise.
  tar_target(frame_users,          make_frame_users(sample_candidates, sample_params), format = "rds"),
  tar_target(frame_playlists_raw,  if(is.null(frame_users)) NULL else make_playlist_data(users = frame_users, automatic_favourites_file),
                                   format = "rds"),
  tar_target(sample_numbers,       summarise_sample(sample_candidates, users, sample_params)),
  # ISEI: frozen snapshot (make_isei_data() needs an interactive Google login).
  # Re-read every run (cheap); downstream only reruns if the snapshot changed.
  tar_target(isei,                 read_isei_snapshot(), cue = tar_cue(mode = "always")),
  # Liked songs etc. (used by liked_share):
  tar_target(favorites,            make_favorites_data(users = users)),
  tar_target(volume_play_files,    list_volume_play_files(), format = "rds"),
  tar_target(volume_play,          make_volume_play_data(volume_play_files$Key)),

  # Playlists data
  # ETags of the hand-made S3 inputs: the downloads below take it as an argument, so they rerun when S3 changes
  tar_target(s3_etags,             s3_etags_listing(), cue = tar_cue("always")),
  # (the etags_* targets: each download reruns only when its own files change on S3)
  tar_target(etags_fixed_inputs,   etags_of(s3_etags, c("records_w3/playlists_played/automatic_favourites_ids.csv",
                                                        "records_w3/playlists_editorial/deezer_editorial_playlists.csv",
                                                        "records_w3/playlists_editorial/editorial_annotated.csv",
                                                        unlist(purrr::map(gold_sets, "s3_key")))),
                                   format = "rds", repository = "local"),
  tar_target(etags_annotation_inputs, etags_of(s3_etags, annotation_input_keys), format = "rds", repository = "local"),
  tar_target(etags_predictions,    etags_of(s3_etags, pattern = paste0("^", annotation_s3_folder, "/predictions/")), format = "rds", repository = "local"),
  tar_target(etags_production,     etags_of(s3_etags, pattern = annotation_production_pattern), format = "rds", repository = "local"),
  tar_target(automatic_favourites_file, { etags_fixed_inputs; fetch_s3_file("records_w3/playlists_played/automatic_favourites_ids.csv",
                                                      temp_path("automatic_favourites_ids.csv")) },
                                    format = "file", repository = "local"),
  tar_target(playlists_raw,        make_playlist_data(users = users, automatic_favourites_file)),
  # GPT-5.1 labels (legacy): listing (with ETags) re-run every time; used by the classifier diagnostics only.
  tar_target(playlists_annotation_data_files, list_playlists_annotation_data_files(),
             format = "rds", cue = tar_cue(mode = "always")),
  # Production labels (Mistral batch, R/annotation_production.R), joined by playlist id. The GPT-5.1 files above
  # are still listed for the legacy classifier diagnostics.
  tar_target(annotation_production_pred_file, fetch_production_pred_files(etags_production),
                                    format = "file", repository = "local"),
  tar_target(annotation_production_labels, read_production_labels(annotation_production_pred_file)),
  tar_target(playlists,            add_production_labels(annotation_production_labels, playlists_raw)),

  ## Streaming data ------
  tar_target(streaming_data_files, list_streaming_data_files(), format = "rds"),
  # Schema of the raw stream files (parquet footers only: cheap)
  tar_target(streams_schema,       make_streams_schema(streaming_data_files), format = "rds"),
  # One DuckDB pass over the 19 files on S3 -> plays of the sample users, with the
  # detailed context, on S3 (the target holds the address of the table)
  tar_target(streams_file,         make_streams_file(streaming_data_files, users, streams_schema, stream_context_cols,
                                                     dir = file.path(s3_tables_dir, "streams")), format = "rds"),

  # Likes: the favourites table (one row per user and song) and the plays not counted as listened that carry a
  # like click or concern a favourite (read by the like analyses only; notes/like_routes_plan.md section 8)
  tar_target(favourite_songs,      make_favourite_songs(favorites)),
  tar_target(nonlistened_file,     make_nonlistened_file(streaming_data_files, streams_file, favourite_songs, streams_schema,
                                                         stream_context_cols, dir = file.path(s3_tables_dir, "streams_nonlistened")),
             format = "rds"),

  # Like at first sight ------
  tar_target(favorites_replayed_file,     make_favorites_replayed_file(streams_file, "fixed",
                                                                       path = file.path(s3_tables_dir, "favorites_replayed_fixed"),
                                                                       horizons_months = censoring_horizons,
                                                                       nonlistened_file = nonlistened_file,
                                                                       favourite_songs = favourite_songs),
             format = "rds"),
  # (~65M user x song rows: parquet files on S3, not loaded in R)
  # Left-censoring: "fixed" logic only. The original ("old") logic was compared
  # during the code audit (notes/code_audit.md, bug 2: the fix drops 7.7M of
  # 60.9M user x song pairs, 12.7%) and removed from the pipeline 2026-11-30;
  # make_favorites_replayed_file(..., "old") still computes it if needed.
  tar_target(ltfs_summary,         summarise_like_at_first_sight(c(fixed = favorites_replayed_file)),
             repository = "local", format = "file"),
  tar_target(gg_ltfsight,          plot_like_at_first_sight(favorites_replayed_file, get_window_end(streams_overview), censoring_main_horizon, .what = "raw"), 
             repository = "local", format = "file"),
  # Commented out 2026-12-17: only gg_ltfsight is kept, which now has an inset on the first ten plays
  # tar_target(gg_ltfsight_zoomed,   plot_like_at_first_sight(favorites_replayed_file, get_window_end(streams_overview), censoring_main_horizon, .what = "raw", .zoomed = TRUE), 
  #            repository = "local", format = "file"),
  # tar_target(gg_ltfsight_dev,      plot_like_at_first_sight(favorites_replayed_file, get_window_end(streams_overview), censoring_main_horizon, .what = "by_device"),
  #            repository = "local", format = "file"),
  # Observation window (global end = export date) and plays by context
  tar_target(streams_overview,     make_streams_overview(streams_file)),
  # Right-censoring sensitivity: main estimate + variants (also writes
  # output/like_at_first_sight_censoring.csv)
  tar_target(ltfs_censoring,       summarise_ltfs_censoring(favorites_replayed_file, 
                                                            get_window_end(streams_overview),
                                                            horizons_months = censoring_horizons,
                                                            main_variant = censoring_main_variant), repository = "local"),
  # Context of plays before/after the like ("the song leaves the algorithm")
  tar_target(context_around_like,  make_context_around_like(streams_file)),
  tar_target(gg_context_around_like, plot_context_around_like(context_around_like),
             repository = "local", format = "file"),
  
  
  # Playlist use ------
  tar_target(users_playlists,       make_users_playlists_data(users, playlists, isei, volume_play,
                                                              survey = if(use_survey) survey else NULL)),
  tar_target(gg_noplaylists,        plot_noplaylists(users_playlists),
                                    repository = "local", format = "file"),

  # Playlists cat ------
  tar_target(gg_pl_annotations,     plot_pl_annotations(users_playlists),
                                    repository = "local", format = "file"),
  # Socio-demographic targets: see socdem_targets (respondents sample only)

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

  # Hand-coded titles (R/annotation_gold.R) and annotation strategies (R/annotation_strategies.R) ------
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
  tar_target(annotation_validation_sample, draw_annotation_validation_sample(
                                      playlists_raw, played_playlists,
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
  # Round 2 (2026-12-07, R/annotation_control.R): the analysis moved to the control group. Production input = every
  # title the Mistral batch annotates (members' own playlists + user and editorial playlists they played from, with
  # top-5 artists); 500 personal and 250 friends' titles drawn again from it (sheets personal_ctl, friends_ctl), the
  # 150 non-pilot editorial titles kept (sheet editorial). Batches 6-10 of the personal sheet and the others sheet
  # are abandoned.
  tar_target(annotation_production_input, build_annotation_input(playlists_raw, played_playlists,
                                      annotation_input_files[names(annotation_input_keys) == "played_titles"], editorial_raw_file,
                                      automatic_favourites_file,
                                      dest = paste0("data/annotation/production/annotation_input_", sample_params$sample, ".csv"),
                                      frame_playlists_raw = frame_playlists_raw),
                                    format = "file", repository = "local"),
  # Playlists of this sample's input without a label yet: the input of the next batch run (see the function)
  tar_target(annotation_todo_file,  write_annotation_todo(annotation_production_input, annotation_production_labels,
                                      dest = paste0("data/annotation/production/annotation_todo_", sample_params$sample, ".csv")),
                                    format = "file", repository = "local"),
  tar_target(annotation_validation_sample_round2, draw_annotation_validation_round2(
                                      annotation_production_input, annotation_validation_sample,
                                      annotation_input_files[names(annotation_input_keys) == "played_titles"]),
                                    format = "file", repository = "local"),
  tar_target(annotation_validation_sheets_round2, write_annotation_validation_sheets(annotation_validation_sample_round2),
                                    format = "file", repository = "local"),
  # Round 3 (2026-12-18): friends' playlists of the respondents (sheet friends_resp), drawn once by the "respondents"
  # project from its input; the other projects fetch it (nothing while it is not drawn)
  tar_target(annotation_validation_sample_round3, draw_annotation_validation_round3(annotation_production_input, sample_name,
                                                                                                     draw = annotation_draw_round3),
                                    format = "file", repository = "local", cue = tar_cue("always")),
  tar_target(annotation_validation_sheets_round3, if(length(annotation_validation_sample_round3))
                                      write_annotation_validation_sheets(annotation_validation_sample_round3) else character(0),
                                    format = "file", repository = "local"),
  tar_target(annotation_validation_final, fetch_validation_final(c("personal", "pilot", annotation_validation_sheets_r2,
                                                                   annotation_validation_sheets_r3)),
                                    format = "file", repository = "local", cue = tar_cue("always")),
  # Double coding by a second coder on a subsample (R/annotation_double_coding.R): the subsample (frozen on S3) and
  # the agreement with the finalized codes, once the filled sheet is on S3 (NULL until then; checked at every run)
  tar_target(annotation_double_coding_files, draw_double_coding_sample(
                                      annotation_validation_final[!grepl("friends_resp", basename(annotation_validation_final))]),
                                    format = "file", repository = "local"),
  tar_target(annotation_double_coding_agreement, compute_double_coding_agreement(
                                      annotation_double_coding_files[grepl("\\.csv$", annotation_double_coding_files)],
                                      annotation_validation_final, sheets = unique(unlist(dsl_sheets))),
                                    format = "rds", cue = tar_cue("always")),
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

  # Genre diversity of playlists by type ------
  # DuckDB: playlists -> tracks -> genre under 4 definitions (genre_def: main =
  # song-level Deezer item genre, album then artist fallback in the same
  # vocabulary; song_only; style_tags; deezer_album_old = previous version),
  # local parquet in data/temp/playlist_genres/
  tar_target(playlist_genre_counts_dir, make_playlist_genre_counts(playlists_raw),   # ids only: annotation updates do not rerun it
                                    format = "file", repository = "local"),
  tar_target(playlist_genre_diversity, compute_playlist_genre_diversity(playlist_genre_counts_dir,
                                        # the smallest in-sample playlist has this many genred tracks (rarefied richness defined for all)
                                        rarefy_m = as.integer(ceiling(genre_div_min_tracks * genre_div_min_coverage)))),
  tar_target(genre_div,             summarise_genre_diversity_by_type(playlist_genre_diversity, playlists,
                                                                      min_tracks = genre_div_min_tracks,
                                                                      max_tracks = genre_div_max_tracks,
                                                                      min_coverage = genre_div_min_coverage,
                                                                      genre_counts_dir = playlist_genre_counts_dir),
                                    format = "rds", repository = "local"),
  tar_target(gg_genre_div,          plot_genre_diversity_by_type(genre_div),
                                    repository = "local", format = "file"),
  # Appendix: all labelled vs single-label playlists
  tar_target(gg_genre_div_subsets,  plot_genre_diversity_by_type(genre_div, by_subset = TRUE,
                                      filename = out_path("genre_diversity_by_type_subsets.png")),
                                    repository = "local", format = "file"),

  # Editorial playlists (scraped public Deezer playlists; kept on S3 in records_w3/playlists_editorial/, not in
  # the public repo; downloaded to data/editorial/, which is gitignored) ------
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
  tar_target(editorial_vs_users,    compare_editorial_users(editorial_shares, desc_stats), repository = "local"),
  tar_target(gg_editorial_vs_users, plot_editorial_vs_users(editorial_vs_users),
                                    repository = "local", format = "file"),


  # Playlist types for RQ2 (R/analyse_playlist_types.R) ------
  # DSL correction of the shares with the hand-coded validation samples (R/annotation_dsl.R)
  tar_target(dsl_gold,              build_dsl_gold(annotation_validation_final,
                                                   c(annotation_validation_sample, annotation_validation_sample_round2,
                                                     annotation_validation_sample_round3))),
  tar_target(type_shares_dsl,       dsl_playlist_shares(playlists, dsl_gold, sheets = dsl_sheets$own), repository = "local"),
  tar_target(types_table,           make_playlist_types_table(desc_stats, type_shares_dsl), repository = "local"),
  tar_target(type_prevalence,       summarise_type_prevalence(playlists), format = "rds", repository = "local"),
  tar_target(type_prevalence_sim,   simulate_type_prevalence(playlists, dsl_gold, type_prevalence, sheets = dsl_sheets$own),
                                    format = "rds", repository = "local"),
  tar_target(gg_type_prevalence,    plot_type_prevalence(type_prevalence_sim), repository = "local", format = "file"),
  tar_target(liked_share,           summarise_liked_share_by_type(playlists, playlist_membership_file, favorites, like_clicks_file),
                                    repository = "local"),
  tar_target(gg_liked_share,        plot_liked_share_by_type(liked_share), repository = "local", format = "file"),
  # Plays from playlists (own and others): scope of the title fetch + annotation
  tar_target(played_playlists,      make_played_playlists(streams_file, context_family_map, playlists_raw,
                                                          editorial_raw_file),
                                    format = "rds"),
  tar_target(played_scope,          summarise_played_playlists_scope(played_playlists, playlists, editorial), repository = "local"),
  # Share of plays by playlist type: own, friends' and editorial playlists, DSL-corrected (R/analyse_played_types.R)
  # Inclusion probabilities of the samples proportional to plays in this sample's plays, written to S3 for the samples
  # that are subpopulations of it; a subpopulation sample (dsl_frame_sample) reads its frame's file at every run
  tar_target(dsl_frame_pi_file,     if(is.na(dsl_frame_sample))
                                      write_dsl_frame_pi(played_playlists, annotation_production_input, annotation_production_labels,
                                                         dsl_gold, dsl_sheets, sample_name) else character(0),
                                    format = "file", repository = "local"),
  tar_target(dsl_frame_pi,          if(is.na(dsl_frame_sample)) NULL else read_dsl_frame_pi(dsl_frame_sample),
                                    format = "rds", repository = "local", cue = tar_cue("always")),
  tar_target(played_type_shares,    summarise_played_type_shares(played_playlists, annotation_production_input,
                                                                 annotation_production_labels, dsl_gold,
                                                                 sheets = dsl_sheets, frame_pi = dsl_frame_pi),
                                    format = "rds", repository = "local"),
  tar_target(gg_played_type_shares, plot_played_type_shares(played_type_shares), repository = "local", format = "file"),
  tar_target(playlist_types_numbers, bind_rows(misc_playlist_types(types_table, type_prevalence, liked_share, played_scope,
                                                                   type_prevalence_sim),
                                               misc_played_types(played_type_shares)), repository = "local"),

  # Supplementary analysis ------
  tar_target(desc_stats,            compute_descriptive_stats(playlists, users, users_playlists),
                                    format = "rds"),
  tar_target(tbl_supp_desc,         write_descriptive_stats(desc_stats),
                                    repository = "local", format = "file"),

  # Detailed play context (R/analyse_like_dynamics.R) ------
  # (context_4, detail) -> source
  tar_target(context_mapping,       make_context_mapping(streams_file, playlists_raw, context_source_rules,
                                                         own_playlist_detail_pattern, context_detail_max_levels), repository = "local"),
  # + three-way family (archive / catalogue / delegated / other); writes
  # output/context_detail_mapping.csv (CHECK IT)
  tar_target(context_family_map,    make_context_family_mapping(context_mapping, context_family_params), repository = "local"),

  # Dynamics of the like: selection-artifact check (A) and sources of replays (B)
  tar_target(like_dynamics,         make_like_dynamics(streams_file, context_family_map, playlists_raw, editorial_raw_file,
                                                       get_window_end(streams_overview),
                                                       horizons_months = censoring_horizons,
                                                       max_rank = hazard_max_rank,
                                                       nonlistened_file = nonlistened_file,
                                                       favourite_songs = favourite_songs,
                                                       like_routes_file = like_routes_file),
                                    format = "rds"),
  # Likes made outside a play have no date: like_main_sample says how the figures and numbers treat them; the
  # three treatments are compared in like_samples_comparison (R/analyse_like_dynamics.R, like_dynamics_sample())
  tar_target(like_samples_comparison, summarise_like_samples(like_dynamics), repository = "local"),
  tar_target(like_hazard,           summarise_like_hazard(like_dynamics, sample = like_main_sample), repository = "local"),
  tar_target(gg_like_hazard,        plot_like_hazard(like_hazard, censoring_main_variant),
                                    repository = "local", format = "file"),
  # Commented out 2026-12-17: only the figure by context is kept
  # tar_target(gg_like_hazard_source, plot_like_hazard(like_hazard, censoring_main_variant, dim = "source",
  #                                                    filename = out_path("like_hazard_by_source.png")),
  #                                   repository = "local", format = "file"),
  tar_target(never_liked_survival,  summarise_never_liked_survival(like_dynamics, sample = like_main_sample), repository = "local"),
  tar_target(gg_lasting_love,       plot_lasting_love(never_liked_survival, censoring_main_variant),
                                    repository = "local", format = "file"),
  tar_target(first_play_like_rates, summarise_first_play_like_rates(like_dynamics), repository = "local"),
  tar_target(replays_by_source,     summarise_replays_by_source(like_dynamics, sample = like_main_sample), repository = "local"),
  tar_target(like_dynamics_numbers, bind_rows(misc_like_dynamics(like_hazard, never_liked_survival, first_play_like_rates,
                                                                 replays_by_source, context_mapping,
                                                                 main_variant = censoring_main_variant),
                                              misc_like_samples(like_samples_comparison, censoring_main_variant)),
                                    repository = "local"),

  # Share of listening going to liked songs (D, R/analyse_like_dynamics.R):
  # per user, plays and distinct songs of liked songs, then medians, quartiles
  # and pooled shares (output/liked_listening_share.csv). Reuses streams_file.
  tar_target(liked_listening,       make_liked_listening(streams_file, context_family_map, playlists_raw, editorial_raw_file, favorites,
                                                         get_window_end(streams_overview),
                                                         horizons_months = censoring_horizons,
                                                         nonlistened_file = nonlistened_file),
                                    format = "rds"),
  tar_target(liked_listening_share, summarise_liked_listening(liked_listening, min_plays = liked_listening_min_plays), repository = "local"),
  # Check (2026-12-18): songs in the favourites with no like click seen (output/like_click_coverage.csv)
  tar_target(like_click_coverage,   summarise_like_click_coverage(liked_listening), repository = "local"),
  tar_target(liked_listening_numbers, bind_rows(misc_liked_listening(liked_listening_share, main_variant = censoring_main_variant),
                                                misc_like_click_coverage(like_click_coverage, main_variant = censoring_main_variant)),
                                    repository = "local"),

  # Check (2026-12-18, R/analyse_fav_order.R): where do the favourites without a like click sit in the favourites
  # list (ordered by date of the like), and were they played around the date of their like?
  # Replaced on 2026-12-18 by the like routes analysis below (their outputs of the 18 December run stay in output/)
  # tar_target(fav_order_check,       make_fav_order_check(streams_file, playlists_raw), format = "rds"),
  # tar_target(fav_order,             summarise_fav_order(fav_order_check), repository = "local"),
  # tar_target(gg_fav_order_rank,     plot_fav_order_rank(fav_order), repository = "local", format = "file"),
  # tar_target(gg_fav_order_bracket,  plot_fav_order_bracket(fav_order), repository = "local", format = "file"),
  # Like routes (R/analyse_like_routes.R; stage 3 of notes/like_routes_plan.md): how songs enter the favourites.
  # The width of the dating (windows) and the distance of the plays (around) are arguments of the summary only.
  tar_target(like_routes_file,      make_like_routes_file(streams_file, nonlistened_file, favourite_songs, context_family_map,
                                                          playlists_raw, editorial_raw_file, get_window_end(streams_overview)),
                                    format = "file", repository = "local"),
  tar_target(like_routes,           make_like_routes(like_routes_file), format = "rds"),
  tar_target(like_routes_summary,   summarise_like_routes(like_routes, windows = like_routes_windows, around = like_routes_around),
                                    repository = "local"),
  tar_target(gg_like_routes,        plot_like_routes(like_routes_summary, sample = like_routes_sample,
                                                     window = like_routes_figure_window), repository = "local", format = "file"),
  tar_target(like_routes_numbers,   misc_like_routes(like_routes_summary), repository = "local"),
  # Checks before the like routes refactoring (stage 0 of notes/like_routes_plan.md; R/check_like_sources.R)
  tar_target(check_fav_sources_out,   check_fav_sources(favorites, playlists_raw), repository = "local"),
  tar_target(check_missing_fav_out,   check_missing_fav_playlists(favorites, playlists_raw), repository = "local"),
  tar_target(check_click_sources_out, check_click_sources(streams_file, favorites, playlists_raw), repository = "local"),
  tar_target(check_nonlistened_out,   check_nonlistened_plays(streaming_data_files, users, favorites), repository = "local"),
  # Provisional like routes figure (will change with notes/like_routes_plan.md)
  # tar_target(gg_like_routes_prototype, plot_like_routes_prototype(fav_order), repository = "local", format = "file"),

  # Archiving regimes, EXPLORATORY (R/analyse_regimes.R) (C) ------
  tar_target(playlist_membership_file, make_playlist_membership_file(playlists_raw),
                                    format = "file", repository = "local"),
  tar_target(user_play_profiles,    make_user_play_profiles(streams_file, context_family_map, playlists_raw,
                                                            playlist_membership_file, editorial_raw_file),
                                    format = "rds"),
  # realised plays per family, by context (output/context_family_plays.csv)
  tar_target(context_family_plays,  summarise_context_family_plays(user_play_profiles), repository = "local"),
  # user x period (whole window "all" + calendar years): features + main three-way regime
  tar_target(user_regimes,          make_user_regimes(user_play_profiles, playlists_raw, regime_params),
                                    format = "rds"),
  tar_target(regimes_clusters,      cluster_regimes(user_regimes, ks = regime_params$k),
                                    format = "rds"),
  # shares (main t + grid), qualification, medians, transitions, distributions
  tar_target(regimes_summary,       summarise_regimes(user_regimes, regimes_clusters, users_playlists, regime_params),
                                    format = "rds", repository = "local"),
  # Unlikes (R/analyse_unlikes.R): songs with a like click that are no longer in the favourites table
  tar_target(like_clicks_file,      make_like_clicks_file(streams_file, nonlistened_file, favourite_songs, playlist_membership_file),
                                    format = "file", repository = "local"),
  tar_target(unlikes,               summarise_unlikes(like_clicks_file, favourite_songs, playlist_membership_file,
                                                      get_window_end(streams_overview), min_clicked = unlike_min_clicked),
                                    format = "rds", repository = "local"),
  tar_target(unlikes_by_regime,     summarise_unlikes_by_regime(unlikes, user_regimes), repository = "local"),
  tar_target(gg_regimes_features,   plot_regimes_features(user_regimes, regime_params, unlikes),
                                    repository = "local", format = "file"),
  tar_target(gg_regimes_shares,     plot_regimes_shares(user_regimes, regime_params),
                                    repository = "local", format = "file"),
  tar_target(gg_regimes_shares_ternary, plot_regimes_shares_ternary(user_regimes, regime_params),
                                    repository = "local", format = "file"),
  tar_target(gg_regimes_archive_ternary, plot_regimes_archive_ternary(user_regimes, regime_params),
                                    repository = "local", format = "file"),
  # Not used in the paper (2026-12-17):
  # tar_target(gg_regimes_shares_pairs, plot_regimes_shares_pairs(user_regimes, regime_params),
  #                                   repository = "local", format = "file"),
  tar_target(regimes_numbers,       bind_rows(misc_regimes(regimes_summary, user_regimes, regime_params),
                                              misc_unlikes(unlikes, unlikes_by_regime)), repository = "local"),
  # Validation hook (needs interviewee_map_file, see above):
  # tar_target(interviewee_map,       interviewee_map_file, format = "file", repository = "local"),
  # tar_target(regimes_interview_check, validate_regimes_interviews(user_regimes, interviewee_map),
  #                                   repository = "local"),

  # Inscription (sorting) regimes: REMOVED from the analysis (2026-12-17). The Gaussian mixture finds no clear
  # groups (BIC still rising at the largest G tried, 9; median ARI 0.65 across subsamples). The code stays in
  # R/analyse_sorting.R; to run it again, uncomment these targets and sorting_numbers in misc_numbers.
  # tar_target(sorting_snapshot,      make_sorting_snapshot(user_regimes, playlists_raw, playlist_membership_file,
  #                                                         sorting_params),
  #                                   format = "rds"),
  # tar_target(monthly_like_activity, make_monthly_like_activity(streams_file)),
  # tar_target(user_sorting,          make_user_sorting(sorting_snapshot, monthly_like_activity, user_play_profiles,
  #                                                     user_regimes, sorting_params),
  #                                   format = "rds"),
  # tar_target(sorting_mixture,       fit_sorting_mixture(user_sorting, sorting_params),
  #                                   format = "rds"),
  # tar_target(sorting_summary,       summarise_sorting(user_sorting, sorting_mixture, users_playlists, sorting_params),
  #                                   format = "rds", repository = "local"),
  # tar_target(gg_sorting_profiles,   plot_sorting_profiles(sorting_summary),
  #                                   repository = "local", format = "file"),
  # tar_target(gg_sorting_x_regimes,  plot_sorting_x_regimes(sorting_summary),
  #                                   repository = "local", format = "file"),
  # tar_target(sorting_numbers,       misc_sorting(sorting_summary, sorting_params), repository = "local"),

  # Comparison of the samples (R/analyse_sample_comparison.R) ------
  # headline statistics of this sample: whole sample, groups of declared sharing (survey), strata common to the samples
  tar_target(headline_by_group,     summarise_headline_by_group(users, user_groups, user_regimes, liked_listening, streams_file,
                                                                playlists, users_playlists, favourite_songs, played_playlists,
                                                                dsl_gold, dsl_sheets$own, regime_params,
                                                                min_plays_liked = liked_listening_min_plays),
                                    repository = "local"),
  # types of own playlists by declared number of users (samples with sharers and non-sharers: "respondents"; NULL elsewhere)
  tar_target(sharing_types,         if(use_survey) analyse_sharing_types(playlists, users, user_groups, survey) else NULL,
                                    format = "rds", repository = "local"),
  # this sample's numbers and manifest on S3, then the samples side by side (reads S3 at every run)
  tar_target(misc_numbers_published, publish_misc_numbers(misc_numbers, sample_name, analysis_params, nrow(users),
                                                         inputs = list(etags_production$ETag, unname(tools::md5sum(annotation_validation_final)))),
                                    format = "file", repository = "local"),
  tar_target(sample_comparison,     compare_samples(misc_numbers_published, sample_name),
                                    repository = "local", cue = tar_cue("always")),

  # Every number quoted in the papers/slides (notes/numbers_provenance.md) ------
  misc_numbers_target,
  tar_target(misc_numbers_csv,      write_misc_numbers(misc_numbers),
                                    repository = "local", format = "file"),
  socdem_targets

)
