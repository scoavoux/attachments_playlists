# Detailed play context, dynamics of the like, sources of replays ------
#
# Written 2026-11-18 WITHOUT access to the raw schema (not run on real data).
# ASSUMPTIONS TO CONFIRM (parameters at the top of _targets.R):
#  - Besides context_4 (organic / edito / reco_algo / other), the raw stream
#    files carry a DETAILED context column and a CONTEXT ID column (id of the
#    playlist, album, artist... the play came from). Their names are unknown:
#    `stream_context_cols` gives candidate names, the first one present in a
#    file is used. make_streams_file() stops with the list of available
#    columns if none is found. Run `tar_make(streams_schema)` first (reads only
#    the parquet footers, a few MB) and check `tar_read(streams_schema)`.
#  - For plays from a playlist, context_id = the playlist_id of the playlists
#    file (records_w3/playlists_data/...). Ids are compared as normalised
#    strings (5, 5.0 and '5' are equal).
#  - The user's playlists are the rows of `playlists_raw` with their hashed_id;
#    the favourites playlist ("Loved tracks" / "Coups de cœur") is identified
#    by its title, as everywhere else in the pipeline
#    (favorites_playlists_titles, R/analyse_playlist_use.R).
#
# Source of a play (7 categories, see assign_context_sources()):
#  1. favourites   : context_id = the user's favourites playlist, or the
#                    detailed context matches rules$favourites;
#  2. own_playlist : context_id = another playlist of the user;
#     (1 and 2 only when the play is "archive" in the regimes' family: a radio
#     seeded by the user's playlist stays algorithmic; since 2026-12-12)
#  then, for the other plays: a scraped Deezer editorial playlist played from a
#  playlist context is editorial; otherwise, from (context_4, detailed context):
#  5. algorithmic  : context_4 = reco_algo, or detail matches rules$algorithmic;
#  6. editorial    : context_4 = edito, or detail matches rules$editorial (tested last);
#  4. search       : detail matches rules$search;
#  3. album_artist : detail matches rules$album_artist;
#  (order of the tests: favourites rule, context_4 reco_algo, context_4 edito,
#  algorithmic rule, search, album_artist, editorial rule)
#  7. other        : everything else (incl. other users' playlists, unknown).
# The context_4 classification (precomputed by Deezer) has priority over the
# regular expressions for algorithmic/editorial plays. The full mapping, with
# play counts and the number of plays whose context_id matches one of the
# user's playlists, is written to output/chk_context_mapping.csv: CHECK IT
# before reading any result (it also carries the three-way family used by the
# archiving regimes, see R/analyse_regimes.R).

stream_sources <- c("favourites", "own_playlist", "album_artist", "search",
                    "algorithmic", "editorial", "other")
stream_source_labels <- c(favourites = "Favourites (loved tracks)", own_playlist = "Own playlists",
                          album_artist = "Library: album / artist pages, collection", search = "Search",
                          algorithmic = "Algorithmic", editorial = "Editorial playlists",
                          other = "Other / unknown")

# Schema of the raw stream files (DESCRIBE reads only the parquet footer) ------
make_streams_schema <- function(streaming_data_files){
  con <- duck_connect()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbExecute(con, "SET http_timeout = 60000; SET http_retries = 5;")
  purrr::map_dfr(streaming_data_files$Key, function(k){
    d <- DBI::dbGetQuery(con, sprintf("DESCRIBE SELECT * FROM read_parquet('%s')", s3_uri(k)))
    tibble::tibble(key = k, column_name = d$column_name, column_type = d$column_type)
  })
}

# Resolve the candidate names against the schema of each file. Returns a tibble
# key / detail / id (column names to read). Stops with the available columns if
# a role has no candidate in some file.
resolve_stream_context_cols <- function(streams_schema, stream_context_cols){
  purrr::map_dfr(split(streams_schema, streams_schema$key), function(s){
    res <- purrr::imap_chr(stream_context_cols, function(cands, role){
      hit <- intersect(cands, s$column_name)
      if(!length(hit)) stop(sprintf(paste0(
        "Stream context column '%s' not found in %s.\n  Candidates tried: %s\n",
        "  Available columns: %s\n  -> set stream_context_cols$%s in _targets.R"),
        role, s$key[1], paste(cands, collapse = ", "), paste(s$column_name, collapse = ", "), role), call. = FALSE)
      hit[1]
    })
    tibble::tibble(key = s$key[1], !!!as.list(res))
  })
}

# The extract itself: make_streams_file() (R/s3_tables.R).

# The user's playlists (incl. favourites), ids normalised as strings
user_playlist_ids <- function(playlists_raw){
  playlists_raw %>%
    transmute(hashed_id,
              pid = normid_r(playlist_id),
              is_fav = title %in% favorites_playlists_titles) %>%
    filter(!is.na(pid)) %>%
    group_by(hashed_id, pid) %>% summarize(is_fav = any(is_fav), .groups = "drop")
}

# R twin of the SQL macro normid(): 5, 5.0, "5" -> "5"
normid_r <- function(x){
  if(bit64::is.integer64(x)) return(as.character(x))
  y <- suppressWarnings(as.numeric(as.character(x)))
  ifelse(!is.na(y) & y == round(y) & abs(y) < 9e15, format(y, scientific = FALSE, trim = TRUE), as.character(x))
}

# Context mapping ------
# Counts plays by (context_4, context_detail), with the number of plays whose
# context_id is one of the user's (favourites / other) playlists, then assigns
# a base source to each pair with assign_context_sources().
# output/chk_context_mapping.csv is now written by
# make_context_family_mapping() (R/analyse_regimes.R), which adds the
# three-way family (archive / catalogue / delegated / other) of each pair; it
# is written here only if a filename is given.
# With `cells` (hashed_id, cell: every user of the extract): the counts are also kept by cell (attribute
# "by_cell"). The mapping itself (source of each pair, detailed contexts kept as such) is ONE definition, made on
# the plays of all users; subset_context_mapping() gives the same mapping with the counts of one sample.
make_context_mapping <- function(streams_file, playlists_raw, rules, own_playlist_detail_pattern = NULL,
                                 max_levels = 40L, filename = NULL, cells = NULL){
  con <- duck_connect(memory_limit = "1500MB", threads = 2)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  set_s3_options(con)
  duckdb::duckdb_register(con, "ownpl", user_playlist_ids(playlists_raw))
  duckdb::duckdb_register(con, "cells_r", if(is.null(cells)) tibble::tibble(hashed_id = character(), cell = character()) else
    tibble::tibble(hashed_id = cells$hashed_id, cell = as.character(cells$cell)))
  DBI::dbExecute(con, "CREATE TEMP TABLE uc AS SELECT * FROM cells_r")
  d <- tibble::as_tibble(DBI::dbGetQuery(con, sprintf("
    SELECT uc.cell, coalesce(s.context_4, 'NA') AS context_4, coalesce(s.context_detail, 'NA') AS context_detail,
      CAST(count(*) AS DOUBLE) AS n_plays,
      CAST(count(DISTINCT s.hashed_id) AS DOUBLE) AS n_users,
      CAST(sum(s.click_loved) AS DOUBLE) AS n_like_clicks,
      CAST(count(*) FILTER (WHERE s.context_id IS NULL) AS DOUBLE) AS n_context_id_missing,
      CAST(approx_count_distinct(s.context_id) AS DOUBLE) AS n_distinct_context_id,
      CAST(count(*) FILTER (WHERE o.is_fav) AS DOUBLE) AS n_id_is_favourites,
      CAST(count(*) FILTER (WHERE NOT o.is_fav) AS DOUBLE) AS n_id_is_own_playlist
    FROM %s s
    LEFT JOIN ownpl o ON s.hashed_id = o.hashed_id AND s.context_id = o.pid
    LEFT JOIN uc ON s.hashed_id = uc.hashed_id
    GROUP BY ALL", streams_plays_sql(streams_file))))
  by_cell <- d
  if(!is.null(cells) && anyNA(d$cell)) stop("plays of users without a cell: the extract was not built for these users")
  if(!is.null(cells)) d <- d[d$cell != excluded_cell, ]   # the mapping is defined on the plays of the samples' users
  # users are disjoint across cells: n_users adds up; the number of distinct ids does not (largest cell: a lower bound)
  d <- d %>% group_by(context_4, context_detail) %>%
    summarize(across(c(n_plays, n_users, n_like_clicks, n_context_id_missing, n_id_is_favourites, n_id_is_own_playlist), sum),
              n_distinct_context_id = max(n_distinct_context_id), .groups = "drop")   # NOT a count: diagnostic only, never quoted
  m <- assign_context_sources(d, rules, own_playlist_detail_pattern, max_levels)
  if(!is.null(cells)) attr(m, "by_cell") <- by_cell
  if(!is.null(filename)){
    dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
    write_csv(arrange(m, desc(n_plays)), filename)
  }
  m
}

# The mapping with the counts of the cells given: same sources and same lumped contexts as the mapping of all users,
# pairs without a play in these cells left out.
subset_context_mapping <- function(context_mapping, cells){
  d <- in_cells(attr(context_mapping, "by_cell"), cells) %>% group_by(context_4, context_detail) %>%
    summarize(across(c(n_plays, n_users, n_like_clicks, n_context_id_missing, n_id_is_favourites, n_id_is_own_playlist), sum),
              n_distinct_context_id = max(n_distinct_context_id), .groups = "drop")
  def <- tibble::as_tibble(context_mapping) %>% select(context_4, context_detail, source_base, own_playlist_allowed, detail_lumped)
  m <- d %>% inner_join(def, by = c("context_4", "context_detail")) %>% mutate(share_plays = n_plays / sum(n_plays))
  if(nrow(m) != nrow(d)) stop("contexts of the cells are missing from the mapping")
  m[, intersect(names(context_mapping), names(m))]
}

# Base source of (context_4, context_detail) pairs from the rules (named list
# of regular expressions, matched case-insensitively on context_detail).
# own_playlist_allowed: whether a context_id match with the user's playlists
# counts for this detail value (pattern NULL = always).
assign_context_sources <- function(d, rules, own_playlist_detail_pattern = NULL, max_levels = 40L){
  rx <- function(r) if(is.null(r) || is.na(r) || r == "") rep(FALSE, nrow(d)) else
    str_detect(d$context_detail, regex(r, ignore_case = TRUE))
  d %>%
    mutate(source_base = case_when(rx(rules$favourites) ~ "favourites",
                                   context_4 == "reco_algo" ~ "algorithmic",
                                   context_4 == "edito" ~ "editorial",
                                   rx(rules$algorithmic) ~ "algorithmic",
                                   rx(rules$search) ~ "search",
                                   rx(rules$album_artist) ~ "album_artist",
                                   rx(rules$editorial) ~ "editorial",
                                   TRUE ~ "other"),
           own_playlist_allowed = if(is.null(own_playlist_detail_pattern)) TRUE else
             str_detect(context_detail, regex(own_playlist_detail_pattern, ignore_case = TRUE))) %>%
    group_by(context_detail) %>% mutate(n_detail = sum(n_plays)) %>% ungroup() %>%
    mutate(detail_rank = dense_rank(desc(n_detail)),
           detail_lumped = ifelse(detail_rank <= max_levels, context_detail, "(other values)"),
           share_plays = n_plays / sum(n_plays)) %>%
    select(-n_detail, -detail_rank)
}

# Plays are classified by ctx_family_annotate_sql / ctx_family_setup() (R/analyse_regimes.R).

# Dynamics of the like (one pass over the extract) ------
# Left-censoring fix as in make_favorites_replayed_file(logic = "fixed"):
# only (user, song) pairs first played more than one year after the user's
# first observed play. Right-censoring: variant "none" (all plays until the
# end of the window E) and, for each horizon H, "fixed_horizon_Hm": pairs
# first played before E - H, only their plays within H of the first play, and
# "liked" = liked within H (same definition as summarise_ltfs_censoring()).
# Returns a list of two count tables:
#  - plays: n_plays by variant, rank_k (play rank, capped at max_rank + 1 =
#    "max_rank+"), like_group (never / first_sight / later), phase (before /
#    at / after the like, never_liked), context_4, detail, source;
#  - pairs: n_pairs by variant, like_group, n_plays_pair (capped at 200).
# Everything in Tasks A and B is derived from these two tables.
#
# Like status (2026-12-18, notes/like_routes_plan.md section 8). Songs, plays, ranks and first plays are those of
# the listened plays, as before. What changes is what we know of the like:
#  - with nonlistened_file, a like clicked on a play not counted as listened is seen. It is the moment of the like
#    and not a play: its row has nl = TRUE and phase "at" (with the context of that play), at rank 1 + the number
#    of listened plays before it, and is counted in no number of plays. The listened plays that follow are "after".
#    The summaries leave nl rows out of the hazard (events and plays at risk are listened plays; a like made on a
#    non-listened play only takes the song out of the songs at risk).
#    like_group = pre_play: liked on a non-listened play before the first listened play. Such a song is in the
#    tables only because it was listened to afterwards, so it is kept apart from first_sight (like clicked on the
#    first listened play) and the summaries keep it out of every pooled group and denominator.
#    like_group = later_nl: liked on a non-listened play after at least one listened play. Kept apart from later
#    (like clicked on a listened play of rank 2 or more) because its number of plays does not include the play of
#    the like: a later like has 2 plays or more, a later_nl like can have 1.
#    A song with a click on a non-listened play during the user's first year is left out (fr_like_rows_sql()).
#    Under a fixed horizon, pre_play only asks for a like before the end of the horizon (it can be long before
#    the first listened play): another reason to read it apart.
#  - with favourite_songs, both tables get in_fav (the song is in the user's favourites) and like_group gets the
#    level other_like: no click at any time and in the favourites (liked outside a play); its plays have the
#    phase other_like. A song clicked after the horizon stays "never" (liked late), as before. A song with a click
#    and in_fav = FALSE was unliked since. Without favourite_songs in_fav is NA and other_like does not exist.
#  - with like_routes_file (make_like_routes_file(), R/analyse_like_routes.R), the other likes are dated where
#    possible: for a user whose Favourites list is ordered, an other like placed after a dated like of the list
#    (and whose neighbours are not in the wrong order) was made at or after the date `lo` of that dated like.
#    other_place: "placed" (lo known; its plays have the phase other_before if before lo, other_after if not),
#    "after_horizon" (fixed-horizon variants: lo is after the horizon, so the song was not liked within it),
#    "before_first_play" (lo is at or before the first listened play: no play is known to come before the like),
#    "unplaced" (no lo). Without the file every other like is "unplaced".
# The summaries below read these tables through like_dynamics_sample().
make_like_dynamics <- function(streams_file, context_family_map, playlists_raw, editorial_raw_file, window_end,
                               horizons_months = c(6, 12), max_rank = 20L,
                               user_subset = NULL, nonlistened_file = NULL, favourite_songs = NULL,
                               like_routes_file = NULL, cells = NULL){
  E <- as.numeric(window_end)
  hz <- horizon_seconds(horizons_months)
  variants <- c(list(none = NULL), as.list(setNames(hz, paste0("fixed_horizon_", names(hz), "m"))))
  has_fav <- !is.null(favourite_songs)
  fav_join <- if(has_fav) "LEFT JOIN fav f ON f.uid = g.uid AND f.song_id = TRY_CAST(g.song_id AS BIGINT)" else ""
  in_fav <- if(has_fav) "f.uid IS NOT NULL" else "CAST(NULL AS BOOLEAN)"
  if(!is.null(like_routes_file) && !has_fav) stop("like_routes_file needs favourite_songs")
  setup_ctx <- ctx_family_setup(context_family_map, playlists_raw, read_editorial_playlist_ids(editorial_raw_file))
  setup <- function(con){
    setup_ctx(con)
    fr_cells_setup(con, cells)   # uid_cell: the counts are grouped by cell in one pass
    # lb: start of the bracket of the other likes that have one
    if(is.null(like_routes_file)){
      DBI::dbExecute(con, "CREATE TEMP TABLE lb (uid INTEGER, song_id BIGINT, lo DOUBLE)")
    } else {
      DBI::dbExecute(con, sprintf("
        CREATE TEMP TABLE lb AS
        SELECT uid.uid, r.song_id, min(r.lo) AS lo
        FROM read_parquet('%s/songs/*.parquet', union_by_name = true) r JOIN uid USING (hashed_id)
        WHERE r.status = 'other' AND r.user_class = 'ordered' AND r.location IN ('between', 'new_edge')
          AND r.inverted IS DISTINCT FROM TRUE AND r.lo IS NOT NULL
        GROUP BY uid.uid, r.song_id", like_routes_file))
    }
  }
  res <- fr_bucket_loop(streams_file, "fixed", user_subset = user_subset,
                        extra_cols = c("context_detail", "context_id"),
                        setup = setup,
                        annotate_sql = ctx_family_annotate_sql,
                        nonlistened_file = nonlistened_file, favourite_songs = favourite_songs,
                        fun = function(con, kept, b){
    DBI::dbExecute(con, "DROP TABLE IF EXISTS p; DROP TABLE IF EXISTS pl;")
    # nl: like click on a play not counted as listened; n: order of the rows of the song; r: rank of the row
    # (listened plays up to it, + 1 for a nl row)
    DBI::dbExecute(con, sprintf("
      CREATE TEMP TABLE p AS
      WITH kept AS (%s),
      p0 AS (%s)
      SELECT *,
        row_number() OVER w AS n,
        sum(CASE WHEN nl THEN 0 ELSE 1 END) OVER (w ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW)
          + CASE WHEN nl THEN 1 ELSE 0 END AS r
      FROM p0
      WINDOW w AS (PARTITION BY uid, song_id ORDER BY ts_listen, nl, click_loved DESC NULLS LAST, context_4 NULLS LAST,
                   detail NULLS LAST, source NULLS LAST)", kept,
      fr_like_rows_sql(c("ts_listen", "click_loved", "context_4", "detail", "source"))))
    # ts_first: first listened play; Ln: row of the first click; L: its rank; Lnl: that click is on a nl row
    DBI::dbExecute(con, sprintf("
      CREATE TEMP TABLE pl AS
      SELECT g.*, %s AS in_fav, lb.lo
      FROM (SELECT uid, song_id, min(ts_listen) FILTER (WHERE NOT nl) AS ts_first,
              min(n) FILTER (WHERE click_loved = 1) AS Ln,
              arg_min(r, n) FILTER (WHERE click_loved = 1) AS L,
              arg_min(nl, n) FILTER (WHERE click_loved = 1) AS Lnl,
              min(ts_listen) FILTER (WHERE click_loved = 1) AS ts_like
            FROM p GROUP BY uid, song_id) g
      %s
      LEFT JOIN lb ON lb.uid = g.uid AND lb.song_id = TRY_CAST(g.song_id AS BIGINT)", in_fav, fav_join))
    grp <- "CASE WHEN LH = 1 AND Lnl THEN 'pre_play' WHEN LH = 1 THEN 'first_sight'
                 WHEN LH IS NOT NULL AND Lnl THEN 'later_nl' WHEN LH IS NOT NULL THEN 'later'
                 WHEN L IS NULL AND in_fav THEN 'other_like' ELSE 'never' END"
    out <- purrr::imap(variants, function(H, v){
      if(is.null(H)){
        lh <- "pl.L"; where <- "TRUE"; late <- "FALSE"
      } else {
        lh <- sprintf("CASE WHEN pl.ts_like <= pl.ts_first + %.0f THEN pl.L END", H)
        where <- sprintf("pl.ts_first <= %.0f AND p.ts_listen <= pl.ts_first + %.0f", E - H, H)
        late <- sprintf("pl.lo > pl.ts_first + %.0f", H)
      }
      # a nl row is kept only as the moment of the like of the variant
      pv <- sprintf("
        pv0 AS (
          SELECT p.uid, p.song_id, p.n, p.r, p.nl, p.context_4, p.detail, p.source, pl.Ln, pl.L, pl.Lnl, pl.in_fav, %s AS LH,
            CASE WHEN pl.L IS NOT NULL OR NOT coalesce(pl.in_fav, FALSE) THEN NULL WHEN pl.lo IS NULL THEN 'unplaced'
                 WHEN %s THEN 'after_horizon' WHEN pl.lo <= pl.ts_first THEN 'before_first_play'
                 ELSE 'placed' END AS other_place,
            (p.ts_listen < pl.lo) AS before_lo
          FROM p JOIN pl USING (uid, song_id)
          WHERE %s),
        pv AS (SELECT * FROM pv0 WHERE NOT nl OR (LH IS NOT NULL AND n = Ln))", lh, late, where)
      plays <- DBI::dbGetQuery(con, sprintf("
        WITH %s
        SELECT c.cell, '%s' AS variant, CAST(least(r, %d) AS INTEGER) AS rank_k,
          %s AS like_group,
          CASE WHEN other_place = 'placed' AND before_lo THEN 'other_before'
               WHEN other_place IN ('placed', 'before_first_play') THEN 'other_after'
               WHEN LH IS NULL AND L IS NULL AND in_fav THEN 'other_like'
               WHEN LH IS NULL THEN 'never_liked' WHEN n < Ln THEN 'before'
               WHEN n = Ln THEN 'at' ELSE 'after' END AS phase,
          nl, in_fav, other_place, context_4, detail, source, CAST(count(*) AS DOUBLE) AS n_plays
        FROM pv %s GROUP BY ALL", pv, v, max_rank + 1L, grp, fr_cell_join("pv")))
      pairs <- DBI::dbGetQuery(con, sprintf("
        WITH %s
        SELECT c.cell, '%s' AS variant, like_group, in_fav, other_place, CAST(least(np, 200) AS INTEGER) AS n_plays_pair,
          CAST(count(*) AS DOUBLE) AS n_pairs
        FROM (SELECT uid, song_id, count(*) FILTER (WHERE NOT nl) AS np, any_value(in_fav) AS in_fav,
                any_value(other_place) AS other_place, any_value(%s) AS like_group
              FROM pv GROUP BY uid, song_id) g %s
        GROUP BY ALL", pv, v, grp, fr_cell_join("g")))
      list(plays = plays, pairs = pairs)
    })
    DBI::dbExecute(con, "DROP TABLE IF EXISTS p; DROP TABLE IF EXISTS pl;")
    list(plays = bind_rows(purrr::map(out, "plays")), pairs = bind_rows(purrr::map(out, "pairs")))
  })
  # (with `cells`: the two tables keep the cell; subset_like_dynamics() gives a sample's tables)
  plays <- bind_cells(res, "plays", cells) %>%
    group_by(across(any_of("cell")), variant, rank_k, like_group, phase, nl, in_fav, other_place, context_4, detail, source) %>%
    summarize(n_plays = sum(n_plays), .groups = "drop")
  pairs <- bind_cells(res, "pairs", cells) %>%
    group_by(across(any_of("cell")), variant, like_group, in_fav, other_place, n_plays_pair) %>%
    summarize(n_pairs = sum(n_pairs), .groups = "drop")
  list(plays = as_tibble(plays), pairs = as_tibble(pairs), max_rank = max_rank)
}
subset_like_dynamics <- function(like_dynamics, cells){
  list(plays = in_cells(like_dynamics$plays, cells) %>%
         group_by(variant, rank_k, like_group, phase, nl, in_fav, other_place, context_4, detail, source) %>%
         summarize(n_plays = sum(n_plays), .groups = "drop"),
       pairs = in_cells(like_dynamics$pairs, cells) %>%
         group_by(variant, like_group, in_fav, other_place, n_plays_pair) %>%
         summarize(n_pairs = sum(n_pairs), .groups = "drop"),
       max_rank = like_dynamics$max_rank)
}

# The like dynamics tables as the summaries read them, under one treatment of the other likes (songs of the
# favourites with no click: liked outside a play, at a date we do not see). `sample`:
#  - dated_where_possible (main, decided 2026-12-18): an other like that the Favourites list dates (other_place)
#    is at risk of a like until the start of its bracket: its plays before that date are kept (like_group
#    other_like, phase other_before), the later ones are left out. Under a fixed horizon, an other like whose
#    bracket starts after the horizon was not liked within it: never liked. The other likes that cannot be dated
#    are left out. In `pairs` (number of plays per song) only the never-liked ones remain: a song followed until
#    an unknown date has no number of plays;
#  - all_removed: every other like is left out (as if each had been liked before its first play). Under a fixed
#    horizon this is not clean: an old song had more time to be liked outside a play than a recent one;
#  - all_kept: they are counted as never liked, which is what a click-only measure does (the numbers until
#    2026-12-18).
# What the three versions are to each other (Gemini review, stage 2b):
#  - hazard of a click-like at rank k: the likes are the same in the three, the plays at risk are nested, so
#    all_kept <= dated_where_possible <= all_removed. The true hazard (other likes at risk until the like, whose
#    date is at or after lo) is between all_kept and dated_where_possible: the main version is still too high,
#    less so than all_removed. It leaves out plays between lo and the real date of the like, and every play of
#    the other likes with no date, while keeping all the click-likes of the same users;
#  - shares (source of the replays, plays per never-liked song, relative propensities): numerator and denominator
#    both change, so all_removed and all_kept are two other versions, not bounds;
#  - under a fixed horizon, dated_where_possible only partly removes the problem of all_removed: an other like
#    made after the horizon is brought back to "never liked" only if the list dates it there.
# No in_fav in the tables.
# In `plays`, nl = TRUE marks the likes clicked on a play not counted as listened: one row per such like, phase
# "at"; not a play (filter !nl for any number of plays). Every summary carries `sample` as a column.
like_samples <- c("dated_where_possible", "all_removed", "all_kept")
like_dynamics_sample <- function(like_dynamics, sample = "all_kept"){
  sample <- match.arg(sample, like_samples)
  plays <- like_dynamics$plays; pairs <- like_dynamics$pairs
  if(!"other_place" %in% names(plays)){ plays$other_place <- NA_character_; pairs$other_place <- NA_character_ }
  oth <- function(d) d$like_group == "other_like"
  if(sample == "all_kept"){
    plays <- mutate(plays, phase = ifelse(oth(plays), "never_liked", phase), like_group = ifelse(oth(plays), "never", like_group))
    pairs <- mutate(pairs, like_group = ifelse(oth(pairs), "never", like_group))
  } else if(sample == "all_removed"){
    plays <- plays[!oth(plays), ]; pairs <- pairs[!oth(pairs), ]
  } else {
    if(any(oth(pairs)) && !any(pairs$other_place %in% c("placed", "after_horizon")))
      stop("No other like is dated: make_like_dynamics() was run without like_routes_file")
    plays <- plays[!(oth(plays) & (plays$other_place %in% c("unplaced", "before_first_play") | plays$phase == "other_after")), ]
    pairs <- pairs[!(oth(pairs) & pairs$other_place %in% c("unplaced", "before_first_play", "placed")), ]
    late <- function(d) oth(d) & d$other_place %in% "after_horizon"
    plays <- mutate(plays, phase = ifelse(late(plays), "never_liked", phase), like_group = ifelse(late(plays), "never", like_group))
    pairs <- mutate(pairs, like_group = ifelse(late(pairs), "never", like_group))
  }
  plays <- plays %>% group_by(variant, rank_k, like_group, phase, nl, context_4, detail, source) %>%
    summarize(n_plays = sum(n_plays), .groups = "drop")
  pairs <- pairs %>% group_by(variant, like_group, n_plays_pair) %>% summarize(n_pairs = sum(n_pairs), .groups = "drop")
  groups <- c("never", "first_sight", "later", "pre_play", "later_nl", if(sample == "dated_where_possible") "other_like")
  stopifnot(all(plays$like_group %in% groups), all(pairs$like_group %in% setdiff(groups, "other_like")),
            all(plays$phase %in% c("never_liked", "before", "at", "after", "other_before")),
            all(plays$phase[plays$like_group == "other_like"] == "other_before"),
            all(plays$like_group[plays$phase == "other_before"] == "other_like"),
            all(plays$phase[plays$nl] == "at"), all(pairs$n_plays_pair >= 1))
  list(plays = plays, pairs = pairs, max_rank = like_dynamics$max_rank, sample = sample)
}

# A1. Discrete-time hazard of the like ------
# At rank k, the plays "at risk" are the k-th plays of pairs not liked before
# k (phases before / at / never_liked, and other_before: plays of an other like before the earliest date it can
# have been made, sample dated_where_possible); events = likes at k (phase "at").
# hazard = events / at risk, overall and by the context of the k-th play
# (dim = context_4, source, detail). share_at_risk = share of at-risk plays at k
# in that context; share_likes = share of likes at k in that context;
# rel_propensity = share_likes / share_at_risk = hazard(context) / hazard(all).
# rank "2+" pools all ranks >= 2 (likes that are not at first sight).
# Since 2026-12-18 this is the hazard of a like clicked on a LISTENED play: events and plays at risk are listened
# plays. A like clicked on a play not counted as listened takes the song out of the songs at risk and is counted
# in n_likes_nonlistened, not in the hazard (the non-listened plays without a click are not in our tables, so a
# rate including these likes would have no denominator). Contexts where plays are often cut short have more of
# their likes there: read rel_propensity with n_likes_nonlistened beside it.
summarise_like_hazard <- function(like_dynamics, filename = out_path("rq1_like_hazard.csv"), sample = "all_kept"){
  like_dynamics <- like_dynamics_sample(like_dynamics, sample)
  mr <- like_dynamics$max_rank
  # listened plays only: a like clicked on a non-listened play is not an event of a play (see make_like_dynamics())
  d <- like_dynamics$plays %>%
    filter(!nl, phase %in% c("before", "at", "never_liked", "other_before")) %>%
    mutate(rank = ifelse(rank_k > mr, paste0(mr + 1, "+"), as.character(rank_k)),
           is_like = phase == "at")
  d <- bind_rows(d, filter(d, rank_k >= 2) %>% mutate(rank = "2+"))
  # likes clicked on a non-listened play, by the rank they would have (1 + listened plays before) and the context
  # of that play: not in the hazard, given beside it (n_likes_nonlistened). At rank 1 these are the pre_play likes.
  nlk <- like_dynamics$plays %>% filter(nl) %>%
    mutate(rank = as.character(ifelse(rank_k > mr, paste0(mr + 1, "+"), as.character(rank_k))))
  nlk <- bind_rows(nlk, filter(nlk, rank_k >= 2) %>% mutate(rank = "2+"))
  one <- function(dim){
    x <- if(dim == "all") mutate(d, level = "all") else mutate(d, level = .data[[dim]])
    x %>%
      group_by(variant, rank, level) %>%
      summarize(n_at_risk = sum(n_plays), n_likes = sum(n_plays[is_like]), .groups = "drop") %>%
      full_join((if(dim == "all") mutate(nlk, level = "all") else mutate(nlk, level = .data[[dim]])) %>%
                  group_by(variant, rank, level) %>% summarize(n_likes_nonlistened = sum(n_plays), .groups = "drop") %>%
                  select(variant, rank, level, n_likes_nonlistened),
                by = c("variant", "rank", "level")) %>%
      # (a level can have such likes at a rank and no listened play at risk there: the row is kept, hazard NA)
      mutate(across(c(n_at_risk, n_likes, n_likes_nonlistened), ~coalesce(.x, 0))) %>%
      group_by(variant, rank) %>%
      mutate(hazard = n_likes / n_at_risk,
             share_at_risk = n_at_risk / sum(n_at_risk),
             share_likes = n_likes / sum(n_likes),
             rel_propensity = share_likes / share_at_risk) %>%
      ungroup() %>% mutate(dim = dim)
  }
  res <- bind_rows(lapply(c("all", "context_4", "source", "detail"), one)) %>%
    mutate(rank_num = suppressWarnings(as.integer(str_remove(rank, "\\+$")))) %>%
    select(variant, dim, level, rank, rank_num, everything()) %>%
    arrange(variant, dim, level, rank_num)
  res <- mutate(res, sample = sample, .before = 1)
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  res
}

# Caption of the figures drawn from make_like_dynamics(): songs and plays counted under a right-censoring variant
like_sample_caption <- function(variant, sample = NULL, level = "plays"){
  h <- str_match(variant, "^fixed_horizon_(\\d+)m$")[, 2] # NA for "none"
  first <- "Songs first played more than a year after the user's first play"
  # how the likes made outside a play are treated (like_dynamics_sample())
  other <- if(is.null(sample)) "" else c(
    dated_where_possible = "\nSongs liked outside a play: kept until the earliest possible date of the like,\nleft out when the Favourites list gives none.",
    all_removed = "\nSongs liked outside a play are left out.",
    all_kept = "\nSongs liked outside a play are counted as never liked.")[[sample]]
  # numbers of plays per song: only the other likes dated after the horizon are kept (as never liked)
  if(level == "pairs" && identical(sample, "dated_where_possible"))
    other <- if(is.na(h)) "\nSongs liked outside a play are left out." else
      "\nSongs liked outside a play: never liked if the Favourites list dates the like later,\nleft out otherwise."
  if(is.na(h)) return(paste0(first, ".", other))
  paste0(first, "\nand at least ", h, " months before the end of the data;\n",
         "plays and likes within ", h, " months of the first play.", other)
}

# Chance of a like at play k among songs not liked before, by context of play k
plot_like_hazard <- function(like_hazard, variant = "fixed_horizon_12m", dim = "context_4",
                             filename = out_path("rq1_like_hazard.png")){
  set_ggplot_options()
  v <- variant; dm <- dim
  lv <- c(all = "All", organic = "Organic", edito = "Editorial", reco_algo = "Algorithmic", stream_source_labels)
  d <- like_hazard %>%
    filter(.data$variant == v, .data$dim %in% c("all", dm), rank != "2+") %>%
    filter(.data$dim == "all" | dm != "context_4" | level %in% c("organic", "edito", "reco_algo")) %>%
    mutate(level = factor(coalesce(lv[level], level), levels = unique(c(lv, sort(unique(level))))) %>% droplevels())
  mr <- max(d$rank_num)
  ctx_lab <- ifelse(dim == "context_4", "Context of play k", "Source of play k")
  gg <- ggplot(d, aes(rank_num, hazard, colour = level, linetype = level)) +
    geom_line() + geom_point(size = 1) +
    scale_x_continuous(breaks = c(1, 5, 10, 15, mr), labels = c(1, 5, 10, 15, paste0(mr, "+"))) +
    scale_y_continuous(labels = scales::percent) +
    scale_colour_manual(values = if(dim == "context_4") context_colours else source_colours) +
    # "All" dashed: not a context, and close to the darkest blue
    scale_linetype_manual(values = setNames(ifelse(levels(d$level) == "All", "dashed", "solid"), levels(d$level))) +
    labs(title = "Chance of liking a song at its k-th play, if not liked before",
         x = "Play k of the song by the user", y = "Share of plays with a like",
         colour = ctx_lab, linetype = ctx_lab,
         caption = like_sample_caption(v, unique(like_hazard$sample))) +
    theme(plot.caption = element_text(hjust = 0))
  ggsave(filename, gg, width = 8, height = 5.6)
  filename
}

# A2. Survival of never-liked songs ------
# (i) distribution of the number of plays per pair, never liked vs liked;
# (ii) for never-liked pairs with >= 2 plays, composition of their plays 2+ by
# context_4 and by source (and, for comparison, the plays after the like of
# liked pairs).
summarise_never_liked_survival <- function(like_dynamics, filename = out_path("rq1_lasting_love.csv"), sample = "all_kept"){
  like_dynamics <- like_dynamics_sample(like_dynamics, sample)
  # liked = like clicked on a listened play (first_sight, later); pre_play and later_nl only as groups of their own
  pr <- like_dynamics$pairs %>%
    mutate(liked = case_when(like_group == "never" ~ "never_liked", like_group %in% c("first_sight", "later") ~ "liked"))
  dist <- bind_rows(filter(pr, !is.na(liked)), mutate(pr, liked = like_group) %>% filter(liked != "never")) %>%
    group_by(variant, liked, n_plays_pair) %>% summarize(n = sum(n_pairs), .groups = "drop") %>%
    group_by(variant, liked) %>% arrange(n_plays_pair, .by_group = TRUE) %>%
    mutate(share = n / sum(n), cum_share = cumsum(share)) %>% ungroup() %>%
    transmute(table = "n_plays_distribution", variant, group = liked, dim = "n_plays_pair",
              level = ifelse(n_plays_pair >= 200, "200+", as.character(n_plays_pair)), n, share, cum_share)
  comp <- like_dynamics$plays %>%
    filter((phase == "never_liked" & rank_k >= 2) | phase == "after") %>%
    mutate(group = case_when(phase == "never_liked" ~ "never_liked_plays_2plus",
                             like_group == "pre_play" ~ "pre_play_plays_after_like",
                             TRUE ~ "liked_plays_after_like"))
  comp <- bind_rows(lapply(c("context_4", "source"), function(dm)
    comp %>% group_by(variant, group, level = .data[[dm]]) %>% summarize(n = sum(n_plays), .groups = "drop") %>%
      group_by(variant, group) %>% mutate(share = n / sum(n)) %>% ungroup() %>%
      mutate(table = "replay_composition", dim = dm, cum_share = NA_real_)))
  res <- bind_rows(dist, comp) %>% select(table, variant, group, dim, level, n, share, cum_share)
  res <- mutate(res, sample = sample, .before = 1)
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  res
}

# "Lasting love" figure for the deck: share of user x song pairs played at
# least k times within the horizon of the variant (12 months after the first
# play by default), for songs liked at their first play vs never liked. Later
# likes are left out: they have >= 2 plays by construction (replays before the
# like). Survival S(k) = share of pairs with >= k plays, from the
# n_plays_distribution table (counts capped at 200).
lasting_love_survival <- function(never_liked_survival, variant = "fixed_horizon_12m",
                                  groups = c("first_sight", "never_liked")){
  never_liked_survival %>%
    filter(table == "n_plays_distribution", .data$variant == .env$variant, group %in% groups) %>%
    mutate(k = as.integer(str_remove(level, fixed("+")))) %>%
    group_by(group) %>% arrange(k, .by_group = TRUE) %>%
    mutate(surv = 1 - lag(cum_share, default = 0)) %>% ungroup() %>%
    select(group, k, surv)
}

plot_lasting_love <- function(never_liked_survival, variant = "fixed_horizon_12m",
                              filename = out_path("rq1_lasting_love.png")){
  set_ggplot_options()
  h <- str_match(variant, "^fixed_horizon_(\\d+)m$")[, 2]
  hz <- if(is.na(h)) "until the end of the data" else paste("in the", h, "months after the first play")
  d <- lasting_love_survival(never_liked_survival, variant) %>%
    filter(k <= 100) %>%
    mutate(group = factor(group, levels = c("first_sight", "never_liked"),
                          labels = c("Liked at first play", "Never liked")))
  gg <- ggplot(d, aes(k, surv, colour = group)) +
    geom_line(linewidth = 1) +
    geom_point(data = filter(d, k %in% c(1, 2, 5, 10, 20, 50, 100))) +
    scale_x_log10(breaks = c(1, 2, 5, 10, 20, 50, 100)) +
    scale_y_continuous(labels = scales::percent, limits = c(0, 1)) +
    scale_colour_manual(values = liked_colours) +
    labs(x = str_glue("Number of plays {hz} (log scale)"),
         y = "Share of songs played at least x times", colour = NULL,
         caption = like_sample_caption(variant, unique(never_liked_survival$sample), level = "pairs")) +
    theme(legend.position = "bottom", plot.caption = element_text(hjust = 0))
  ggsave(filename, gg, width = 8, height = 5.6)
  filename
}

# A3. Like rate by context of the first play ------
# Among all pairs: P(like at play 1 | first-play context) and P(ever liked |
# first-play context) (ever = within the window, or within H for the
# fixed-horizon variants).
# These rates are always computed on all pairs (sample all_kept): leaving out the other likes would turn "share of
# songs liked at first play" into a share among songs not liked from a page later. Beside the click rates,
# p_liked_any_route = share of pairs with a click (within the horizon of the variant) or in the favourites with no
# click (liked outside a play at a date we do not see: whenever, except those the list dates after the horizon).
# Under a fixed horizon the two routes are not treated alike (a click after the horizon does not count, an undated
# other like does): quote p_liked_any_route from the variant "none".
# An other like whose first listened play comes from the Favourites was liked before that play: like pre_play, it
# is out of the rates and counted apart (n_pre_play_other).
# Without the favourites table (in_fav all NA) n_other_like and p_liked_any_route are NA.
summarise_first_play_like_rates <- function(like_dynamics, filename = out_path("rq1_like_by_first_context.csv"), sample = "all_kept"){
  if(sample != "all_kept") stop("First-play like rates are computed on all pairs (sample all_kept)")
  has_fav <- any(!is.na(like_dynamics$plays$in_fav))
  other <- like_dynamics$plays %>% filter(rank_k == 1, !nl, like_group == "other_like")
  if(!"other_place" %in% names(other)) other$other_place <- NA_character_
  other <- other %>% mutate(pre = source == "favourites", late = other_place %in% "after_horizon")
  like_dynamics <- like_dynamics_sample(like_dynamics, sample)
  # one row per pair: its first listened play. Liked at play 1 = like clicked on that play (first_sight);
  # ever liked includes the likes clicked later on non-listened plays (later_nl).
  # Songs liked before their first listened play (pre_play) are out of the rates: they were already liked at
  # play 1, whose context is where a liked song is played, not where it was found. n_pre_play counts them.
  d <- like_dynamics$plays %>% filter(rank_k == 1, !nl)
  res <- bind_rows(lapply(c("all", "context_4", "source", "detail"), function(dm){
    x <- if(dm == "all") mutate(d, level = "all") else mutate(d, level = .data[[dm]])
    x %>% group_by(variant, level) %>%
      summarize(n_pairs = sum(n_plays[like_group != "pre_play"]),
                n_liked_at_play1 = sum(n_plays[like_group == "first_sight"]),
                n_ever_liked = sum(n_plays[!like_group %in% c("never", "pre_play")]),
                n_pre_play = sum(n_plays[like_group == "pre_play"]), .groups = "drop") %>%
      left_join((if(dm == "all") mutate(other, level = "all") else mutate(other, level = .data[[dm]])) %>%
                  group_by(variant, level) %>%
                  summarize(n_other_like = sum(n_plays[!pre & !late]), n_pre_play_other = sum(n_plays[pre]), .groups = "drop"),
                by = c("variant", "level")) %>%
      mutate(dim = dm, n_other_like = if(has_fav) coalesce(n_other_like, 0) else NA_real_,
             n_pre_play_other = coalesce(n_pre_play_other, 0), n_pairs = n_pairs - n_pre_play_other,
             p_like_at_play1 = n_liked_at_play1 / n_pairs, p_ever_liked = n_ever_liked / n_pairs,
             p_liked_any_route = (n_ever_liked + n_other_like) / n_pairs) %>%
      relocate(n_pre_play, n_pre_play_other, n_other_like, p_liked_any_route, .after = last_col())
  })) %>%
    group_by(variant, dim) %>% mutate(share_of_pairs = n_pairs / sum(n_pairs)) %>% ungroup() %>%
    select(variant, dim, level, everything())
  res <- mutate(res, sample = sample, .before = 1)
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  res
}

# B. Where replays come from ------
# Share of plays by source, for: liked pairs, plays before the like (later
# likes only), at the like, after the like (by like_group); never-liked pairs,
# first play and replays (plays 2+).
summarise_replays_by_source <- function(like_dynamics, filename = out_path("rq1_replays_by_source.csv"), sample = "all_kept"){
  like_dynamics <- like_dynamics_sample(like_dynamics, sample)
  d <- like_dynamics$plays %>%
    mutate(segment = case_when(phase == "after" & like_group == "first_sight" ~ "after_like_first_sight",
                               phase == "after" & like_group == "pre_play" ~ "after_like_pre_play",
                               phase == "after" ~ "after_like_later",
                               phase == "before" ~ "before_like",
                               phase == "other_before" ~ "before_other_like",
                               nl & like_group == "pre_play" ~ "at_like_nonlistened_pre_play",
                               nl ~ "at_like_nonlistened_later",
                               phase == "at" ~ "at_like",
                               phase == "never_liked" & rank_k == 1 ~ "never_liked_play1",
                               TRUE ~ "never_liked_replays"))
  d <- bind_rows(d, filter(d, phase == "after", like_group != "pre_play") %>% mutate(segment = "after_like_all"))
  res <- d %>%
    group_by(variant, segment, source) %>% summarize(n_plays = sum(n_plays), .groups = "drop") %>%
    complete(nesting(variant, segment), source = stream_sources, fill = list(n_plays = 0)) %>%
    group_by(variant, segment) %>% mutate(share = n_plays / sum(n_plays)) %>% ungroup()
  res <- mutate(res, sample = sample, .before = 1)
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  res
}

# The three treatments of the other likes side by side (like_samples), for the numbers the text quotes: hazard at
# a few ranks, relative propensity by context at rank 1 and 2+, plays per never-liked song, sources of the replays; and how many other likes are dated.
# One long table (output/sens_rq1_like_undated_versions.csv): sample x variant x table x item: value, n.
summarise_like_samples <- function(like_dynamics, samples = like_samples, filename = out_path("sens_rq1_like_undated_versions.csv")){
  tf <- tempfile(fileext = ".csv"); on.exit(unlink(tf))
  mr <- like_dynamics$max_rank
  res <- purrr::map_dfr(samples, function(sm){
    hz <- summarise_like_hazard(like_dynamics, tf, sm) %>% filter(dim == "all", rank %in% c("1", "2", "3", "5", "10", "2+", paste0(mr + 1, "+"))) %>%
      transmute(variant, table = "hazard", item = paste("rank", rank), value = hazard, n = n_at_risk)
    sv0 <- summarise_never_liked_survival(like_dynamics, tf, sm) %>%
      filter(table == "n_plays_distribution", group == "never_liked") %>% mutate(k = as.integer(str_remove(level, fixed("+"))))
    sv <- purrr::map_dfr(c(1L, 2L, 5L, 10L), function(thr) sv0 %>% group_by(variant) %>%
      summarize(table = "never_liked_plays", item = paste("share of songs with more than", thr, "plays"),
                value = sum(n[k > thr]) / sum(n), n = sum(n), .groups = "drop"))
    rp <- summarise_like_hazard(like_dynamics, tf, sm) %>% filter(dim == "context_4", rank %in% c("1", "2+")) %>%
      transmute(variant, table = "rel_propensity", item = paste("rank", rank, level), value = rel_propensity, n = n_at_risk)
    rb <- summarise_replays_by_source(like_dynamics, tf, sm) %>% filter(segment %in% c("never_liked_replays", "after_like_all")) %>%
      transmute(variant, table = paste0("source_", segment), item = source, value = share, n = n_plays)
    bind_rows(hz, rp, sv, rb) %>% mutate(sample = sm, .before = 1)
  })
  pr <- like_dynamics$pairs %>% filter(like_group == "other_like")
  if(!"other_place" %in% names(pr)) pr$other_place <- "unplaced"
  placed <- pr %>% group_by(variant, item = other_place) %>% summarize(n = sum(n_pairs), .groups = "drop_last") %>%
    mutate(value = n / sum(n), table = "other_likes_dated", sample = "all") %>% ungroup()
  res <- bind_rows(res, placed) %>% select(sample, variant, table, item, value, n)
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  res
}
misc_like_samples <- function(like_samples_comparison, main_variant = "fixed_horizon_12m"){
  like_samples_comparison %>% filter(variant == main_variant, !is.na(value)) %>%
    transmute(name = as.character(str_glue("likesample_{sample}_{table}_{slugify(str_replace(item, fixed('+'), ' plus'))}")), value,
              description = as.character(str_glue("Treatment of the likes made outside a play = {sample} ({main_variant}): {table}, {item}")))
}

# Misc numbers for A and B ------
misc_like_dynamics <- function(like_hazard, never_liked_survival, first_play_like_rates, replays_by_source,
                               context_mapping, main_variant = "fixed_horizon_12m"){
  # rows of the main variant are duplicated under the variant name "main"
  vs <- function(v) v
  vlab <- function(v) ifelse(v == "main", paste0("MAIN ESTIMATE (", main_variant, ")"), v)
  keep_ranks <- c("1", "2", "3", "5", "10", "2+", paste0(max(like_hazard$rank_num, na.rm = TRUE), "+"))
  hz <- like_hazard %>%
    filter(dim %in% c("all", "context_4", "source"), rank %in% keep_ranks) %>%
    select(variant, dim, level, rank, hazard, share_at_risk, share_likes, rel_propensity, n_at_risk, n_likes) %>%
    pivot_longer(c(hazard, share_at_risk, share_likes, rel_propensity, n_at_risk, n_likes), names_to = "metric") %>%
    filter(!(dim == "all" & metric %in% c("share_at_risk", "share_likes", "rel_propensity")), !is.na(value))
  hz <- bind_rows(hz %>% filter(variant == main_variant) %>% mutate(variant = "main"), hz) %>%
    transmute(name = str_glue("hazard_{vs(variant)}_{slugify(dim)}_{slugify(level)}_rank{str_replace(rank, fixed('+'), 'plus')}_{metric}"),
              value,
              description = str_glue("Like hazard, {vlab(variant)}: {metric} at play rank {rank} ({dim} = {level}); pairs not liked before"))
  sv <- never_liked_survival
  s1 <- sv %>% filter(table == "n_plays_distribution", level %in% c("1", "2", "5", "10")) %>%
    transmute(variant, name0 = str_glue("{slugify(group)}_share_pairs_le_{level}_plays"), value = cum_share,
              d = str_glue("share of {group} pairs with <= {level} plays"))
  s2 <- sv %>% filter(table == "replay_composition") %>%
    transmute(variant, name0 = str_glue("{slugify(group)}_{dim}_{slugify(level)}_share"), value = share,
              d = str_glue("{group}: share of plays with {dim} = {level}"))
  s3 <- bind_rows(lapply(unique(never_liked_survival$variant), function(v)
    lasting_love_survival(never_liked_survival, v, groups = c("first_sight", "later", "liked", "never_liked")) %>%
      mutate(variant = v))) %>%
    filter(k %in% c(2, 5, 10, 20)) %>%
    transmute(variant, name0 = str_glue("{slugify(group)}_share_pairs_ge_{k}_plays"), value = surv,
              d = str_glue("share of {group} pairs with >= {k} plays (lasting love figure)"))
  sv <- bind_rows(s1, s2, s3)
  sv <- bind_rows(sv %>% filter(variant == main_variant) %>% mutate(variant = "main"), sv) %>%
    transmute(name = str_glue("survival_{vs(variant)}_{name0}"), value,
              description = str_glue("Never-liked survival, {vlab(variant)}: {d}"))
  fp <- first_play_like_rates %>% filter(dim != "detail") %>%
    pivot_longer(c(p_like_at_play1, p_ever_liked, p_liked_any_route, n_pairs, share_of_pairs), names_to = "metric")
  fp <- bind_rows(fp %>% filter(variant == main_variant) %>% mutate(variant = "main"), fp) %>%
    transmute(name = str_glue("firstplay_{vs(variant)}_{slugify(dim)}_{slugify(level)}_{metric}"), value,
              description = str_glue("Pairs by first-play {dim} = {level}, {vlab(variant)}: {metric}"))
  rb <- bind_rows(replays_by_source %>% filter(variant == main_variant) %>% mutate(variant = "main"), replays_by_source) %>%
    transmute(name = str_glue("replaysrc_{vs(variant)}_{segment}_{source}_share"), value = share,
              description = str_glue("Share of plays from source {source}, segment {segment}, {vlab(variant)}"))
  cm <- context_mapping %>% group_by(source_base) %>%
    summarize(share = sum(n_plays) / sum(context_mapping$n_plays),
              id_fav = sum(n_id_is_favourites) / sum(context_mapping$n_plays),
              id_own = sum(n_id_is_own_playlist) / sum(context_mapping$n_plays), .groups = "drop")
  cmn <- bind_rows(
    transmute(cm, name = str_glue("ctxmap_share_plays_source_base_{source_base}"), value = share,
              description = str_glue("Share of all plays (extract) whose (context_4, detail) maps to {source_base}, before the id match")),
    tibble(name = c("ctxmap_share_plays_id_is_favourites", "ctxmap_share_plays_id_is_own_playlist", "ctxmap_n_detail_values"),
           value = c(sum(cm$id_fav), sum(cm$id_own), n_distinct(context_mapping$context_detail)),
           description = c("Share of all plays whose context_id is the user's favourites playlist",
                           "Share of all plays whose context_id is another playlist of the user",
                           "Number of distinct values of the detailed context")))
  bind_rows(hz, sv, fp, rb, cmn) %>% mutate(name = as.character(name), description = as.character(description))
}

# D. How much of the listening goes to liked songs ------
# Added 2026-12-05 (not run on real data yet). A more tangible version of
# "never-liked songs get ~1 play, liked songs ~10": per user, then summarised
# across users,
#  (1) share of the user's plays that are plays of liked songs,
#  (2) share of the distinct songs the user played that are liked.
# (Listening time dropped on 2026-12-05: it tracks the number of plays closely
# and needed a second full stream extract.)
# Overall, by context_4 (organic / edito / reco_algo / NA) and by source (the
# 7 categories of assign_context_sources()).
#
# "Liked" (song level, definitions = columns *_<def>):
#  - fav          : song in the user's favourites SNAPSHOT (`favorites`,
#                   item_type = song; no dates, export at the end of the
#                   window). All plays count, before or after the like; songs
#                   un-liked before the export count as not liked.
#  - click_ever   : click_loved observed on at least one play of the
#                   (user, song) pair (in the window, or within H of the first
#                   play in the fixed-horizon variants). All plays of the
#                   pair count, incl. the plays before the like. Misses likes
#                   given before 2018 (left-censoring).
#  - click_after  : same pairs, but only the plays STRICTLY AFTER the play
#                   during which the song was (first) liked (rank n > L, as
#                   nlisten_after_clicked_love). The play of the like and
#                   the plays before it count as plays of a non-liked song.
#                   For songs (2), "liked" = replayed at least once after the
#                   like.
#  - fav_or_click : fav or click_ever (upper bound: union of the snapshot and
#                   of the likes observed in the logs).
# Populations (variant):
#  - all_plays    : every play of the extract (respondents, 2018+, songs,
#                   is_listened = 1), no censoring correction: the plain
#                   descriptive share. Main population for `fav`.
#  - none, fixed_horizon_Hm : the like_dynamics conventions (left-censoring
#                   "fixed": pairs first played > 1 year after the user's
#                   first observed play; fixed_horizon_Hm: pairs first played
#                   before E - H, their plays within H of the first play,
#                   liked = liked within H). censoring_main_variant is the
#                   main population for click_ever / click_after.
#
# Input: streams_file.
# Returns a list: users (one row per variant x user x dim x level: counts of
# plays and songs, total and liked by definition).

liked_definitions <- c("fav", "click_ever", "click_after", "fav_or_click")

# With nonlistened_file (2026-12-18), the click definitions also see the likes clicked on plays not counted as
# listened: click_ever counts the pair as liked from that click on (within H of the first play for the horizon
# variants), and click_after counts the listened plays after it (a listened play in the same second counts as
# before it). Plays and songs stay those of the listened plays. A like clicked on a non-listened play before the
# first listened play makes every play of the song a play of a liked song, however long before it was.
# Limit: a click on a non-listened play of a song that is not in the favourites may be the unlike of a like made
# from a page; it counts as a like here, as a click on a listened play does.
make_liked_listening <- function(streams_file, context_family_map, playlists_raw, editorial_raw_file, favorites, window_end,
                                 horizons_months = c(6, 12), user_subset = NULL, nonlistened_file = NULL){
  E <- as.numeric(window_end)
  hz <- horizon_seconds(horizons_months)
  variants <- c(list(all_plays = NULL, none = NULL),
                as.list(setNames(hz, paste0("fixed_horizon_", names(hz), "m"))))
  fav <- favorites %>% filter(item_type == "song") %>%
    transmute(hashed_id, song_id = suppressWarnings(as.numeric(as.character(item_id)))) %>%
    filter(!is.na(song_id)) %>% distinct()
  setup_ctx <- ctx_family_setup(context_family_map, playlists_raw, read_editorial_playlist_ids(editorial_raw_file))
  setup <- function(con){
    setup_ctx(con)
    duckdb::duckdb_register(con, "fav_r", fav)
    DBI::dbExecute(con, "CREATE TEMP TABLE fav_u AS
      SELECT DISTINCT uid.uid, CAST(f.song_id AS BIGINT) AS song_id FROM fav_r f JOIN uid USING (hashed_id)")
  }
  # LH: plays of rank above LH come after the like (rank of the play of the like; for a like clicked on a
  # non-listened play, the number of listened plays before it)
  flags <- c(fav = "is_fav", click_ever = "LH IS NOT NULL", click_after = "n > LH",
             fav_or_click = "(is_fav OR LH IS NOT NULL)")
  # Plays are first counted by user x song x context, then by user x song within each dimension, so that songs are
  # counted as rows: no count(DISTINCT), whose five hash tables x three groupings filled the disk of the server.
  each <- function(sql) paste(purrr::imap_chr(flags, function(f, d) gsub("{d}", d, gsub("{flag}", f, sql, fixed = TRUE), fixed = TRUE)), collapse = ", ")
  by_context_sql <- each("count(*) FILTER (WHERE {flag}) AS n_{d}")
  by_song_sql    <- each("sum(n_{d}) AS n_{d}")
  by_user_sql    <- each("CAST(sum(n_{d}) AS DOUBLE) AS n_plays_{d}, CAST(count(*) FILTER (WHERE n_{d} > 0) AS DOUBLE) AS n_songs_{d}")
  res <- fr_bucket_loop(streams_file, "fixed", user_subset = user_subset,
                        extra_cols = c("context_detail", "context_id"),
                        setup = setup, annotate_sql = ctx_family_annotate_sql,
                        nonlistened_file = nonlistened_file,
                        fun = function(con, kept, b){
    DBI::dbExecute(con, "DROP TABLE IF EXISTS p; DROP TABLE IF EXISTS pl;")
    # all plays (the left-censoring selection is the flag is_kept below, the
    # same condition as fr_kept_sql("fixed"); rank n is the same since kept
    # pairs keep all their plays).
    DBI::dbExecute(con, "
      CREATE TEMP TABLE p AS
      SELECT uid, song_id, ts_listen, click_loved, context_4, source,
        row_number() OVER (PARTITION BY uid, song_id ORDER BY ts_listen, click_loved DESC NULLS LAST, context_4 NULLS LAST, source NULLS LAST) AS n
      FROM s")
    DBI::dbExecute(con, "
      CREATE TEMP TABLE pl AS
      WITH x AS (SELECT uid, TRY_CAST(song_id AS BIGINT) AS song_id, min(ts_listen) AS ts_x FROM xs GROUP BY ALL),
      q AS (SELECT p.uid, p.song_id, min(p.ts_listen) AS ts_first,
              min(p.n) FILTER (WHERE p.click_loved = 1) AS Lc,
              min(p.ts_listen) FILTER (WHERE p.click_loved = 1) AS ts_c,
              any_value(x.ts_x) AS ts_x,
              count(*) FILTER (WHERE p.ts_listen <= x.ts_x) AS k_x
            FROM p LEFT JOIN x ON p.uid = x.uid AND TRY_CAST(p.song_id AS BIGINT) = x.song_id GROUP BY p.uid, p.song_id)
      SELECT q.uid, q.song_id, q.ts_first,
        CASE WHEN q.ts_x IS NOT NULL AND (q.ts_c IS NULL OR q.ts_x < q.ts_c) THEN q.k_x ELSE q.Lc END AS L,
        least(q.ts_c, q.ts_x) AS ts_like,
        (f.song_id IS NOT NULL) AS is_fav,
        -- a song clicked on a non-listened play during the user's first year was known before (table xb)
        (q.ts_first > uf.user_first + 31557600 AND b.song_id IS NULL) AS is_kept
      FROM q
      JOIN uf USING (uid)
      LEFT JOIN fav_u f ON q.uid = f.uid AND TRY_CAST(q.song_id AS BIGINT) = f.song_id
      LEFT JOIN (SELECT DISTINCT uid, TRY_CAST(song_id AS BIGINT) AS song_id FROM xb) b
        ON q.uid = b.uid AND TRY_CAST(q.song_id AS BIGINT) = b.song_id")
    DBI::dbExecute(con, "DROP TABLE s") # p holds all that is needed: frees memory and temp space
    users <- purrr::imap(variants, function(H, v){
      if(v == "all_plays"){
        lh <- "pl.L"; where <- "TRUE"
      } else if(is.null(H)){
        lh <- "pl.L"; where <- "pl.is_kept"
      } else {
        lh <- sprintf("CASE WHEN pl.ts_like <= pl.ts_first + %.0f THEN pl.L END", H)
        where <- sprintf("pl.is_kept AND pl.ts_first <= %.0f AND p.ts_listen <= pl.ts_first + %.0f", E - H, H)
      }
      DBI::dbGetQuery(con, sprintf("
        WITH pv AS (
          SELECT p.uid, p.song_id, p.n, p.context_4, p.source, pl.is_fav, %s AS LH
          FROM p JOIN pl USING (uid, song_id)
          WHERE %s),
        by_context AS (
          SELECT uid, song_id, context_4, source, count(*) AS n_all, %s
          FROM pv GROUP BY uid, song_id, context_4, source),
        by_song AS (
          SELECT uid, song_id,
            CASE WHEN GROUPING(context_4) = 0 THEN 'context_4' WHEN GROUPING(source) = 0 THEN 'source' ELSE 'all' END AS dim,
            CASE WHEN GROUPING(context_4) = 0 THEN context_4 WHEN GROUPING(source) = 0 THEN source ELSE 'all' END AS level,
            sum(n_all) AS n_all, %s
          FROM by_context
          GROUP BY GROUPING SETS ((uid, song_id), (uid, song_id, context_4), (uid, song_id, source)))
        SELECT '%s' AS variant, uid, dim, level,
          CAST(sum(n_all) AS DOUBLE) AS n_plays, CAST(count(*) AS DOUBLE) AS n_songs, %s
        FROM by_song GROUP BY uid, dim, level", lh, where, by_context_sql, by_song_sql, v, by_user_sql))
    }) %>% bind_rows()
    DBI::dbExecute(con, "DROP TABLE p; DROP TABLE pl;") # before the next bucket is loaded
    users
  })
  # uid is bucket-local but unique over the whole run (fr_bucket_loop numbers
  # all users once); no hashed_id leaves DuckDB.
  list(users = as_tibble(bind_rows(res)))
}

# The rows of the users of a sample (liked_listening holds the uid of the stream extract, not the hashed_id).
# stream_users: hashed_id and uid of the extract (read_stream_users()).
subset_liked_listening <- function(liked_listening, stream_users, users){
  ids <- stream_users$uid[stream_users$hashed_id %in% users$hashed_id]
  list(users = liked_listening$users[liked_listening$users$uid %in% ids, , drop = FALSE])
}

# Summary across users. Per-user shares are computed for users with at least
# min_plays plays in the cell (variant x dim x level); pooled shares use all
# plays.
# Also, pooled: plays per liked song vs per non-liked song (the contrast the
# shares make tangible).
summarise_liked_listening <- function(liked_listening, min_plays = 100,
                                      filename = out_path("rq1_liked_listening.csv")){
  u <- liked_listening$users
  long <- bind_rows(lapply(liked_definitions, function(d)
    u %>% transmute(variant, uid, dim, level, n_plays, n_songs, definition = d,
                    n_plays_liked = .data[[paste0("n_plays_", d)]],
                    n_songs_liked = .data[[paste0("n_songs_", d)]],
                    # songs never liked: for click_after, the complement of click_ever (a liked song's plays
                    # before its like are not "liked plays", but the song is not a never-liked song either)
                    n_plays_ever = .data[[paste0("n_plays_", if(d == "click_after") "click_ever" else d)]],
                    n_songs_ever = .data[[paste0("n_songs_", if(d == "click_after") "click_ever" else d)]])))
  q <- function(x, p) if(length(x)) unname(quantile(x, p, na.rm = TRUE)) else NA_real_
  res <- long %>%
    mutate(share_plays = n_plays_liked / n_plays,
           share_songs = n_songs_liked / n_songs) %>%
    group_by(variant, definition, dim, level) %>%
    summarize(
      n_users_any = n(),
      n_users = sum(n_plays >= min_plays),
      pooled_share_plays = sum(n_plays_liked) / sum(n_plays),
      pooled_share_songs = sum(n_songs_liked) / sum(n_songs),
      plays_per_song_liked = sum(n_plays_liked) / sum(n_songs_liked),
      plays_per_song_not_liked = (sum(n_plays) - sum(n_plays_ever)) / (sum(n_songs) - sum(n_songs_ever)),
      across(c(share_plays, share_songs),
             list(mean = ~mean(.x[n_plays >= min_plays], na.rm = TRUE),
                  p10 = ~q(.x[n_plays >= min_plays], .1), p25 = ~q(.x[n_plays >= min_plays], .25),
                  median = ~q(.x[n_plays >= min_plays], .5), p75 = ~q(.x[n_plays >= min_plays], .75),
                  p90 = ~q(.x[n_plays >= min_plays], .9)),
             .names = "user_{.col}_{.fn}"),
      user_share_majority_plays_liked = mean(share_plays[n_plays >= min_plays] >= 0.5),
      .groups = "drop") %>%
    mutate(min_plays = min_plays,
           # songs (3) for click_after = songs replayed after the like
           note = ifelse(definition == "click_after", "liked = plays strictly after the like play; songs = replayed after the like; not liked = songs never liked", NA_character_)) %>%
    arrange(variant, definition, dim, level)
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  res
}

# Check: does the click on the like button (click_loved, seen only during a play) catch the songs of the favourites?
# Added 2026-12-18 after replays_by_source showed "never liked" songs replayed from the favourites playlist.
# Songs (user x song pairs) and plays are split in four groups, by variant x dim x level:
#  - both       : in the favourites snapshot and a like click seen;
#  - fav_only   : in the favourites snapshot, no like click seen ("never liked" in the click-based analyses:
#                 like at first sight, like hazard, lasting love, replays by source);
#  - click_only : like click seen, not in the snapshot (un-liked since);
#  - neither.
# Derived from the counts of make_liked_listening() (both = fav + click_ever - fav_or_click): no new pass over the plays.
# The snapshot has no dates: in the fixed-horizon variants a fav_only song may have been liked after the horizon.
summarise_like_click_coverage <- function(liked_listening, filename = out_path("meth_likes_click_coverage.csv")){
  tot <- liked_listening$users %>%
    group_by(variant, dim, level) %>%
    summarize(across(c(n_plays, n_songs, matches("^n_(plays|songs)_(fav|click_ever|fav_or_click)$")), sum), .groups = "drop")
  res <- bind_rows(lapply(c("songs", "plays"), function(u){
    g <- function(x) tot[[paste0("n_", u, x)]]
    tot %>% transmute(variant, dim, level, unit = u, n = g(""), n_fav = g("_fav"), n_click = g("_click_ever"),
                      n_both = n_fav + n_click - g("_fav_or_click"), n_fav_only = n_fav - n_both,
                      n_click_only = n_click - n_both, n_neither = n - g("_fav_or_click"))
  })) %>%
    mutate(share_fav_with_click = n_both / n_fav,                      # coverage of the favourites by the click
           share_click_in_fav = n_both / n_click,                      # clicked likes still in the favourites
           share_no_click_in_fav = n_fav_only / (n_fav_only + n_neither)) # "never liked" that are in the favourites
  pps <- res %>% select(variant, dim, level, unit, n_both, n_fav_only, n_click_only, n_neither) %>%
    pivot_longer(starts_with("n_"), names_to = "group", names_prefix = "n_") %>%
    pivot_wider(names_from = unit, values_from = value) %>%
    transmute(variant, dim, level, group = paste0("plays_per_song_", group), value = plays / songs) %>%
    pivot_wider(names_from = group, values_from = value)
  res <- left_join(res, pps, by = c("variant", "dim", "level")) %>% arrange(variant, dim, level, desc(unit))
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  res
}

# Misc numbers of the check: all songs / plays (dim = all), main censoring variant and no censoring
misc_like_click_coverage <- function(like_click_coverage, main_variant = "fixed_horizon_12m"){
  like_click_coverage %>%
    filter(dim == "all", variant %in% c(main_variant, "none", "all_plays")) %>%
    select(variant, unit, starts_with("share_"), starts_with("plays_per_song_")) %>%
    pivot_longer(-c(variant, unit), names_to = "metric") %>%
    filter(!is.na(value), unit == "songs" | str_detect(metric, "^share_")) %>%
    mutate(unit = ifelse(str_detect(metric, "^plays_per_song_"), "", paste0("_", unit))) %>%
    transmute(name = as.character(str_glue("likecov_{variant}_{metric}{unit}")), value,
              description = as.character(str_glue("Like click vs favourites snapshot, {variant}: {metric}{unit}",
                                                  " (fav = in the snapshot, click = like click seen during a play)")))
}

# Misc numbers: overall and by context_4 / source, for the populations that
# fit each definition (fav and fav_or_click: all_plays; click_*: the main
# censoring variant, duplicated under "main", and all_plays), plus the

misc_liked_listening <- function(liked_listening_share, main_variant = "fixed_horizon_12m"){
  d <- liked_listening_share %>%
    filter(variant %in% c("all_plays", main_variant), dim %in% c("all", "context_4", "source")) %>%
    filter(!(variant == main_variant & definition %in% c("fav", "fav_or_click")))
  d <- bind_rows(d %>% filter(variant == main_variant) %>% mutate(variant = "main"), d)
  metrics <- c("pooled_share_plays", "pooled_share_songs",
               "plays_per_song_liked", "plays_per_song_not_liked", "n_users",
               "user_share_plays_p25", "user_share_plays_median", "user_share_plays_p75", "user_share_plays_mean",
               "user_share_songs_p25", "user_share_songs_median", "user_share_songs_p75",
               "user_share_majority_plays_liked")
  # The estimate to quote is the favourites-based one on all plays (the favourites table says what is liked; a
  # click is only one of the ways to like, decided 2026-12-18). The click-based numbers under the censoring
  # variant (still named "main" for the stability of the number names) are a diagnostic.
  vlab <- function(v, def) case_when(v == "all_plays" & def == "fav" ~ "MAIN ESTIMATE (favourites table, all plays)",
                                     v == "main" ~ paste0("click-based diagnostic (", main_variant, ")"), TRUE ~ v)
  out <- d %>% select(variant, definition, dim, level, min_plays, all_of(metrics)) %>%
    pivot_longer(all_of(metrics), names_to = "metric") %>%
    # by context_4 / source: pooled shares, per-user median and n only
    filter(!is.na(value), dim == "all" | metric %in% c("pooled_share_plays", "pooled_share_songs",
                                                        "user_share_plays_median",
                                                        "user_share_songs_median", "n_users")) %>%
    transmute(name = str_glue("likedlisten_{variant}_{definition}_{slugify(dim)}_{slugify(level)}_{metric}"),
              value,
              description = str_glue("Listening to liked songs ({definition}), {vlab(variant, definition)}, {dim} = {level}: {metric}",
                                     " (per-user stats: users with >= {min_plays} plays in the cell)"))
  out %>% mutate(name = as.character(name), description = as.character(description))
}
