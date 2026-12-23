# Like at first sight ------
# For each (user, song): number of plays, context of the first play, rank of the
# play at which the like button was first clicked, and number of plays after
# (and excluding) that like. Computed in DuckDB with window functions over the
# stream extract on S3 (make_streams_file(), R/s3_tables.R). The result is also a
# folder of parquet files on S3 (`path`).
#
# Left-censoring: we only observe plays from 2018 on, so a song "discovered"
# early in a user's history may in fact have been played before. We use the
# first year of each user's observed history as a burn-in period.
#  - logic = "fixed" (intended): keep only songs whose FIRST play (over the
#    user's whole history) is more than one year after the user's first observed
#    play; all plays of these songs are counted.
#  - logic = "old" (original R code): drop every PLAY that happened during the
#    user's first year. A song first heard in year 1 is then kept and its first
#    post-year-1 play is wrongly treated as its discovery.
# 1 year = lubridate::duration(1, "year") = 365.25 days = 31557600 seconds.
#
# Like status (2026-12-18, notes/like_routes_plan.md section 8).
# The songs, their plays and their first play are those of the listened plays, as before: same rows in this file,
# same counts of plays. What changes is what we know of the like:
#  - with nonlistened_file, a like clicked on a play not counted as listened is seen (table xs of
#    fr_bucket_loop()). It is the moment of a like, not a play. The rank of the like is 1 + the number of
#    listened plays before the click (for a click on a listened play: the rank of that play, as before); the
#    replays after the like are the listened plays after the click. click_on_nonlistened tells these likes apart;
#    with rank 1 they were made before the first listened play.
#    Limit: a song liked on such a play and never listened to is not in the file (no listened play), so the likes
#    made before the first listened play are here only when the song was listened to afterwards.
#  - with favourite_songs: in_fav (the song is in the user's favourites) and status:
#      click_like (click, in the favourites), unliked (click, not in the favourites any more),
#      other_like (in the favourites, no click: liked outside a play), never_liked.
#    Without it, in_fav and status are NULL.
#  - a song with such a click during the user's first year is left out: it was known before the date its first
#    listened play gives (left-censoring; see fr_like_rows_sql()).
# Rows of the same second are ordered the same way at every run (listened play first).
make_favorites_replayed_file <- function(streams_file, logic = c("fixed", "old"),
                                         path, user_subset = NULL,
                                         horizons_months = c(6, 12),
                                         nonlistened_file = NULL, favourite_songs = NULL){
  logic <- match.arg(logic)
  if(logic == "old" && !is.null(nonlistened_file)) stop("nonlistened_file is only handled with logic = 'fixed'")
  clear_table(path)
  # Right-censoring (end of the observation window): besides the play counts
  # over the whole window, we store the timestamps of the first play and of the
  # like, and play counts within fixed horizons (in months) after the first
  # play and after the like, so that summarise_ltfs_censoring() can restrict
  # to songs/likes with enough follow-up. 1 month = 1/12 of 365.25 days.
  hz <- horizon_seconds(horizons_months)
  hz_sql <- paste0(purrr::imap_chr(hz, function(sec, h) sprintf("
            CAST(sum(CASE WHEN NOT nl AND ts_listen <= ts_first_w + %1$.0f THEN 1 ELSE 0 END) AS INTEGER)
              AS nlisten_%2$sm_after_discovery,
            CASE WHEN max(scl) > 0 THEN
              CAST(sum(CASE WHEN NOT nl AND scl > 0 AND ts_listen <= ts_like_w + %1$.0f THEN 1 ELSE 0 END)
                   - max(CASE WHEN first_click AND NOT nl THEN 1 ELSE 0 END) AS INTEGER) END
              AS nlisten_%2$sm_after_clicked_love,", sec, h)), collapse = "")
  has_fav <- !is.null(favourite_songs)
  fav_sql <- if(has_fav) list(join = "LEFT JOIN fav f ON f.uid = agg.uid AND f.song_id = TRY_CAST(agg.song_id AS BIGINT)",
                              in_fav = "f.uid IS NOT NULL") else list(join = "", in_fav = "CAST(NULL AS BOOLEAN)")
  fr_bucket_loop(streams_file, logic, user_subset = user_subset,
                 nonlistened_file = nonlistened_file, favourite_songs = favourite_songs,
                 fun = function(con, kept, b){
    # nl: like click on a play not counted as listened; n: order of the rows of the song; ln: number of listened
    # plays up to the row; scl: number of clicks up to the row
    DBI::dbExecute(con, sprintf("
      COPY (
        WITH kept AS (%1$s),
        p0 AS (%6$s),
        p1 AS (
          SELECT *,
            row_number() OVER w AS n,
            sum(CASE WHEN click_loved = 1 THEN 1 ELSE 0 END) OVER (w ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS scl,
            sum(CASE WHEN nl THEN 0 ELSE 1 END) OVER (w ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS ln,
            min(CASE WHEN NOT nl THEN ts_listen END) OVER (PARTITION BY uid, song_id) AS ts_first_w,
            min(CASE WHEN click_loved = 1 THEN ts_listen END) OVER (PARTITION BY uid, song_id) AS ts_like_w
          FROM p0
          WINDOW w AS (PARTITION BY uid, song_id ORDER BY ts_listen, nl, click_loved DESC NULLS LAST, context_4 NULLS LAST)
        ),
        p AS (SELECT *, click_loved = 1 AND scl = 1 AS first_click FROM p1),
        agg AS (
          SELECT uid, song_id,
            CAST(count(*) FILTER (WHERE NOT nl) AS INTEGER) AS nlisten_after_discovery,
            first(context_4 ORDER BY n) FILTER (WHERE NOT nl) AS context_at_discovery,
            CASE WHEN max(scl) > 0 THEN CAST(count(*) FILTER (WHERE scl > 0 AND NOT nl)
                                             - max(CASE WHEN first_click AND NOT nl THEN 1 ELSE 0 END) AS INTEGER) END
              AS nlisten_after_clicked_love,
            CAST(min(ln + CASE WHEN nl THEN 1 ELSE 0 END) FILTER (WHERE first_click) AS INTEGER) AS nlisten_at_clicked_love,
            first(context_4 ORDER BY n) FILTER (WHERE click_loved = 1) AS context_at_clicked_love,
            %2$s
            min(ts_first_w) AS ts_first_play,
            min(ts_like_w) AS ts_clicked_love,
            bool_or(nl) FILTER (WHERE first_click) AS click_on_nonlistened,
            CAST(count(*) FILTER (WHERE click_loved = 1) AS INTEGER) AS n_clicks,
            max(ts_listen) FILTER (WHERE click_loved = 1) AS ts_last_click
          FROM p GROUP BY uid, song_id
        )
        SELECT uid.hashed_id, agg.* EXCLUDE (uid), %3$s AS in_fav,
          CASE WHEN %3$s IS NULL THEN NULL
               WHEN agg.ts_clicked_love IS NOT NULL AND %3$s THEN 'click_like'
               WHEN agg.ts_clicked_love IS NOT NULL THEN 'unliked'
               WHEN %3$s THEN 'other_like' ELSE 'never_liked' END AS status
        FROM agg JOIN uid USING (uid) %4$s
      ) TO '%5$s' (FORMAT parquet, COMPRESSION zstd)", kept, hz_sql, fav_sql$in_fav, fav_sql$join,
      file.path(path, sprintf("bucket_%02d.parquet", b)), fr_like_rows_sql(c("ts_listen", "click_loved", "context_4"))))
  })
  table_ref(path)
}

# Rows of a like analysis, from the CTE `kept` (plays kept by the left-censoring rule) and the tables xs and uf of
# fr_bucket_loop(): the plays (nl = FALSE) and the like clicks made on non-listened plays of the same songs
# (nl = TRUE). A song with such a click during the user's first year is left out altogether: the click shows that
# the song was known in the burn-in year, whatever the date of its first listened play.
fr_like_rows_sql <- function(cols){
  sprintf("
          SELECT k.uid, k.song_id, %1$s, FALSE AS nl
          FROM kept k ANTI JOIN xb ON k.uid = xb.uid AND k.song_id = xb.song_id
          UNION ALL
          SELECT x.uid, x.song_id, %2$s, TRUE AS nl
          FROM xs x SEMI JOIN (SELECT DISTINCT uid, song_id FROM kept) k ON x.uid = k.uid AND x.song_id = k.song_id
          ANTI JOIN xb ON x.uid = xb.uid AND x.song_id = xb.song_id",
          paste0("k.", cols, collapse = ", "), paste0("x.", cols, collapse = ", "))
}

# Horizons in months -> seconds (1 year = 365.25 days, as lubridate), named by month
horizon_seconds <- function(horizons_months){
  setNames(as.numeric(horizons_months) / 12 * 31557600, horizons_months)
}

# SQL selecting the plays kept under each left-censoring logic, from the
# bucket tables `s` (plays) and `uf` (first observed play of each user).
fr_kept_sql <- function(logic = c("fixed", "old")){
  logic <- match.arg(logic)
  if(logic == "old"){
    "
      SELECT s.* FROM s JOIN uf USING (uid)
      WHERE s.ts_listen > uf.user_first + 31557600"
  } else {
    "
      SELECT s.* FROM s
      SEMI JOIN (
        SELECT sf.uid, sf.song_id 
        FROM (SELECT uid, song_id, min(ts_listen) AS song_first FROM s GROUP BY uid, song_id) sf
        JOIN uf USING (uid)
        WHERE sf.song_first > uf.user_first + 31557600
      ) k USING (uid, song_id)"
  }
}

# Shared bucket loop over users of the stream extract (on S3, split by bucket of
# users: only the files of the bucket are read). For each bucket b,
# creates the temp tables `s` (plays of the bucket's users, integer uid) and
# `uf` (user first play), then calls fun(con, kept_sql, b). Returns the list of
# fun() results.
# Integer user ids make sorts and hash tables much lighter than 64-char
# hashes; users are processed in buckets to bound memory (all computations
# are within-user, so buckets are independent).
#
# Optional (used by R/analyse_like_dynamics.R and R/analyse_regimes.R; the
# defaults reproduce the original behaviour):
#  - extra_cols: further columns of the extract to copy into `s`;
#  - setup: function(con) run once after the `uid` table is created (e.g. to
#    register lookup tables keyed by uid);
#  - annotate_sql: a SELECT over `s0` (the raw bucket table, with uid) whose
#    result becomes `s` (e.g. to add the source of each play).
#
# For the like analyses only (2026-12-18, notes/like_routes_plan.md section 8):
#  - nonlistened_file (make_nonlistened_file()): table `xs`, the like clicks made on plays not counted as
#    listened, with the columns of `s` (annotated the same way). One row per (user, song, time). `s`, `uf` and
#    the plays kept by the left-censoring rule are untouched: these rows are moments of a like, never plays.
#    Without the argument `xs` is empty. fr_like_rows_sql() gives the rows of an analysis: plays kept + these clicks.
#  - favourite_songs (make_favourite_songs()): table `fav` (uid, song_id BIGINT), the favourites of the users.
# Results by CELL of users (R/make_data.R), for the functions whose results are sums over users (2026-12-20): they
# call the loop WITHOUT `cells`, make the table uid_cell in their `setup` (fr_cells_setup()), and join it and group
# by cell in their final aggregation (fr_cell_join()). `fun` then runs once per bucket on all its users. Every
# computation before the final aggregation is within a user (the windows are partitioned by uid), so the counts of
# a cell are exactly those of a run on its users alone. A sample's result is the sum over its cells (the subset_*()
# functions); users are disjoint across buckets and across cells. Per-user results need no cell.
# The argument `cells` of the loop is the older way (one run of `fun` per bucket and cell, on tables cut down to the
# cell: same results, slower). No function uses it any more. It is kept because targets reruns every pass that
# calls the loop when the loop's code changes (comments do not count): delete it together with the next change
# that reruns them all anyway.
fr_bucket_loop <- function(streams_file, logic, fun, user_subset = NULL,
                           extra_cols = character(), setup = NULL, annotate_sql = NULL,
                           nonlistened_file = NULL, favourite_songs = NULL, cells = NULL){
  # Low budget: this runs on a 14 GB laptop with ~3 GB free; DuckDB spills
  # the window sorts to temp_directory.
  con <- duck_connect(memory_limit = "1500MB", threads = 2)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  set_s3_options(con)
  subset_sql <- ""
  if(!is.null(user_subset)){
    duckdb::duckdb_register(con, "user_subset", tibble::tibble(hashed_id = user_subset))
    subset_sql <- "WHERE hashed_id IN (SELECT hashed_id FROM user_subset)"
  }
  DBI::dbExecute(con, sprintf("
    CREATE TEMP TABLE uid AS
    SELECT hashed_id, CAST(uid AS INTEGER) AS uid FROM %s %s", streams_users_sql(streams_file), subset_sql))
  if(!is.null(cells)){
    if(anyDuplicated(cells$hashed_id) || anyNA(cells$cell)) stop("cells: one row per user and no missing cell")
    duckdb::duckdb_register(con, "cells_r", tibble::tibble(hashed_id = cells$hashed_id, cell = as.character(cells$cell)))
    DBI::dbExecute(con, "CREATE TEMP TABLE uid_cell AS SELECT uid.uid, c.cell FROM uid LEFT JOIN cells_r c USING (hashed_id)")
    duckdb::duckdb_unregister(con, "cells_r")
    if(DBI::dbGetQuery(con, "SELECT count(*) AS n FROM uid_cell WHERE cell IS NULL")$n > 0)
      stop("users of the stream extract have no cell: the extract was not built for these users")
  }
  if(!is.null(favourite_songs)){
    duckdb::duckdb_register(con, "fav_r", favourite_songs)
    DBI::dbExecute(con, "CREATE TEMP TABLE fav AS
      SELECT DISTINCT uid.uid, CAST(f.song_id AS BIGINT) AS song_id FROM fav_r f JOIN uid USING (hashed_id)")
    duckdb::duckdb_unregister(con, "fav_r")
  }
  if(!is.null(setup)) setup(con)
  kept <- fr_kept_sql(logic)
  cols <- paste0("s.", c("ts_listen", "song_id", "click_loved", "context_4", extra_cols), collapse = ", ")
  buckets <- streams_buckets(con, streams_file)
  out <- list()
  # timing log (output/all/timing_log.csv for the passes on all users): seconds to load each bucket and to run the caller's queries on it
  caller <- tryCatch(as.character(sys.call(-1)[[1]])[1], error = function(e) NA_character_)
  for(i in seq_along(buckets)){
    b <- buckets[i]
    t_load <- Sys.time()
    DBI::dbExecute(con, "DROP TABLE IF EXISTS s; DROP TABLE IF EXISTS s0; DROP TABLE IF EXISTS uf; DROP TABLE IF EXISTS xs;")
    for(tb in c("s", "uf", "xs", "xb")) DBI::dbExecute(con, sprintf("DROP TABLE IF EXISTS %s_all", tb))
    DBI::dbExecute(con, sprintf("
      CREATE TEMP TABLE %s AS
      SELECT uid.uid, %s
      FROM %s s JOIN uid USING (hashed_id)
      WHERE s.bucket = %d", ifelse(is.null(annotate_sql), "s", "s0"), cols, streams_plays_sql(streams_file), b))
    if(!is.null(annotate_sql)){
      DBI::dbExecute(con, paste("CREATE TEMP TABLE s AS", annotate_sql))
      DBI::dbExecute(con, "DROP TABLE s0")
    }
    DBI::dbExecute(con, "
      CREATE TEMP TABLE uf AS SELECT uid, min(ts_listen) AS user_first FROM s GROUP BY uid")
    if(is.null(nonlistened_file)){
      DBI::dbExecute(con, "CREATE TEMP TABLE xs AS SELECT * FROM s LIMIT 0")
    } else {
      # the clicks, in a table with the column types of the plays (the two extracts are written file by file
      # from raw files whose song id is a number or a string: a string id is normalised as the context id is)
      base <- ifelse(is.null(annotate_sql), "xs", "s0")
      ty <- DBI::dbGetQuery(con, "SELECT column_type FROM (DESCRIBE s) WHERE column_name = 'song_id'")$column_type
      song <- if(grepl("CHAR", ty)) "coalesce(CAST(TRY_CAST(x.song_id AS BIGINT) AS VARCHAR), CAST(x.song_id AS VARCHAR))" else
        sprintf("TRY_CAST(x.song_id AS %s)", ty)
      xcols <- paste0("x.", c("ts_listen", "song_id", "click_loved", "context_4", extra_cols), collapse = ", ")
      xcols <- sub("x.song_id", paste(song, "AS song_id"), xcols, fixed = TRUE)
      DBI::dbExecute(con, sprintf("
        CREATE TEMP TABLE %1$s AS
        SELECT uid, %2$s FROM (SELECT uid.uid, %3$s FROM %4$s x JOIN uid USING (hashed_id)
                               WHERE x.bucket = %5$d AND x.click_loved = 1 AND x.song_id IS NOT NULL)
        WHERE song_id IS NOT NULL
        QUALIFY row_number() OVER (PARTITION BY uid, song_id, ts_listen ORDER BY %6$s) = 1",
        base, paste(c("ts_listen", "song_id", "click_loved", "context_4", extra_cols), collapse = ", "), xcols,
        streams_plays_sql(nonlistened_file), b,
        paste0(c("context_4", extra_cols), " NULLS LAST", collapse = ", ")))
      if(!is.null(annotate_sql)){
        DBI::dbExecute(con, paste("CREATE TEMP TABLE xs AS", annotate_sql))
        DBI::dbExecute(con, "DROP TABLE s0")
      }
    }
    # xb: songs with such a click during the user's first year (see fr_like_rows_sql())
    DBI::dbExecute(con, "DROP TABLE IF EXISTS xb")
    DBI::dbExecute(con, "CREATE TEMP TABLE xb AS
      SELECT DISTINCT x.uid, x.song_id FROM xs x JOIN uf USING (uid) WHERE x.ts_listen <= uf.user_first + 31557600")
    t_fun <- Sys.time()
    if(is.null(cells)){
      r <- fun(con, kept, b)
      if(!is.null(r)) attr(r, "bucket") <- b
      out[length(out) + 1] <- list(r)
    } else {
      for(tb in c("s", "uf", "xs", "xb")) DBI::dbExecute(con, sprintf("ALTER TABLE %s RENAME TO %s_all", tb, tb))
      for(k in DBI::dbGetQuery(con, "SELECT DISTINCT c.cell FROM uf_all JOIN uid_cell c USING (uid) ORDER BY 1")$cell){
        DBI::dbExecute(con, "DROP TABLE IF EXISTS uc")
        DBI::dbExecute(con, sprintf("CREATE TEMP TABLE uc AS SELECT uid FROM uid_cell WHERE cell = %s", DBI::dbQuoteString(con, k)))
        for(tb in c("s", "uf", "xs", "xb")){
          DBI::dbExecute(con, sprintf("DROP TABLE IF EXISTS %s", tb))
          DBI::dbExecute(con, sprintf("CREATE TEMP TABLE %s AS SELECT * FROM %s_all WHERE uid IN (SELECT uid FROM uc)", tb, tb))
        }
        r <- fun(con, kept, b)
        if(!is.null(r)){ attr(r, "bucket") <- b; attr(r, "cell") <- k }
        out[length(out) + 1] <- list(r)
      }
      for(tb in c("s", "uf", "xs", "xb")) DBI::dbExecute(con, sprintf("DROP TABLE IF EXISTS %s; DROP TABLE IF EXISTS %s_all", tb, tb))
    }
    log_timing(caller, b, load = as.numeric(t_fun - t_load, units = "secs"), run = as.numeric(Sys.time() - t_fun, units = "secs"))
  }
  out
}

# Table uid_cell (uid, cell) of a pass by cell, made in the `setup` of fr_bucket_loop() (the table uid exists).
# cells: a table (hashed_id, cell) giving a cell to EVERY user of the extract, or NULL (one cell, "all").
fr_cells_setup <- function(con, cells){
  if(DBI::dbExistsTable(con, "uid_cell")) stop("uid_cell exists: give `cells` to fr_cells_setup(), not to fr_bucket_loop()")
  if(is.null(cells)) return(invisible(DBI::dbExecute(con, "CREATE TEMP TABLE uid_cell AS SELECT uid, 'all' AS cell FROM uid")))
  if(anyDuplicated(cells$hashed_id) || anyNA(cells$cell)) stop("cells: one row per user and no missing cell")
  duckdb::duckdb_register(con, "cells_r", tibble::tibble(hashed_id = cells$hashed_id, cell = as.character(cells$cell)))
  DBI::dbExecute(con, "CREATE TEMP TABLE uid_cell AS SELECT uid.uid, c.cell FROM uid LEFT JOIN cells_r c USING (hashed_id)")
  duckdb::duckdb_unregister(con, "cells_r")
  if(DBI::dbGetQuery(con, "SELECT count(*) AS n FROM uid_cell WHERE cell IS NULL")$n > 0)
    stop("users of the stream extract have no cell: the extract was not built for these users")
  invisible(NULL)
}
# The join that gives the cell of the rows of `alias` (a table or CTE with uid): select c.cell and group by it
fr_cell_join <- function(alias) sprintf("JOIN uid_cell c ON c.uid = %s.uid", alias)
# One table of the results of fr_bucket_loop(), all buckets bound, for a table computed by cell (fr_cell_join()):
# it has the column `cell`. cells: the `cells` of the pass (no default); NULL = the pass has one cell, "all", and
# the column is dropped.
bind_cells <- function(res, name, cells){
  if(any(purrr::map_lgl(res, ~ !is.null(attr(.x, "cell")))))
    stop("results of the per-cell branch of fr_bucket_loop(): give `cells` to fr_cells_setup(), not to the loop")
  d <- dplyr::bind_rows(purrr::map(res, name))
  if(nrow(d) && !"cell" %in% names(d)) stop("bind_cells(): table '", name, "' has no column cell")
  if(is.null(cells)) d$cell <- NULL
  d
}
# The rows of the cells given, and the columns to group by besides the cell
in_cells <- function(d, cells){
  if(!"cell" %in% names(d)) stop("this table was not computed by cell")
  d[d$cell %in% cells, setdiff(names(d), "cell"), drop = FALSE]
}

# The full table has ~65M rows (user x song); load it in R only if needed:
# arrow::open_dataset(tar_read(favorites_replayed_file)) %>% filter(...) %>% collect()
fr_glob <- function(dir) paste0(dir, "/*.parquet")

# Run an aggregation query on a favorites_replayed directory (table `fr`). users: the users of a sample (a table
# with hashed_id); the table holds the pairs of all users, `fr` is then those of the sample.
fr_query <- function(dir, sql, users = NULL){
  con <- duck_connect()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  set_s3_options(con)
  if(is.null(users)){
    DBI::dbExecute(con, sprintf("CREATE VIEW fr AS SELECT * FROM read_parquet('%s')", fr_glob(dir)))
  } else {
    duckdb::duckdb_register(con, "su_r", tibble::tibble(hashed_id = unique(users$hashed_id)))
    DBI::dbExecute(con, "CREATE TEMP TABLE su AS SELECT * FROM su_r")
    DBI::dbExecute(con, sprintf("CREATE VIEW fr AS SELECT f.* FROM read_parquet('%s') f SEMI JOIN su USING (hashed_id)", fr_glob(dir)))
  }
  tibble::as_tibble(DBI::dbGetQuery(con, sql))
}

# Like at first sight counts likes clicked while the song plays (2026-12-23, same rule as the hazard of
# analyse_like_dynamics.R):
#  - a song liked before its first listened play (first click on a non-listened play, rank 1: pre_play) is out of
#    the like-at-first-sight rows altogether, denominators included: it was liked before the plays we follow;
#  - the rank of the like (share at play 1, by play 5, median rank, the rank figure) is that of likes clicked on a
#    listened play; a later click on a non-listened play (later_nl) is a liked song, without a play rank.
fr_pre_play_sql  <- "coalesce(click_on_nonlistened AND nlisten_at_clicked_love = 1, FALSE)"
fr_rank_like_sql <- "(nlisten_at_clicked_love IS NOT NULL AND NOT coalesce(click_on_nonlistened, FALSE))"

# Key like-at-first-sight numbers, computed in DuckDB from the parquet files
# (one per logic), overall and by context of first play. pre_play songs out; ranks of likes clicked on a listened
# play only (see fr_rank_like_sql).
summarise_like_at_first_sight <- function(files, filename = out_path("chk_like_rank_uncensored.csv"), users = NULL){
  one <- function(dir, logic){
    q <- function(where, label){
      rk <- fr_rank_like_sql
      fr_query(dir, users = users, sql = sprintf("
        SELECT '%1$s' AS logic, '%2$s' AS subset,
          count(*) AS n_user_songs,
          count(nlisten_at_clicked_love) AS n_liked,
          count(*) FILTER (WHERE %4$s) AS n_liked_in_play,
          1 - count(*) FILTER (WHERE %4$s) / nullif(count(nlisten_at_clicked_love), 0) AS share_later_nl,
          avg(CASE WHEN nlisten_at_clicked_love IS NOT NULL THEN 1.0 ELSE 0 END) AS share_songs_liked,
          avg(CASE WHEN nlisten_at_clicked_love = 1 THEN 1.0 ELSE 0 END) FILTER (WHERE %4$s) AS share_likes_at_play1,
          avg(CASE WHEN nlisten_at_clicked_love <= 5 THEN 1.0 ELSE 0 END) FILTER (WHERE %4$s) AS share_likes_by_play5,
          median(nlisten_at_clicked_love) FILTER (WHERE %4$s) AS median_play_rank_at_like,
          median(nlisten_after_clicked_love) AS median_replays_after_like,
          avg(nlisten_after_clicked_love) AS mean_replays_after_like,
          median(nlisten_after_discovery) FILTER (WHERE nlisten_at_clicked_love IS NOT NULL) AS median_plays_liked,
          median(nlisten_after_discovery) FILTER (WHERE nlisten_at_clicked_love IS NULL) AS median_plays_never_liked,
          avg(nlisten_after_discovery) FILTER (WHERE nlisten_at_clicked_love IS NOT NULL) AS mean_plays_liked,
          avg(nlisten_after_discovery) FILTER (WHERE nlisten_at_clicked_love IS NULL) AS mean_plays_never_liked,
          median(nlisten_after_discovery) FILTER (WHERE %4$s AND nlisten_at_clicked_love = 1) AS median_plays_liked_at_play1,
          median(nlisten_after_clicked_love) FILTER (WHERE %4$s AND nlisten_at_clicked_love = 1) AS median_replays_after_like_at_play1
        FROM fr WHERE NOT %5$s AND (%3$s)", logic, label, where, rk, fr_pre_play_sql))
    }
    bind_rows(
      q("TRUE", "all songs"),
      q("context_at_discovery IN ('organic', 'edito', 'reco_algo')", "3 contexts (as in figures)"),
      q("context_at_discovery = 'organic'", "first play: organic"),
      q("context_at_discovery = 'edito'", "first play: editorial"),
      q("context_at_discovery = 'reco_algo'", "first play: algorithmic")
    )
  }
  res <- purrr::imap(files, one) %>% bind_rows()
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  return(filename)
}

# Plots: aggregation is done in DuckDB, only count tables come back to R.
# Same figures as before (counts are passed as weights).
# Right-censoring as the quoted numbers (variant fixed_horizon_<H>m of summarise_ltfs_censoring()): songs first
# played before E - H, liked within H of the first play.
plot_like_at_first_sight <- function(favorites_replayed_file, window_end, horizon_months = 12,
                                     .what = c("raw", "by_device"),
                                     .zoomed = FALSE, .suffix = "", users = NULL){
  set_ggplot_options()
  .what = .what[1]
  H <- horizon_seconds(horizon_months)[[1]]
  d <- fr_query(favorites_replayed_file, users = users, sql = sprintf("
    SELECT context_at_discovery, least(nlisten_at_clicked_love, 500) AS nlisten_at_clicked_love, count(*) AS n
    FROM fr
    WHERE %3$s
      AND context_at_discovery IN ('edito', 'organic', 'reco_algo')
      AND ts_first_play <= %1$.0f AND ts_clicked_love <= ts_first_play + %2$.0f
    GROUP BY ALL", as.numeric(window_end) - H, H, fr_rank_like_sql)) %>% 
    mutate(n = as.numeric(n), nlisten_at_clicked_love = as.integer(nlisten_at_clicked_love),
           context_at_discovery2 = recode_device(context_at_discovery))
  if(.what == "raw"){
    if(.zoomed){
      gg <- d %>% 
        filter(nlisten_at_clicked_love <= 10) %>% 
        ggplot(aes(nlisten_at_clicked_love, weight = n)) +
        geom_bar() +
#        scale_y_log10(label = scales::comma, breaks = c(1, 10, 100, 1000, 10000, 100000, 1000000)) +
        labs(x = "Play rank at the like (1 = liked at first play)", y = "") +
        scale_x_continuous(breaks = 1:10)
    } else if(!.zoomed){
      # Bars of 10 ranks, everything above 100 in the last one: on a log scale an empty bin is drawn as a bar
      # going down and a bin with a single like is invisible, which happened in the sparse tail.
      lab <- c(paste0(seq(1, 91, 10), "\u2013", seq(10, 100, 10)), "> 100")
      main <- d %>% 
        mutate(bin = factor(lab[pmin(ceiling(nlisten_at_clicked_love / 10), 11)], levels = lab)) %>% 
        count(bin, wt = n, name = "likes")
      # Inset: the first ten plays one by one, as a share of all the likes of the figure
      inset <- d %>% 
        count(nlisten_at_clicked_love, wt = n, name = "likes") %>% 
        mutate(f = likes / sum(likes)) %>% 
        filter(nlisten_at_clicked_love <= 10) %>% 
        ggplot(aes(nlisten_at_clicked_love, f)) +
        geom_col(width = .8) +
        scale_x_continuous(breaks = 1:10) +
        scale_y_continuous(labels = scales::percent) +
        labs(title = "First ten plays (% of all likes)", x = NULL, y = NULL) +
        theme(text = element_text(size = 11), plot.title = element_text(size = 12),
              panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
              plot.background = element_rect(fill = "white", colour = "grey60"))
      gg <- ggplot(main, aes(bin, likes)) +
        geom_col(width = .9) +
        scale_x_discrete(drop = FALSE) +
        scale_y_log10(label = scales::comma, breaks = 10^(0:6)) +
        annotation_custom(ggplotGrob(inset), xmin = 3.5, xmax = 11.6, ymin = 10^3.9, ymax = 10^6.1) +
        labs(x = "Play rank at the like (1 = liked at first play)", y = "Likes (log scale)",
             caption = "Likes clicked during a listened play (30 seconds or more); songs liked before their first listened play left out.") +
        theme(plot.caption = element_text(hjust = 0))
    }
  } else if(.what == "by_device"){
    gg <- d %>% 
      count(context_at_discovery2, nlisten_at_clicked_love, wt = n) %>% 
      group_by(context_at_discovery2) %>% 
      mutate(f = n / sum(n)) %>% 
      ungroup() %>% 
      filter(nlisten_at_clicked_love < 11) %>% 
      ggplot(aes(nlisten_at_clicked_love, f, fill = context_at_discovery2)) +
        geom_col(position = "dodge") +
        scale_fill_manual(values = context_colours) +
        labs(x = "Play rank at the like (1 = liked at first play)", y = "", fill = "Context of first play") +
        scale_x_continuous(breaks = 1:10)
  }
  zoomed_char <- ifelse(.zoomed, "zoomed", "unzoomed")
  filename <- str_glue(out_path("rq1_like_rank_{.what}_{zoomed_char}{.suffix}.png"))
  if(.what == "raw" && !.zoomed) ggsave(filename, gg, width = 9, height = 6, bg = "white") else ggsave(filename, gg)
  return(filename)
}

# Observation window and context of plays ------
# Overview of the stream extract: window start/end (epoch seconds and
# dates), number of plays and users, share of plays by context_4. The window
# end is global (the date of the data export, the same for all users): it is
# used for the right-censoring corrections below.
# With `cells` (hashed_id, cell: every user of the extract): one scan, the counts by cell and context (a list;
# subset_streams_overview() gives a sample's table, and window_end_all() the end of the window over all users).
make_streams_overview <- function(streams_file, cells = NULL){
  con <- duck_connect()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  set_s3_options(con)
  g <- streams_plays_sql(streams_file)
  if(!is.null(cells)){
    duckdb::duckdb_register(con, "cells_r", tibble::tibble(hashed_id = cells$hashed_id, cell = as.character(cells$cell)))
    DBI::dbExecute(con, "CREATE TEMP TABLE uc AS SELECT * FROM cells_r")
    by_ctx <- tibble::as_tibble(DBI::dbGetQuery(con, sprintf("
      SELECT uc.cell, coalesce(CAST(s.context_4 AS VARCHAR), 'NA') AS context_4,
        CAST(min(s.ts_listen) AS DOUBLE) AS window_start_ts, CAST(max(s.ts_listen) AS DOUBLE) AS window_end_ts,
        CAST(count(*) AS DOUBLE) AS n_plays, CAST(coalesce(sum(s.click_loved), 0) AS DOUBLE) AS n_like_clicks
      FROM %s s LEFT JOIN uc USING (hashed_id) GROUP BY ALL", g)))
    n_users <- tibble::as_tibble(DBI::dbGetQuery(con, sprintf("
      SELECT uc.cell, CAST(count(*) AS DOUBLE) AS n_users
      FROM (SELECT DISTINCT hashed_id FROM %s) s LEFT JOIN uc USING (hashed_id) GROUP BY ALL", g)))
    if(anyNA(by_ctx$cell)) stop("plays of users without a cell: the extract was not built for these users")
    return(list(by_ctx = by_ctx, n_users = n_users))
  }
  a <- DBI::dbGetQuery(con, sprintf("
    SELECT CAST(min(ts_listen) AS DOUBLE) AS window_start_ts, CAST(max(ts_listen) AS DOUBLE) AS window_end_ts,
      CAST(count(*) AS DOUBLE) AS n_plays, CAST(count(DISTINCT hashed_id) AS DOUBLE) AS n_users,
      CAST(sum(click_loved) AS DOUBLE) AS n_like_clicks
    FROM %s", g))
  ctx <- DBI::dbGetQuery(con, sprintf("
    SELECT coalesce(CAST(context_4 AS VARCHAR), 'NA') AS context_4, CAST(count(*) AS DOUBLE) AS n
    FROM %s GROUP BY ALL", g))
  streams_overview_table(a, ctx)
}
streams_overview_table <- function(a, ctx){
  bind_rows(
    tibble(name = names(a), value = as.numeric(unlist(a[1, ]))),
    tibble(name = paste0("share_plays_context_", ctx$context_4), value = ctx$n / sum(ctx$n))
  ) %>% 
    mutate(label = case_when(str_detect(name, "_ts$") ~ format(as.POSIXct(value, origin = "1970-01-01", tz = "UTC"), "%Y-%m-%d"),
                             TRUE ~ NA_character_))
}

# The overview of one sample from the counts by cell. Users are disjoint across cells: n_users adds up.
# The window (first and last play) is that of ALL users, as used by every censoring rule: one window for the three
# samples (their own last plays differ by hours at most, and the export date is the same).
subset_streams_overview <- function(streams_overview, cells){
  d <- in_cells(streams_overview$by_ctx, cells)
  a <- tibble(window_start_ts = min(streams_overview$by_ctx$window_start_ts[streams_overview$by_ctx$cell != excluded_cell]), window_end_ts = window_end_all(streams_overview), n_plays = sum(d$n_plays),
              n_users = sum(in_cells(streams_overview$n_users, cells)$n_users), n_like_clicks = sum(d$n_like_clicks))
  streams_overview_table(a, d %>% group_by(context_4) %>% summarize(n = sum(n_plays), .groups = "drop"))
}
# End of the observation window: the last play of ALL users (the date of the data export, one date for every sample)
window_end_all <- function(streams_overview){
  o <- streams_overview$by_ctx[streams_overview$by_ctx$cell != excluded_cell, ]   # users of the samples only
  e <- tapply(o$window_end_ts, o$cell, max)
  # one window for all is right only if every cell is observed to the same date
  if(diff(range(e)) > 7 * 86400) warning("the last play of the cells of users differs by more than a week: ",
                                         paste(names(e), format(as.POSIXct(e, origin = "1970-01-01", tz = "UTC"), "%Y-%m-%d"), collapse = ", "))
  max(e)
}



# Right-censoring of replays and likes ------
# Songs first played (or liked) near the end of the observation window have
# less time to be replayed, so replay counts after a like, and total plays of
# liked vs never-liked songs, are biased downwards. Like at first sight is
# affected too: a song first played late can only be liked after few plays
# (later likes fall outside the window), which inflates the share of likes at
# play 1. Variants (H = horizon in months, E = window end):
#  - none: no correction (as in summarise_like_at_first_sight()).
#  - exclude_first_play_last_Hm: drop songs first played after E - H. All
#    metrics, plays counted until E.
#  - exclude_like_last_Hm: replay metrics only, on likes given before E - H
#    (plays counted until E). Like-at-first-sight metrics are NA (dropping
#    recent likes but not recent non-likes would bias them).
#  - fixed_horizon_Hm: equal follow-up for everyone. Like at first sight:
#    songs first played before E - H, "liked" = liked within H of the first
#    play. Replays: plays within H after the like, for likes given before
#    E - H. Plays liked vs not liked: plays within H of the first play, songs
#    first played before E - H, liked within H vs not liked within H.
# The left-censoring fix (logic = "fixed") is applied upstream in all variants.
# `main_variant` is flagged as the estimate to report (PI to confirm).
summarise_ltfs_censoring <- function(dir, window_end, horizons_months = c(6, 12),
                                     main_variant = "fixed_horizon_12m",
                                     filename = out_path("sens_rq1_like_rank_censoring.csv"), users = NULL){
  E <- as.numeric(window_end)
  hz <- horizon_seconds(horizons_months)
  subsets <- c("all songs" = "TRUE",
               "3 contexts (as in figures)" = "context_at_discovery IN ('organic', 'edito', 'reco_algo')",
               "first play: organic" = "context_at_discovery = 'organic'",
               "first play: editorial" = "context_at_discovery = 'edito'",
               "first play: algorithmic" = "context_at_discovery = 'reco_algo'")
  liked <- "nlisten_at_clicked_love IS NOT NULL"
  v <- list(none = list(S = "TRUE", L = liked, R = liked,
                        RE = "nlisten_after_clicked_love", P = "nlisten_after_discovery", ltfs = TRUE, h = NA))
  for(h in names(hz)){
    cut <- sprintf("%.0f", E - hz[[h]])
    v[[str_glue("exclude_first_play_last_{h}m")]] <- 
      list(S = str_glue("ts_first_play <= {cut}"), L = liked, R = str_glue("{liked} AND ts_first_play <= {cut}"),
           RE = "nlisten_after_clicked_love", P = "nlisten_after_discovery", ltfs = TRUE, h = as.numeric(h))
    v[[str_glue("exclude_like_last_{h}m")]] <- 
      list(S = "TRUE", L = liked, R = str_glue("ts_clicked_love <= {cut}"),
           RE = "nlisten_after_clicked_love", P = "nlisten_after_discovery", ltfs = FALSE, h = as.numeric(h))
    v[[str_glue("fixed_horizon_{h}m")]] <- 
      list(S = str_glue("ts_first_play <= {cut}"), 
           L = sprintf("ts_clicked_love <= ts_first_play + %.0f", hz[[h]]),
           R = str_glue("ts_clicked_love <= {cut}"),
           RE = str_glue("nlisten_{h}m_after_clicked_love"), P = str_glue("nlisten_{h}m_after_discovery"),
           ltfs = TRUE, h = as.numeric(h))
  }
  # pre_play songs out of every row; ranks of likes clicked on a listened play (fr_rank_like_sql)
  one <- function(x, variant, subset_label, subset_where){
    L <- sprintf("coalesce((%s), false)", x$L)
    K <- sprintf("(%s AND %s)", L, fr_rank_like_sql)
    r <- fr_query(dir, users = users, sql = str_glue("
      SELECT
        count(*) FILTER (WHERE {x$S}) AS n_user_songs,
        count(*) FILTER (WHERE {x$S} AND {L}) AS n_liked,
        count(*) FILTER (WHERE {x$S} AND {K}) AS n_liked_in_play,
        1 - count(*) FILTER (WHERE {x$S} AND {K}) / nullif(count(*) FILTER (WHERE {x$S} AND {L}), 0) AS share_later_nl,
        avg(CASE WHEN {L} THEN 1.0 ELSE 0 END) FILTER (WHERE {x$S}) AS share_songs_liked,
        avg(CASE WHEN nlisten_at_clicked_love = 1 THEN 1.0 ELSE 0 END) FILTER (WHERE {x$S} AND {K}) AS share_likes_at_play1,
        avg(CASE WHEN nlisten_at_clicked_love <= 5 THEN 1.0 ELSE 0 END) FILTER (WHERE {x$S} AND {K}) AS share_likes_by_play5,
        median(nlisten_at_clicked_love) FILTER (WHERE {x$S} AND {K}) AS median_play_rank_at_like,
        count(*) FILTER (WHERE {x$R}) AS n_likes_replays,
        median({x$RE}) FILTER (WHERE {x$R}) AS median_replays_after_like,
        avg({x$RE}) FILTER (WHERE {x$R}) AS mean_replays_after_like,
        median({x$P}) FILTER (WHERE {x$S} AND {L}) AS median_plays_liked,
        median({x$P}) FILTER (WHERE {x$S} AND NOT {L}) AS median_plays_not_liked,
        avg({x$P}) FILTER (WHERE {x$S} AND {L}) AS mean_plays_liked,
        avg({x$P}) FILTER (WHERE {x$S} AND NOT {L}) AS mean_plays_not_liked
      FROM fr WHERE NOT {fr_pre_play_sql} AND ({subset_where})")) %>% 
      mutate(across(everything(), as.numeric))
    if(!x$ltfs){
      r <- mutate(r, across(c(n_user_songs, n_liked, n_liked_in_play, share_later_nl, share_songs_liked, share_likes_at_play1, share_likes_by_play5,
                              median_play_rank_at_like, median_plays_liked, median_plays_not_liked,
                              mean_plays_liked, mean_plays_not_liked), ~NA_real_))
    }
    tibble(variant = variant, horizon_months = x$h, subset = subset_label) %>% bind_cols(r)
  }
  res <- purrr::imap(v, function(x, variant){
    purrr::imap(subsets, function(w, lab) one(x, variant, lab, w)) %>% bind_rows()
  }) %>% bind_rows() %>% 
    mutate(main = variant == main_variant,
           window_end = format(as.POSIXct(E, origin = "1970-01-01", tz = "UTC"), "%Y-%m-%d"))
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  res
}

# Context of plays around the like ------
# For liked songs (left-censoring logic "fixed"), counts of plays by context_4
# and rank relative to the like (rel_rank = play rank - like rank, from
# -max_rel to +max_rel; 0 = the play at which the like was clicked), separately
# for likes at first sight and later likes. Used for "after the like, the song
# leaves the algorithm" (share of recommended plays before vs after the like).
# With `cells`: the counts by cell, without the shares (subset_context_around_like() gives a sample's table).
make_context_around_like <- function(streams_file, max_rel = 10L, user_subset = NULL, cells = NULL){
  res <- fr_bucket_loop(streams_file, "fixed", user_subset = user_subset,
                        setup = function(con) fr_cells_setup(con, cells),
                        fun = function(con, kept, b){
    DBI::dbGetQuery(con, sprintf("
      WITH kept AS (%s),
      p AS (
        SELECT uid, song_id, context_4, click_loved,
          row_number() OVER (PARTITION BY uid, song_id ORDER BY ts_listen, click_loved DESC NULLS LAST, context_4 NULLS LAST) AS n
        FROM kept
      ),
      lr AS (
        SELECT uid, song_id, min(n) FILTER (WHERE click_loved = 1) AS like_rank
        FROM p GROUP BY uid, song_id
      )
      SELECT c.cell, CASE WHEN lr.like_rank = 1 THEN 'at first sight' ELSE 'later' END AS like_type,
        CAST(p.n - lr.like_rank AS INTEGER) AS rel_rank,
        coalesce(CAST(p.context_4 AS VARCHAR), 'NA') AS context_4,
        CAST(count(*) AS DOUBLE) AS n
      FROM p JOIN lr ON p.uid = lr.uid AND p.song_id = lr.song_id %s
      WHERE lr.like_rank IS NOT NULL AND p.n - lr.like_rank BETWEEN -%d AND %d
      GROUP BY ALL", kept, fr_cell_join("p"), max_rel, max_rel))
  })
  if(!is.null(cells))
    return(bind_rows(res) %>%
             group_by(cell, like_type, rel_rank, context_4) %>% summarize(n = sum(n), .groups = "drop") %>% as_tibble())
  context_around_like_shares(bind_rows(res) %>% select(-cell))
}
context_around_like_shares <- function(d){
  d %>%
    group_by(like_type, rel_rank, context_4) %>% 
    summarize(n = sum(n), .groups = "drop") %>% 
    group_by(like_type, rel_rank) %>% 
    mutate(share = n / sum(n)) %>% 
    ungroup() %>% 
    as_tibble()
}
subset_context_around_like <- function(context_around_like, cells) context_around_like_shares(in_cells(context_around_like, cells))

plot_context_around_like <- function(context_around_like, filename = out_path("sens_rq1_replays_around_like.png")){
  set_ggplot_options()
  d <- context_around_like %>% 
    filter(context_4 %in% c("organic", "edito", "reco_algo")) %>% 
    mutate(context = recode_device(context_4))
  gg <- ggplot(d, aes(rel_rank, share, colour = context)) +
    geom_vline(xintercept = 0, linetype = 2) +
    geom_line() + geom_point() +
    scale_colour_manual(values = context_colours) +
    facet_wrap(~like_type) +
    scale_y_continuous(labels = scales::percent) +
    labs(x = "Play rank relative to the like (0 = play at which the song is liked)",
         y = "Share of plays", colour = "Context of play") +
    theme(legend.position = "bottom")
  ggsave(filename, gg, width = 9, height = 4.5)
  filename
}

# Single-panel version for the deck. .like_type = NULL pools likes at first
# sight and later likes (counts summed, shares recomputed); beware that ranks
# < 0 then only contain later likes, while ranks >= 0 are dominated by likes at
# first sight (composition change at 0). .like_type = "later" keeps the same
# songs on both sides of the like.
plot_context_around_like_single <- function(context_around_like, .like_type = NULL,
                                            filename = out_path("sens_rq1_replays_around_like_single.png")){
  set_ggplot_options()
  d <- context_around_like
  if(!is.null(.like_type)) d <- filter(d, like_type %in% .like_type)
  d <- d %>%
    group_by(rel_rank, context_4) %>%
    summarize(n = sum(n), .groups = "drop") %>%
    group_by(rel_rank) %>%
    mutate(share = n / sum(n)) %>%
    ungroup() %>%
    filter(context_4 %in% c("organic", "edito", "reco_algo")) %>%
    mutate(context = recode_device(context_4))
  gg <- ggplot(d, aes(rel_rank, share, colour = context)) +
    geom_vline(xintercept = 0, linetype = 2) +
    geom_line() + geom_point() +
    scale_colour_manual(values = context_colours) +
    scale_y_continuous(labels = scales::percent, limits = c(0, NA)) +
    labs(x = "Play rank relative to the like (0 = play at which the song is liked)",
         y = "Share of plays", colour = "Context of play") +
    theme(legend.position = "bottom")
  ggsave(filename, gg, width = 8, height = 5)
  filename
}
