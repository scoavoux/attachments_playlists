# Playlists the users play music from whose title and tracklist we do not have.
# Run on the SERVER from code/, after tar_make(streams_file) (never on the laptop):
#   Rscript scripts/list_missing_played_playlists.R
# The users are those of the stream extract (its users.parquet): ALL the users of the three samples (one extract
# since 2026-12-19), so one run and one fetch cover every sample.
# Prints AGGREGATES ONLY. Uploads to s3://scoavoux/records_w3/playlists_played/missing_ids_all.csv:
#   playlist_id, n_plays, n_users (no user ids), most played first. Playlists already fetched earlier (for the
#   control group) are still listed: the fetch script skips the ids of its output file (its checkpoint), so fetch
#   into the same file.
# The Deezer API fetch then runs from that file (scripts/fetch_deezer_playlists.py).
# "Played from": listened songs from 2018 to the end of the analysis window (May 2023) whose detailed context is a
# playlist context. Reads the table of the target streams_file (R/s3_tables.R).
# "Missing": the id is not in the users' playlists file, which already holds titles and tracks.
source("R/common_functions.R")
source("R/s3_tables.R")
suppressMessages({library(DBI); library(dplyr)})

# dir: folder of the extract; one bucket of users at a time, so only (playlist, user) counts stay in memory
list_played_playlists <- function(con, dir, f_pl){
  dbExecute(con, sprintf("CREATE OR REPLACE TEMP TABLE ctl AS SELECT DISTINCT hashed_id FROM %s", streams_users_sql(dir)))
  dbExecute(con, "CREATE OR REPLACE TEMP TABLE pu (playlist_id BIGINT, hashed_id VARCHAR, n BIGINT)")
  for(b in streams_buckets(con, dir)){
    message(format(Sys.time(), "%H:%M:%S "), "users, bucket ", b)
    dbExecute(con, sprintf("INSERT INTO pu
      SELECT TRY_CAST(context_id AS BIGINT) AS playlist_id, hashed_id, count(*)
      FROM %s SEMI JOIN ctl USING (hashed_id)
      WHERE bucket = %d AND context_detail ILIKE '%%playlist%%' AND TRY_CAST(context_id AS BIGINT) > 0
      GROUP BY ALL", streams_plays_sql(dir), b))
  }
  n_ctl <- dbGetQuery(con, "SELECT count(DISTINCT hashed_id) AS n FROM pu")$n
  message("Users of the sample with plays from a playlist: ", n_ctl)
  if(n_ctl == 0) stop("No user with plays from a playlist in this extract")
  # sorted in R: ORDER BY is not reliable here (preserve_insertion_order = false in duck_connect())
  dbGetQuery(con, sprintf("
    WITH p AS (SELECT playlist_id, sum(n) AS n_plays, count(DISTINCT hashed_id) AS n_users FROM pu GROUP BY playlist_id),
    have AS (SELECT DISTINCT playlist_id FROM read_parquet('%s'))
    SELECT CAST(p.playlist_id AS VARCHAR) AS playlist_id, CAST(n_plays AS DOUBLE) AS n_plays,
           CAST(n_users AS DOUBLE) AS n_users, h.playlist_id IS NOT NULL AS have_it
    FROM p LEFT JOIN have h USING (playlist_id)", f_pl)) %>%
    arrange(desc(n_plays), playlist_id)
}

summarise_missing <- function(res){
  m <- filter(res, !have_it) %>% mutate(cum = cumsum(n_plays) / sum(n_plays))
  cat("Plays from playlists:", sum(res$n_plays), "| from playlists we already have:", round(sum(res$n_plays[res$have_it]) / sum(res$n_plays), 3), "\n")
  cat("Distinct playlists played:", nrow(res), "| missing:", nrow(m), "\n")
  cat("Missing playlists needed to cover x% of the missing plays (API time at 9 calls/s):\n")
  for(p in c(.5, .8, .9, .95, .99, 1)){
    k <- if(p == 1) nrow(m) else sum(m$cum < p) + 1
    cat(sprintf("  %3.0f%%: %8d playlists, %5.1f h\n", 100 * p, k, k / 9 / 3600))
  }
  cat("Missing playlists by number of users:\n")
  print(m %>% mutate(users = cut(n_users, c(0, 1, 4, 19, Inf), c("1", "2-4", "5-19", "20+"))) %>%
          group_by(users) %>% summarise(n = n(), share_plays = round(sum(n_plays) / sum(m$n_plays), 3)))
}

if(!exists("TEST_RUN")){
  con <- duck_connect(memory_limit = "12GB", threads = 8L)
  set_s3_options(con)
  smp <- "all"
  ctx_dir <- "s3://scoavoux/attachments_playlists_pooled/tables/streams"   # s3_tables_dir in _targets.R
  res <- list_played_playlists(con, ctx_dir,
    s3_uri("records_w3/playlists_data/RECORDS_hashed_user_playlists.parquet"))
  dbDisconnect(con, shutdown = TRUE)
  summarise_missing(res)
  dir.create("data/temp", recursive = TRUE, showWarnings = FALSE)
  out <- sprintf("data/temp/missing_ids_%s.csv", smp)
  readr::write_csv(select(filter(res, !have_it), playlist_id, n_plays, n_users), out)
  key <- sprintf("records_w3/playlists_played/missing_ids_%s.csv", smp)
  initialize_s3()$put_object(Bucket = "scoavoux", Key = key, Body = out)
  message("Uploaded ", key)
}
