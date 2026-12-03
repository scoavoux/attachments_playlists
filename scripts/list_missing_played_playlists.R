# Playlists the control group plays music from whose title and tracklist we do not have.
# Run on the SERVER from code/ (full pass over the stream_with_context files, never on the laptop):
#   Rscript scripts/list_missing_played_playlists.R
# Prints AGGREGATES ONLY. Uploads to s3://scoavoux/records_w3/playlists_played/missing_ids.csv:
#   playlist_id, n_plays, n_users (no user ids), most played first.
# The Deezer API fetch then runs from that file (scripts/fetch_deezer_playlists.py).
# "Played from": listened songs since 2018 whose detailed context (context_type) is a playlist context.
# "Missing": the id is not in the users' playlists file, which already holds titles and tracks.
source("R/common_functions.R")
suppressMessages({library(DBI); library(dplyr)})

# f_ctx: vector of parquet paths; one file at a time, so only (playlist, user) counts stay in memory
list_played_playlists <- function(con, f_ctx, f_grp, f_pl){
  dbExecute(con, sprintf("CREATE OR REPLACE TEMP TABLE ctl AS
    SELECT DISTINCT hashed_id FROM read_parquet('%s') WHERE is_in_control_group", f_grp))
  dbExecute(con, "CREATE OR REPLACE TEMP TABLE pu (playlist_id BIGINT, hashed_id VARCHAR, n BIGINT)")
  for(f in f_ctx){
    message(format(Sys.time(), "%H:%M:%S "), basename(f))
    dbExecute(con, sprintf("INSERT INTO pu
      SELECT TRY_CAST(context_id AS BIGINT) AS playlist_id, hashed_id, count(*)
      FROM read_parquet('%s') SEMI JOIN ctl USING (hashed_id)
      WHERE is_listened = 1 AND media_type = 'song' AND ts_listen >= 1514764800
        AND context_type ILIKE '%%playlist%%' AND TRY_CAST(context_id AS BIGINT) > 0
      GROUP BY ALL", f))
  }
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
  dbExecute(con, "SET http_timeout = 60000; SET http_retries = 5;")
  keys <- list_s3_objects("records_w3/streams/streams_short/")$Key
  res <- list_played_playlists(con, s3_uri(keys[grepl("stream_with_context.*parquet$", keys)]),
    s3_uri("records_w3/survey/RECORDS_hashed_user_group.parquet"),
    s3_uri("records_w3/playlists_data/RECORDS_hashed_user_playlists.parquet"))
  dbDisconnect(con, shutdown = TRUE)
  summarise_missing(res)
  out <- "data/temp/missing_ids.csv"
  readr::write_csv(select(filter(res, !have_it), playlist_id, n_plays, n_users), out)
  initialize_s3()$put_object(Bucket = "scoavoux", Key = "records_w3/playlists_played/missing_ids.csv", Body = out)
  message("Uploaded records_w3/playlists_played/missing_ids.csv")
}
