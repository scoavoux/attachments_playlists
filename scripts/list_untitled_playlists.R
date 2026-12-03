# Personal playlists (control group + respondents) with no title in our file; Deezer often has one.
# Run on the SERVER from code/:  Rscript scripts/list_untitled_playlists.R
# Uploads s3://scoavoux/records_w3/playlists_played/untitled_ids.csv (playlist_id only), automatic favourites excluded.
# Titles are then fetched with scripts/fetch_deezer_playlists.py --meta-only.
source("R/common_functions.R")
list_untitled <- function(con, f_pl, f_grp, f_auto) DBI::dbGetQuery(con, sprintf("
  SELECT DISTINCT CAST(p.playlist_id AS VARCHAR) AS playlist_id
  FROM read_parquet('%s') p
  SEMI JOIN (SELECT hashed_id FROM read_parquet('%s') WHERE is_in_control_group OR is_respondent) u ON p.hashed_id = u.hashed_id
  ANTI JOIN read_csv('%s', header = true, all_varchar = true) a ON CAST(p.playlist_id AS VARCHAR) = a.playlist_id
  WHERE p.title IS NULL OR trim(p.title) = ''", f_pl, f_grp, f_auto))
if(!exists("TEST_RUN")){
  con <- duck_connect()
  auto <- fetch_s3_file("records_w3/playlists_played/automatic_favourites_ids.csv", "data/temp/automatic_favourites_ids.csv")
  d <- list_untitled(con, s3_uri("records_w3/playlists_data/RECORDS_hashed_user_playlists.parquet"),
                     s3_uri("records_w3/survey/RECORDS_hashed_user_group.parquet"), auto)
  DBI::dbDisconnect(con, shutdown = TRUE)
  cat("Untitled personal playlists:", nrow(d), "\n")
  out <- "data/temp/untitled_ids.csv"
  readr::write_csv(d, out)
  invisible(initialize_s3()$put_object(Bucket = "scoavoux", Key = "records_w3/playlists_played/untitled_ids.csv", Body = out))
  message("Uploaded records_w3/playlists_played/untitled_ids.csv")
}
