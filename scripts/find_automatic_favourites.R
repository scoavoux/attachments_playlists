# Which playlists are Deezer's automatic favourites lists ("Coups de coeur", "Loved tracks", and their names in
# other languages)? Run on the SERVER from code/:  Rscript scripts/find_automatic_favourites.R
# The current filter (favorites_playlists_titles in R/analyse_playlist_use.R) only knows three exact titles.
# An automatic list holds the user's liked songs, whatever its title, so for control-group users and respondents
# each playlist is compared with the liked songs:
#   share_liked = share of the playlist's tracks the user has liked;  cover = share of the liked songs in the playlist.
# Prints AGGREGATES ONLY (by title, for titles used by >= 5 users) and uploads the candidates to
# s3://scoavoux/records_w3/playlists_played/favourites_candidates.csv (playlist_id, title, n_tracks, share_liked, cover;
# no user ids). Their is_loved_track flag is then checked with scripts/fetch_deezer_playlists.py --meta-only.
source("R/common_functions.R")
suppressMessages({library(DBI); library(dplyr)})
known_titles <- c("Loved tracks", "Loved Tracks", "Coups de cœur")
fav_regex <- paste0("^(les |mes |my |meine |i miei )?(coups? de coeurs?|loved ?tracks?|favou?rite? ?(tracks?|songs?|titles?)|",
                    "titres? (favoris|preferes)|(canciones|musicas|faixas|musiques|chansons|morceaux) (favoritas?|preferee?s)|",
                    "lieblings.*|favoriete .*|brani preferiti|ulubione .*)$")

compare_playlists_with_likes <- function(con, f_pl, f_fav, f_grp){
  dbExecute(con, sprintf("CREATE OR REPLACE TEMP TABLE usr AS
    SELECT DISTINCT hashed_id FROM read_parquet('%s') WHERE is_in_control_group OR is_respondent", f_grp))
  dbExecute(con, sprintf("CREATE OR REPLACE TEMP TABLE lk AS
    SELECT DISTINCT hashed_id, TRY_CAST(item_id AS BIGINT) AS song_id
    FROM read_parquet('%s') SEMI JOIN usr USING (hashed_id) WHERE item_type = 'song'", f_fav))
  dbGetQuery(con, sprintf("
    WITH t AS (SELECT DISTINCT hashed_id, playlist_id, title, unnest(tracks.list).element AS song_id
               FROM read_parquet('%s') SEMI JOIN usr USING (hashed_id)),
    n AS (SELECT hashed_id, count(*) AS n_liked FROM lk GROUP BY hashed_id),
    p AS (SELECT t.hashed_id, t.playlist_id, t.title, count(*) AS n_tracks, count(lk.song_id) AS n_both
          FROM t LEFT JOIN lk USING (hashed_id, song_id) GROUP BY ALL)
    SELECT CAST(playlist_id AS VARCHAR) AS playlist_id, title, CAST(n_tracks AS DOUBLE) AS n_tracks,
           n_both / n_tracks AS share_liked, n_both / n_liked AS cover,
           regexp_matches(trim(strip_accents(replace(lower(title), 'œ', 'oe'))), '%s') AS fav_title
    FROM p JOIN n USING (hashed_id)", f_pl, fav_regex))
}

summarise_favourites <- function(d){
  d <- d %>% mutate(known = title %in% known_titles, both = share_liked >= .9 & cover >= .9 & n_tracks >= 10)
  cat("Calibration: do the known automatic lists match the liked songs?\n")
  print(d %>% filter(n_tracks >= 10) %>%
          group_by(group = case_when(known ~ "known automatic titles", fav_title ~ "other favourites-like titles", TRUE ~ "all other titles")) %>%
          summarise(n = n(), median_share_liked = round(median(share_liked), 2), median_cover = round(median(cover), 2),
                    share_matching = round(mean(both), 3)) %>% as.data.frame())
  cat("\nTitles not filtered today, used >= 5 times, with >= 1 playlist matching the liked songs or a favourites-like title:\n")
  print(d %>% filter(!known) %>% group_by(title) %>%
          summarise(n = n(), n_matching = sum(both), fav_title = any(fav_title)) %>%
          filter(n >= 5, fav_title | n_matching / n >= .2) %>% arrange(desc(n_matching)) %>% head(50) %>% as.data.frame())
  filter(d, !known, both | fav_title) %>% select(playlist_id, title, n_tracks, share_liked, cover)
}

if(!exists("TEST_RUN")){
  con <- duck_connect(memory_limit = "12GB", threads = 8L)
  dbExecute(con, "SET http_timeout = 60000; SET http_retries = 5;")
  d <- compare_playlists_with_likes(con, s3_uri("records_w3/playlists_data/RECORDS_hashed_user_playlists.parquet"),
    s3_uri("records_w3/favorites/RECORDS_hashed_user_favorites.parquet"), s3_uri("records_w3/survey/RECORDS_hashed_user_group.parquet"))
  dbDisconnect(con, shutdown = TRUE)
  cand <- summarise_favourites(d)
  cat("\nCandidates to check with the API:", nrow(cand), "\n")
  out <- "data/temp/favourites_candidates.csv"
  readr::write_csv(cand, out)
  initialize_s3()$put_object(Bucket = "scoavoux", Key = "records_w3/playlists_played/favourites_candidates.csv", Body = out)
  message("Uploaded records_w3/playlists_played/favourites_candidates.csv")
}
