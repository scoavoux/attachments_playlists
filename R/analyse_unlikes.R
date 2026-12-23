# Unlikes (notes/like_routes_plan.md section 8.2, 2026-12-18) ------
#
# An unliked song is a song with a click on the like button (on any play, listened or not) that is not in the
# favourites table (the list of what the user likes today). Whether a given click is the like or the unlike itself
# does not matter for the count: in both cases the song was liked at some point and is not any more.
#
# Limits, to state wherever a rate is shown:
#  1. Only songs with a click during a play can be seen as unliked. A like made from a page and removed from a
#     page leaves no trace: a count of unliked songs (in a tracklist, or over all known likes: share_known_unliked)
#     is a lower bound.
#  2. The rate among clicked songs (unlike_rate) is not a lower bound: a song liked from a page and unliked
#     during a play is in the numerator, while the songs liked from a page and kept are not in the denominator.
#     Users who like from pages and unlike while playing get a higher rate. Hence the split of the regime table by
#     share of the favourites that were liked while playing (share_fav_clicked).
#  3. The rate grows with the time the user had to unlike (20% of the songs clicked in 2018 are gone, 5% of those
#     clicked in 2023, check of 2026-12-18). Hence the ratio observed / expected, where expected applies to each
#     clicked song the pooled rate of the songs with the same exposure: time from the FIRST click on the song (the
#     last one may be the unlike itself) to the user's last listened play (a user who left could not unlike), in
#     unlike_exposure_breaks. 1 = unlikes as often as all users do for songs clicked as long ago.
#     No tenure-driven measure: the ratio is built so that the dates of the clicks and of the user's activity do
#     not drive it.
#  4. A song can leave the favourites without an unlike (withdrawn from the catalogue): see `catalogue` below.
#  5. In another own playlist or not (in / out): playlist additions have no date, so this is an association, not
#     "added, then unliked". Songs put in a playlist may be the preferred ones; a playlist that is no longer
#     edited keeps songs the user has dropped; songs of playlists are replayed more, with more occasions to click.

# exposure after the first click, in days: upper bounds of the bins (then one last open bin)
unlike_exposure_breaks <- c(30, 91, 182, 365, 548, 730, 1095, 1461, 1826)

# One row per user and clicked song. Local parquet (one file per bucket):
#   hashed_id, song_id (BIGINT), ts_first_click, ts_last_click, n_clicks, click_year (of the first click, UTC),
#   exposure_days (first click to the user's last listened play, >= 0), in_fav (in the favourites table),
#   in_other_pl (in a playlist of the user other than the Favourites).
# And songs/song_plays.parquet: for the clicked songs that are in no user's favourites, the last listened play by
# any user (last_play) and the number of users who played it (n_users): used to tell withdrawn songs.
# All clicks of the extract are read (no left-censoring rule: a like is a like whenever the song was first played).
make_like_clicks_file <- function(streams_file, nonlistened_file, favourite_songs, playlist_membership_file,
                                  path = temp_path("like_clicks"), user_subset = NULL){
  unlink(path, recursive = TRUE)
  tmp_songs <- file.path(path, "songs", "buckets")
  dir.create(tmp_songs, recursive = TRUE, showWarnings = FALSE)
  setup <- function(con){
    # the users of this file (summarise_unlikes() counts the favourites of these users only)
    DBI::dbExecute(con, sprintf("COPY (SELECT hashed_id FROM uid) TO '%s' (FORMAT parquet)", file.path(path, "songs", "users.parquet")))
    # (the membership file stores song_id as BIGINT)
    DBI::dbExecute(con, sprintf("
      CREATE TEMP TABLE memo AS
      SELECT DISTINCT uid.uid, m.song_id FROM read_parquet('%s/*.parquet') m JOIN uid USING (hashed_id)
      WHERE NOT m.is_fav AND m.song_id IS NOT NULL", playlist_membership_file))
    # songs clicked by anyone and in nobody's favourites (the song id is cast in each branch: the two extracts
    # may store it under different types)
    DBI::dbExecute(con, sprintf("
      CREATE TEMP TABLE clicked AS
      SELECT DISTINCT c.song_id FROM (
        SELECT TRY_CAST(song_id AS BIGINT) AS song_id FROM %s WHERE click_loved = 1
        UNION ALL SELECT TRY_CAST(song_id AS BIGINT) FROM %s WHERE click_loved = 1) c
      WHERE c.song_id IS NOT NULL AND NOT EXISTS (SELECT 1 FROM fav f WHERE f.song_id = c.song_id)",
      streams_plays_sql(streams_file), streams_plays_sql(nonlistened_file)))
  }
  fr_bucket_loop(streams_file, "fixed", user_subset = user_subset, setup = setup,
                 nonlistened_file = nonlistened_file, favourite_songs = favourite_songs,
                 fun = function(con, kept, b){
    DBI::dbExecute(con, sprintf("
      COPY (
        WITH c AS (SELECT uid, TRY_CAST(song_id AS BIGINT) AS song_id, ts_listen FROM s WHERE click_loved = 1
                   UNION ALL SELECT uid, TRY_CAST(song_id AS BIGINT), ts_listen FROM xs),
        g AS (SELECT uid, song_id, min(ts_listen) AS ts_first_click,
                max(ts_listen) AS ts_last_click, CAST(count(*) AS INTEGER) AS n_clicks
              FROM c WHERE song_id IS NOT NULL AND ts_listen IS NOT NULL GROUP BY ALL),
        ul AS (SELECT uid, max(ts_listen) AS user_last FROM s GROUP BY uid)
        SELECT uid.hashed_id, g.song_id, g.ts_first_click, g.ts_last_click, g.n_clicks,
          CAST(year(make_timestamp(CAST(g.ts_first_click AS BIGINT) * 1000000)) AS INTEGER) AS click_year,
          greatest(0, CAST(ul.user_last - g.ts_first_click AS DOUBLE) / 86400) AS exposure_days,
          EXISTS (SELECT 1 FROM fav f WHERE f.uid = g.uid AND f.song_id = g.song_id) AS in_fav,
          EXISTS (SELECT 1 FROM memo m WHERE m.uid = g.uid AND m.song_id = g.song_id) AS in_other_pl
        FROM g JOIN uid USING (uid) JOIN ul USING (uid)
      ) TO '%s' (FORMAT parquet, COMPRESSION zstd)", file.path(path, sprintf("bucket_%02d.parquet", b))))
    DBI::dbExecute(con, sprintf("
      COPY (
        SELECT song_id, max(ts_listen) AS last_play, count(DISTINCT uid) AS n_users
        FROM (SELECT uid, TRY_CAST(song_id AS BIGINT) AS song_id, ts_listen FROM s)
        WHERE song_id IN (SELECT song_id FROM clicked) GROUP BY song_id
      ) TO '%s' (FORMAT parquet, COMPRESSION zstd)", file.path(tmp_songs, sprintf("bucket_%02d.parquet", b))))
    NULL
  })
  # users belong to one bucket each: the numbers of users add up
  con <- duck_connect(memory_limit = "1500MB", threads = 2)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbExecute(con, sprintf("
    COPY (SELECT song_id, max(last_play) AS last_play, CAST(sum(n_users) AS BIGINT) AS n_users
          FROM read_parquet('%s/*.parquet') GROUP BY song_id)
    TO '%s' (FORMAT parquet, COMPRESSION zstd)", tmp_songs, file.path(path, "songs", "song_plays.parquet")))
  unlink(tmp_songs, recursive = TRUE)
  path
}

# Per-user counts and the pooled tables. Returns a list:
#  - users  : one row per user with a click or a favourite: n_fav (songs of the favourites table),
#             n_fav_in_other_pl, share_fav_in_other_pl; n_clicked, n_unliked, n_expected, unlike_rate (raw),
#             unlike_ratio (observed / expected; both NA under min_clicked clicked songs); the same split by
#             in_other_pl (suffixes _in, _out) and without the songs that may have left the catalogue (_ng);
#             share_fav_clicked (share of the favourites with a click: how much of the user's liking the clicks
#             show), share_known_unliked (unliked / (favourites + unliked): lower bound over all known likes);
#  - strata : hashed_id x exposure bin x in_other_pl: n_clicked, n_unliked (for the comparison in / out within
#             user and exposure, summarise_unlikes_by_regime());
#  - pooled : counts by click_year x in_other_pl x unliked x catalogue x number of clicks (written to `filename`);
#  - exposure: the pooled rate by exposure bin (the reference of the expected numbers).
# catalogue, for an unliked song: "liked_by_others" (in another user's favourites), "played_recently" (a listened
# play by any user in the last withdrawn_days days of the window), "gone" (neither, and played by at least
# withdrawn_min_users users: the song has probably left the catalogue), "cannot_tell" (neither, rare song).
# users: the users of a sample (a table with hashed_id) when the file and favourite_songs hold all users. The clicks,
# the favourites and the reference rates are then those of the sample; the evidence on the catalogue (a song in
# another user's favourites, played recently, played by enough users) comes from ALL users of the file, so it is
# the same whatever the sample.
summarise_unlikes <- function(like_clicks_file, favourite_songs, playlist_membership_file, window_end, min_clicked = 30,
                              withdrawn_days = 180, withdrawn_min_users = 5, filename = out_path("meth_likes_unlike_rates.csv"),
                              users = NULL){
  E <- as.numeric(window_end)
  con <- duck_connect(memory_limit = "1500MB", threads = 2)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  q <- function(sql, ...) tibble::as_tibble(DBI::dbGetQuery(con, sprintf(sql, ...))) %>%
    mutate(across(where(bit64::is.integer64), as.numeric))
  duckdb::duckdb_register(con, "fav_r", favourite_songs)
  DBI::dbExecute(con, "CREATE TEMP TABLE fav AS
    SELECT DISTINCT hashed_id, CAST(song_id AS BIGINT) AS song_id FROM fav_r WHERE song_id IS NOT NULL")
  duckdb::duckdb_unregister(con, "fav_r")
  # song_fav: songs in anybody's favourites (catalogue status); then fav is cut down to the users of the file
  DBI::dbExecute(con, "CREATE TEMP TABLE song_fav AS SELECT DISTINCT song_id FROM fav")
  DBI::dbExecute(con, sprintf("DELETE FROM fav WHERE hashed_id NOT IN (SELECT hashed_id FROM read_parquet('%s/songs/users.parquet'))",
                              like_clicks_file))
  duckdb::duckdb_register(con, "su_r", if(is.null(users)) tibble::tibble(hashed_id = character()) else tibble::tibble(hashed_id = unique(users$hashed_id)))
  DBI::dbExecute(con, "CREATE TEMP TABLE su AS SELECT * FROM su_r")
  in_sample <- if(is.null(users)) "" else "SEMI JOIN su ON su.hashed_id = lc.hashed_id"
  if(!is.null(users)) DBI::dbExecute(con, "DELETE FROM fav WHERE hashed_id NOT IN (SELECT hashed_id FROM su)")
  users_f <- q("
    WITH memo AS (SELECT DISTINCT m.hashed_id, m.song_id FROM read_parquet('%s/*.parquet') m
                  SEMI JOIN fav f ON f.hashed_id = m.hashed_id AND f.song_id = m.song_id WHERE NOT m.is_fav)
    SELECT f.hashed_id, count(*) AS n_fav, count(m.song_id) AS n_fav_in_other_pl
    FROM fav f LEFT JOIN memo m ON f.hashed_id = m.hashed_id AND f.song_id = m.song_id GROUP BY f.hashed_id",
    playlist_membership_file)
  DBI::dbExecute(con, "DROP TABLE fav")
  stratum <- paste0("CASE", paste0(" WHEN lc.exposure_days <= ", unlike_exposure_breaks, " THEN ", seq_along(unlike_exposure_breaks), collapse = ""),
                    " ELSE ", length(unlike_exposure_breaks) + 1, " END")
  DBI::dbExecute(con, sprintf("
    CREATE TEMP TABLE lc AS
    SELECT lc.hashed_id, lc.click_year, lc.in_other_pl, NOT lc.in_fav AS unliked, least(lc.n_clicks, 3) AS n_clicks,
      %s AS stratum,
      CASE WHEN lc.in_fav THEN NULL WHEN sf.song_id IS NOT NULL THEN 'liked_by_others'
           WHEN sp.last_play >= %.0f THEN 'played_recently'
           WHEN coalesce(sp.n_users, 0) >= %d THEN 'gone' ELSE 'cannot_tell' END AS catalogue
    FROM read_parquet('%s/*.parquet') lc
    LEFT JOIN song_fav sf USING (song_id)
    LEFT JOIN read_parquet('%s/songs/song_plays.parquet') sp USING (song_id)
    %s",
    stratum, E - withdrawn_days * 86400, withdrawn_min_users, like_clicks_file, like_clicks_file, in_sample))
  DBI::dbExecute(con, "DROP TABLE song_fav")
  # reference rates by exposure bin; _ng: without the songs that have probably left the catalogue
  DBI::dbExecute(con, "CREATE TEMP TABLE ref AS
    SELECT stratum, count(*) AS n, count(*) FILTER (WHERE unliked) AS n_unliked,
      count(*) FILTER (WHERE unliked) / count(*) AS rate,
      count(*) FILTER (WHERE unliked AND catalogue <> 'gone') / greatest(count(*) FILTER (WHERE catalogue IS DISTINCT FROM 'gone'), 1) AS rate_ng
    FROM lc GROUP BY stratum")
  exposure <- q("SELECT * FROM ref ORDER BY stratum") %>%
    mutate(exposure = c(paste("up to", unlike_exposure_breaks, "days"), paste("more than", max(unlike_exposure_breaks), "days"))[stratum])
  pooled <- q("
    SELECT click_year, in_other_pl, unliked, catalogue, n_clicks, count(*) AS n_songs, count(DISTINCT hashed_id) AS n_users
    FROM lc GROUP BY ALL ORDER BY ALL")
  users_c <- q("
    SELECT lc.hashed_id, count(*) AS n_clicked, count(*) FILTER (WHERE unliked) AS n_unliked, sum(ref.rate) AS n_expected,
      count(*) FILTER (WHERE in_other_pl) AS n_clicked_in, count(*) FILTER (WHERE in_other_pl AND unliked) AS n_unliked_in,
      coalesce(sum(ref.rate) FILTER (WHERE in_other_pl), 0) AS n_expected_in,
      count(*) FILTER (WHERE NOT in_other_pl) AS n_clicked_out, count(*) FILTER (WHERE NOT in_other_pl AND unliked) AS n_unliked_out,
      coalesce(sum(ref.rate) FILTER (WHERE NOT in_other_pl), 0) AS n_expected_out,
      count(*) FILTER (WHERE catalogue IS DISTINCT FROM 'gone') AS n_clicked_ng,
      count(*) FILTER (WHERE unliked AND catalogue <> 'gone') AS n_unliked_ng,
      coalesce(sum(ref.rate_ng) FILTER (WHERE catalogue IS DISTINCT FROM 'gone'), 0) AS n_expected_ng
    FROM lc JOIN ref USING (stratum) GROUP BY lc.hashed_id")
  strata <- q("
    SELECT hashed_id, stratum, in_other_pl, count(*) AS n_clicked, count(*) FILTER (WHERE unliked) AS n_unliked
    FROM lc GROUP BY ALL")
  ratio <- function(o, e, n) ifelse(n >= min_clicked & e > 0, o / e, NA_real_)
  users <- full_join(users_f, users_c, by = "hashed_id") %>%
    mutate(across(-hashed_id, ~coalesce(.x, 0)),
           share_fav_in_other_pl = ifelse(n_fav > 0, n_fav_in_other_pl / n_fav, NA_real_),
           share_fav_clicked = ifelse(n_fav > 0, (n_clicked - n_unliked) / n_fav, NA_real_),
           share_known_unliked = ifelse(n_fav + n_unliked > 0, n_unliked / (n_fav + n_unliked), NA_real_),
           unlike_rate = ifelse(n_clicked >= min_clicked, n_unliked / n_clicked, NA_real_),
           unlike_ratio = ratio(n_unliked, n_expected, n_clicked),
           unlike_ratio_in = ratio(n_unliked_in, n_expected_in, n_clicked_in),
           unlike_ratio_out = ratio(n_unliked_out, n_expected_out, n_clicked_out),
           unlike_ratio_ng = ratio(n_unliked_ng, n_expected_ng, n_clicked_ng))
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(pooled, filename)
  list(users = users, strata = strata, pooled = pooled, exposure = exposure, min_clicked = min_clicked,
       withdrawn_days = withdrawn_days, withdrawn_min_users = withdrawn_min_users)
}

# Unlikes by regime (whole window). The test for distillation: do users of this regime unlike more the songs they
# have put in another playlist of theirs? Songs in another own playlist (in) against the others (out).
# Rows: regime x songs:
#  - all / in / out / all without the songs that may have left the catalogue: users of the regime (n_users, also
#    those with no click), users with a ratio, pooled observed and expected unlikes and their ratio, quartiles of
#    the per-user ratio;
#  - all, by half of the users ordered by share of favourites liked while playing (limit 2 above);
#  - "in vs out": risk_ratio = Mantel-Haenszel risk ratio of being unliked, in against out, across the cells user
#    x exposure bin that hold both kinds of songs (n_cells; n_users_with_ratio = users with such a cell). It
#    compares songs of the same user clicked as long ago: no reference rate, no minimum per user.
summarise_unlikes_by_regime <- function(unlikes, user_regimes, filename = out_path("rq1_regimes_unlikes.csv")){
  reg <- user_regimes %>% filter(period == "all", regime != "insufficient_data") %>% select(hashed_id, regime)
  d <- reg %>% left_join(unlikes$users, by = "hashed_id") %>%
    mutate(across(c(matches("^n_(fav|clicked|unliked|expected)")), ~coalesce(.x, 0)))
  qs <- function(x, p) if(any(!is.na(x))) unname(quantile(x, p, na.rm = TRUE)) else NA_real_
  div <- function(a, b) ifelse(b > 0, a / b, NA_real_)
  one <- function(lab, n, o, e, r, d. = d) d. %>% group_by(regime) %>%
    summarize(songs = lab, n_users = n(), n_users_with_ratio = sum(!is.na(.data[[r]])),
              n_clicked = sum(.data[[n]]), n_unliked = sum(.data[[o]]), n_expected = sum(.data[[e]]),
              pooled_rate = div(n_unliked, n_clicked), pooled_ratio = div(n_unliked, n_expected),
              user_ratio_p25 = qs(.data[[r]], .25), user_ratio_median = qs(.data[[r]], .5), user_ratio_p75 = qs(.data[[r]], .75),
              .groups = "drop")
  all4 <- function(lab, d.) one(lab, "n_clicked", "n_unliked", "n_expected", "unlike_ratio", d.)
  # halves by share of the favourites liked while playing, among the users with a ratio
  wr <- filter(d, !is.na(unlike_ratio), !is.na(share_fav_clicked))
  # (if half of the users or more are at the maximum, they are the high half)
  med <- median(wr$share_fav_clicked)
  high <- if(nrow(wr) && med == max(wr$share_fav_clicked)) wr$share_fav_clicked >= med else wr$share_fav_clicked > med
  mh <- unlikes$strata %>% inner_join(reg, by = "hashed_id") %>%
    group_by(regime, hashed_id, stratum) %>%
    summarize(n1 = sum(n_clicked[in_other_pl]), a = sum(n_unliked[in_other_pl]),
              n0 = sum(n_clicked[!in_other_pl]), c = sum(n_unliked[!in_other_pl]), .groups = "drop") %>%
    filter(n1 > 0, n0 > 0) %>% group_by(regime) %>%
    summarize(songs = "in vs out (same user, same exposure)", n_users_with_ratio = n_distinct(hashed_id), n_cells = n(),
              n_clicked = sum(n1 + n0), n_unliked = sum(a + c),
              risk_ratio = div(sum(a * n0 / (n1 + n0)), sum(c * n1 / (n1 + n0))), .groups = "drop")
  res <- bind_rows(all4("all", d),
                   one("in", "n_clicked_in", "n_unliked_in", "n_expected_in", "unlike_ratio_in"),
                   one("out", "n_clicked_out", "n_unliked_out", "n_expected_out", "unlike_ratio_out"),
                   one("all_not_gone", "n_clicked_ng", "n_unliked_ng", "n_expected_ng", "unlike_ratio_ng"),
                   all4("all_low_share_fav_clicked", wr[!high, ]),
                   all4("all_high_share_fav_clicked", wr[high, ]),
                   mh) %>%
    mutate(min_clicked = unlikes$min_clicked) %>% arrange(songs, regime)
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  res
}

unlike_songs_labels <- c(all = "all clicked songs", `in` = "clicked songs that are in another own playlist",
                         out = "clicked songs that are in no other own playlist",
                         all_not_gone = "all clicked songs but those that have probably left the catalogue",
                         all_low_share_fav_clicked = "all clicked songs, users with a low share of favourites liked while playing",
                         all_high_share_fav_clicked = "all clicked songs, users with a high share of favourites liked while playing")
misc_unlikes <- function(unlikes, unlikes_by_regime){
  p <- unlikes$pooled; u <- unlikes$users
  un <- sum(p$n_songs[p$unliked])
  tot <- tibble(
    name = c("unlike_n_clicked_songs", "unlike_n_unliked_songs", "unlike_pooled_rate", "unlike_share_unliked_gone",
             "unlike_share_unliked_cannot_tell", "unlike_share_known_unliked"),
    value = c(sum(p$n_songs), un, un / sum(p$n_songs), sum(p$n_songs[p$catalogue %in% "gone"]) / un,
              sum(p$n_songs[p$catalogue %in% "cannot_tell"]) / un, sum(u$n_unliked) / sum(u$n_fav + u$n_unliked)),
    description = c("Songs with a click on the like button (listened or non-listened play), all users",
                    "Songs with a click on the like button that are not in the favourites table (unliked)",
                    "Unliked songs / songs with a click on the like button (not a lower bound: a like made from a page and removed while playing counts as unliked)",
                    str_glue("Share of unliked songs that have probably left the catalogue (in no user's favourites, no listened play by any user in the last {unlikes$withdrawn_days} days, played by >= {unlikes$withdrawn_min_users} users)"),
                    str_glue("Share of unliked songs for which leaving the catalogue cannot be told (in no user's favourites, no recent play, played by < {unlikes$withdrawn_min_users} users)"),
                    "Unliked songs / (favourites + unliked songs): lower bound of the share of liked songs since unliked (likes made and removed from a page are not seen)"))
  by_year <- p %>% group_by(click_year) %>% summarize(value = sum(n_songs[unliked]) / sum(n_songs), .groups = "drop") %>%
    transmute(name = str_glue("unlike_rate_click_year_{click_year}"), value,
              description = str_glue("Unlike rate of the songs first clicked in {click_year}"))
  note <- function(metric) ifelse(metric %in% c("user_ratio_median", "n_users_with_ratio"),
                                  str_glue(" (users with >= {unlikes$min_clicked} such songs)"), "")
  reg <- unlikes_by_regime %>% filter(songs %in% names(unlike_songs_labels)) %>%
    pivot_longer(c(pooled_rate, pooled_ratio, user_ratio_median, n_users_with_ratio), names_to = "metric") %>%
    filter(!is.na(value)) %>%
    transmute(name = str_glue("unlike_{slugify(as.character(regime))}_{songs}_{metric}"), value,
              description = str_glue("Unlikes, regime {regime}, {unlike_songs_labels[songs]}: {metric}{note(metric)}; ",
                                     "ratio = observed / expected for songs clicked as long ago"))
  mh <- unlikes_by_regime %>% filter(str_detect(songs, "^in vs out")) %>%
    pivot_longer(c(risk_ratio, n_users_with_ratio, n_cells), names_to = "metric") %>% filter(!is.na(value)) %>%
    transmute(name = str_glue("unlike_{slugify(as.character(regime))}_in_vs_out_{metric}"), value,
              description = str_glue("Unlikes, regime {regime}: {metric} of the comparison of clicked songs that are in another own ",
                                     "playlist with those that are not, within user and exposure (Mantel-Haenszel risk ratio of being unliked)"))
  bind_rows(tot, by_year, reg, mh) %>% mutate(name = as.character(name), description = as.character(description))
}
