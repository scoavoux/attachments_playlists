# Annotation of the control group's playlists (decision 2026-12-07): the titles the at-scale run (Mistral batch,
# playlist_annotation/mistral_batch.py) annotates, and the round-2 validation sample drawn from them.
#
# Production input (build_annotation_input()), one row per playlist:
#   personal   the control group members' own playlists (playlists_raw: automatic favourites and empty titles out)
#   friends    playlists of other users the members played from (title from the Deezer API fetch, or from the
#              playlists file when the owner is in the group file)
#   editorial  Deezer-side playlists the members played from (scraped editorial list, or a non-user account type)
# artists = the 5 most frequent artists of the playlist's tracklist, ties broken by first appearance, as in the
# validation eval sets (tracklist from the playlists file, else from the Deezer API fetch; "[]" when unknown).
# id = "pl" + playlist id: never equal to an id of eval_search.csv (run_knn.py drops an example with the same id).

ok_playlist_title <- function(t) !is.na(t) & str_trim(t) != ""

# JSON array of artist names, in the format of the eval sets ('["A", "B"]')
artists_json <- function(lst){
  u <- unique(unlist(lst)); enc <- setNames(vapply(u, function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE)), ""), u)
  vapply(lst, function(a) if(!length(a)) "[]" else paste0("[", paste(enc[a], collapse = ", "), "]"), "")
}

# Tracklists of the Deezer API fetch (jsonl, gz or not): playlist_id, pos, artist
read_played_playlist_tracks <- function(f){
  rs <- purrr::map(readLines(f, warn = FALSE, encoding = "UTF-8"), jsonlite::fromJSON, simplifyVector = FALSE)
  rs <- purrr::keep(rs, ~ identical(.x$status, "ok") && length(.x$tracks) > 0)
  tibble(playlist_id = normid_r(rep(purrr::map_chr(rs, ~ as.character(.x$id)), purrr::map_int(rs, ~ length(.x$tracks)))),
         pos = unlist(purrr::map(rs, ~ seq_along(.x$tracks))),
         artist = unlist(purrr::map(rs, ~ purrr::map_chr(.x$tracks, function(t) t[[3]] %||% NA_character_))))
}

# Top-5 artists of the given playlist ids: tibble(playlist_id, artists). Playlists file first (the source of the
# validation eval sets), then the API tracklists for the ids it does not hold.
# (2026-12-18: the ids are filtered BEFORE the tracklists are deduplicated, and the artists file is filtered on the
# artists needed; the earlier version deduplicated the tracklists of the whole playlists file, 31 minutes.)
playlist_top5_artists <- function(ids, played_titles_file, sources = genre_sources, memory_limit = "8GB", threads = 4L){
  ids <- unique(normid_r(ids))
  con <- duck_connect(memory_limit = memory_limit, threads = threads)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  duckdb::duckdb_register(con, "ids_r", tibble(playlist_id = as.numeric(ids)))
  DBI::dbExecute(con, "CREATE TEMP TABLE ids AS SELECT DISTINCT CAST(playlist_id AS BIGINT) AS playlist_id FROM ids_r")
  DBI::dbExecute(con, sprintf("
    CREATE TEMP TABLE pt AS
    SELECT p.playlist_id, u.pos, u.song_id
    FROM (SELECT DISTINCT p0.playlist_id, p0.tracks FROM read_parquet('%s') p0
          SEMI JOIN ids ON p0.playlist_id = ids.playlist_id) p,
    LATERAL (SELECT generate_subscripts(p.tracks.list, 1) AS pos, unnest(p.tracks.list).element AS song_id) u",
    s3_uri(playlists_key)))
  DBI::dbExecute(con, sprintf("
    CREATE TEMP TABLE tr AS
    WITH sn AS (SELECT song_id, any_value(artist_id) AS artist_id FROM read_parquet('%s') WHERE song_id IN (SELECT song_id FROM pt) GROUP BY song_id),
    so AS (SELECT CAST(song_id AS BIGINT) AS song_id, any_value(CAST(artist_id AS BIGINT)) AS artist_id FROM read_parquet('%s')
           WHERE TRY_CAST(song_id AS BIGINT) IN (SELECT song_id FROM pt) GROUP BY 1),
    ar AS (SELECT artist_id, any_value(name) AS name FROM read_parquet('%s')
           WHERE artist_id IN (SELECT artist_id FROM sn UNION SELECT artist_id FROM so) GROUP BY artist_id)
    SELECT pt.playlist_id, pt.pos, coalesce(ar.name, '') AS artist
    FROM pt LEFT JOIN sn USING (song_id) LEFT JOIN so ON pt.song_id = so.song_id
    LEFT JOIN ar ON ar.artist_id = coalesce(sn.artist_id, so.artist_id)",
    s3_uri(sources$songs_new), s3_uri(sources$songs_old), s3_uri(sources$artists_items)))
  have <- DBI::dbGetQuery(con, "SELECT DISTINCT playlist_id FROM tr")$playlist_id |> normid_r()
  api <- read_played_playlist_tracks(played_titles_file) |> filter(playlist_id %in% setdiff(ids, have))
  if(nrow(api)){
    duckdb::duckdb_register(con, "api_r", api |> mutate(playlist_id = as.numeric(playlist_id)))
    DBI::dbExecute(con, "INSERT INTO tr SELECT CAST(playlist_id AS BIGINT), pos, coalesce(artist, '') FROM api_r")
  }
  top <- DBI::dbGetQuery(con, "
    WITH c AS (SELECT playlist_id, artist, count(*) AS n, min(pos) AS first FROM tr WHERE artist <> '' GROUP BY ALL),
    r AS (SELECT *, row_number() OVER (PARTITION BY playlist_id ORDER BY n DESC, first) AS rk FROM c)
    SELECT playlist_id, list(artist ORDER BY rk) AS artists FROM r WHERE rk <= 5 GROUP BY playlist_id")
  out <- tibble(playlist_id = normid_r(top$playlist_id), artists = artists_json(top$artists))
  message(sprintf("top-5 artists: %d of %d playlists (%d from the API fetch)", nrow(out), length(ids),
                  sum(out$playlist_id %in% api$playlist_id)))
  tibble(playlist_id = ids) |> left_join(out, by = "playlist_id") |> mutate(artists = coalesce(artists, "[]"))
}

# Titles of playlists held in the playlists file (owner in the group file): playlist_id, title
playlist_file_titles <- function(ids){
  con <- duck_connect(); on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  duckdb::duckdb_register(con, "ids_r", tibble(playlist_id = as.numeric(unique(normid_r(ids)))))
  DBI::dbGetQuery(con, sprintf("SELECT DISTINCT p.playlist_id, p.title FROM read_parquet('%s') p
    SEMI JOIN (SELECT CAST(playlist_id AS BIGINT) AS playlist_id FROM ids_r) i ON p.playlist_id = i.playlist_id",
    s3_uri(playlists_key))) |>
    as_tibble() |> mutate(playlist_id = normid_r(playlist_id)) |> distinct(playlist_id, .keep_all = TRUE)
}

# frame_playlists_raw (a sample that is a subpopulation of another one, e.g. non-sharers among respondents): the
# playlists of ALL the users of the frame sample. Their own playlists are "personal" in the frame's input, where the
# validation samples were drawn, so they must not become "friends" here when a user of this sample plays the
# playlist of a frame user who is outside it (a sharer): such playlists are left out of the input (counted in the
# message below), so their plays are plays from untyped playlists in the shares of plays by type (they lower the
# coverage share_typed of "others", they are in no stratum).
build_annotation_input <- function(playlists_raw, played_playlists, played_titles_file, editorial_raw_file,
                                   automatic_favourites_file, dest = "data/annotation/control/annotation_input.csv",
                                   frame_playlists_raw = NULL){
  auto <- read_csv(automatic_favourites_file, col_types = cols(.default = "c"))$playlist_id |> normid_r()
  frame_own <- if(is.null(frame_playlists_raw)) character() else
    frame_playlists_raw |> filter_personal_playlists() |> filter(ok_playlist_title(title)) |>
      pull(playlist_id) |> normid_r() |> unique()
  own <- playlists_raw |> filter_personal_playlists() |>
    transmute(playlist_id = normid_r(playlist_id), title, stratum = "personal", n_plays = NA_real_, n_users = NA_real_) |>
    filter(ok_playlist_title(title)) |> distinct(playlist_id, .keep_all = TRUE)
  fetched <- read_played_playlist_titles(played_titles_file) |> distinct(pid, .keep_all = TRUE)
  ed <- read_csv(editorial_raw_file, col_types = cols(.default = "c")) |> transmute(pid = normid_r(id), title_ed = title) |>
    distinct(pid, .keep_all = TRUE)
  oth <- played_playlists$other |> mutate(pid = normid_r(pid)) |> filter(!pid %in% own$playlist_id, !pid %in% auto)
  if(length(frame_own)){
    out_frame <- oth$pid %in% frame_own
    message(sprintf("played-from playlists owned by a user of the frame sample outside this sample: %d ids, %.0f plays (left out)",
                    sum(out_frame), sum(oth$n_plays[out_frame])))
    oth <- oth[!out_frame, ]
  }
  pf <- playlist_file_titles(oth$pid) |> rename(pid = playlist_id, title_pf = title)
  other <- oth |> left_join(fetched, by = "pid") |> left_join(ed, by = "pid") |> left_join(pf, by = "pid") |>
    mutate(stratum = case_when(is_editorial_scraped | !is.na(title_ed) ~ "editorial",
                               !is.na(title_pf) | account_type == "user" ~ "friends",
                               !is.na(account_type) ~ "editorial"),
           title = coalesce(title_ed, title_pf, title)) |>
    filter(!is.na(stratum), ok_playlist_title(title), !is_loved_track %in% TRUE, !title %in% favorites_playlists_titles) |>
    transmute(playlist_id = pid, title, stratum, n_plays, n_users)
  message(sprintf("played-from playlists: %d ids, %d with a usable title (%d friends, %d editorial)", nrow(oth), nrow(other),
                  sum(other$stratum == "friends"), sum(other$stratum == "editorial")))
  d <- bind_rows(own, other)
  d <- d |> left_join(playlist_top5_artists(d$playlist_id, played_titles_file), by = "playlist_id") |>
    mutate(id = paste0("pl", playlist_id), title = str_trim(title), title_norm = norm_title(title)) |>
    select(id, playlist_id, stratum, title, title_norm, artists, n_plays, n_users)
  message(sprintf("annotation input: %d playlists (%s); %d distinct titles", nrow(d),
                  paste(names(table(d$stratum)), table(d$stratum), sep = " ", collapse = ", "), n_distinct(d$title_norm)))
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  write_csv(d, dest)
  dest
}

# Round-2 validation sample (decision 2026-12-07): the analysis moved to the control group, so the 500 personal
# titles not coded yet (batches 6-10 of the respondents' sheet, abandoned) and the 250 friends' titles (others
# sheet, not coded) are drawn again, from the control group's playlists (the production input):
#   personal_ctl  simple random sample of the members' own playlists
#   friends_ctl   other users' playlists they played from, proportional to plays, without replacement
#   editorial     the 150 non-pilot editorial titles of the first sample, kept as drawn
# Batches 1-5 of the respondents' personal sheet and the editorial pilot stay as they are.
# Drawn once and frozen on S3 (delete the object by hand to redraw), with each playlist's top-5 artists.
# Sample ids: K0001... (in random order, strata mixed).
draw_annotation_validation_round2 <- function(input_file, first_sample_file, played_titles_file,
                                              sizes = c(personal = 500, friends = 250), seed = 20261207,
                                              key = paste0(annotation_s3_folder, "/inputs/validation_sample_round2.csv"),
                                              dest = "data/annotation/validation/validation_sample_round2.csv"){
  if(s3_exists(key)) return(fetch_s3_file(key, dest))
  if(!grepl("_control\\.csv$", input_file)) stop("the round-2 validation sample is not on S3 and can only be drawn again from the control group's input")
  inp <- read_csv(input_file, col_types = cols(.default = "c", n_plays = "d"))
  set.seed(seed)
  pers <- filter(inp, stratum == "personal"); fr <- filter(inp, stratum == "friends")
  i <- sample.int(nrow(pers), sizes[["personal"]])
  j <- sample.int(nrow(fr), sizes[["friends"]], prob = fr$n_plays)
  fr$pi <- dsl_inclusion(fr$n_plays, sizes[["friends"]])   # inclusion probabilities in the frame of the draw
  new <- bind_rows(
    pers[i, ] |> transmute(stratum = "personal", playlist_id, title, artists, n_plays = NA_real_, pi = NA_real_, draw = row_number(),
                           frame_n = nrow(pers), frame_plays = NA_real_),
    fr[j, ] |> transmute(stratum = "friends", playlist_id, title, artists, n_plays, pi, draw = row_number(),
                         frame_n = nrow(fr), frame_plays = sum(fr$n_plays))) |>
    mutate(.o = sample.int(n())) |> arrange(.o) |> mutate(sample_id = sprintf("K%04d", row_number()), part = "round2") |>
    select(-.o)
  ed <- read_csv(first_sample_file, col_types = cols(.default = "c")) |> filter(stratum == "editorial", part == "main") |>
    mutate(across(c(n_plays, draw, frame_n, frame_plays), as.numeric))
  ed <- ed |> left_join(playlist_top5_artists(ed$playlist_id, played_titles_file), by = "playlist_id")
  smp <- bind_rows(new, ed) |>
    mutate(sheet = case_when(stratum == "personal" ~ "personal_ctl", stratum == "friends" ~ "friends_ctl", TRUE ~ "editorial")) |>
    select(sample_id, part, sheet, stratum, playlist_id, title, artists, n_plays, pi, draw, frame_n, frame_plays)
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  # the frame of the draw (playlist ids and plays, no title), frozen next to the sample
  frame_file <- sub("\\.csv$", "_frame.csv", dest)
  write_csv(fr |> select(playlist_id, n_plays, pi), frame_file)
  write_csv(smp, dest)
  s3 <- initialize_s3()
  s3$put_object(Bucket = "scoavoux", Key = sub("\\.csv$", "_frame.csv", key), Body = frame_file)
  s3$put_object(Bucket = "scoavoux", Key = key, Body = dest)
  dest
}

# Round-3 validation sample (decisions 2026-12-18 and 2026-12-20, notes/sample_switch_plan.md): the main sample is
# back to the respondents. Three sheets, each drawn proportional to plays, without replacement, with the inclusion
# probabilities stored in the sample file:
#   own_ns        own playlists of the NON-SHARERS, by the plays of their owner (250)
#   own_sh        own playlists of the other respondents (sharers), by the plays of their owner (150)
#   friends_resp  other users' playlists the respondents played from, by the respondents' plays (100)
# Why own playlists again: the earlier samples of own playlists (personal, personal_ctl) are simple random samples
# of playlists, right for shares of playlists but very imprecise for shares of PLAYS, which are concentrated on a
# few playlists (intervals of +/- 10 to 14 points on the non-sharers' own playlists, run of 2026-12-20).
# own_ns is the non-sharers' sample; own_ns and own_sh are two strata of the respondents' own playlists.
# friends_resp is drawn among ALL respondents: the non-sharers use it as a domain (R/annotation_dsl.R).
# Frames: the "personal" stratum of the respondents' annotation input that its owner played from (favourites
# excluded), and its "friends" stratum. Drawn once, when `draw` is TRUE, and frozen on S3 with the frame of each
# sheet (playlist ids, plays and probabilities, no title; delete both objects by hand to redraw). Until then the
# target is empty (character(0)). These sheets correct the shares of plays; they are NOT part of the samples the
# annotation strategies are scored on (annotation_validation_samples).
# Sample ids: R0001... (in random order, sheets mixed).
round3_frame_key <- function(key) sub("\\.csv$", "_frame.csv", key)
draw_annotation_validation_round3 <- function(input_file, played_respondents, played_nonsharers, draw = FALSE,
                                              sizes = c(own_ns = 250, own_sh = 150, friends_resp = 100), seed = 20261220,
                                              key = paste0(annotation_s3_folder, "/inputs/validation_sample_round3.csv"),
                                              dest = "data/annotation/validation/validation_sample_round3.csv"){
  if(s3_exists(key)) return(fetch_s3_file(key, dest))
  if(!isTRUE(draw)){
    message("round-3 validation sample: not drawn yet (set annotation_draw_round3 to TRUE)")
    return(character(0))
  }
  if(!grepl("_respondents\\.csv$", input_file)) stop("the round-3 validation sample can only be drawn from the respondents' input")
  # A new draw gives the same sample ids (R0001...) to other playlists. Coding sheets of an earlier draw would then
  # be matched to the wrong playlists, and write_annotation_validation_sheets() never overwrites a sheet: no draw
  # while any round-3 sheet (blank, filled or final) is on S3 (Gemini review 2026-12-20, F1).
  old <- unlist(lapply(c("blank", "filled", "final"), function(d)
    list_s3_objects(paste0(annotation_s3_folder, "/inputs/validation_sheets/", d, "/validation_"), "scoavoux")[["Key"]]))
  old <- old[grepl(paste0("/validation_(", paste(names(sizes), collapse = "|"), ")_"), old)]
  if(length(old)) stop("round 3: the sample is not on S3 (", key, ") but ", length(old), " coding sheets of an earlier draw are (",
                       paste(basename(old), collapse = ", "), "). Restore the sample, or move these sheets (and the local copies in ",
                       dirname(dest), ") away before drawing again.")
  inp <- read_csv(input_file, col_types = cols(.default = "c", n_plays = "d")) |> mutate(playlist_id = normid_r(playlist_id))
  own_plays <- function(pp) pp$own |> filter(!is_fav, !is.na(pid)) |> mutate(playlist_id = normid_r(pid)) |>
    filter(!is.na(playlist_id)) |> group_by(playlist_id) |> summarise(n_plays = sum(n_plays), .groups = "drop")
  ns_ids <- own_plays(played_nonsharers)$playlist_id
  own <- inp |> filter(stratum == "personal") |> select(-n_plays) |>
    inner_join(own_plays(played_respondents), by = "playlist_id") |> filter(n_plays > 0) |>
    mutate(sheet = if_else(playlist_id %in% ns_ids, "own_ns", "own_sh"))
  fr <- inp |> filter(stratum == "friends", !is.na(n_plays), n_plays > 0) |> mutate(sheet = "friends_resp")
  frames <- bind_rows(own, fr) |> split(~ sheet)
  if(!setequal(names(frames), names(sizes))) stop("round 3: a sheet has an empty frame")
  set.seed(seed)
  drawn <- purrr::imap(frames[names(sizes)], function(f, sh){
    n <- sizes[[sh]]
    if(nrow(f) < n) stop("round 3, ", sh, ": fewer playlists than the size of the sample")
    if(anyDuplicated(f$playlist_id)) stop("round 3, ", sh, ": a playlist is twice in the frame")
    f$pi <- dsl_inclusion(f$n_plays, n)   # inclusion probabilities in the frame of the draw, kept with the sample
    j <- sample.int(nrow(f), n, prob = f$n_plays)
    list(frame = f |> select(sheet, playlist_id, n_plays, pi),
         sample = f[j, ] |> transmute(sheet, stratum, playlist_id, title, artists, n_plays, pi, draw = row_number(),
                                      frame_n = nrow(f), frame_plays = sum(f$n_plays)))
  })
  smp <- purrr::map(drawn, "sample") |> bind_rows() |>
    mutate(.o = sample.int(n())) |> arrange(.o) |>
    mutate(sample_id = sprintf("R%04d", row_number()), part = "round3") |>
    select(sample_id, part, sheet, stratum, playlist_id, title, artists, n_plays, pi, draw, frame_n, frame_plays)
  if(anyNA(smp$pi) || any(smp$pi <= 0 | smp$pi > 1)) stop("round 3: a drawn playlist has no valid inclusion probability")
  message("round-3 validation sample drawn: ", paste(names(sizes), table(smp$sheet)[names(sizes)], collapse = ", "),
          "; playlists in the frames: ", paste(names(sizes), purrr::map_int(drawn, ~ nrow(.x$frame))[names(sizes)], collapse = ", "))
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  frame_file <- round3_frame_key(dest)
  write_csv(purrr::map(drawn, "frame") |> bind_rows(), frame_file)
  write_csv(smp, dest)
  s3 <- initialize_s3()
  s3$put_object(Bucket = "scoavoux", Key = round3_frame_key(key), Body = frame_file)   # the frame first: the sample's key marks the draw as done
  s3$put_object(Bucket = "scoavoux", Key = key, Body = dest)
  dest
}

# The frames of the round-3 draw (sheet, playlist_id, n_plays, pi), frozen with the sample: they say which design
# stratum (own_ns, own_sh) each own playlist of the respondents belongs to. Empty until the sample is drawn.
fetch_round3_frame <- function(sample_file, key = paste0(annotation_s3_folder, "/inputs/validation_sample_round3.csv")){
  if(!length(sample_file)) return(character(0))
  fetch_s3_file(round3_frame_key(key), round3_frame_key(sample_file))
}
