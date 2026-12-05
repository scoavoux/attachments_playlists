# Hand-coded playlist titles: from the coding sheets to the evaluation sets.
# (Formerly playlist_annotation/build_dev_set.R, match_artists.py and
# make_eval_set.py; the coding rules are in R/annotation_decisions.R.)
#
# Inputs (hand-made, fetched from S3 records_w3/playlists_annotations_gold/inputs/,
# see annotation_input_keys in _targets.R; never in the public repo):
#   round1          first annotation round, Google Sheet export (xlsx, tab "Annotation")
#   gold            reconciled gold standard (1,000 titles on all 9 categories + 1,000 on period only)
#   recode          Samuel's recode of round 1 on top and mood (title_norm, top, mood)
#   corrections     hand-written single-title fixes (title_norm, category, value, reason)
#   owner_group     sample group of the owners of round-1 playlists (built once on the server)
#   split           frozen search / check split of the titles
#   round1_tracks   Deezer API tracklists of the round-1 playlists (jsonl)
#
# Workbook conventions (Samuel, 2026-12-03): one coder at a time, binary coding
# of each category, blank = 0; buffer and album dropped; inclassable dropped
# (all-zero = unclassifiable); rows with code = FALSE were not coded.

annotation_categories <- c("genre", "artist", "period", "context", "moment",
                           "top", "event", "person", "mood")

norm_title <- function(x) str_squish(str_to_lower(x))

# Round-1 tracklists: list(playlist id = character vector of artist names, one per track)
read_round1_tracks <- function(f){
  rs <- purrr::map(readLines(f, warn = FALSE, encoding = "UTF-8"), jsonlite::fromJSON, simplifyVector = FALSE)
  rs <- purrr::keep(rs, ~ .x$status == "ok")
  setNames(purrr::map(rs, function(r) purrr::map_chr(r$tracks, ~ if(is.null(.x[[3]])) "" else .x[[3]])),
           purrr::map_chr(rs, "id"))
}

# One row per coding (not deduplicated): title, title_norm, source, wave, coder,
# playlist_id, owner_group, the 9 categories (0/1, NA when not coded in that
# source or contested), none (1 when coded on all 9 and 0 everywhere).
build_annotation_dev_set <- function(files){
  fr_to_en <- c(contexte = "context", evenement = "event", personne = "person", artiste = "artist")
  cats <- annotation_categories
  wb <- readxl::read_excel(files[["round1"]], sheet = "Annotation", col_types = "text") |>
    rename(any_of(setNames(names(fr_to_en), fr_to_en))) |>
    filter(code == "TRUE", !is.na(title)) |>
    mutate(across(all_of(cats), ~ as.integer(!is.na(.x))),
           # albums (dropped category), incl. films and series, are artists; not titles about albums in general
           artist = if_else(!is.na(album) & !str_detect(str_to_lower(title), "\\balbums?\\b|^bo$|listen later"), 1L, artist),
           source = "round1",
           wave = paste0("round1_w", as.integer(as.numeric(vague)))) |>
    select(title, source, wave, coder, playlist_id, all_of(cats))
  gt <- read_csv(files[["gold"]], col_types = cols(.default = "c")) |>
    mutate(valeur = as.integer(valeur)) |>
    pivot_wider(names_from = cat, values_from = valeur, values_fn = first) |>
    mutate(all9 = !is.na(person), source = "gold",
           wave = if_else(all9, "gold_all9", "gold_period_only"),
           coder = "reconciled", playlist_id = NA_character_) |>
    select(title, source, wave, coder, playlist_id, all_of(cats))
  base <- bind_rows(wb, gt) |>
    mutate(title_norm = norm_title(title)) |>
    merge_recode(read_csv(files[["recode"]], col_types = "cii"))   # Samuel's recode of round 1 on top and mood
  split <- read_csv(files[["split"]], col_types = "cc")
  grp <- read_csv(files[["owner_group"]], col_types = "cc")
  finish <- function(d){
    # The 54 gold moods of the check set were left as they were in the review sheet, so they did not go through the
    # "explicit mood" rule as the search set's did: gold moods of the check set are not scored.
    d$mood[d$source == "gold" & d$title_norm %in% split$title_norm[split$set == "check"]] <- NA_integer_
    d |>
      mutate(n_coded = rowSums(!is.na(pick(all_of(cats)))),
             none = if_else(n_coded == 9, as.integer(rowSums(pick(all_of(cats)), na.rm = TRUE) == 0), NA_integer_),
             playlist_id = as.character(as.numeric(playlist_id))) |>
      left_join(grp, by = "playlist_id") |>
      mutate(owner_group = if_else(source == "gold", NA_character_, owner_group)) |>
      select(title, title_norm, source, wave, coder, playlist_id, owner_group, all_of(cats), none)
  }
  manual <- read_csv(files[["corrections"]], col_types = "ccic")
  # two passes: the tracklist corrections are found on the codes with the hand-written corrections applied
  first <- base |> apply_decisions(manual) |> set_contested() |> finish()
  corr <- bind_rows(manual, tracklist_corrections(first, read_round1_tracks(files[["round1_tracks"]]), manual))
  dev <- base |> apply_decisions(corr) |> set_contested() |> finish()   # contested codes: not scored
  attr(dev, "contested") <- contested_codes(base |> apply_decisions(corr))
  attr(dev, "tracklist_corrections") <- nrow(corr) - nrow(manual)
  dev
}

# Round-1 titles that are exactly the name of an artist filling at least half of
# the playlist: coded artist, not person (unless a hand-written correction says
# otherwise). The normalisation (accents, "best of"/"top" prefixes) is on purpose
# not title_norm.
tracklist_corrections <- function(dev, tracks, manual){
  norm_artist <- function(s){
    s <- stringi::stri_trans_nfkd(str_to_lower(s)) |> str_remove_all("\\p{Mn}")
    s <- str_remove(s, "^\\W*(100 ?%|best of|the best of|top|playlist|#)\\W*")
    str_trim(str_replace_all(s, "[^\\w]+", " "))
  }
  tracks <- purrr::map(purrr::keep(tracks, ~ length(.x) > 0), norm_artist)
  r <- dev |> filter(source == "round1", playlist_id %in% names(tracks)) |> mutate(t = norm_artist(title))
  share <- purrr::map2_dbl(r$t, r$playlist_id, ~ mean(tracks[[.y]] == .x))
  r <- r[nchar(r$t) >= 3 & share >= .5, ]
  done <- paste(manual$title_norm, manual$category)
  bind_rows(r |> filter(artist != 1 | is.na(artist)) |> transmute(title_norm, category = "artist", value = 1L),
            r |> filter(person != 0 | is.na(person)) |> transmute(title_norm, category = "person", value = 0L)) |>
    mutate(reason = "tracklist") |>
    filter(!paste(title_norm, category) %in% done) |>
    distinct(title_norm, category, .keep_all = TRUE)
}

# One row per distinct title, as the classifiers see it: eval_<set>.csv in `dir`
# for each set of the split. Codes: the gold's if the title is in it, else the
# majority of the round-1 codings (tie = blank, not scored). artists: up to 5
# most frequent artists of the playlist (round 1 only; "[]" when unknown).
# id = rank of title_norm in code-point order (as Python's sorted()).
write_annotation_eval_sets <- function(dev, split_file, tracks_file, dir = "data/annotation"){
  split <- read_csv(split_file, col_types = "cc")
  tracks <- read_round1_tracks(tracks_file)
  top5 <- function(a){
    a <- a[a != ""]; if(!length(a)) return(character())
    n <- table(factor(a, levels = unique(a)))
    names(n)[order(-as.integer(n), seq_along(n), method = "radix")][seq_len(min(5, length(n)))]
  }
  json_list <- function(a) paste0("[", paste(vapply(a, function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE)), ""), collapse = ", "), "]")
  art <- purrr::map_chr(tracks, ~ json_list(top5(.x)))
  majority <- function(x){
    x <- x[!is.na(x)]
    if(!length(x) || sum(x == 0) == sum(x == 1)) NA_integer_ else as.integer(sum(x == 1) > sum(x == 0))
  }
  d <- dev |> filter(wave != "gold_period_only") |> mutate(.row = row_number())
  has_gold <- d |> group_by(title_norm) |> summarise(gold = any(source == "gold"), .groups = "drop")
  codes <- d |> left_join(has_gold, by = "title_norm") |> filter(!gold | source == "gold") |>
    group_by(title_norm) |> summarise(across(all_of(annotation_categories), majority), .groups = "drop")
  first <- d |> group_by(title_norm) |>
    summarise(title = str_trim(title[1]), source = if_else(any(source == "gold"), "gold", "round1"),
              artists = { a <- art[playlist_id[!is.na(playlist_id) & playlist_id %in% names(art)]]
                          if(length(a)) a[[1]] else "[]" }, .groups = "drop")
  e <- first |> left_join(codes, by = "title_norm") |> left_join(split, by = "title_norm")
  if(anyNA(e$set)) stop(sum(is.na(e$set)), " hand-coded titles are not in the split: assign them first")
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  purrr::map_chr(sort(unique(e$set)), function(s){
    x <- e |> filter(set == s)
    x <- x[order(x$title_norm, method = "radix"), ] |>
      mutate(id = row_number()) |>
      select(id, title, title_norm, source, artists, all_of(annotation_categories))
    f <- file.path(dir, paste0("eval_", s, ".csv"))
    write_csv(x, f, na = "")
    f
  })
}

# Codes left out of the scoring because they contradict the explicit-word rules (for Samuel to settle).
write_annotation_contested <- function(dev, file){
  write_csv(attr(dev, "contested"), file)
  file
}

# Fetch the hand-made inputs (named vector of S3 keys) into data/annotation/inputs/.
fetch_annotation_inputs <- function(keys, dest = "data/annotation/inputs"){
  purrr::imap_chr(keys, function(k, nm) fetch_s3_file(k, file.path(dest, basename(k)))) |> setNames(names(keys))
}
