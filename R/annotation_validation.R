# Validation set of the playlist-title annotation: a stratified sample drawn once,
# then frozen on S3, and the blank coding sheets for two coders.
#
# Strata (sizes: annotation_validation_sizes in _targets.R):
#   personal   respondents' own playlists (playlists_raw, Deezer's automatic favourites
#              and empty titles left out; round-1 playlists left out), simple random
#              sample: the frame of the first gold standard
#   friends    playlists of other users (account_type "user") that respondents played
#              from, drawn with probability proportional to their plays
#   editorial  Deezer-side playlists (editorial, artist, brand, chart accounts: the
#              scraped editorial list or a non-user account type) that respondents
#              played from, proportional to plays; the first n_pilot drawn form the
#              editorial pilot (coded first, to see whether the codebook needs rules)
# PPS draws are without replacement (sample(prob = n_plays)); frame_n, frame_plays and
# n_plays are kept so that weights can be computed (approximately frame_plays / (n * n_plays)).
# A playlist can be in two strata (a respondent's playlist played by another one): rare, coded twice.
# Titles already hand-coded are kept: they are part of the population (the similar
# titles shown to the LLM never include the title itself).

# Read the titles fetched from the Deezer API for the played playlists (jsonl).
read_played_playlist_titles <- function(f){
  rs <- purrr::map(readLines(f, warn = FALSE, encoding = "UTF-8"), jsonlite::fromJSON, simplifyVector = FALSE)
  rs <- purrr::keep(rs, ~ identical(.x$status, "ok"))
  tibble(pid = normid_r(purrr::map_chr(rs, ~ as.character(.x$id))),
         title = purrr::map_chr(rs, ~ .x$title %||% NA_character_),
         account_type = purrr::map_chr(rs, ~ .x$account_type %||% NA_character_),
         is_loved_track = purrr::map_lgl(rs, ~ isTRUE(.x$is_loved_track)))
}

# Draw the sample, or fetch it if it was drawn before (it is never drawn again:
# delete the S3 object by hand to redraw). Returns the local CSV.
draw_annotation_validation_sample <- function(playlists_raw, played_playlists, played_titles_file, editorial_raw_file,
                                              round1_file, sizes, seed,
                                              key = "records_w3/playlists_annotations_gold/inputs/validation_sample.csv",
                                              dest = "data/annotation/validation/validation_sample.csv"){
  if(nrow(list_s3_objects(key)) > 0) return(fetch_s3_file(key, dest))
  ok_title <- function(t) !is.na(t) & str_trim(t) != ""
  round1_ids <- readxl::read_excel(round1_file, sheet = "Annotation", col_types = "text")$playlist_id |> normid_r()
  personal <- playlists_raw |> filter_personal_playlists() |>
    transmute(pid = normid_r(playlist_id), title) |> filter(ok_title(title), !pid %in% round1_ids) |>
    distinct(pid, .keep_all = TRUE)
  fetched <- read_played_playlist_titles(played_titles_file) |> distinct(pid, .keep_all = TRUE)
  ed <- read_csv(editorial_raw_file, col_types = cols(.default = "c")) |> transmute(pid = normid_r(id), title_ed = title) |> distinct(pid, .keep_all = TRUE)
  other <- played_playlists$other |> mutate(pid = normid_r(pid)) |>
    left_join(fetched, by = "pid") |> left_join(ed, by = "pid") |>
    mutate(stratum = case_when(is_editorial_scraped | pid %in% ed$pid ~ "editorial",
                               account_type == "user" ~ "friends",
                               !is.na(account_type) ~ "editorial"),
           title = coalesce(title_ed, title)) |>
    # automatic favourites lists, whoever the owner: not titles
    filter(!is.na(stratum), ok_title(title), !is_loved_track %in% TRUE, !title %in% favorites_playlists_titles)
  set.seed(seed)
  pps <- function(fr, n, s){
    i <- sample.int(nrow(fr), min(n, nrow(fr)), prob = fr$n_plays)
    fr[i, ] |> transmute(stratum = s, pid, title, n_plays, draw = row_number(), frame_n = nrow(fr), frame_plays = sum(fr$n_plays))
  }
  smp <- bind_rows(
    personal[sample.int(nrow(personal), min(sizes[["personal"]], nrow(personal))), ] |>
      transmute(stratum = "personal", pid, title, n_plays = NA_real_, draw = row_number(), frame_n = nrow(personal), frame_plays = NA_real_),
    pps(filter(other, stratum == "friends"), sizes[["friends"]], "friends"),
    pps(filter(other, stratum == "editorial"), sizes[["editorial"]], "editorial")) |>
    mutate(part = if_else(stratum == "editorial" & draw <= sizes[["pilot"]], "pilot", "main"))
  # order of the sheets: random, strata mixed (the coders are not told the stratum)
  smp <- smp |> mutate(.o = sample.int(n())) |> arrange(part != "pilot", .o) |>
    group_by(part) |> mutate(sheet_row = row_number()) |> ungroup() |>
    mutate(sample_id = sprintf("%s%04d", if_else(part == "pilot", "P", "V"), sheet_row)) |>
    select(sample_id, part, stratum, playlist_id = pid, title, n_plays, draw, frame_n, frame_plays)
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  write_csv(smp, dest)
  initialize_s3()$put_object(Bucket = "scoavoux", Key = key, Body = dest)
  dest
}

# Blank coding sheets, one per coder and part (pilot, main): sample_id, title, a link
# to the playlist, the 9 categories (blank = 0, 1 = yes) and a comment. Written only
# when absent (locally and on S3 under inputs/validation_sheets/blank/), so a sheet
# being filled is never overwritten. Fill a copy; upload the filled sheets under
# inputs/validation_sheets/filled/.
write_annotation_validation_sheets <- function(sample_file, coders = c("coder1", "coder2"),
                                               dir = "data/annotation/validation",
                                               folder = "records_w3/playlists_annotations_gold/inputs/validation_sheets/blank"){
  smp <- read_csv(sample_file, col_types = cols(.default = "c"))
  out <- c()
  for(p in c("pilot", "main")) for(k in coders){
    f <- file.path(dir, paste0("validation_", p, "_", k, ".xlsx"))
    if(!file.exists(f)){
      x <- smp |> filter(part == p) |> arrange(sample_id) |>
        transmute(sample_id, title, link = paste0("https://www.deezer.com/playlist/", playlist_id))
      for(cat in annotation_categories) x[[cat]] <- NA_character_
      x$comment <- NA_character_
      wb <- openxlsx::createWorkbook(); openxlsx::addWorksheet(wb, "codes")
      openxlsx::writeData(wb, "codes", x); openxlsx::freezePane(wb, "codes", firstRow = TRUE)
      openxlsx::setColWidths(wb, "codes", cols = 2, widths = 50)
      openxlsx::saveWorkbook(wb, f)
      key <- paste0(folder, "/", basename(f))
      if(nrow(list_s3_objects(key)) == 0) initialize_s3()$put_object(Bucket = "scoavoux", Key = key, Body = f)
    }
    out <- c(out, f)
  }
  out
}
