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

# Order of a set of titles that puts similar titles next to each other: a greedy
# chain on character-trigram Jaccard similarity, starting from the first title in
# alphabetical order. Uses the titles only (never a model).
similarity_order <- function(t){
  n <- length(t); if(n <= 2) return(seq_len(n))
  g <- purrr::map(t, function(x){ x <- paste0(" ", x, " "); if(nchar(x) < 3) x else unique(substring(x, 1:(nchar(x) - 2), 3:nchar(x))) })
  J <- outer(seq_len(n), seq_len(n), Vectorize(function(i, j) length(intersect(g[[i]], g[[j]])) / length(union(g[[i]], g[[j]]))))
  o <- order(t, method = "radix")[1]; left <- setdiff(seq_len(n), o)
  while(length(left)){ nx <- left[which.max(J[tail(o, 1), left])]; o <- c(o, nx); left <- setdiff(left, nx) }
  o
}

# Blank coding sheets, one file per coder and part:
#   pilot     the 50 editorial pilot titles
#   personal  the personal stratum (coded first: the go/no-go checkpoint)
#   others    friends' and editorial titles
# One row per distinct title (title_norm) of the part, with the sample ids of its
# playlists and a link to the first one; the 9 categories (blank = 0, 1 = yes) and a
# comment. Titles are put at random in batches of 100 (one worksheet each), so the
# first batches are a random subset (the checkpoint at 500 personal titles is batches
# 1-5); within a batch, similar titles are next to each other. Written only when
# absent (locally and on S3 under inputs/validation_sheets/blank/), so a sheet being
# filled is never overwritten. Fill a copy; upload the filled sheets under
# inputs/validation_sheets/filled/.
write_annotation_validation_sheets <- function(sample_file, coders = c("coder1", "coder2"), batch_size = 100, seed = 1,
                                               dir = "data/annotation/validation",
                                               folder = "records_w3/playlists_annotations_gold/inputs/validation_sheets/blank"){
  smp <- read_csv(sample_file, col_types = cols(.default = "c")) |>
    mutate(sheet = case_when(part == "pilot" ~ "pilot", stratum == "personal" ~ "personal", TRUE ~ "others"),
           title_norm = norm_title(title))
  out <- c()
  for(p in c("pilot", "personal", "others")){
    x <- smp |> filter(sheet == p) |> arrange(sample_id) |> group_by(title_norm) |>
      summarise(sample_ids = paste(sample_id, collapse = " "), title = str_trim(first(title)),
                link = paste0("https://www.deezer.com/playlist/", first(playlist_id)), .groups = "drop")
    set.seed(seed)
    x <- x[sample.int(nrow(x)), ] |> mutate(batch = (row_number() - 1) %/% batch_size + 1)
    x <- x |> group_by(batch) |> group_modify(~ .x[similarity_order(.x$title_norm), ]) |> ungroup()
    for(cat in annotation_categories) x[[cat]] <- NA_character_
    x$comment <- NA_character_
    for(k in coders){
      f <- file.path(dir, paste0("validation_", p, "_", k, ".xlsx"))
      if(!file.exists(f)){
        wb <- openxlsx::createWorkbook()
        for(b in unique(x$batch)){
          ws <- sprintf("batch_%02d", b); openxlsx::addWorksheet(wb, ws)
          openxlsx::writeData(wb, ws, x |> filter(batch == b) |> select(-batch, -title_norm))
          openxlsx::freezePane(wb, ws, firstRow = TRUE); openxlsx::setColWidths(wb, ws, cols = 2, widths = 50)
        }
        openxlsx::saveWorkbook(wb, f)
        key <- paste0(folder, "/", basename(f))
        if(nrow(list_s3_objects(key)) == 0) initialize_s3()$put_object(Bucket = "scoavoux", Key = key, Body = f)
      }
      out <- c(out, f)
    }
  }
  out
}
