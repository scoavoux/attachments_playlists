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
  if(s3_exists(key)) return(fetch_s3_file(key, dest))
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
  smp <- read_csv(sample_file, col_types = cols(.default = "c"))
  # first sample: sheets from part and stratum; round-2 sample: its own sheet column
  if(!"sheet" %in% names(smp)) smp <- smp |>
    mutate(sheet = case_when(part == "pilot" ~ "pilot", stratum == "personal" ~ "personal", TRUE ~ "others"))
  smp <- smp |> mutate(title_norm = norm_title(title))
  out <- c()
  for(p in unique(smp$sheet)){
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
        if(!s3_exists(key)) initialize_s3()$put_object(Bucket = "scoavoux", Key = key, Body = f)
      }
      out <- c(out, f)
    }
  }
  out
}

# Filled validation sheet -> one row per title row (title_norm, sample_ids, title, link, comment, batch, the 9
# categories). Samuel codes the 1s only: blanks stay NA unless blank_to_zero (an unfinished batch is all blank).
# batches: worksheet names to read (default all).
# A category cell holds 1, 0 or nothing. Anything else (a space, "?", a note typed in the wrong column) used to be
# read as 1 without a word: it now stops, with the batches and columns concerned (Gemini review 2026-12-20, F4).
read_validation_sheet <- function(f, batches = NULL, blank_to_zero = FALSE){
  sh <- readxl::excel_sheets(f); if(!is.null(batches)) sh <- intersect(sh, batches)
  d <- purrr::map(sh, ~ readxl::read_excel(f, sheet = .x, col_types = "text") |> mutate(batch = .x)) |>
    bind_rows() |>
    mutate(across(all_of(annotation_categories), ~ na_if(str_trim(.x), "")))
  bad <- d |> select(batch, all_of(annotation_categories)) |>
    pivot_longer(-batch, names_to = "category", values_to = "v") |>
    filter(!is.na(v), !v %in% c("0", "1", "0.0", "1.0")) |> count(batch, category)
  if(nrow(bad)) stop(basename(f), ": category cells that are not 1, 0 or blank (", sum(bad$n), " cells): ",
                     paste0(bad$batch, " ", bad$category, " (", bad$n, ")", collapse = ", "))
  d |> mutate(across(all_of(annotation_categories),
                     ~ if(blank_to_zero) as.integer(coalesce(.x, "0") %in% c("1", "1.0")) else
                         if_else(is.na(.x), NA_integer_, as.integer(.x %in% c("1", "1.0")))),
              title_norm = norm_title(title))
}

# Batches Samuel has declared done -> final codes, blanks turned to 0. Run only on his word that the batches are
# finished. Writes <sheet>_final.csv next to the sheet (merged with batches finalized earlier; the batches given
# replace their earlier version) and uploads it to S3 inputs/validation_sheets/final/. Returns the sanity check: the
# rows with no 1 at all, to read and confirm they are unclassifiable rather than skipped.
finalize_validation_sheet <- function(filled_file, batches = NULL, upload = TRUE){
  d <- read_validation_sheet(filled_file, batches, blank_to_zero = TRUE) |>
    mutate(finalized = as.character(Sys.Date()))
  out <- sub("\\.xlsx$", "_final.csv", filled_file)
  key <- paste0(annotation_s3_folder, "/inputs/validation_sheets/final/", basename(out))
  # Batches finalized earlier: the copy on S3 is the reference (the pipeline reads it), the local one may be older
  # (batches finalized on another machine) or newer (finalized with upload = FALSE). Both are read; a batch they
  # code differently stops, unless it is one of the batches finalized now (Gemini review 2026-12-20, F11).
  read_final <- function(x) read_csv(x, col_types = cols(.default = "c")) |> mutate(across(all_of(annotation_categories), as.integer))
  prev <- if(file.exists(out)) read_final(out) |> filter(!batch %in% d$batch) else NULL
  if(s3_exists(key)){
    remote <- read_final(fetch_s3_file(key, tempfile(fileext = ".csv"))) |> filter(!batch %in% d$batch)
    if(!is.null(prev)){
      cmp <- function(x) x |> select(batch, sample_ids, all_of(annotation_categories)) |> arrange(batch, sample_ids)
      both <- intersect(prev$batch, remote$batch)
      if(!isTRUE(all.equal(cmp(filter(prev, batch %in% both)), cmp(filter(remote, batch %in% both)), check.attributes = FALSE)))
        stop(basename(out), ": the local file and the one on S3 code a batch finalized earlier differently (",
             paste(both, collapse = ", "), "): settle which is right before finalizing another batch")
      prev <- bind_rows(prev, filter(remote, !batch %in% prev$batch))
    } else prev <- remote
  }
  if(!is.null(prev)) d <- bind_rows(prev, d)
  d <- arrange(d, batch)
  write_csv(d, out)
  if(upload) initialize_s3()$put_object(Bucket = "scoavoux", Body = out, Key = key)
  message(basename(out), ": ", nrow(d), " titles, batches ", paste(unique(d$batch), collapse = ", "))
  d |> filter(batch %in% (if(is.null(batches)) unique(d$batch) else batches), rowSums(pick(all_of(annotation_categories))) == 0) |>
    select(batch, sample_ids, title, link, comment)
}

# Character-trigram Jaccard similarity between two sets of titles (sparse; rows = a, cols = b)
trigram_similarity <- function(a, b){
  grams <- function(x) purrr::map(paste0(" ", x, " "), ~ unique(substring(.x, 1:max(1, nchar(.x) - 2), 3:max(3, nchar(.x)))))
  ga <- grams(a); gb <- grams(b); voc <- unique(c(unlist(ga), unlist(gb)))
  inc <- function(g) Matrix::sparseMatrix(i = rep(seq_along(g), lengths(g)), j = match(unlist(g), voc), x = 1,
                                          dims = c(length(g), length(voc)))
  A <- inc(ga); B <- inc(gb)
  inter <- as.matrix(Matrix::tcrossprod(A, B))
  inter / (outer(lengths(ga), lengths(gb), "+") - inter)
}

# Strictness check of a filled sheet, before any model runs on it (notes/validation_plan.md, step 2).
# Flags, one row per title x category:
#   rule       the rules of R/annotation_decisions.R change the hand code (applied anyway at the gold build)
#   explicit   the code contradicts an explicit-word rule (mood or top word coded 0): would be left out of scoring
#   neighbour  the code differs from the majority code of at least 2 similar titles of the search gold (Jaccard >= sim)
#   none       no category at all (unclassifiable)
# Uses hand codes and titles only, never a model.
check_validation_strictness <- function(filled_file, batches = NULL, search_file = "data/annotation/eval_search.csv", sim = 0.5, k = 5){
  cats <- annotation_categories
  d <- read_validation_sheet(filled_file, batches, blank_to_zero = TRUE) |> distinct(title_norm, .keep_all = TRUE)
  no_corr <- tibble(title_norm = character(), category = character(), value = integer(), reason = character())
  ruled <- apply_decisions(d, no_corr)
  long <- function(x, v) x |> select(title_norm, all_of(cats)) |> pivot_longer(-title_norm, names_to = "category", values_to = v)
  rule <- inner_join(long(d, "code"), long(ruled, "after"), by = c("title_norm", "category")) |>
    filter(code != after) |> transmute(title_norm, category, flag = "rule", code, detail = paste("rule sets", after))
  m <- contested_masks(ruled)
  explicit <- bind_rows(tibble(title_norm = ruled$title_norm[m$mood], category = "mood"),
                        tibble(title_norm = ruled$title_norm[m$top], category = "top")) |>
    mutate(flag = "explicit", code = 0L, detail = "explicit mood/top word coded 0")
  g <- read_csv(search_file, show_col_types = FALSE)
  S <- trigram_similarity(d$title_norm, g$title_norm)
  neigh <- purrr::map_dfr(seq_len(nrow(d)), function(i){
    j <- head(order(-S[i, ]), k); j <- j[S[i, j] >= sim & g$title_norm[j] != d$title_norm[i]]
    if(length(j) < 2) return(NULL)
    purrr::map_dfr(cats, function(c){
      v <- g[[c]][j]; v <- v[!is.na(v)]; if(length(v) < 2) return(NULL)
      maj <- as.integer(mean(v) > .5)
      if(is.na(ruled[[c]][i]) || mean(v) == .5 || ruled[[c]][i] == maj) return(NULL)
      tibble(title_norm = d$title_norm[i], category = c, flag = "neighbour", code = ruled[[c]][i],
             detail = paste0(sum(v == maj), "/", length(v), " similar coded ", maj, ": ",
                             paste(g$title[j], collapse = " | ")))
    })
  })
  none <- ruled |> filter(rowSums(pick(all_of(cats))) == 0) |>
    transmute(title_norm, category = NA_character_, flag = "none", code = 0L, detail = "no category")
  bind_rows(rule, explicit, neigh, none) |>
    left_join(d |> select(title_norm, title, sample_ids, batch, comment), by = "title_norm") |>
    select(batch, sample_ids, title, category, flag, code, detail, comment) |> arrange(batch, title, category)
}

# Tracklist artists of the personal validation playlists (the prompt shows each playlist's 5 most frequent
# artists, as for round 1): playlist_id, pos (track order), artist (main artist name, "" when unknown). Read once
# with DuckDB from the playlists parquet and the song and artist item tables, then frozen on S3 (key). Friends' and
# editorial playlists are not in the playlists parquet: no artists for them yet.
fetch_validation_tracks <- function(sample_file, key = paste0(annotation_s3_folder, "/inputs/validation_tracks.csv"),
                                    dest = "data/annotation/validation/validation_tracks.csv",
                                    sources = genre_sources, memory_limit = "1500MB", threads = 2L){
  if(s3_exists(key)) return(fetch_s3_file(key, dest))
  ids <- read_csv(sample_file, col_types = cols(.default = "c")) |> filter(stratum == "personal") |>
    distinct(playlist_id = as.numeric(playlist_id))
  con <- duck_connect(memory_limit = memory_limit, threads = threads)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  duckdb::duckdb_register(con, "ids", ids)
  q <- sprintf("
    WITH pt AS (
      SELECT p.playlist_id, u.pos, u.song_id FROM read_parquet('%s') p
      SEMI JOIN ids ON p.playlist_id = ids.playlist_id,
      LATERAL (SELECT generate_subscripts(p.tracks.list, 1) AS pos, unnest(p.tracks.list).element AS song_id) u),
    sn AS (SELECT song_id, any_value(artist_id) AS artist_id FROM read_parquet('%s') WHERE song_id IN (SELECT song_id FROM pt) GROUP BY song_id),
    so AS (SELECT CAST(song_id AS BIGINT) AS song_id, any_value(CAST(artist_id AS BIGINT)) AS artist_id FROM read_parquet('%s')
           WHERE TRY_CAST(song_id AS BIGINT) IN (SELECT song_id FROM pt) GROUP BY 1),
    ar AS (SELECT artist_id, any_value(name) AS name FROM read_parquet('%s') GROUP BY artist_id)
    SELECT pt.playlist_id, pt.pos, coalesce(ar.name, '') AS artist
    FROM pt LEFT JOIN sn USING (song_id) LEFT JOIN so ON pt.song_id = so.song_id
    LEFT JOIN ar ON ar.artist_id = coalesce(sn.artist_id, so.artist_id)
    ORDER BY pt.playlist_id, pt.pos",
    s3_uri(playlists_key), s3_uri(sources$songs_new), s3_uri(sources$songs_old), s3_uri(sources$artists_items))
  tr <- DBI::dbGetQuery(con, q) |> mutate(playlist_id = format(playlist_id, scientific = FALSE, trim = TRUE))
  dir.create(dirname(dest), showWarnings = FALSE, recursive = TRUE)
  write_csv(tr, dest)
  initialize_s3()$put_object(Bucket = "scoavoux", Key = key, Body = dest)
  dest
}

# Validation eval set of one sheet (eval_validation_<sheet>.csv, the format of eval_search.csv): the finalized
# titles of <sheet>_final.csv, rules of R/annotation_decisions.R applied (no single-title corrections) and codes
# contradicting the explicit-word rules left out (NA), as in the gold; artists = the 5 most frequent artists of the
# title's first sample playlist ("[]" when unknown); source = sheet; id = rank of title_norm in code-point order.
# The round-2 sample (draw_annotation_validation_round2()) carries the artists itself: tracks_file is then ignored.
write_validation_eval_set <- function(final_file, tracks_file, sample_file, sheet, dir = "data/annotation"){
  smp <- read_csv(sample_file, col_types = cols(.default = "c"))
  top5 <- function(a){
    a <- a[!is.na(a) & a != ""]; if(!length(a)) return("[]")
    n <- table(factor(a, levels = unique(a)))
    a <- names(n)[order(-as.integer(n), seq_along(n), method = "radix")][seq_len(min(5, length(n)))]
    paste0("[", paste(vapply(a, function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE)), ""), collapse = ", "), "]")
  }
  art <- if("artists" %in% names(smp)) distinct(smp, playlist_id, artists) else
    read_csv(tracks_file, col_types = "cic") |> arrange(playlist_id, pos) |> group_by(playlist_id) |>
      summarise(artists = top5(artist), .groups = "drop")
  smp <- select(smp, -any_of("artists"))
  no_corr <- tibble(title_norm = character(), category = character(), value = integer(), reason = character())
  d <- read_csv(final_file, col_types = cols(.default = "c")) |>
    mutate(across(all_of(annotation_categories), as.integer), title = str_trim(title), title_norm = norm_title(title)) |>
    distinct(title_norm, .keep_all = TRUE) |>
    apply_decisions(no_corr) |> set_contested() |>
    mutate(sample_id = str_extract(str_trim(sample_ids), "^\\S+")) |>
    left_join(smp |> select(sample_id, playlist_id), by = "sample_id") |>
    left_join(art, by = "playlist_id") |>
    mutate(artists = coalesce(artists, "[]"), source = sheet)
  d <- d[order(d$title_norm, method = "radix"), ] |> mutate(id = row_number()) |>
    select(id, title, title_norm, source, artists, all_of(annotation_categories))
  f <- file.path(dir, paste0("eval_validation_", sheet, ".csv"))
  write_csv(d, f, na = "")
  f
}

# Finalized codes of the given sheets, fetched from S3 (inputs/validation_sheets/final/, written by
# finalize_validation_sheet()); named by sheet. Missing sheets (not finalized yet) are skipped.
fetch_validation_final <- function(sheets, coder = "coder1", dest = "data/annotation/inputs/validation_final"){
  keys <- paste0(annotation_s3_folder, "/inputs/validation_sheets/final/validation_", sheets, "_", coder, "_final.csv")
  ok <- vapply(keys, function(k) s3_exists(k), TRUE)
  f <- vapply(keys[ok], function(k) fetch_s3_file(k, file.path(dest, basename(k))), "")
  setNames(unname(f), sheets[ok])
}
