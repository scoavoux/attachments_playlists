# Double coding of the validation set by a second coder, on a subsample (notes/sample_switch_plan.md, section 7).
#
# Population: the title rows finalized by coder 1 on the given sheets (<sheet>_coder1_final.csv).
# Draw: stratified simple random sample, without replacement, in cells sheet x group, where the group comes from
# coder 1's codes (the second coder never sees it):
#   a  top, period, event, person or moment coded (the rare categories)
#   b  else mood or context coded
#   c  the rest
# The sampling rate of each group is given (rates); n per cell = round(rate * N), and pi = n / N is stored so that
# agreement can be weighted back to the whole validation set (weight 1 / pi).
# Written once, then frozen: the key file (never sent to the coder) and the blank sheet are returned as they are
# when they exist locally or on S3.
#
# Sheet of the second coder: the format of coder 1's sheets (sample_ids, title, link, the 9 categories, comment;
# blank = 0, 1 = yes; batches of 100 titles, one worksheet each; similar titles next to each other in a batch).
# All sheets are mixed, in an order of its own (the coder is not told the sample a title comes from). A title
# drawn from two sheets is one row, with the sample ids of both.
draw_double_coding_sample <- function(final_files, rates = c(a = 0.45, b = 0.30, c = 0.163), seed = 20261218,
                                      coder = "coder2", batch_size = 100,
                                      dir = "data/annotation/validation",
                                      folder = paste0(annotation_s3_folder, "/inputs/validation_sheets")){
  key_file   <- file.path(dir, "double_coding_sample.csv")
  sheet_file <- file.path(dir, paste0("validation_double_", coder, ".xlsx"))
  key_s3   <- paste0(folder, "/double/", basename(key_file))
  sheet_s3 <- paste0(folder, "/blank/", basename(sheet_file))
  if(!file.exists(key_file) && s3_exists(key_s3)) fetch_s3_file(key_s3, key_file)
  if(!file.exists(sheet_file) && s3_exists(sheet_s3)) fetch_s3_file(sheet_s3, sheet_file)
  if(file.exists(key_file) && file.exists(sheet_file)) return(c(key = key_file, sheet = sheet_file))
  if(file.exists(key_file) || file.exists(sheet_file)) stop("only one of the key file and the sheet exists: check before drawing again")

  d <- purrr::map_dfr(final_files, function(f) read_csv(f, col_types = cols(.default = "c")) |>
                        mutate(sheet = sub("^validation_(.*)_coder1_final\\.csv$", "\\1", basename(f))))
  if(anyDuplicated(d$sample_ids)) stop("sample_ids are not unique across the sheets")
  any1 <- function(v) rowSums(d[v] == "1", na.rm = TRUE) > 0
  d$group <- case_when(any1(c("top", "period", "event", "person", "moment")) ~ "a",
                       any1(c("mood", "context")) ~ "b", TRUE ~ "c")
  set.seed(seed)
  d <- d |> arrange(sheet, group, sample_ids) |> group_by(sheet, group) |>
    mutate(N_cell = n(), n_cell = round(rates[group] * N_cell), pi = n_cell / N_cell,
           drawn = row_number() %in% sample.int(n(), first(n_cell))) |> ungroup()
  key <- d |> select(sheet, sample_ids, title_norm, group, N_cell, n_cell, pi, drawn)

  # the coder's sheet: titles only, all sheets mixed
  x <- d |> filter(drawn) |> arrange(sample_ids) |> group_by(title_norm) |>
    summarise(sample_ids = paste(sample_ids, collapse = " "), title = first(title), link = first(link), .groups = "drop")
  x <- x[sample.int(nrow(x)), ] |> mutate(batch = (row_number() - 1) %/% batch_size + 1)
  x <- x |> group_by(batch) |> group_modify(~ .x[similarity_order(.x$title_norm), ]) |> ungroup()
  for(cat in annotation_categories) x[[cat]] <- NA_character_
  x$comment <- NA_character_
  key <- key |> left_join(x |> select(title_norm, sheet_row_ids = sample_ids, batch), by = "title_norm") |>
    mutate(across(c(sheet_row_ids, batch), ~ if_else(drawn, as.character(.x), NA_character_)))

  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  write_csv(key, key_file)
  wb <- openxlsx::createWorkbook()
  for(b in unique(x$batch)){
    ws <- sprintf("batch_%02d", b); openxlsx::addWorksheet(wb, ws)
    openxlsx::writeData(wb, ws, x |> filter(batch == b) |> select(sample_ids, title, link, all_of(annotation_categories), comment))
    openxlsx::freezePane(wb, ws, firstRow = TRUE); openxlsx::setColWidths(wb, ws, cols = 2, widths = 50)
  }
  openxlsx::saveWorkbook(wb, sheet_file)
  s3 <- initialize_s3()
  s3$put_object(Bucket = "scoavoux", Key = key_s3, Body = key_file)
  s3$put_object(Bucket = "scoavoux", Key = sheet_s3, Body = sheet_file)
  c(key = key_file, sheet = sheet_file)
}

# Agreement between coder 1 (finalized codes) and the second coder on the double-coded subsample.
# filled_key: S3 key of the second coder's filled sheet (NULL result while it is not there). batches: worksheets to
# read (default all; give the finished ones while the coding is going on, since a blank cell means 0).
# Each drawn title weighs 1 / pi, so that the figures estimate the agreement over the whole validation set of the
# sheets given (and not over the subsample, where the rare categories are over-represented).
# Returns one row per category and one "Mean" row: n_titles, weighted share of titles coded 1 by each coder,
# agreement, Cohen's kappa and F1 with a 95% interval (bootstrap of the titles within sheet x group cells), and
# `low` = kappa under kappa_min (default rule of the plan: nothing is dropped, the category is reported with a warning).
compute_double_coding_agreement <- function(key_file, final_files, coder = "coder2", batches = NULL, sheets = NULL,
                                            filled_key = paste0(annotation_s3_folder, "/inputs/validation_sheets/filled/validation_double_", coder, ".xlsx"),
                                            dest = "data/annotation/inputs/validation_filled", n_boot = 1000, seed = 1, kappa_min = 0.6){
  if(!s3_exists(filled_key)) { message("double coding: no filled sheet of ", coder, " on S3 yet"); return(NULL) }
  f <- fetch_s3_file(filled_key, file.path(dest, basename(filled_key)))
  c2 <- read_validation_sheet(f, batches = batches, blank_to_zero = TRUE)
  # a batch without a single code is a batch not started (a blank cell means 0 only in a batch that was coded)
  started <- c2 |> group_by(batch) |> summarise(any1 = sum(across(all_of(annotation_categories))) > 0) |> filter(any1) |> pull(batch)
  if(length(setdiff(unique(c2$batch), started)))
    message("double coding: batches without any code left out: ", paste(setdiff(unique(c2$batch), started), collapse = ", "))
  c2 <- c2 |> filter(batch %in% started) |>
    transmute(sheet_row_ids = sample_ids, across(all_of(annotation_categories), ~ as.integer(.x %in% c("1", "1.0")), .names = "c2_{.col}"))
  c1 <- purrr::map_dfr(final_files, function(g) read_csv(g, col_types = cols(.default = "c")) |>
                         mutate(sheet = sub("^validation_(.*)_coder1_final\\.csv$", "\\1", basename(g)))) |>
    transmute(sheet, sample_ids, across(all_of(annotation_categories), ~ as.integer(.x %in% "1"), .names = "c1_{.col}"))
  key <- read_csv(key_file, col_types = cols(.default = "c", pi = "d", drawn = "l")) |> filter(drawn)
  if(!is.null(sheets)) key <- filter(key, sheet %in% sheets)
  d <- key |> inner_join(c2, by = "sheet_row_ids") |> left_join(c1, by = c("sheet", "sample_ids"))
  if(anyNA(d$c1_genre)) stop("double coding: drawn titles are missing from coder 1's finalized codes")
  message(sprintf("double coding: %d of the %d drawn titles coded by %s", nrow(d), nrow(key), coder))
  if(!nrow(d)) return(NULL)
  # weight: titles of the cell in the validation set / titles of the cell coded so far (= 1 / pi once all are coded)
  d <- d |> group_by(sheet, group) |> mutate(w = as.numeric(N_cell) / n()) |> ungroup()
  one <- function(x, k){
    a <- x[[paste0("c1_", k)]]; b <- x[[paste0("c2_", k)]]; w <- x$w / sum(x$w)
    pa <- sum(w * a); pb <- sum(w * b); po <- sum(w * (a == b)); pe <- pa * pb + (1 - pa) * (1 - pb)
    c(share_coder1 = pa, share_coder2 = pb, agreement = po, kappa = if(pe == 1) NA_real_ else (po - pe) / (1 - pe),
      f1 = if(pa + pb == 0) NA_real_ else 2 * sum(w * (a & b)) / (pa + pb))
  }
  all_cats <- function(x){ m <- sapply(annotation_categories, function(k) one(x, k)); cbind(m, Mean = rowMeans(m, na.rm = TRUE)) }
  est <- all_cats(d)
  set.seed(seed)
  cells <- split(seq_len(nrow(d)), paste(d$sheet, d$group))
  boot <- replicate(n_boot, all_cats(d[unlist(lapply(cells, function(i) i[sample.int(length(i), replace = TRUE)]), use.names = FALSE), ]))
  q <- function(p) apply(boot, c(1, 2), quantile, p, na.rm = TRUE)
  lo <- q(.025); hi <- q(.975)
  npos <- c(sapply(annotation_categories, function(k) sum(d[[paste0("c1_", k)]] | d[[paste0("c2_", k)]])), Mean = NA)
  purrr::map_dfr(colnames(est), function(k)
    tibble(category = k, measure = rownames(est), value = est[, k], lo = lo[, k], hi = hi[, k],
           n_titles = n_distinct(d$sheet_row_ids), n_coded_by_either = npos[[k]])) |>
    group_by(category) |> mutate(low = value[measure == "kappa"] < kappa_min, coder = coder) |> ungroup()
}

# For misc_numbers: dc_<category>_<measure> (+ _lo, _hi for kappa)
misc_double_coding <- function(agreement){
  if(!NROW(agreement)) return(NULL)
  a <- agreement |> mutate(cat = tolower(category))
  bind_rows(
    a |> transmute(name = paste0("dc_", cat, "_", measure), value,
                   description = paste0("Double coding (second coder vs finalized codes, weighted to the validation set): ", measure, ", ", category)),
    a |> filter(measure == "kappa") |> transmute(name = paste0("dc_", cat, "_kappa_lo"), value = lo, description = paste0("Double coding: kappa, lower bound of the 95% interval, ", category)),
    a |> filter(measure == "kappa") |> transmute(name = paste0("dc_", cat, "_kappa_hi"), value = hi, description = paste0("Double coding: kappa, upper bound of the 95% interval, ", category)),
    a |> distinct(n_titles) |> transmute(name = "dc_n_titles", value = n_titles, description = "Double coding: titles coded by the second coder"))
}
