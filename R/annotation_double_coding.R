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
