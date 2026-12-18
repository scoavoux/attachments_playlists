# Production labels of the playlist titles (decision 2026-12-15, notes/validation_plan.md): Mistral Large 4, prompt
# v9, 10 similar hand-coded titles as examples, effort low (strategy large_v9), run once through Mistral's batch API
# on 2026-12-16 (playlist_annotation/mistral_batch.py) over the production input (annotation_production_input:
# the control group's own playlists and the user and editorial playlists they played from). They replace the
# GPT-5.1 labels (records_w3/playlists_annotations/full_<category>.csv, joined by title).

# One folder per batch run under production/ (the control group's run of 2026-12-16, then one per later run on the
# titles not labelled yet: target annotation_todo_file). Every pred_merged.json found there is read (2026-12-18).
annotation_production_pattern <- "^records_w3/playlists_annotations_gold/production/mistral_large_v9_batch[^/]*/pred_merged\\.json$"

fetch_production_pred_files <- function(etags, dest = "data/annotation/production"){
  if(!nrow(etags)) stop("no production labels on S3 (", annotation_production_pattern, ")")
  purrr::map_chr(etags$Key[order(basename(dirname(etags$Key)), etags$Key, method = "radix")], function(k) fetch_s3_file(k, file.path(dest, paste0("pred_", basename(dirname(k)), ".json"))))
}

# {"pl<playlist id>": [categories] or null} -> one row per playlist: playlist_id, an_<category> (0/1; NA for a title
# the batch did not answer). Every category of type_order gets a column, even one the model never gave.
# Several files (batch runs): a playlist answered in several keeps its first answer, in the order of the files
# (same model, prompt and examples: a later run only fills the playlists not answered before).
read_production_labels <- function(pred_files){
  p <- list()
  for(f in pred_files){
    q <- jsonlite::fromJSON(f, simplifyVector = FALSE)
    if(!length(q)) stop("no production label in ", f)
    new <- setdiff(names(q), names(p)); redo <- intersect(names(q), names(p))
    redo <- redo[purrr::map_lgl(p[redo], is.null)]                 # not answered before, maybe answered now
    p[c(new, redo)] <- q[c(new, redo)]                             # (a null answer keeps its id, with NULL)
  }
  ids <- names(p)
  if(is.null(ids) || anyNA(ids) || !all(startsWith(ids, "pl")) || any(!nzchar(sub("^pl", "", ids))))
    stop("production ids must be 'pl<playlist id>'")
  bad <- purrr::map_lgl(unname(p), ~ !is.null(.x) && (!is.list(.x) || !is.null(names(.x)) ||
                          !all(purrr::map_lgl(.x, function(v) is.character(v) && length(v) == 1L && !is.na(v)))))
  if(any(bad)) stop(sum(bad), " production entries are not null or an array of category names")
  lab <- purrr::map(unname(p), ~ if(is.null(.x)) NULL else unlist(.x))
  unknown <- setdiff(unique(unlist(lab)), type_order)
  if(length(unknown)) stop("unknown categories in the production labels: ", paste(unknown, collapse = ", "))
  answered <- !purrr::map_lgl(unname(p), is.null)
  out <- tibble(playlist_id = normid_r(sub("^pl", "", ids)))
  for(k in sort(type_order)) out[[paste0("an_", k)]] <- ifelse(answered, as.integer(purrr::map_lgl(lab, ~ k %in% .x)), NA_integer_)
  if(anyDuplicated(out$playlist_id)) stop("duplicated playlist ids in the production labels")
  out
}

# Playlists of this sample's production input that have no label yet (not sent to a batch, or not answered): the
# input of the next batch run (playlist_annotation/mistral_batch.py prepare <this file> <new folder under
# production/>; upload the folder's pred_merged.json to S3 under production/mistral_large_v9_batch_<name>/).
# Same columns as the production input. The count is printed and returned as an attribute of nothing: see the file.
write_annotation_todo <- function(production_input_file, production_labels, dest){
  an_cols <- setdiff(names(production_labels), "playlist_id")
  inp <- read_csv(production_input_file, col_types = cols(.default = "c"))
  done <- production_labels$playlist_id[!is.na(production_labels[[an_cols[1]]])]
  todo <- inp |> filter(!normid_r(playlist_id) %in% done)
  message(sprintf("annotation: %d of the %d playlists of the input have no label yet (%s); %d distinct titles",
                  nrow(todo), nrow(inp), paste(names(table(todo$stratum)), table(todo$stratum), sep = " ", collapse = ", "),
                  n_distinct(todo$title_norm)))
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  write_csv(todo, dest, na = "")
  dest
}
