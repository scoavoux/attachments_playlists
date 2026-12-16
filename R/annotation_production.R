# Production labels of the playlist titles (decision 2026-12-15, notes/validation_plan.md): Mistral Large 4, prompt
# v9, 10 similar hand-coded titles as examples, effort low (strategy large_v9), run once through Mistral's batch API
# on 2026-12-16 (playlist_annotation/mistral_batch.py) over the production input (annotation_production_input:
# the control group's own playlists and the user and editorial playlists they played from). They replace the
# GPT-5.1 labels (records_w3/playlists_annotations/full_<category>.csv, joined by title).

annotation_production_key <- "records_w3/playlists_annotations_gold/production/mistral_large_v9_batch/pred_merged.json"  # under annotation_s3_folder

# {"pl<playlist id>": [categories] or null} -> one row per playlist: playlist_id, an_<category> (0/1; NA for a title
# the batch did not answer). Every category of type_order gets a column, even one the model never gave.
read_production_labels <- function(pred_file){
  p <- jsonlite::fromJSON(pred_file, simplifyVector = FALSE)
  if(!length(p)) stop("no production label in ", pred_file)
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
