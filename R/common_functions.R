# Common functions ------
# Folders of the files written by the targets: output/<sample>/ and data/temp/<sample>/, where <sample> is the
# sample the target is computed for, or "all" for the targets computed once for all users. The targets of a sample
# are run inside with_sample(), which sets the sample for the time of the call (so the default file names of the
# functions, out_path("x.csv"), land in the sample's folder without being passed around).
current_sample <- function() getOption("playlists_sample", "all")
out_path  <- function(f) file.path("output", current_sample(), f)
temp_path <- function(f) if(nzchar(f)) file.path("data/temp", current_sample(), f) else file.path("data/temp", current_sample())
with_sample <- function(sample, expr){
  old <- options(playlists_sample = sample)
  on.exit(options(old))
  dir.create(out_path(""), recursive = TRUE, showWarnings = FALSE)
  dir.create(temp_path(""), recursive = TRUE, showWarnings = FALSE)
  expr   # evaluated here: default arguments read the sample when the function runs
}

# One line per step in output/all/timing_log.csv (output/<sample>/ for a step of a sample) (time, label, bucket, seconds to load and to run, DuckDB
# settings of the environment): to see where a server run spends its time. Never fails the caller.
log_timing <- function(label, bucket = NA, load = NA, run = NA, file = out_path("timing_log.csv")){
  try({
    dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
    row <- data.frame(time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), label = label, bucket = bucket,
                      load_s = round(load, 1), run_s = round(run, 1),
                      memory_limit = Sys.getenv("DUCKDB_MEMORY_LIMIT", NA), threads = Sys.getenv("DUCKDB_THREADS", NA))
    utils::write.table(row, file, sep = ",", row.names = FALSE, col.names = !file.exists(file), append = file.exists(file), qmethod = "double")
  }, silent = TRUE)
  invisible(NULL)
}

initialize_s3 <- function(){
  require("paws")
  s3 <- paws::s3(config = list(
    credentials = list(
      creds = list(
        access_key_id = Sys.getenv("AWS_ACCESS_KEY_ID"),
        secret_access_key = Sys.getenv("AWS_SECRET_ACCESS_KEY"),
        session_token = Sys.getenv("AWS_SESSION_TOKEN")
      )),
    endpoint = paste0("https://", Sys.getenv("AWS_S3_ENDPOINT")),
    region = Sys.getenv("AWS_DEFAULT_REGION")))

  return(s3)
}

# List objects under a prefix, following pagination (list_objects_v2 returns
# at most 1000 keys per call). Returns a tibble with Key, Size and ETag, so that
# downstream targets rerun when a file's content changes, not only its name.
list_s3_objects <- function(prefix, bucket = "scoavoux"){
  s3 <- initialize_s3()
  token <- NULL
  out <- list()
  repeat {
    args <- list(Bucket = bucket, Prefix = prefix)
    if(!is.null(token)) args$ContinuationToken <- token
    r <- do.call(s3$list_objects_v2, args)
    out <- c(out, lapply(r$Contents, function(x) tibble::tibble(Key = x$Key, Size = x$Size, ETag = x$ETag)))
    if(!isTRUE(r$IsTruncated)) break
    token <- r$NextContinuationToken
  }
  dplyr::bind_rows(out)
}

# ETags of the hand-made S3 inputs, read at every tar_make() (target s3_etags, cue always). The targets that
# download one of these files take s3_etags as an argument, so they download again when a file changes on S3
# (a changed download then reruns only what depends on it: format = "file" targets compare contents). Left out:
# the LLM answer cache and the validation predictions (fetched at every run anyway).
s3_etags_listing <- function(prefixes = c("records_w3/playlists_annotations_gold/", "records_w3/playlists_played/",
                                          "records_w3/playlists_editorial/")){
  dplyr::bind_rows(lapply(prefixes, list_s3_objects)) |>
    dplyr::filter(!grepl("llm_cache\\.sqlite$|/predictions/validation_", Key)) |>
    dplyr::select(Key, ETag) |> dplyr::arrange(Key)
}

# The rows of s3_etags for the given keys (or the keys matching a regular expression): small targets built with it
# stand between s3_etags and the downloads, so that a download reruns only when ITS files change on S3, not when
# any file under the watched prefixes does (2026-12-18).
etags_of <- function(s3_etags, keys = NULL, pattern = NULL){
  d <- if(!is.null(pattern)) s3_etags[grepl(pattern, s3_etags$Key), ] else s3_etags[s3_etags$Key %in% keys, ]
  miss <- setdiff(keys, d$Key)
  if(length(miss)) stop("not on S3: ", paste(miss, collapse = ", "))
  d
}

# TRUE if this exact key exists (a prefix listing would also match "<key>.bak" or "<key>_old").
s3_exists <- function(key, bucket = "scoavoux"){
  key %in% list_s3_objects(key, bucket)[["Key"]]
}

.duck_counter <- new.env(); .duck_counter$n <- 0L

# DuckDB connection with httpfs and an S3 secret built from the environment
# (~/.Renviron). memory_limit + temp_directory let large window/sort
# operations spill to disk instead of exhausting RAM.
duck_connect <- function(memory_limit = "2GB",
                         threads = 4L,
                         temp_directory = "data/temp/duckdb_tmp"){
  require(DBI)
  require(duckdb)
  # Machine settings (2026-12-18): when these environment variables are set (server: ~/.Renviron), they replace the
  # values of every caller, which are laptop values. DuckDB reads the machine's memory and cores, not the limits of
  # the container, so the server must set them. Not arguments of the targets: changing them reruns nothing.
  #   DUCKDB_MEMORY_LIMIT (e.g. "60GB"), DUCKDB_THREADS (e.g. "12"), DUCKDB_TEMP_DIR (e.g. "/tmp/duckdb_tmp")
  if(nzchar(Sys.getenv("DUCKDB_MEMORY_LIMIT"))) memory_limit <- Sys.getenv("DUCKDB_MEMORY_LIMIT")
  if(nzchar(Sys.getenv("DUCKDB_THREADS")))      threads <- as.integer(Sys.getenv("DUCKDB_THREADS"))
  if(nzchar(Sys.getenv("DUCKDB_TEMP_DIR")))     temp_directory <- Sys.getenv("DUCKDB_TEMP_DIR")
  # One subdirectory per connection: successive connections in the same R
  # process must not clean up each other's spill files.
  # (a counter, not sample.int(): drawing a random number would move the RNG of the caller, and its seeds)
  .duck_counter$n <- .duck_counter$n + 1L
  temp_directory <- file.path(temp_directory,
                              paste0("c", Sys.getpid(), "_", format(Sys.time(), "%H%M%OS3"), "_", .duck_counter$n))
  dir.create(temp_directory, recursive = TRUE, showWarnings = FALSE)
  # shared_home: cache the httpfs extension in ~/.duckdb instead of re-downloading it
  con <- dbConnect(duckdb::duckdb(shared_home = TRUE), bigint = "integer64")
  dbExecute(con, sprintf("SET memory_limit = '%s'", memory_limit))
  dbExecute(con, sprintf("SET threads = %d", as.integer(threads)))
  dbExecute(con, sprintf("SET temp_directory = '%s'", normalizePath(temp_directory)))
  dbExecute(con, "SET preserve_insertion_order = false")
  dbExecute(con, "INSTALL httpfs; LOAD httpfs;")
  # Values are interpolated into the statement but never printed.
  sql <- sprintf(
    "CREATE OR REPLACE SECRET s3sec (TYPE s3, KEY_ID '%s', SECRET '%s', SESSION_TOKEN '%s', ENDPOINT '%s', REGION '%s', URL_STYLE 'path')",
    Sys.getenv("AWS_ACCESS_KEY_ID"), Sys.getenv("AWS_SECRET_ACCESS_KEY"),
    Sys.getenv("AWS_SESSION_TOKEN"), Sys.getenv("AWS_S3_ENDPOINT"),
    Sys.getenv("AWS_DEFAULT_REGION", "us-east-1"))
  invisible(dbExecute(con, sql))
  con
}

# Delete the DuckDB spill folders left by R processes that no longer run (a killed or crashed run never removes its
# own, and they fill the disk). Called at the top of _targets.R and not in duck_connect(), which would rerun every
# target that uses it. Folder names start with "c<pid>_"; folders of running processes are kept.
clean_duckdb_tmp <- function(temp_directory = "data/temp/duckdb_tmp"){
  if(nzchar(Sys.getenv("DUCKDB_TEMP_DIR"))) temp_directory <- Sys.getenv("DUCKDB_TEMP_DIR")
  if(!dir.exists("/proc/self")) return(invisible(character())) # no way to tell which processes run
  d <- list.files(temp_directory, pattern = "^c[0-9]+_", full.names = TRUE)
  pid <- sub("^c([0-9]+)_.*", "\\1", basename(d))
  old <- d[!dir.exists(file.path("/proc", pid))]
  unlink(old, recursive = TRUE)
  invisible(old)
}

s3_uri <- function(key, bucket = "scoavoux"){
  paste0("s3://", bucket, "/", sub("^/", "", key))
}

# SQL list literal of S3 URIs, e.g. ['s3://...', 's3://...']
sql_file_list <- function(keys){
  paste0("[", paste0("'", s3_uri(keys), "'", collapse = ", "), "]")
}

set_ggplot_options <- function(){
  theme_set(theme_minimal(base_size = 13))
}

recode_device <- function(x){
  factor(x, levels = c("organic", "edito", "reco_algo"), labels = c("Organic", "Editorial", "Algorithmic recommendation"))
}

# Download one S3 object to a local path (for small inputs that file targets
# read locally). Returns the path, for format = "file" targets.
fetch_s3_file <- function(key, dest, bucket = "scoavoux"){
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  s3 <- initialize_s3()
  s3$download_file(Bucket = bucket, Key = key, Filename = dest)
  dest
}
