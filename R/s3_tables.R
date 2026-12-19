# Large tables on S3 ------
# Tables too large for R are folders of parquet files. They are written to and read from S3 directly by DuckDB and
# never stored on the local disk (9.8 GB on the server, also used by DuckDB for its temporary files). `targets`
# cannot store a folder itself (format = "file" on S3 takes single files, and downloads them to read them), so the
# value of such a target is the address of the folder, with a fingerprint of its files as attribute: what depends on
# the table reruns when its content changes, although the address stays the same.
# The same functions accept a local folder (tests).

is_s3_dir <- function(dir) startsWith(dir, "s3://")

# "s3://bucket/a/b" -> list(bucket = "bucket", prefix = "a/b/")
split_s3_dir <- function(dir){
  x <- sub("^s3://", "", dir)
  list(bucket = sub("/.*$", "", x), prefix = paste0(sub("/+$", "", sub("^[^/]+/", "", x)), "/"))
}

# Delete the files of a table before writing it again (a leftover file would be read as part of the table).
# On S3, only under a "/tables/" folder: nothing else can be deleted by mistake.
clear_table <- function(dir){
  dir <- as.character(dir)
  if(!is_s3_dir(dir)){
    unlink(dir, recursive = TRUE)
    dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    return(invisible(dir))
  }
  d <- split_s3_dir(dir)
  if(!grepl("/tables/[^/]+/", d$prefix)) stop("Not a table folder, nothing deleted: ", dir)
  s3 <- initialize_s3()
  for(k in list_s3_objects(d$prefix, d$bucket)[["Key"]]) s3$delete_object(Bucket = d$bucket, Key = k)
  invisible(dir)
}

# Value of the target: the address, with the fingerprint of the files
table_ref <- function(dir){
  dir <- as.character(dir)
  if(is_s3_dir(dir)){
    d <- split_s3_dir(dir)
    f <- list_s3_objects(d$prefix, d$bucket)
    if(!nrow(f)) stop("No file in ", dir)
    f <- dplyr::arrange(f, Key)
    id <- paste(f$Key, f$ETag)
  } else {
    f <- sort(list.files(dir, recursive = TRUE, full.names = TRUE))
    if(!length(f)) stop("No file in ", dir)
    id <- paste(f, tools::md5sum(f))
  }
  structure(dir, fingerprint = rlang::hash(id))
}

# Connection settings for long reads and writes on S3. DuckDB keeps one upload buffer per open file, sized for the
# largest file allowed (800 GB by default, i.e. 80 MB per buffer): 20 GB is ample and keeps the buffers small.
set_s3_options <- function(con){
  DBI::dbExecute(con, "SET http_timeout = 60000; SET http_retries = 5;")
  DBI::dbExecute(con, "SET s3_uploader_max_filesize = '20GB';")
  invisible(con)
}

# Stream extract ------
# Plays of the sample users (listened, songs, 2018+), with the detailed context and the context id (normalised
# string). One DuckDB pass over each of the 19 raw files on S3. Layout:
#   users.parquet                          hashed_id, uid (integer, unique over the extract), bucket
#   plays/part_XX/bucket=B/data_N.parquet  plays of the users of bucket B found in raw file XX
# The analyses go through the users bucket by bucket (fr_bucket_loop()), and read only the files of that bucket.
# (Until 2026-12-13: two local extracts, 3.1 + 3.8 GB, the first a subset of the columns of the second.)
# 64 buckets since 2026-12-19 (32 before): the extract now holds the users of the three samples, about twice as many.
# The analyses read the bucket list from users.parquet (streams_buckets()), so nothing else depends on the number.
make_streams_file <- function(streaming_data_files, users, streams_schema, stream_context_cols, dir,
                              n_buckets = 64L, max_attempts = 3, uri = s3_uri){
  colmap <- resolve_stream_context_cols(streams_schema, stream_context_cols)
  keys <- streaming_data_files$Key
  miss <- setdiff(keys, colmap$key)
  if(length(miss)) stop("streams_schema does not cover: ", paste(miss, collapse = ", "), " (rerun streams_schema)")
  message("Stream context columns used:\n",
          paste(utils::capture.output(print(dplyr::count(colmap, detail, id))), collapse = "\n"))
  ids <- sort(unique(users$hashed_id), method = "radix")
  u <- tibble::tibble(hashed_id = ids, uid = seq_along(ids), bucket = seq_along(ids) %% as.integer(n_buckets))
  # one connection per attempt: a query over all files was seen to hang on a stalled S3 connection
  run <- function(sql, part = NULL){
    con <- duck_connect(threads = 2L)
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
    set_s3_options(con)
    duckdb::duckdb_register(con, "u_r", u)
    DBI::dbExecute(con, "CREATE TEMP TABLE u AS SELECT * FROM u_r")
    DBI::dbExecute(con, sql)
  }
  clear_table(dir)
  run(sprintf("COPY u TO '%s/users.parquet' (FORMAT parquet, COMPRESSION zstd)", dir))
  for(i in seq_along(keys)){
    cm <- colmap[colmap$key == keys[i], ]
    is_long <- stringr::str_detect(keys[i], "streams_long")
    out <- sprintf("%s/plays/part_%02d", dir, i)
    # 1514764800 = 2018-01-01 00:00:00 UTC, i.e. year(as_datetime(ts_listen)) > 2017
    sql <- sprintf("
      COPY (
        SELECT u.bucket, r.hashed_id, r.ts_listen, %s, r.click_loved, CAST(r.context_4 AS VARCHAR) AS context_4,
          CAST(r.\"%s\" AS VARCHAR) AS context_detail,
          coalesce(CAST(TRY_CAST(r.\"%s\" AS BIGINT) AS VARCHAR), CAST(r.\"%s\" AS VARCHAR)) AS context_id
        FROM read_parquet('%s') r JOIN u USING (hashed_id)
        WHERE r.is_listened = 1 AND r.ts_listen >= 1514764800 %s
      ) TO '%s' (FORMAT parquet, COMPRESSION zstd, PARTITION_BY (bucket))",
      ifelse(is_long, "r.song_id", "r.media_id AS song_id"), cm$detail, cm$id, cm$id,
      uri(keys[i]), ifelse(is_long, "", "AND r.media_type = 'song'"), out)
    for(attempt in seq_len(max_attempts)){
      # files of a failed attempt must not stay: they would be counted twice
      ok <- tryCatch({ clear_table(out); run(sql); TRUE },
                     error = function(e){ message("Attempt ", attempt, " failed for ", keys[i], ": ", conditionMessage(e)); FALSE })
      if(ok) break
      if(attempt == max_attempts) stop("Could not extract ", keys[i])
    }
  }
  table_ref(dir)
}

# SQL: the plays (all, or add WHERE bucket = B to read only the files of one bucket), and the users
streams_plays_sql <- function(dir) sprintf("read_parquet('%s/plays/*/*/*.parquet', hive_partitioning = true)", dir)
streams_users_sql <- function(dir) sprintf("read_parquet('%s/users.parquet')", dir)
streams_buckets <- function(con, dir){
  DBI::dbGetQuery(con, sprintf("SELECT DISTINCT CAST(bucket AS INTEGER) AS b FROM %s ORDER BY b", streams_users_sql(dir)))$b
}

# hashed_id, uid and bucket of the users of the extract
read_stream_users <- function(streams_file){
  con <- duck_connect(); on.exit(DBI::dbDisconnect(con, shutdown = TRUE)); set_s3_options(con)
  tibble::as_tibble(DBI::dbGetQuery(con, sprintf("SELECT hashed_id, CAST(uid AS INTEGER) AS uid, CAST(bucket AS INTEGER) AS bucket FROM %s",
                                                 streams_users_sql(streams_file))))
}

# Favourites of the sample users ------
# One row per user and song of the favourites table (the reference source of the likes, decided 2026-12-18 after
# check_fav_sources(): the Favourites playlist holds the same songs to 99.4% and only gives the order).
# The raw table repeats some rows; song ids are whole numbers below 2^53 (checked here), so a double is exact.
make_favourite_songs <- function(favorites){
  x <- favorites %>% filter(item_type == "song") %>% transmute(hashed_id, song_id = suppressWarnings(as.numeric(as.character(item_id))))
  bad <- is.na(x$song_id) | x$song_id != round(x$song_id) | abs(x$song_id) >= 2^53
  if(mean(bad) > .001) stop(sprintf("favourites: %d song ids of %d are not whole numbers below 2^53", sum(bad), nrow(x)))
  if(any(bad)) message(sprintf("favourites: %d rows dropped (song id not a whole number below 2^53)", sum(bad)))
  distinct(x[!bad, ])
}

# Plays that are not counted as listened ------
# The stream extract keeps the plays counted as listened (is_listened = 1). The like button also works on the
# other plays (every row whose is_listened is not 1; most likely plays cut short): 28% of the like clicks are on them (check_nonlistened_plays(),
# 2026-12-18). This second extract keeps, for the like analyses only, the non-listened plays (songs, 2018+) that
#  - carry a like click, or
#  - are plays of a song of the user's favourites.
# Same columns and same layout as the stream extract (plays/part_XX/bucket=B/...), same users and buckets (read
# from the users file of the stream extract, so that a bucket holds the same users in both).
# Play counts and dates of first play elsewhere stay on listened plays: nothing else reads this table.
make_nonlistened_file <- function(streaming_data_files, streams_file, favourite_songs, streams_schema, stream_context_cols,
                                  dir, max_attempts = 3, uri = s3_uri){
  colmap <- resolve_stream_context_cols(streams_schema, stream_context_cols)
  keys <- streaming_data_files$Key
  miss <- setdiff(keys, colmap$key)
  if(length(miss)) stop("streams_schema does not cover: ", paste(miss, collapse = ", "), " (rerun streams_schema)")
  run <- function(sql){
    con <- duck_connect(memory_limit = "1500MB", threads = 2L)
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
    set_s3_options(con)
    DBI::dbExecute(con, sprintf("CREATE TEMP TABLE u AS SELECT hashed_id, CAST(uid AS INTEGER) AS uid, bucket FROM %s",
                                streams_users_sql(streams_file)))
    duckdb::duckdb_register(con, "fav_r", favourite_songs)
    DBI::dbExecute(con, "CREATE TEMP TABLE fav AS
      SELECT DISTINCT u.uid, CAST(f.song_id AS BIGINT) AS song_id FROM fav_r f JOIN u USING (hashed_id)")
    duckdb::duckdb_unregister(con, "fav_r")
    DBI::dbExecute(con, sql)
  }
  clear_table(dir)
  for(i in seq_along(keys)){
    cm <- colmap[colmap$key == keys[i], ]
    is_long <- stringr::str_detect(keys[i], "streams_long")
    song <- ifelse(is_long, "r.song_id", "r.media_id")
    out <- sprintf("%s/plays/part_%02d", dir, i)
    sql <- sprintf("
      COPY (
        SELECT u.bucket, r.hashed_id, r.ts_listen, %1$s AS song_id, r.click_loved, CAST(r.context_4 AS VARCHAR) AS context_4,
          CAST(r.\"%2$s\" AS VARCHAR) AS context_detail,
          coalesce(CAST(TRY_CAST(r.\"%3$s\" AS BIGINT) AS VARCHAR), CAST(r.\"%3$s\" AS VARCHAR)) AS context_id
        FROM read_parquet('%4$s') r JOIN u USING (hashed_id)
        LEFT JOIN fav f ON f.uid = u.uid AND f.song_id = TRY_CAST(%1$s AS BIGINT)
        WHERE r.is_listened IS DISTINCT FROM 1 AND %1$s IS NOT NULL AND r.ts_listen >= 1514764800 %5$s
          AND (r.click_loved = 1 OR f.song_id IS NOT NULL)
      ) TO '%6$s' (FORMAT parquet, COMPRESSION zstd, PARTITION_BY (bucket))",
      song, cm$detail, cm$id, uri(keys[i]), ifelse(is_long, "", "AND r.media_type = 'song'"), out)
    for(attempt in seq_len(max_attempts)){
      ok <- tryCatch({ clear_table(out); run(sql); TRUE },
                     error = function(e){ message("Attempt ", attempt, " failed for ", keys[i], ": ", conditionMessage(e)); FALSE })
      if(ok) break
      if(attempt == max_attempts) stop("Could not extract ", keys[i])
    }
  }
  table_ref(dir)
}
