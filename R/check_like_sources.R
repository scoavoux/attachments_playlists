# Checks before the like routes refactoring (stage 0 of notes/like_routes_plan.md, 2026-12-18) ------
#
# Three checks, counts only (no song or user id leaves DuckDB):
#  1. check_fav_sources()      : the favourites table against the Favourites playlist of the playlists file;
#  2. check_click_sources()    : the songs with a like click against both sources (are they still there? does a
#                                size cap cut the old or the new end?);
#  3. check_nonlistened_plays(): plays not counted as listened in the raw stream files (the extract drops them):
#                                how many like clicks and how many favourites do they hide?
# Prior (2026-12-18): the favourites table is the reference source; the playlist gives the order of the likes.

like_sources_big_id <- 9007199254740992 # 2^53: above, an id read as a double in R is not exact

# intid(x): the id as a BIGINT, NULL if it is not a whole number (TRY_CAST alone would round 12.4 to 12)
like_sources_intid_macro <- function(con) DBI::dbExecute(con, "CREATE OR REPLACE TEMP MACRO intid(x) AS
  CASE WHEN TRY_CAST(x AS DOUBLE) = floor(TRY_CAST(x AS DOUBLE)) THEN TRY_CAST(x AS BIGINT) END")

# Favourites playlists in DuckDB: table favpl (hashed_id, pid, song_id, pos), one row per distinct song of each
# playlist with a Favourites title; favbest (hashed_id, pid): the largest one of each user (as in the order check)
like_sources_load_playlists <- function(con, playlists_raw, playlists_file){
  duckdb::duckdb_register(con, "ownfav_r", user_playlist_ids(playlists_raw) %>% filter(is_fav) %>% select(hashed_id, pid))
  DBI::dbExecute(con, "CREATE OR REPLACE TEMP MACRO normid(x) AS
    coalesce(CAST(TRY_CAST(x AS BIGINT) AS VARCHAR), CAST(x AS VARCHAR))")
  like_sources_intid_macro(con)
  # one row per playlist: the raw file holds some playlists twice (the copy with the longest list is kept);
  # favpl_meta keeps the number of copies
  DBI::dbExecute(con, sprintf("
    CREATE TEMP TABLE favpl_one AS
    SELECT o.hashed_id, o.pid, p.tracks.list AS l, count(*) OVER (PARTITION BY o.hashed_id, o.pid) AS n_copies
    FROM read_parquet('%s') p
    JOIN ownfav_r o ON normid(p.playlist_id) = o.pid AND p.hashed_id = o.hashed_id
    QUALIFY row_number() OVER (PARTITION BY o.hashed_id, o.pid ORDER BY len(p.tracks.list) DESC NULLS LAST, p.tracks.list) = 1", playlists_file))
  DBI::dbExecute(con, "CREATE TEMP TABLE favpl_meta AS SELECT hashed_id, pid, n_copies, coalesce(len(l), 0) AS n_rows FROM favpl_one")
  DBI::dbExecute(con, "
    CREATE TEMP TABLE favpl_raw AS
    SELECT p.hashed_id, p.pid, u.pos, intid(u.song_id) AS song_id, u.song_id IS NOT NULL AS has_id
    FROM favpl_one p,
    LATERAL (SELECT generate_subscripts(p.l, 1) AS pos, unnest(p.l).element AS song_id) u")
  DBI::dbExecute(con, "DROP TABLE favpl_one")
  DBI::dbExecute(con, "
    CREATE TEMP TABLE favpl AS
    SELECT hashed_id, pid, song_id, min(pos) AS pos FROM favpl_raw WHERE song_id IS NOT NULL GROUP BY ALL")
  # the largest list of each user; ties broken by pid so that every run picks the same one
  DBI::dbExecute(con, "
    CREATE TEMP TABLE favbest AS
    WITH n AS (SELECT hashed_id, pid, count(*) AS n FROM favpl GROUP BY ALL)
    SELECT hashed_id, pid, n AS n_pl, count(*) OVER (PARTITION BY hashed_id) AS n_playlists,
      count(*) FILTER (WHERE n >= 20) OVER (PARTITION BY hashed_id) AS n_playlists_20
    FROM n QUALIFY row_number() OVER (PARTITION BY hashed_id ORDER BY n DESC, pid) = 1")
  invisible(con)
}

# Favourites table in DuckDB: favtab_raw (one row per row of the table, songs only), favtab (distinct pairs)
like_sources_load_table <- function(con, favorites){
  duckdb::duckdb_register(con, "fav_r", favorites %>% filter(item_type == "song") %>% select(hashed_id, item_id))
  like_sources_intid_macro(con)
  DBI::dbExecute(con, "
    CREATE TEMP TABLE favtab_raw AS
    SELECT hashed_id, intid(item_id) AS song_id, item_id IS NOT NULL AS has_id FROM fav_r")
  DBI::dbExecute(con, "CREATE TEMP TABLE favtab AS SELECT DISTINCT hashed_id, song_id FROM favtab_raw WHERE song_id IS NOT NULL")
  invisible(con)
}

# bands just under 2,000 and 10,000 are set apart: a list at a cap from which a few songs were removed sits there
like_sources_size_class <- function(x) sprintf(
  "CASE WHEN %1$s IS NULL THEN '0: no list' WHEN %1$s < 1950 THEN '1: under 1,950' WHEN %1$s <= 2000 THEN '2: 1,950-2,000'
        WHEN %1$s < 9950 THEN '3: 2,001-9,949' ELSE '4: 9,950 or more' END", x)

# 1. Table against playlist. One long table (output/chk_likes_fav_sources.csv), column `table`:
#  - ids       : rows, rows whose id is not an integer, repeated rows, ids above 2^53, by source; playlists of the
#                raw file that appear twice;
#  - playlists : users by number of playlists with a Favourites title (all, and with 20 songs or more);
#  - presence  : users (and their songs) by presence in each source;
#  - overlap   : users of both sources by share of common songs (Jaccard), by relation between the two sets, and by
#                whether the user has several Favourites playlists of 20 songs or more (the largest one is compared);
#  - songs     : songs in both / table only / playlist only, by size class of each list;
#  - sizes     : list sizes of 1,000 or more shared by 5 users or more (a mode shows a cap), by source; and the
#                largest size of each source with the number of users at that size.
check_fav_sources <- function(favorites, playlists_raw, playlists_file = s3_uri(playlists_key),
                              filename = out_path("chk_likes_fav_sources.csv")){
  con <- duck_connect(memory_limit = "1500MB", threads = 2)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  set_s3_options(con)
  like_sources_load_playlists(con, playlists_raw, playlists_file)
  like_sources_load_table(con, favorites)
  q <- function(sql, ...) tibble::as_tibble(DBI::dbGetQuery(con, sprintf(sql, ...))) %>%
    mutate(across(where(bit64::is.integer64), as.numeric))
  ids <- bind_rows(
    q("SELECT 'table' AS source, count(*) AS n_rows, count(*) FILTER (WHERE song_id IS NULL AND has_id) AS n_id_not_integer,
         count(*) FILTER (WHERE NOT has_id) AS n_id_missing, count(*) FILTER (WHERE abs(song_id) >= %1$.0f) AS n_id_2_53_or_more,
         count(*) - (SELECT count(*) FROM favtab) - count(*) FILTER (WHERE song_id IS NULL) AS n_repeated_rows
       FROM favtab_raw", like_sources_big_id),
    q("SELECT 'playlist' AS source, count(*) AS n_rows, count(*) FILTER (WHERE song_id IS NULL AND has_id) AS n_id_not_integer,
         count(*) FILTER (WHERE NOT has_id) AS n_id_missing, count(*) FILTER (WHERE abs(song_id) >= %1$.0f) AS n_id_2_53_or_more,
         count(*) - (SELECT count(*) FROM favpl) - count(*) FILTER (WHERE song_id IS NULL) AS n_repeated_rows
       FROM favpl_raw", like_sources_big_id)) %>%
    pivot_longer(-source, names_to = "metric") %>%
    bind_rows(q("SELECT 'playlist' AS source, 'n_playlists_twice_in_raw_file' AS metric,
                   CAST(count(*) FILTER (WHERE n_copies > 1) AS DOUBLE) AS value FROM favpl_meta
                 UNION ALL SELECT 'playlist', 'n_playlists_empty', CAST(count(*) FILTER (WHERE n_rows = 0) AS DOUBLE) FROM favpl_meta")) %>%
    mutate(table = "ids")
  DBI::dbExecute(con, "DROP TABLE favpl_raw; DROP TABLE favtab_raw;")
  playlists <- q("SELECT least(n_playlists, 3) AS n_fav_playlists, least(n_playlists_20, 3) AS n_fav_playlists_20_songs,
                    count(*) AS n_users FROM favbest GROUP BY ALL ORDER BY ALL") %>% mutate(table = "playlists")
  DBI::dbExecute(con, "
    CREATE TEMP TABLE cmp AS
    WITH pl AS (SELECT hashed_id, song_id FROM favpl JOIN favbest USING (hashed_id, pid)),
    j AS (SELECT coalesce(t.hashed_id, p.hashed_id) AS hashed_id, t.song_id IS NOT NULL AS in_tab, p.song_id IS NOT NULL AS in_pl
          FROM favtab t FULL JOIN pl p ON t.hashed_id = p.hashed_id AND t.song_id = p.song_id)
    SELECT hashed_id, count(*) FILTER (WHERE in_tab) AS n_tab, count(*) FILTER (WHERE in_pl) AS n_pl,
      count(*) FILTER (WHERE in_tab AND in_pl) AS n_both, count(*) AS n_union,
      coalesce((SELECT b.n_playlists_20 FROM favbest b WHERE b.hashed_id = j.hashed_id), 0) > 1 AS several_fav_playlists
    FROM j GROUP BY hashed_id")
  presence <- q("SELECT CASE WHEN n_tab > 0 AND n_pl > 0 THEN 'both' WHEN n_tab > 0 THEN 'table_only' ELSE 'playlist_only' END AS presence,
                   count(*) AS n_users, sum(n_tab) AS n_songs_table, sum(n_pl) AS n_songs_playlist
                 FROM cmp GROUP BY ALL ORDER BY ALL") %>% mutate(table = "presence")
  overlap <- q("SELECT CASE WHEN n_both = n_union THEN '1: identical' WHEN n_both >= .99 * n_union THEN '2: 99%% or more'
                            WHEN n_both >= .9 * n_union THEN '3: 90-99%%' WHEN n_both >= .5 * n_union THEN '4: 50-90%%'
                            ELSE '5: under 50%%' END AS share_common,
                  CASE WHEN n_both = n_union THEN 'identical' WHEN n_both = n_pl THEN 'playlist_within_table'
                       WHEN n_both = n_tab THEN 'table_within_playlist' ELSE 'each_has_own_songs' END AS relation,
                  several_fav_playlists, count(*) AS n_users, sum(n_tab) AS n_songs_table, sum(n_pl) AS n_songs_playlist
                FROM cmp WHERE n_tab > 0 AND n_pl > 0 GROUP BY ALL ORDER BY ALL") %>% mutate(table = "overlap")
  songs <- q("SELECT %s AS table_size, %s AS playlist_size, count(*) AS n_users, sum(n_both) AS n_songs_both,
                sum(n_tab - n_both) AS n_songs_table_only, sum(n_pl - n_both) AS n_songs_playlist_only
              FROM cmp GROUP BY ALL ORDER BY ALL",
             like_sources_size_class("nullif(n_tab, 0)"), like_sources_size_class("nullif(n_pl, 0)")) %>% mutate(table = "songs")
  sizes <- q("SELECT 'table' AS source, n_tab AS list_size, count(*) AS n_users FROM cmp WHERE n_tab >= 1000 GROUP BY ALL HAVING count(*) >= 5
              UNION ALL
              SELECT 'playlist', n_pl, count(*) FROM cmp WHERE n_pl >= 1000 GROUP BY ALL HAVING count(*) >= 5
              UNION ALL SELECT 'table_max', max(n_tab), count(*) FILTER (WHERE n_tab = (SELECT max(n_tab) FROM cmp)) FROM cmp
              UNION ALL SELECT 'playlist_max', max(n_pl), count(*) FILTER (WHERE n_pl = (SELECT max(n_pl) FROM cmp)) FROM cmp
              ORDER BY ALL") %>% mutate(table = "sizes")
  res <- bind_rows(ids, playlists, presence, overlap, songs, sizes) %>% relocate(table)
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  res
}

# 1b. Users with a favourites table and no playlist with a Favourites title (51 users on 2026-12-18): is one of
# their other playlists the Favourites list under a title we do not know? Each of their playlists is compared
# with their table. output/chk_likes_missing_fav_playlists.csv, column `table`:
#  - users  : these users by number of playlists in the file, size of the table and best match (Jaccard between
#             the table and the closest playlist);
#  - titles : titles of the playlists that share half of their songs or more with the table (Jaccard >= min_jaccard),
#             with the number of playlists and the match class. Titles only for these candidates, nothing else
#             about the playlists leaves DuckDB.
check_missing_fav_playlists <- function(favorites, playlists_raw, playlists_file = s3_uri(playlists_key),
                                        min_jaccard = .5, filename = out_path("chk_likes_missing_fav_playlists.csv")){
  con <- duck_connect(memory_limit = "1500MB", threads = 2)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  set_s3_options(con)
  ids <- user_playlist_ids(playlists_raw)
  no_fav <- favorites %>% filter(item_type == "song") %>% distinct(hashed_id) %>%
    anti_join(filter(ids, is_fav), by = "hashed_id")
  titles <- playlists_raw %>% transmute(hashed_id, pid = normid_r(playlist_id), title) %>%
    filter(!is.na(pid)) %>% semi_join(no_fav, by = "hashed_id") %>% distinct(hashed_id, pid, .keep_all = TRUE)
  duckdb::duckdb_register(con, "nofav_r", no_fav)
  duckdb::duckdb_register(con, "cand_r", titles)
  like_sources_load_table(con, semi_join(favorites, no_fav, by = "hashed_id"))
  DBI::dbExecute(con, "CREATE OR REPLACE TEMP MACRO normid(x) AS
    coalesce(CAST(TRY_CAST(x AS BIGINT) AS VARCHAR), CAST(x AS VARCHAR))")
  # one copy per playlist (as in like_sources_load_playlists), then distinct songs
  DBI::dbExecute(con, sprintf("
    CREATE TEMP TABLE cpl AS
    WITH one AS (
      SELECT c.hashed_id, c.pid, p.tracks.list AS l
      FROM read_parquet('%s') p JOIN cand_r c ON normid(p.playlist_id) = c.pid AND p.hashed_id = c.hashed_id
      QUALIFY row_number() OVER (PARTITION BY c.hashed_id, c.pid ORDER BY len(p.tracks.list) DESC NULLS LAST, p.tracks.list) = 1)
    SELECT DISTINCT o.hashed_id, o.pid, intid(u.song_id) AS song_id
    FROM one o, LATERAL (SELECT unnest(o.l).element AS song_id) u WHERE intid(u.song_id) IS NOT NULL", playlists_file))
  DBI::dbExecute(con, "
    CREATE TEMP TABLE m AS
    WITH nt AS (SELECT hashed_id, count(*) AS n_tab FROM favtab GROUP BY ALL),
    np AS (SELECT hashed_id, pid, count(*) AS n_pl FROM cpl GROUP BY ALL),
    nb AS (SELECT c.hashed_id, c.pid, count(*) AS n_both FROM cpl c JOIN favtab t USING (hashed_id, song_id) GROUP BY ALL)
    SELECT c.hashed_id, c.pid, c.title, nt.n_tab, coalesce(np.n_pl, 0) AS n_pl, coalesce(nb.n_both, 0) AS n_both,
      coalesce(nb.n_both, 0) / (nt.n_tab + coalesce(np.n_pl, 0) - coalesce(nb.n_both, 0)) AS jaccard
    FROM cand_r c JOIN nt USING (hashed_id) LEFT JOIN np USING (hashed_id, pid) LEFT JOIN nb USING (hashed_id, pid)")
  jc <- function(x) paste0("CASE WHEN ", x, " IS NULL THEN '0: no playlist in the file' WHEN ", x, " >= .9 THEN '4: 90% or more' WHEN ",
    x, " >= ", min_jaccard, " THEN '3: ", 100 * min_jaccard, "-90%' WHEN ", x, " > 0 THEN '2: under ", 100 * min_jaccard,
    "%' ELSE '1: no common song' END")
  q0 <- function(sql) tibble::as_tibble(DBI::dbGetQuery(con, sql)) %>% mutate(across(where(bit64::is.integer64), as.numeric))
  users <- q0(paste0("
    WITH u AS (SELECT t.hashed_id, count(*) AS n_tab FROM favtab t GROUP BY ALL),
    b AS (SELECT hashed_id, count(*) AS n_playlists, max(jaccard) AS best FROM m GROUP BY ALL)
    SELECT least(coalesce(b.n_playlists, 0), 3) AS n_playlists_in_file,
      CASE WHEN u.n_tab < 5 THEN '1: 1-4 songs' WHEN u.n_tab < 20 THEN '2: 5-19 songs' ELSE '3: 20 songs or more' END AS table_size,
      ", jc("b.best"), " AS best_match, count(*) AS n_users, sum(u.n_tab) AS n_songs_table
    FROM u LEFT JOIN b USING (hashed_id) GROUP BY ALL ORDER BY ALL")) %>% mutate(table = "users")
  cand <- q0(paste0("SELECT title, ", jc("jaccard"), " AS best_match, count(*) AS n_playlists, sum(n_pl) AS n_songs_playlist,
                       sum(n_tab) AS n_songs_table FROM m WHERE jaccard >= ", min_jaccard, " GROUP BY ALL ORDER BY n_playlists DESC, title")) %>%
    mutate(table = "titles")
  res <- bind_rows(users, cand) %>% relocate(table)
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  res
}

# 2. Songs with a like click (any time; the date is the last click) against both sources.
# output/chk_likes_click_sources.csv, one row per cell:
#  click_year (UTC) x click_period (fifth of the user's clicked songs, by date: 1 = oldest; empty for users with
#  fewer than min_clicked clicked songs) x in_table x in_playlist x table_size x playlist_size x n_clicks (1, 2, 3+)
#  -> n_songs, n_users.
# Reading: a clicked song that is in neither source was unliked, or cut by a cap. Old likes have had more time to be
# unliked, for every user: the cap shows only in the comparison, for the same click_year or click_period, of the users
# whose list is at the cap with the others (or of the two sources, if only one is capped). Songs with one click
# (n_clicks = 1) have an unambiguous date.
check_click_sources <- function(streams_file, favorites, playlists_raw, playlists_file = s3_uri(playlists_key),
                                user_subset = NULL, min_clicked = 30, filename = out_path("chk_likes_click_sources.csv")){
  setup <- function(con){
    like_sources_load_playlists(con, playlists_raw, playlists_file)
    like_sources_load_table(con, favorites)
    DBI::dbExecute(con, "
      CREATE TEMP TABLE tab_u AS SELECT uid.uid, t.song_id FROM favtab t JOIN uid USING (hashed_id);
      CREATE TEMP TABLE pl_u AS SELECT uid.uid, p.song_id FROM favpl p JOIN favbest USING (hashed_id, pid) JOIN uid USING (hashed_id);
      CREATE TEMP TABLE size_u AS
        SELECT uid, max(n_tab) AS n_tab, max(n_pl) AS n_pl FROM (
          SELECT uid, count(*) AS n_tab, NULL AS n_pl FROM tab_u GROUP BY uid
          UNION ALL SELECT uid, NULL, count(*) FROM pl_u GROUP BY uid) GROUP BY uid;
      DROP TABLE favpl_raw; DROP TABLE favpl; DROP TABLE favpl_meta; DROP TABLE favbest; DROP TABLE favtab_raw; DROP TABLE favtab;")
  }
  res <- fr_bucket_loop(streams_file, "fixed", user_subset = user_subset, setup = setup, fun = function(con, kept, b){
    tibble::as_tibble(DBI::dbGetQuery(con, sprintf("
      WITH c AS (SELECT uid, TRY_CAST(song_id AS BIGINT) AS song_id, max(ts_listen) AS ts, count(*) AS n
                 FROM s WHERE click_loved = 1 GROUP BY ALL),
      k AS (SELECT *, CASE WHEN count(*) OVER (PARTITION BY uid) >= %d
                           THEN ntile(5) OVER (PARTITION BY uid ORDER BY ts, song_id) END AS click_period
            FROM c WHERE song_id IS NOT NULL)
      SELECT CAST(year(make_timestamp(CAST(k.ts AS BIGINT) * 1000000)) AS INTEGER) AS click_year, CAST(k.click_period AS INTEGER) AS click_period,
        t.song_id IS NOT NULL AS in_table, p.song_id IS NOT NULL AS in_playlist,
        %s AS table_size, %s AS playlist_size, CAST(least(k.n, 3) AS INTEGER) AS n_clicks, CAST(count(*) AS DOUBLE) AS n_songs,
        CAST(count(DISTINCT k.uid) AS DOUBLE) AS n_users
      FROM k LEFT JOIN tab_u t USING (uid, song_id) LEFT JOIN pl_u p USING (uid, song_id) LEFT JOIN size_u z USING (uid)
      GROUP BY ALL", as.integer(min_clicked), like_sources_size_class("z.n_tab"), like_sources_size_class("z.n_pl"))))
  })
  # a user is in one bucket only, so the users of a cell add up across buckets
  res <- bind_rows(res) %>% group_by(across(-c(n_songs, n_users))) %>%
    summarize(n_songs = sum(n_songs), n_users = sum(n_users), .groups = "drop")
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  res
}

# 3. Plays not counted as listened, in the raw stream files (sample users, songs, 2018+: the filters of the extract
# except is_listened = 1). One pass over each raw file; the user x song pairs that have a like click or are in the
# favourites table are kept in a local scratch directory until the end, then deleted.
# output/chk_likes_nonlistened_plays.csv, column `table`:
#  - plays : plays by is_listened x click_loved (the values as written in the files), with the rows whose song id
#            is missing or not an integer;
#  - files : plays by raw file (number in the list of files) and year: files that overlap would show here;
#  - pairs : user x song pairs by favourite (table) x has a listened play x has a non-listened play x has a like
#            click on a listened play x on a non-listened play. Pairs with neither a click nor a favourite are not
#            counted; favourites with no play at all are added (all four flags FALSE). For the pairs that are not
#            favourites only the plays with a click are read, so their two "has a play" flags are left empty.
check_nonlistened_plays <- function(streaming_data_files, users, favorites, uri = s3_uri, max_attempts = 3,
                                    scratch = file.path(temp_path(""), paste0("check_nonlistened_", Sys.getpid())),
                                    filename = out_path("chk_likes_nonlistened_plays.csv")){
  keys <- unique(streaming_data_files$Key)
  u <- tibble::tibble(hashed_id = unique(users$hashed_id[!is.na(users$hashed_id)])) %>% mutate(uid = row_number())
  fav_u <- semi_join(favorites, u, by = "hashed_id")
  unlink(scratch, recursive = TRUE); dir.create(scratch, recursive = TRUE)
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)
  connect <- function(){
    con <- duck_connect(memory_limit = "1500MB", threads = 2L)
    set_s3_options(con)
    duckdb::duckdb_register(con, "u_r", u)
    like_sources_load_table(con, fav_u)
    DBI::dbExecute(con, "CREATE TEMP TABLE favu AS SELECT u.uid, f.song_id FROM favtab f JOIN u_r u USING (hashed_id);
                         DROP TABLE favtab_raw; DROP TABLE favtab;")
    con
  }
  one_file <- function(i){
    con <- connect()
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
    is_long <- stringr::str_detect(keys[i], "streams_long")
    id <- ifelse(is_long, "r.song_id", "r.media_id")
    # a play is listened / has a click if the flag reads 1 (or true), whatever the type of the column; the values
    # as written are kept for the `plays` table, so that an unexpected coding is seen
    yes <- "lower(CAST(%s AS VARCHAR)) IN ('1', '1.0', 'true')"
    DBI::dbExecute(con, sprintf("
      CREATE TEMP TABLE r AS
      SELECT u.uid, intid(%1$s) AS song_id, %1$s IS NOT NULL AS has_id,
        CAST(r.is_listened AS VARCHAR) AS is_listened, CAST(r.click_loved AS VARCHAR) AS click_loved,
        coalesce(%4$s, FALSE) AS l, coalesce(%5$s, FALSE) AS c,
        CAST(year(make_timestamp(CAST(r.ts_listen AS BIGINT) * 1000000)) AS INTEGER) AS play_year
      FROM read_parquet('%2$s') r JOIN u_r u ON r.hashed_id = u.hashed_id
      WHERE r.ts_listen >= 1514764800 %3$s", id, uri(keys[i]), ifelse(is_long, "", "AND r.media_type = 'song'"),
      sprintf(yes, "r.is_listened"), sprintf(yes, "r.click_loved")))
    DBI::dbExecute(con, sprintf("
      COPY (
        SELECT r.uid, r.song_id, count(*) FILTER (WHERE l) AS n_l, count(*) FILTER (WHERE NOT l) AS n_nl,
          count(*) FILTER (WHERE l AND c) AS c_l, count(*) FILTER (WHERE NOT l AND c) AS c_nl
        FROM r LEFT JOIN favu f ON r.uid = f.uid AND r.song_id = f.song_id
        WHERE r.song_id IS NOT NULL AND (r.c OR f.song_id IS NOT NULL)
        GROUP BY ALL
      ) TO '%s/pairs_%02d.parquet' (FORMAT parquet, COMPRESSION zstd)", scratch, i))
    tibble::as_tibble(DBI::dbGetQuery(con, sprintf("
      SELECT %d AS file, play_year, is_listened, click_loved, CAST(count(*) AS DOUBLE) AS n_plays,
        CAST(count(*) FILTER (WHERE song_id IS NULL AND has_id) AS DOUBLE) AS n_id_not_integer,
        CAST(count(*) FILTER (WHERE NOT has_id) AS DOUBLE) AS n_id_missing
      FROM r GROUP BY ALL", i)))
  }
  plays <- vector("list", length(keys))
  for(i in seq_along(keys)){
    for(attempt in seq_len(max_attempts)){
      # a failed attempt may leave a partial file: it is removed before the next one, so nothing is counted twice
      unlink(sprintf("%s/pairs_%02d.parquet", scratch, i))
      plays[[i]] <- tryCatch(one_file(i), error = function(e){
        message("Attempt ", attempt, " failed for ", keys[i], ": ", conditionMessage(e)); NULL })
      if(!is.null(plays[[i]])) break
      if(attempt == max_attempts) stop("Could not read ", keys[i])
    }
  }
  by_file <- bind_rows(plays)
  plays <- by_file %>% group_by(is_listened, click_loved) %>%
    summarize(across(c(n_plays, n_id_not_integer, n_id_missing), sum), .groups = "drop") %>% mutate(table = "plays")
  files <- by_file %>% group_by(file, play_year) %>% summarize(n_plays = sum(n_plays), .groups = "drop") %>% mutate(table = "files")
  con <- connect()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE, after = FALSE) # before the scratch directory is deleted
  pairs <- tibble::as_tibble(DBI::dbGetQuery(con, sprintf("
    WITH p AS (SELECT uid, song_id, sum(n_l) AS n_l, sum(n_nl) AS n_nl, sum(c_l) AS c_l, sum(c_nl) AS c_nl
               FROM read_parquet('%s/pairs_*.parquet') GROUP BY ALL)
    SELECT f.song_id IS NOT NULL AS is_favourite,
      CASE WHEN f.song_id IS NOT NULL THEN coalesce(p.n_l, 0) > 0 END AS played_listened,
      CASE WHEN f.song_id IS NOT NULL THEN coalesce(p.n_nl, 0) > 0 END AS played_not_listened,
      coalesce(p.c_l, 0) > 0 AS click_on_listened,
      coalesce(p.c_nl, 0) > 0 AS click_on_not_listened, CAST(count(*) AS DOUBLE) AS n_pairs
    FROM p FULL JOIN favu f ON p.uid = f.uid AND p.song_id = f.song_id
    GROUP BY ALL ORDER BY ALL", scratch))) %>% mutate(table = "pairs")
  res <- bind_rows(plays, files, pairs) %>% relocate(table)
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  res
}
