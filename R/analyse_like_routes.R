# How songs enter the favourites: like routes ------
#
# Stage 3 of notes/like_routes_plan.md (2026-12-18). It replaces the order check of R/analyse_fav_order.R.
#
# A like can be made while the song plays (a like click is then recorded on the play) or anywhere else in the
# application (no trace of the moment). The favourites list is ordered by date of the like, and the songs liked
# while playing ("dated likes") have a known date. So the position of another like dates it: between the dates of
# the nearest dated likes before and after it in the list (its "bracket"). The plays of the song around the
# bracket then tell how it was liked.
#
# Sources.
#  - Favourites: the favourites table (favourite_songs). The user's Favourites playlist (the largest one if
#    several) gives the order only; a favourite that is not in the playlist has no position.
#  - Plays: the listened plays (stream extract) and the plays not counted as listened (nonlistened_file, which
#    holds all such plays of the favourites). Both count as plays here, and a like click on either dates the like
#    (decided 2026-12-18).
#  - Date of a dated like: its last click (the list holds the last addition).
#
# Per user: rho = Spearman correlation between position and date over the dated likes that have a position. Its
# sign is the direction of the list, its size says how chronological the list is (user_class):
#  no_list (no favourite with a position), small_list (fewer than min_songs), few_anchors (fewer than
#  min_anchors dated likes), ordered (|rho| >= rho_ordered), loosely_ordered (>= rho_loose), unordered.
#
# Per favourite with a position:
#  - location: between (a dated like on each side), old_edge (before the first dated like of the list), new_edge
#    (after the last one), edge_unknown_side and no_anchor (no direction or no dated like), not_in_list;
#  - lo, hi: date of the neighbouring dated like on the older and on the newer side. If lo > hi the two neighbours
#    are in the wrong order (inverted): the song is counted and left out of what follows, nothing is swapped;
#  - late: the dated like before the song in the list (lo) comes more than a year after the user's first listened
#    play. Before that, "never played before" cannot be told from "played before 2018". The same rule for dated
#    likes (from their neighbours, not from their own date): otherwise the first dated like after the limit would
#    be kept and the other likes just before it dropped, which inflates the share of dated likes;
#  - recent: the dated like after the song (hi; lo at the new edge) is in the last follow_days of the data: too
#    late to see whether the song is played afterwards ("never played" could be "not played yet");
# For the other likes between two dated likes at most 30 days apart, with a direction and not inverted:
#  - has_in: a play within [lo, hi];
#  - gap_before: time from the last play before lo to lo; gap_after: from hi to the first play after hi; both
#    in bins (like_routes_bounds, then "farther", or no such play);
#  - first_src: whether the first play at or after lo comes from the Favourites (the like then came first);
#  - fav_before: a play from the Favourites before lo (should not happen: a sign of a wrong date);
#  - the same three measures on the bracket moved placebo_days earlier and later (placebo: how often a song is
#    played around a date that is not the date of its like), for the songs with enough data on that side.
# How wide a bracket may be (W) and how far from it a play still counts (R) are chosen in summarise_like_routes():
# changing them does not rerun this pass.
#
# make_like_routes_file() writes the per-song table (local parquet, one file per bucket, as the other per-pair
# files of data/temp; also read by make_like_dynamics() to date the other likes) and returns its folder:
#  songs/  one row per favourite: hashed_id, uid, song_id, the columns described above, lo, hi;
#  users/  one row per user;  meta.rds: parameters, and the users with favourites and no listened play.
# make_like_routes() reads it and returns count tables only (no song id, user id or date, except the
# bucket-local uid):
#  users   one row per user;
#  cells   uid x status x location x inverted x late x (for the other likes described above: width, has_in,
#          gap_before, gap_after, first_src): number of songs. Per user because the estimate weights users;
#  songs   pooled description of all favourites (user_class x status x plays_kind x location x ...);
#  detail  pooled, the other likes described above, by year of the bracket and length of the run of other likes;
#  placebo pooled: actual and moved bracket, on the songs for which the moved bracket is inside the data;
#  outside users with favourites and no listened play (not in the stream extract), and their favourites.
like_routes_bounds <- c("10 minutes" = 600, "1 hour" = 3600, "6 hours" = 21600, "1 day" = 86400, "3 days" = 259200,
                        "7 days" = 604800, "30 days" = 2592000)
# code of a duration: 1..7 = at most the k-th bound; 8 = more; for a gap, 0 = no play on that side
like_routes_code_sql <- function(x, none = "0"){
  paste0("CASE WHEN ", x, " IS NULL THEN ", none,
         paste0(" WHEN ", x, " <= ", sprintf("%.0f", like_routes_bounds), " THEN ", seq_along(like_routes_bounds), collapse = ""),
         " ELSE ", length(like_routes_bounds) + 1, " END")
}

make_like_routes_file <- function(streams_file, nonlistened_file, favourite_songs, context_family_map, playlists_raw,
                                  editorial_raw_file, window_end, playlists_file = s3_uri(playlists_key),
                                  path = temp_path("like_routes"),
                                  min_songs = 20, min_anchors = 5, rho_ordered = 0.9, rho_loose = 0.5, placebo_days = 30,
                                  follow_days = 180, user_subset = NULL){
  unlink(path, recursive = TRUE)
  for(d in c("songs", "users", "played")) dir.create(file.path(path, d), recursive = TRUE, showWarnings = FALSE)
  E <- as.numeric(window_end)
  Y <- 31557600
  D <- placebo_days * 86400
  Fw <- follow_days * 86400
  wmax <- max(like_routes_bounds)
  setup_ctx <- ctx_family_setup(context_family_map, playlists_raw, read_editorial_playlist_ids(editorial_raw_file))
  outside <- NULL
  setup <- function(con){
    setup_ctx(con)
    like_sources_load_playlists(con, playlists_raw, playlists_file)
    DBI::dbExecute(con, "DROP TABLE favpl_raw; DROP TABLE favpl_meta;")
    # one row per favourite of the table; pos: rank in the user's largest Favourites playlist among the songs that
    # are also in the table (NULL if the song is not in the playlist)
    DBI::dbExecute(con, "
      CREATE TEMP TABLE favord AS
      WITH o AS (SELECT uid.uid, d.song_id, d.pos FROM favpl d JOIN favbest USING (hashed_id, pid) JOIN uid USING (hashed_id))
      SELECT f.uid, f.song_id,
        CASE WHEN o.pos IS NOT NULL
             THEN row_number() OVER (PARTITION BY f.uid, (o.pos IS NOT NULL) ORDER BY o.pos, f.song_id) END AS pos,
        count(o.pos) OVER (PARTITION BY f.uid) AS n_list, count(*) OVER (PARTITION BY f.uid) AS n_fav
      FROM fav f LEFT JOIN o ON f.uid = o.uid AND f.song_id = o.song_id")
    DBI::dbExecute(con, "DROP TABLE favpl; DROP TABLE favbest; DROP TABLE fav;")
    fa <- dplyr::distinct(favourite_songs, hashed_id, song_id)
    if(!is.null(user_subset)) fa <- fa[fa$hashed_id %in% user_subset, ]
    duckdb::duckdb_register(con, "fav_all_r", dplyr::select(fa, hashed_id))
    DBI::dbExecute(con, "CREATE TEMP TABLE fav_users_all AS SELECT hashed_id FROM fav_all_r")
    duckdb::duckdb_unregister(con, "fav_all_r")
  }
  tabs <- c("s0", "xp", "fb", "sp", "f", "usr", "g", "pa", "gg")
  drop <- function(con, x) DBI::dbExecute(con, paste0("DROP TABLE IF EXISTS ", x, ";", collapse = " "))
  fr_bucket_loop(streams_file, "fixed", user_subset = user_subset, favourite_songs = favourite_songs,
                        extra_cols = c("context_detail", "context_id"), setup = setup,
                        annotate_sql = ctx_family_annotate_sql, fun = function(con, kept, b){
    drop(con, tabs)
    # the users with a listened play (the extract's user list also holds the users without any: until 2026-12-19
    # `outside` was counted against that list, and was always 0)
    DBI::dbExecute(con, sprintf("COPY (SELECT uid.hashed_id FROM uf JOIN uid USING (uid)) TO '%s' (FORMAT parquet)",
                                file.path(path, "played", sprintf("bucket_%02d.parquet", b))))
    outside <<- DBI::dbGetQuery(con, sprintf("
      SELECT CAST(count(DISTINCT hashed_id) AS DOUBLE) AS n_users, CAST(count(*) AS DOUBLE) AS n_songs
      FROM fav_users_all WHERE hashed_id NOT IN (SELECT hashed_id FROM read_parquet('%s/played/*.parquet'))", path))
    # the favourites of the users of the bucket
    DBI::dbExecute(con, "CREATE TEMP TABLE fb AS SELECT fo.* FROM favord fo JOIN uf USING (uid)")
    # plays of these favourites: the listened ones, then (table s dropped first, to spare memory) the plays not
    # counted as listened, with the same source annotation. The song id is cast in each extract: they may store
    # it under different types
    DBI::dbExecute(con, "
      CREATE TEMP TABLE sp AS
      SELECT p.uid, p.song_id, p.ts, p.clk, p.from_fav, FALSE AS nl
      FROM (SELECT uid, TRY_CAST(song_id AS BIGINT) AS song_id, CAST(ts_listen AS DOUBLE) AS ts,
              coalesce(click_loved = 1, FALSE) AS clk, coalesce(source = 'favourites', FALSE) AS from_fav FROM s) p
      SEMI JOIN fb ON p.uid = fb.uid AND p.song_id = fb.song_id")
    drop(con, "s")
    DBI::dbExecute(con, sprintf("
      CREATE TEMP TABLE s0 AS
      SELECT uid.uid, x.ts_listen, x.song_id, x.click_loved, x.context_4, x.context_detail, x.context_id
      FROM %s x JOIN uid USING (hashed_id) WHERE x.bucket = %d", streams_plays_sql(nonlistened_file), b))
    DBI::dbExecute(con, paste("CREATE TEMP TABLE xp AS", ctx_family_annotate_sql))
    drop(con, "s0")
    DBI::dbExecute(con, "
      INSERT INTO sp
      SELECT p.uid, p.song_id, p.ts, p.clk, p.from_fav, TRUE AS nl
      FROM (SELECT uid, TRY_CAST(song_id AS BIGINT) AS song_id, CAST(ts_listen AS DOUBLE) AS ts,
              coalesce(click_loved = 1, FALSE) AS clk, coalesce(source = 'favourites', FALSE) AS from_fav FROM xp) p
      SEMI JOIN fb ON p.uid = fb.uid AND p.song_id = fb.song_id")
    drop(con, "xp")
    DBI::dbExecute(con, sprintf("
      CREATE TEMP TABLE f AS
      SELECT fo.uid, fo.song_id, fo.pos, fo.n_list, fo.n_fav, ps.ts_first, ps.ts_like, ps.ts_like_first,
        coalesce(ps.n_clk, 0) AS n_clk, CAST(uf.user_first AS DOUBLE) AS user_first,
        CASE WHEN ps.ts_like IS NOT NULL THEN 'click' ELSE 'other' END AS status,
        CASE WHEN ps.n_listened > 0 THEN 'listened' WHEN ps.ts_first IS NOT NULL THEN 'nonlistened_only' ELSE 'none' END AS plays_kind
      FROM fb fo JOIN uf USING (uid)
      LEFT JOIN (SELECT uid, song_id, min(ts) AS ts_first, max(ts) FILTER (WHERE clk) AS ts_like,
                   min(ts) FILTER (WHERE clk) AS ts_like_first, count(DISTINCT ts) FILTER (WHERE clk) AS n_clk,
                   count(*) FILTER (WHERE NOT nl) AS n_listened
                 FROM sp GROUP BY uid, song_id) ps USING (uid, song_id)"))
    DBI::dbExecute(con, sprintf("
      CREATE TEMP TABLE usr AS
      WITH a AS (SELECT uid, rank() OVER (PARTITION BY uid ORDER BY pos) AS rp,
                   rank() OVER (PARTITION BY uid ORDER BY ts_like) AS rt
                 FROM f WHERE status = 'click' AND pos IS NOT NULL),
      r AS (SELECT uid, corr(rp, rt) AS rho, count(*) AS n_anchor FROM a GROUP BY uid),
      u AS (SELECT uid, any_value(n_fav) AS n_fav, any_value(n_list) AS n_list, any_value(user_first) AS user_first,
              count(*) FILTER (WHERE status = 'click') AS n_click, count(*) FILTER (WHERE status = 'other') AS n_other,
              count(*) FILTER (WHERE ts_first > user_first + %1$.0f) AS n_fav_late_first,
              count(*) FILTER (WHERE status = 'click' AND ts_first > user_first + %1$.0f) AS n_click_late_first
            FROM f GROUP BY uid)
      SELECT u.*, r.rho, coalesce(r.n_anchor, 0) AS n_anchor,
        CASE WHEN u.n_list = 0 THEN 'no_list' WHEN u.n_list < %2$d THEN 'small_list'
             WHEN coalesce(r.n_anchor, 0) < %3$d OR r.rho IS NULL OR isnan(r.rho) THEN 'few_anchors'
             WHEN abs(r.rho) >= %4$f THEN 'ordered' WHEN abs(r.rho) >= %5$f THEN 'loosely_ordered'
             ELSE 'unordered' END AS user_class
      FROM u LEFT JOIN r USING (uid)", Y, min_songs, min_anchors, rho_ordered, rho_loose))
    # dir: +1 if the date of the like grows with the position, -1 if it decreases, NULL if unknown.
    # older / newer: date of the nearest dated like on the older and on the newer side of the list.
    DBI::dbExecute(con, sprintf("
      CREATE TEMP TABLE g AS
      WITH w AS (
        SELECT f.*, u.user_class,
          CASE WHEN u.user_class IN ('small_list', 'few_anchors') THEN NULL WHEN u.rho >= 0 THEN 1 ELSE -1 END AS dir,
          last_value(f.ts_like IGNORE NULLS) OVER (PARTITION BY f.uid ORDER BY f.pos
                                                   ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING) AS a_prev,
          first_value(f.ts_like IGNORE NULLS) OVER (PARTITION BY f.uid ORDER BY f.pos
                                                    ROWS BETWEEN 1 FOLLOWING AND UNBOUNDED FOLLOWING) AS a_next,
          count(f.ts_like) OVER (PARTITION BY f.uid ORDER BY f.pos ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS k_anchor
        FROM f JOIN usr u USING (uid) WHERE f.pos IS NOT NULL),
      l AS (
        SELECT *,
          CASE WHEN a_prev IS NOT NULL AND a_next IS NOT NULL THEN 'between'
               WHEN a_prev IS NULL AND a_next IS NULL THEN 'no_anchor'
               WHEN dir IS NULL THEN 'edge_unknown_side'
               WHEN (a_prev IS NULL) = (dir = 1) THEN 'old_edge' ELSE 'new_edge' END AS location,
          CASE WHEN dir = -1 THEN a_next ELSE a_prev END AS older, CASE WHEN dir = -1 THEN a_prev ELSE a_next END AS newer,
          count(*) FILTER (WHERE status = 'other') OVER (PARTITION BY uid, k_anchor) AS run_len
        FROM w),
      b AS (
        SELECT *,
          CASE WHEN location = 'between' AND dir IS NOT NULL THEN older > newer END AS inverted,
          CASE location WHEN 'between' THEN (CASE WHEN dir IS NULL THEN least(older, newer) ELSE older END)
                        WHEN 'new_edge' THEN older END AS lo,
          CASE location WHEN 'between' THEN (CASE WHEN dir IS NULL THEN greatest(older, newer) ELSE newer END)
                        WHEN 'old_edge' THEN newer END AS hi
        FROM l)
      SELECT *,
        -- late and recent: from the neighbouring dated likes, for dated likes too (the same rule for both, or the
        -- first dated like after the limit would be kept while the other likes just before it are not)
        CASE WHEN location = 'between' THEN least(lo, hi) > user_first + %1$.0f
             WHEN location = 'new_edge' THEN lo > user_first + %1$.0f END AS late,
        CASE WHEN location = 'between' THEN greatest(lo, hi) > %4$.0f
             WHEN location = 'new_edge' THEN lo > %4$.0f END AS recent,
        CASE WHEN location = 'between' AND NOT coalesce(inverted, FALSE) THEN %2$s END AS width_code,
        (status = 'other' AND location = 'between' AND dir IS NOT NULL AND NOT inverted AND hi - lo <= %3$.0f) AS fine
      FROM b", Y, like_routes_code_sql("(hi - lo)", none = "NULL"), wmax, E - Fw))
    # plays of the songs to describe, one join: actual bracket, bracket moved earlier (_m) and later (_p)
    win <- function(suffix, shift) sprintf("
        count(*) FILTER (WHERE sp.ts >= g.lo + %2$.0f AND sp.ts <= g.hi + %2$.0f) > 0 AS has_in%1$s,
        (g.lo + %2$.0f) - max(sp.ts) FILTER (WHERE sp.ts < g.lo + %2$.0f) AS gap_b%1$s,
        min(sp.ts) FILTER (WHERE sp.ts > g.hi + %2$.0f) - (g.hi + %2$.0f) AS gap_a%1$s", suffix, shift)
    DBI::dbExecute(con, sprintf("
      CREATE TEMP TABLE pa AS
      SELECT g.uid, g.song_id, %s, %s, %s,
        min(sp.ts) FILTER (WHERE sp.ts >= g.lo) AS t_first, min(sp.ts) FILTER (WHERE sp.ts >= g.lo AND sp.from_fav) AS t_first_fav,
        count(*) FILTER (WHERE sp.ts < g.lo AND sp.from_fav) > 0 AS fav_before
      FROM g JOIN sp ON sp.uid = g.uid AND sp.song_id = g.song_id
      WHERE g.fine GROUP BY g.uid, g.song_id, g.lo, g.hi", win("", 0), win("_m", -D), win("_p", D)))
    drop(con, "sp")
    code <- like_routes_code_sql
    DBI::dbExecute(con, sprintf("
      CREATE TEMP TABLE gg AS
      SELECT g.uid, g.song_id, g.user_class, g.status, g.plays_kind, g.location, g.inverted, g.late, g.recent, g.width_code, g.fine, g.run_len,
        g.n_clk, g.ts_like, g.ts_like_first, g.lo, g.hi,
        CASE WHEN g.fine THEN coalesce(pa.has_in, FALSE) END AS has_in,
        CASE WHEN g.fine THEN %1$s END AS gb, CASE WHEN g.fine THEN %2$s END AS ga,
        CASE WHEN NOT g.fine THEN NULL WHEN pa.t_first IS NULL THEN 'none'
             WHEN pa.t_first_fav = pa.t_first THEN 'favourites' ELSE 'other' END AS first_src,
        CASE WHEN g.fine THEN coalesce(pa.fav_before, FALSE) END AS fav_before,
        coalesce(pa.has_in_m, FALSE) AS has_in_m, %3$s AS gb_m, %4$s AS ga_m,
        coalesce(pa.has_in_p, FALSE) AS has_in_p, %5$s AS gb_p, %6$s AS ga_p,
        (g.fine AND g.lo - %7$.0f >= g.user_first AND g.hi + %9$.0f <= %8$.0f) AS ok_m,
        (g.fine AND g.lo - %9$.0f >= g.user_first AND g.hi + %7$.0f <= %8$.0f) AS ok_p
      FROM g LEFT JOIN pa USING (uid, song_id)",
      code("pa.gap_b"), code("pa.gap_a"), code("pa.gap_b_m"), code("pa.gap_a_m"), code("pa.gap_b_p"), code("pa.gap_a_p"),
      D + wmax, E, wmax))
    out <- function(sql, dir) DBI::dbExecute(con, sprintf("COPY (%s) TO '%s' (FORMAT parquet, COMPRESSION zstd)", sql,
                                                          file.path(path, dir, sprintf("bucket_%02d.parquet", b))))
    out("SELECT uid.hashed_id, u.uid, u.user_class, CAST(u.n_fav AS DOUBLE) AS n_fav, CAST(u.n_list AS DOUBLE) AS n_list,
           CAST(u.n_anchor AS DOUBLE) AS n_anchor, CAST(u.n_click AS DOUBLE) AS n_click, CAST(u.n_other AS DOUBLE) AS n_other,
           CAST(u.n_fav_late_first AS DOUBLE) AS n_fav_late_first, CAST(u.n_click_late_first AS DOUBLE) AS n_click_late_first, u.rho
         FROM usr u JOIN uid USING (uid)", "users")
    # the favourites that are not in the list: same columns, location not_in_list, the rest empty
    out("SELECT uid.hashed_id, x.* FROM (
           SELECT * FROM gg
           UNION ALL BY NAME
           SELECT f.uid, f.song_id, u.user_class, f.status, f.plays_kind, 'not_in_list' AS location, FALSE AS fine,
             f.n_clk, f.ts_like, f.ts_like_first, FALSE AS ok_m, FALSE AS ok_p
           FROM f JOIN usr u USING (uid) WHERE f.pos IS NULL) x
         JOIN uid USING (uid)", "songs")
    drop(con, tabs)
    NULL
  })
  saveRDS(list(outside = outside,
               params = list(min_songs = min_songs, min_anchors = min_anchors, rho_ordered = rho_ordered, rho_loose = rho_loose,
                             placebo_days = placebo_days, follow_days = follow_days, bounds = like_routes_bounds)),
          file.path(path, "meta.rds"))
  path
}

# users, favourite_songs: the users of a sample (a table with hashed_id) and the favourites; the file holds the
# songs of all users, the tables are then those of the sample (both or none).
make_like_routes <- function(like_routes_file, users = NULL, favourite_songs = NULL){
  con <- duck_connect(memory_limit = "1500MB", threads = 2)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  if(is.null(users) != is.null(favourite_songs)) stop("give the users and the favourites, or neither")
  semi <- ""
  if(!is.null(users)){
    duckdb::duckdb_register(con, "su_r", tibble::tibble(hashed_id = unique(users$hashed_id)))
    DBI::dbExecute(con, "CREATE TEMP TABLE su AS SELECT * FROM su_r")
    semi <- " SEMI JOIN su USING (hashed_id)"
  }
  q <- function(sql) tibble::as_tibble(DBI::dbGetQuery(con, gsub("{gg}", sprintf("(SELECT * FROM read_parquet('%s/songs/*.parquet', union_by_name = true)%s)", like_routes_file, semi),
                                                               sql, fixed = TRUE)))
  sample_users <- users
  users <- tibble::as_tibble(DBI::dbGetQuery(con, sprintf("SELECT * EXCLUDE (hashed_id) FROM read_parquet('%s/users/*.parquet')%s", like_routes_file, semi)))
  cells <- q("
    SELECT uid, status, location, inverted, late, recent,
      CASE WHEN status = 'other' THEN plays_kind = 'none' END AS never_played,
      CASE WHEN status = 'other' THEN width_code END AS width_code, has_in, gb, ga, first_src,
      CAST(count(*) AS DOUBLE) AS n_songs
    FROM {gg} WHERE location <> 'not_in_list' GROUP BY ALL")
  songs <- q("
    SELECT user_class, status, plays_kind, location, inverted, (late AND NOT recent) AS late, width_code,
      CASE WHEN status = 'click' AND location = 'between' AND inverted IS NOT DISTINCT FROM FALSE
           THEN ts_like >= lo AND ts_like <= hi END AS like_in_bracket,
      CASE WHEN status <> 'click' THEN NULL WHEN n_clk = 1 THEN '1: one click'
           WHEN ts_like - ts_like_first <= 86400 THEN '2: several clicks within 1 day'
           WHEN ts_like - ts_like_first <= 30 * 86400 THEN '3: several clicks within 30 days'
           ELSE '4: several clicks over more than 30 days' END AS click_count,
      CAST(count(*) AS DOUBLE) AS n_songs
    FROM {gg} GROUP BY ALL")
  detail <- q("
    SELECT user_class, (late AND NOT recent) AS late, width_code,
      CASE WHEN year(make_timestamp(CAST(lo AS BIGINT) * 1000000)) = year(make_timestamp(CAST(hi AS BIGINT) * 1000000))
           THEN year(make_timestamp(CAST(lo AS BIGINT) * 1000000)) END AS year,
      CASE WHEN run_len = 1 THEN '1: 1' WHEN run_len <= 4 THEN '2: 2-4' WHEN run_len <= 9 THEN '3: 5-9'
           WHEN run_len <= 19 THEN '4: 10-19' WHEN run_len <= 49 THEN '5: 20-49' ELSE '6: 50 or more' END AS run_bin,
      has_in, gb, ga, first_src, fav_before, CAST(count(*) AS DOUBLE) AS n_songs
    FROM {gg} WHERE fine GROUP BY ALL")
  plc <- function(comparison, window, sfx, ok) sprintf("
    SELECT user_class, (late AND NOT recent) AS late, width_code, '%s' AS comparison, '%s' AS bracket, has_in%s AS has_in, gb%s AS gb, ga%s AS ga,
      CAST(count(*) AS DOUBLE) AS n_songs
    FROM {gg} WHERE %s GROUP BY ALL", comparison, window, sfx, sfx, sfx, ok)
  placebo <- q(paste(plc("earlier", "actual", "", "ok_m"), plc("earlier", "moved", "_m", "ok_m"),
                     plc("later", "actual", "", "ok_p"), plc("later", "moved", "_p", "ok_p"), sep = " UNION ALL "))
  meta <- readRDS(file.path(like_routes_file, "meta.rds"))
  outside <- meta$outside
  if(!is.null(sample_users)){
    # favourites of the sample's users without any listened play, as `outside` for all users
    duckdb::duckdb_register(con, "fav_r", favourite_songs %>% filter(hashed_id %in% sample_users$hashed_id) %>% distinct(hashed_id, song_id) %>% select(hashed_id))
    outside <- DBI::dbGetQuery(con, sprintf("
      SELECT CAST(count(DISTINCT hashed_id) AS DOUBLE) AS n_users, CAST(count(*) AS DOUBLE) AS n_songs
      FROM fav_r WHERE hashed_id NOT IN (SELECT hashed_id FROM read_parquet('%s/played/*.parquet'))", like_routes_file))
  }
  list(users = users, cells = cells, songs = songs, detail = detail, placebo = placebo, outside = outside, params = meta$params)
}

# Routes ------
# A width W and a distance R are given by their name in like_routes_bounds ("1 day"); R may also be "none" (only
# plays inside the bracket count).
like_routes_code <- function(x){
  if(identical(x, "none")) return(0L)
  i <- match(x, names(like_routes_bounds))
  if(is.na(i)) stop("Unknown duration: ", x, ". One of: ", paste(names(like_routes_bounds), collapse = ", "))
  i
}
like_route_levels <- c("around_fav_first", "around_other", "played_earlier", "first_played_later", "never_played")
# Route of an other like, from the columns has_in, gb, ga, first_src (r: code of R):
#  around_fav_first  : played around the like, no play in the R before the bracket, and the first play from the
#                      bracket on comes from the Favourites: liked, then played;
#  around_other      : played around the like otherwise (heard, then liked; or a click the logs missed);
#  played_earlier    : not played around the like, played before;
#  first_played_later: not played around the like nor before, played after;
#  never_played      : no play at all (listened or not).
like_route <- function(has_in, gb, ga, first_src, r){
  near_b <- gb >= 1 & gb <= r
  near_a <- ga >= 1 & ga <= r
  factor(case_when(!near_b & (has_in | near_a) & first_src == "favourites" ~ "around_fav_first",
                   has_in | near_b | near_a ~ "around_other",
                   gb != 0 ~ "played_earlier",
                   ga != 0 ~ "first_played_later",
                   TRUE ~ "never_played"), levels = like_route_levels)
}

# Two-step estimate (notes/like_routes_plan.md, 3.3), users of one class, for a sample of likes ("all", or "late":
# likes more than a year after the user's first listened play and not in the last follow_days of the data):
#  step 1: share of dated likes among the favourites placed after the user's first dated like (location between
#          or new_edge: these likes were made inside the observation period). The first dated like itself is left
#          out (it is dated by construction);
#  step 2: split of the other likes by route, on those dated within W (bracket at most W wide, not inverted).
#          Each user's split is weighted by their number of other likes after the first dated like, so that users
#          with many dated likes (narrow brackets) do not stand for everyone. Users with fewer than min_datable
#          datable other likes are not covered (coverage = share of the other likes that belong to covered users).
#          The pooled split (every datable song counts once) is given beside.
# Checks returned with it: never_played needs no date, so its share is known exactly for all the other likes of
# the sample (p_never_all) and can be compared with the one among the datable ones (p_never_datable; a gap says
# how far the datable songs are from the others); n_eff = effective number of datable songs under the weights
# (a user with many other likes and one datable song weighs a lot) and max_weight.
like_routes_estimate <- function(cells, w, r, sample = "all", min_datable = 1){
  d <- cells %>% filter(location %in% c("between", "new_edge"))
  if(sample == "late") d <- filter(d, late %in% TRUE, !(recent %in% TRUE)) else if(sample != "all") stop("sample: all or late")
  n_click <- sum(d$n_songs[d$status == "click"]); n_other <- sum(d$n_songs[d$status == "other"])
  o <- d %>% filter(status == "other")
  dat <- o %>% filter(location == "between", !is.na(has_in), width_code <= w) %>%
    mutate(route = like_route(has_in, gb, ga, first_src, r))
  pu <- dat %>% group_by(uid, route, .drop = FALSE) %>% summarize(m = sum(n_songs), .groups = "drop_last") %>%
    mutate(m_u = sum(m)) %>% ungroup() %>%
    inner_join(o %>% group_by(uid) %>% summarize(n_u = sum(n_songs)), by = "uid") %>% filter(m_u >= min_datable)
  pu1 <- pu[!duplicated(pu$uid), ]
  n_cov <- sum(pu1$n_u)
  split <- pu %>% group_by(route) %>% summarize(n_datable = sum(m), p_weighted = sum(n_u * m / m_u) / n_cov, .groups = "drop") %>%
    mutate(p_pooled = n_datable / sum(n_datable))
  if(!nrow(split)) split <- tibble(route = factor(like_route_levels, levels = like_route_levels), n_datable = 0,
                                   p_weighted = NA_real_, p_pooled = NA_real_)
  list(n_click = n_click, n_other = n_other, p_click = n_click / (n_click + n_other),
       n_datable = sum(dat$n_songs), coverage = n_cov / n_other, n_users_covered = nrow(pu1),
       p_never_all = sum(o$n_songs[o$never_played %in% TRUE]) / n_other,
       p_never_datable = sum(dat$n_songs[dat$never_played %in% TRUE]) / sum(dat$n_songs),
       n_eff = n_cov^2 / sum(pu1$n_u^2 / pu1$m_u), max_weight = if(nrow(pu1)) max(pu1$n_u / pu1$m_u) else NA_real_, split = split)
}

# One long table (output/meth_likes_routes.csv), column `table`:
#  - users        : users and favourites by user_class; share of dated likes among all favourites (share_click),
#                   among the favourites first played more than a year after the user's first play
#                   (share_click_late_first; no use of the order), and among the favourites after the first dated
#                   like (share_click_after_first: step 1); users with favourites and no listened play;
#  - routes       : the estimate drawn by plot_like_routes(): sample x W (windows) x R (around); route "click" and
#                   the five routes of the other likes; p = share of all likes (step 1 x step 2, weighted);
#  - grid         : step 2 for every W and R (user_class, sample): n_datable, coverage, p_weighted, p_pooled
#                   (shares of the other likes);
#                   p_never_all / p_never_datable, n_eff, max_weight: see like_routes_estimate();
#  - by_click_freq: step 2 by thirds of users ordered by their share of dated likes (if the split moves with it,
#                   the dated songs do not stand for the others);
#  - placebo      : share of the datable other likes played around the bracket, and around the same bracket moved
#                   placebo_days earlier or later, on the same songs (pooled, not weighted). A rough baseline: the
#                   user is active at both ends of the real bracket and not always around the moved one, a song
#                   may not exist yet 30 days earlier, and later the song is in the Favourites and replayed;
#  - by_year, by_run: pooled step 2 by year of the bracket and by length of the run of other likes;
#  - location, plays_kind, benchmark_width, inverted, click_count, fav_before: description and checks of the dating.
summarise_like_routes <- function(like_routes, user_class = "ordered", windows = c("1 day", "7 days"), around = "1 day",
                                  min_datable = 1, filename = out_path("meth_likes_routes.csv")){
  cl <- user_class
  u <- like_routes$users; cells <- like_routes$cells; songs <- like_routes$songs
  stopifnot(cl %in% c("ordered", "loosely_ordered", "unordered"))
  # the moved bracket of the placebo must not touch the real one
  if(around != "none" && any(like_routes_bounds[windows] + 2 * like_routes_bounds[[around]] >= like_routes$params$placebo_days * 86400))
    stop("windows + 2 x around must be shorter than placebo_days")
  smp <- c("all", "late")
  wl <- c(names(like_routes_bounds), "more"); rl <- c("none", names(like_routes_bounds), "farther")
  cu <- cells %>% inner_join(select(u, uid, user_class), by = "uid")
  # (classes with a direction only: without one, both ends of the list are edge_unknown_side)
  af <- cu %>% filter(user_class %in% c("ordered", "loosely_ordered", "unordered"), location %in% c("between", "new_edge")) %>% group_by(user_class) %>%
    summarize(n_click_after_first = sum(n_songs[status == "click"]), n_other_after_first = sum(n_songs[status == "other"]), .groups = "drop")
  users <- u %>% group_by(user_class) %>%
    summarize(n_users = n(), n_fav = sum(n_fav), n_in_list = sum(n_list), n_click = sum(n_click), n_other = sum(n_other),
              share_click = sum(n_click) / sum(n_fav), n_fav_late_first = sum(n_fav_late_first),
              share_click_late_first = sum(n_click_late_first) / sum(n_fav_late_first),
              share_like_date_grows_with_position = mean(rho > 0, na.rm = TRUE),
              abs_rho_median = median(abs(rho), na.rm = TRUE), .groups = "drop") %>%
    left_join(af, by = "user_class") %>%
    mutate(share_click_after_first = n_click_after_first / (n_click_after_first + n_other_after_first)) %>%
    bind_rows(tibble(user_class = "no_listened_play", n_users = like_routes$outside$n_users, n_fav = like_routes$outside$n_songs)) %>%
    pivot_longer(-user_class, names_to = "metric") %>% filter(!is.na(value)) %>% mutate(table = "users")
  mine <- filter(cu, user_class == cl)
  est <- function(w, r, s, cells = mine) like_routes_estimate(cells, like_routes_code(w), like_routes_code(r), s, min_datable)
  routes <- purrr::map_dfr(c("all", "late"), function(s) purrr::map_dfr(windows, function(w){
    e <- est(w, around, s)
    bind_rows(tibble(route = "click", p = e$p_click, n_songs = e$n_click),
              e$split %>% transmute(route = as.character(route), p = (1 - e$p_click) * p_weighted, n_songs = n_datable)) %>%
      mutate(sample = s, W = w, R = around, coverage = e$coverage, n_other = e$n_other, n_users_covered = e$n_users_covered,
             p_never_all = e$p_never_all, p_never_datable = e$p_never_datable, n_eff = e$n_eff, max_weight = e$max_weight)
  })) %>% mutate(table = "routes")
  grid <- purrr::map_dfr(c("all", "late"), function(s) purrr::map_dfr(names(like_routes_bounds), function(w)
    purrr::map_dfr(c("none", names(like_routes_bounds)[1:6]), function(r){
      e <- est(w, r, s)
      e$split %>% transmute(route = as.character(route), n_songs = n_datable, p_weighted, p_pooled) %>%
        mutate(sample = s, W = w, R = r, coverage = e$coverage, n_other = e$n_other, n_users_covered = e$n_users_covered)
    }))) %>% mutate(table = "grid")
  # thirds of users by share of dated likes (users with at least one favourite of the sample after their first
  # dated like)
  in_s <- function(d, sm) if(sm == "late") filter(d, late %in% TRUE, !(recent %in% TRUE)) else d
  by_freq <- purrr::map_dfr(smp, function(sm){
    pcu <- in_s(mine, sm) %>% filter(location %in% c("between", "new_edge")) %>% group_by(uid) %>%
      summarize(p = sum(n_songs[status == "click"]) / sum(n_songs), .groups = "drop") %>%
      mutate(third = paste0(ntile(p, 3), " of 3 (", c("fewest", "middle", "most")[ntile(p, 3)], " dated likes)"))
    purrr::map_dfr(windows, function(w) purrr::map_dfr(sort(unique(pcu$third)), function(t){
      e <- est(w, around, sm, semi_join(mine, filter(pcu, third == t), by = "uid"))
      e$split %>% transmute(route = as.character(route), n_songs = n_datable, p_weighted, p_pooled) %>%
        mutate(click_freq = t, p_click = e$p_click, W = w, R = around, sample = sm, coverage = e$coverage, n_other = e$n_other,
               n_users_covered = e$n_users_covered)
    }))}) %>% mutate(table = "by_click_freq")
  r0 <- like_routes_code(around)
  near <- function(x) x >= 1 & x <= r0
  # detail and placebo: `late` there already means late and not recent
  in_l <- function(d, sm) if(sm == "late") filter(d, late %in% TRUE) else d
  placebo <- purrr::map_dfr(smp, function(sm) purrr::map_dfr(windows, function(w)
    in_l(like_routes$placebo, sm) %>% filter(user_class == cl, width_code <= like_routes_code(w)) %>%
      group_by(comparison, bracket) %>%
      summarize(n = sum(n_songs), share = sum(n_songs[has_in | near(gb) | near(ga)]) / n, share_in_bracket = sum(n_songs[has_in]) / n,
                .groups = "drop") %>% rename(n_songs = n) %>% mutate(W = w, R = around, sample = sm))) %>% mutate(table = "placebo")
  det <- like_routes$detail %>% filter(user_class == cl) %>% mutate(route = as.character(like_route(has_in, gb, ga, first_src, r0)))
  by_dim <- function(dim, tab) purrr::map_dfr(smp, function(sm) purrr::map_dfr(windows, function(w)
    in_l(det, sm) %>% filter(width_code <= like_routes_code(w), !is.na(.data[[dim]])) %>% group_by(level = as.character(.data[[dim]]), route) %>%
      summarize(n_songs = sum(n_songs), .groups = "drop_last") %>% mutate(share = n_songs / sum(n_songs)) %>% ungroup() %>%
      mutate(W = w, R = around, sample = sm))) %>% mutate(table = tab)
  fav_before <- purrr::map_dfr(smp, function(sm) purrr::map_dfr(windows, function(w)
    in_l(det, sm) %>% filter(width_code <= like_routes_code(w)) %>% summarize(n_all = sum(n_songs), n_songs = sum(n_songs[fav_before])) %>%
      transmute(n_songs, share = n_songs / n_all, W = w, sample = sm))) %>% mutate(table = "fav_before")
  cnt <- function(d, ..., within, tab){
    d %>% group_by(...) %>% summarize(n_songs = sum(n_songs), .groups = "drop") %>%
      group_by(across(all_of(within))) %>% mutate(share = n_songs / sum(n_songs)) %>% ungroup() %>% mutate(table = tab)
  }
  sw <- songs %>% mutate(width = wl[pmin(width_code, length(wl))])
  res <- bind_rows(
    users, routes, grid, by_freq, placebo, by_dim("year", "by_year"), by_dim("run_bin", "by_run"), fav_before,
    cnt(songs, user_class, status, location, within = c("user_class", "status"), tab = "location"),
    cnt(songs, user_class, status, plays_kind, within = c("user_class", "status"), tab = "plays_kind"),
    cnt(filter(sw, !is.na(like_in_bracket)), user_class, width, like_in_bracket, within = c("user_class", "width"), tab = "benchmark_width"),
    cnt(filter(songs, !is.na(inverted)), user_class, status, inverted, within = c("user_class", "status"), tab = "inverted"),
    cnt(filter(songs, !is.na(click_count)), user_class, click_count, within = "user_class", tab = "click_count")) %>%
    mutate(user_class = coalesce(user_class, cl)) %>%
    select(table, user_class, any_of(c("sample", "W", "R", "route", "click_freq", "comparison", "bracket", "level", "status", "location",
                                       "plays_kind", "width", "like_in_bracket", "inverted", "click_count", "metric", "value",
                                       "n_songs", "p", "p_weighted", "p_pooled", "share", "share_in_bracket", "p_click", "coverage",
                                       "n_other", "n_users_covered", "p_never_all", "p_never_datable", "n_eff", "max_weight")))
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  res
}

# Figure: three bars (liked while playing / played around the like / not played around the like), the third cut
# in segments. window: the W drawn (one panel each if several; the main figure has one, the other widths are a
# sensitivity analysis for the appendix, table grid of the CSV). sample: "late" (likes more than a year after the user's first play, so that
# "never played" is not "played before 2018", and not in the last follow_days of the data) or "all".
like_routes_bar_labels <- c(click = "Liked\nwhile playing", around = "Played around\nthe like", not_around = "Not played\naround the like")
like_routes_segment_labels <- c(first_played_later = "First played later", played_earlier = "Played earlier", never_played = "Never played")
plot_like_routes <- function(like_routes_summary, sample = "late", window = "1 day", filename = out_path("meth_likes_routes.png")){
  set_ggplot_options()
  s <- sample
  d <- like_routes_summary %>% filter(table == "routes", .data$sample == s, W %in% window) %>%
    mutate(bar = case_when(route == "click" ~ "click", str_detect(route, "^around") ~ "around", TRUE ~ "not_around"),
           detail = if_else(bar == "not_around", like_routes_segment_labels[route], "all")) %>%
    group_by(W, R, bar, detail) %>% summarize(p = sum(p), .groups = "drop")
  if(!nrow(d) || anyNA(d$p)) stop("No estimate to draw for sample ", s)
  details <- c("all", like_routes_segment_labels)
  d <- d %>% mutate(bar = factor(like_routes_bar_labels[bar], levels = like_routes_bar_labels), detail = factor(detail, levels = details),
                    window = forcats::fct_reorder(paste("Like dated within", W), like_routes_bounds[W]))
  tot <- d %>% group_by(window, bar) %>% summarize(p = sum(p), .groups = "drop")
  seg <- d %>% filter(detail != "all") %>% arrange(window, detail) %>% group_by(window) %>%
    mutate(mid = cumsum(p) - p / 2, dark = detail == "First played later") %>% ungroup() %>% filter(p >= .015)
  R <- unique(d$R)
  around <- if(R == "none") "between these two dates" else paste("between these two dates, or within", R, "of them")
  gg <- ggplot(d, aes(bar, p)) +
    geom_col(aes(fill = detail), width = .8, colour = "white", linewidth = .8, position = position_stack(reverse = TRUE)) +
    geom_text(data = tot, aes(label = scales::percent(p, accuracy = 1)), vjust = -.5, size = 4.5) +
    geom_text(data = seg, aes(y = mid, label = str_glue("{detail} ({scales::percent(p, accuracy = 1)})"), colour = dark),
              size = 2.6, show.legend = FALSE) +
    (if(n_distinct(d$window) > 1) facet_wrap(~window, nrow = 1)) +
    scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "black")) +
    scale_x_discrete(drop = FALSE) +
    scale_fill_manual(values = setNames(c("grey15", "grey35", "grey65", "grey82"), details), guide = "none") +
    scale_y_continuous(labels = scales::percent, expand = expansion(mult = c(0, .1))) +
    labs(x = NULL, y = "Share of likes", title = "How songs enter the Favourites",
         caption = paste0("A like made outside a play is dated by the neighbouring songs in the Favourites list",
                          if(n_distinct(d$window) == 1) paste0("\n(here those dated within ", unique(d$W), ")"), ";\n",
                          "\"around the like\" = ", around, ".")) +
    theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(), plot.caption = element_text(hjust = 0),
          panel.spacing.x = grid::unit(2, "lines"))
  ggsave(filename, gg, width = if(n_distinct(d$window) > 1) 5.5 * n_distinct(d$window) else 7, height = 5.5, bg = "white")
  filename
}

# Misc numbers: the estimate of the figure for both samples, its coverage, the placebo, and the size of the classes
misc_like_routes <- function(like_routes_summary){
  d <- like_routes_summary
  slug <- function(x) str_replace_all(tolower(x), "[^a-z0-9]+", "_")
  routes <- d %>% filter(table == "routes")
  bars <- routes %>% mutate(bar = case_when(route == "click" ~ "click", str_detect(route, "^around") ~ "around", TRUE ~ "not_around")) %>%
    group_by(sample, W, R, route = bar) %>% summarize(p = sum(p), .groups = "drop") %>% filter(route != "click")
  bind_rows(
    bind_rows(routes, bars) %>%
      transmute(name = str_glue("likeroutes_{sample}_w{slug(W)}_{route}"), value = p,
                description = str_glue("Like routes, {sample} likes, like dated within {W}, played around = within {R}: ",
                                       "share of likes, {route}")),
    routes %>% distinct(sample, W, R, coverage, n_other, n_users_covered, p_never_all, p_never_datable, n_eff, max_weight) %>%
      pivot_longer(c(coverage, n_other, n_users_covered, p_never_all, p_never_datable, n_eff, max_weight), names_to = "metric") %>%
      transmute(name = str_glue("likeroutes_{sample}_w{slug(W)}_{metric}"), value,
                description = str_glue("Like routes, {sample} likes, like dated within {W}: {metric} ",
                                       "(coverage = share of the other likes that belong to users with a datable other like; p_never = share of other ",
                                       "likes never played, among all of them and among the datable ones; n_eff = effective number of datable songs)")),
    d %>% filter(table == "placebo") %>%
      transmute(name = str_glue("likeroutes_placebo_{sample}_w{slug(W)}_{comparison}_{bracket}"), value = share,
                description = str_glue("Like routes, {sample} likes, like dated within {W}: share of other likes played within {R} of the ",
                                       "{bracket} bracket (comparison: bracket moved {comparison})")),
    d %>% filter(table == "users", metric %in% c("n_users", "n_fav", "share_click", "share_click_late_first", "share_click_after_first")) %>%
      transmute(name = str_glue("likeroutes_users_{user_class}_{metric}"), value,
                description = str_glue("Like routes, users of class {user_class}: {metric}"))) %>%
    mutate(across(c(name, description), as.character))
}
