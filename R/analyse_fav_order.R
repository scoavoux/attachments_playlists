# Where do the favourites without a like click come from? ------
#
# Check written 2026-12-18. About half of the songs of the favourites have no like click (click_loved) on any of
# their plays (output/meth_likes_click_coverage.csv). The favourites playlist is ordered by date of the like, and the
# songs with a click ("anchors") have a known like date. So the position of a song without a click dates its like:
#  - before the first anchor of the list ("old_edge"): liked before the first like we recorded;
#  - after the last anchor ("new_edge");
#  - "between" two anchors: liked between their two dates (the "bracket").
# For a song between two anchors, the plays tell how it was liked:
#  - played_in_bracket      : the user played it in the bracket. The like may have come during a play, and the click
#                             is missing from the logs;
#  - first_played_after     : first played after the bracket: liked before ever playing it (from a page or a list);
#  - played_before_only     : last played before the bracket;
#  - played_before_and_after: played before and after the bracket, not within;
#  - never_played           : no play in the extract.
# The same is computed for the anchors themselves, from their neighbours (their own date left out): they are the
# benchmark. If the order is chronological, their like date falls in the bracket (like_in_bracket) and they are
# "played_in_bracket".
#
# The order is not assumed to be chronological. For each user, rho = Spearman correlation between position and like
# date over the anchors: its sign gives the direction of the list, its size says how chronological it is. Users
# are split in classes (user_class) and the tables are given by class:
#  - small_list  : fewer than min_songs songs in the favourites;
#  - few_anchors : fewer than min_anchors anchors (no direction);
#  - ordered     : |rho| >= rho_ordered;  loosely_ordered: |rho| >= rho_loose;  unordered: below.
# rank_bin: relative position in the list cut in n_bins, 1 = oldest side (not oriented for few_anchors).
#
# Plays: the stream extract (listened plays of songs, 2018+). A like given during a play that was not kept in the
# extract (skipped before it counts as listened) is seen here as a like without a play.
# Favourites: the user's favourites playlist in the playlists file (the largest one if several), in its order.
#
# Returns a list of count tables (no song or user id leaves DuckDB, except the bucket-local uid in `users`):
#  users (one row per user), bins (user_class x status x rank_bin), location (user_class x status x location x
#  play_cat x bracket_width x old_edge_gap x like_in_bracket).
make_fav_order_check <- function(streams_file, playlists_raw, playlists_file = s3_uri(playlists_key),
                                 min_songs = 20, min_anchors = 5, rho_ordered = 0.9, rho_loose = 0.5, n_bins = 20,
                                 user_subset = NULL){
  setup <- function(con){
    # one row per song of the list (first position if repeated), positions renumbered 1..n_fav. The list is the
    # user's largest Favourites playlist; a playlist that is twice in the raw file is read once (R/check_like_sources.R)
    like_sources_load_playlists(con, playlists_raw, playlists_file)
    DBI::dbExecute(con, "
      CREATE TEMP TABLE favord AS
      SELECT uid.uid, d.song_id,
        row_number() OVER (PARTITION BY uid.uid ORDER BY d.pos, d.song_id) AS pos, count(*) OVER (PARTITION BY uid.uid) AS n_fav
      FROM favpl d JOIN favbest USING (hashed_id, pid) JOIN uid USING (hashed_id)")
    DBI::dbExecute(con, "DROP TABLE favpl_raw; DROP TABLE favpl; DROP TABLE favpl_meta; DROP TABLE favbest;")
  }
  res <- fr_bucket_loop(streams_file, "fixed", user_subset = user_subset, setup = setup, fun = function(con, kept, b){
    DBI::dbExecute(con, "DROP TABLE IF EXISTS sp; DROP TABLE IF EXISTS f; DROP TABLE IF EXISTS usr; DROP TABLE IF EXISTS g; DROP TABLE IF EXISTS gg;")
    # plays of the songs of the favourites (all plays: no left-censoring selection here)
    DBI::dbExecute(con, "
      CREATE TEMP TABLE sp AS
      SELECT s.uid, fo.song_id, CAST(s.ts_listen AS DOUBLE) AS ts, s.click_loved
      FROM s JOIN favord fo ON s.uid = fo.uid AND TRY_CAST(s.song_id AS BIGINT) = fo.song_id")
    DBI::dbExecute(con, "
      CREATE TEMP TABLE f AS
      SELECT fo.uid, fo.song_id, fo.pos, fo.n_fav, ps.ts_first, ps.ts_last, ps.ts_like, ps.ts_like_last, ps.n_clk,
        CASE WHEN ps.ts_like IS NOT NULL THEN 'click' WHEN ps.ts_first IS NOT NULL THEN 'played_no_click'
             ELSE 'not_played' END AS status
      FROM favord fo JOIN uf USING (uid)
      LEFT JOIN (SELECT uid, song_id, min(ts) AS ts_first, max(ts) AS ts_last,
                   min(ts) FILTER (WHERE click_loved = 1) AS ts_like,
                   max(ts) FILTER (WHERE click_loved = 1) AS ts_like_last, count(*) FILTER (WHERE click_loved = 1) AS n_clk
                 FROM sp GROUP BY uid, song_id) ps USING (uid, song_id)")
    DBI::dbExecute(con, sprintf("
      CREATE TEMP TABLE usr AS
      WITH a AS (SELECT uid, rank() OVER (PARTITION BY uid ORDER BY pos) AS rp,
                   rank() OVER (PARTITION BY uid ORDER BY ts_like) AS rt
                 FROM f WHERE status = 'click'),
      r AS (SELECT uid, corr(rp, rt) AS rho FROM a GROUP BY uid),
      u AS (SELECT uid, any_value(n_fav) AS n_fav, count(*) FILTER (WHERE status = 'click') AS n_click,
              count(*) FILTER (WHERE status = 'played_no_click') AS n_played_no_click,
              count(*) FILTER (WHERE status = 'not_played') AS n_not_played
            FROM f GROUP BY uid)
      SELECT u.*, r.rho, CAST(uf.user_first AS DOUBLE) AS user_first,
        CASE WHEN u.n_fav < %d THEN 'small_list'
             WHEN u.n_click < %d OR r.rho IS NULL OR isnan(r.rho) THEN 'few_anchors'
             WHEN abs(r.rho) >= %f THEN 'ordered' WHEN abs(r.rho) >= %f THEN 'loosely_ordered'
             ELSE 'unordered' END AS user_class
      FROM u JOIN uf USING (uid) LEFT JOIN r USING (uid)", min_songs, min_anchors, rho_ordered, rho_loose))
    # direction: +1 if the like date grows with the position, -1 if it decreases, NULL if unknown
    DBI::dbExecute(con, sprintf("
      CREATE TEMP TABLE g AS
      WITH w AS (
        SELECT f.*, u.user_class, u.user_first,
          CASE WHEN u.user_class IN ('small_list', 'few_anchors') THEN NULL WHEN u.rho >= 0 THEN 1 ELSE -1 END AS dir,
          last_value(f.ts_like IGNORE NULLS) OVER (PARTITION BY f.uid ORDER BY f.pos
                                                   ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING) AS a_prev,
          first_value(f.ts_like IGNORE NULLS) OVER (PARTITION BY f.uid ORDER BY f.pos
                                                    ROWS BETWEEN 1 FOLLOWING AND UNBOUNDED FOLLOWING) AS a_next
        FROM f JOIN usr u USING (uid)),
      l AS (
        SELECT *,
          CASE WHEN a_prev IS NOT NULL AND a_next IS NOT NULL THEN 'between'
               WHEN a_prev IS NULL AND a_next IS NULL THEN 'no_anchor'
               WHEN dir IS NULL THEN 'edge_unknown_side'
               WHEN (a_prev IS NULL) = (dir = 1) THEN 'old_edge' ELSE 'new_edge' END AS location,
          CASE WHEN n_fav <= 1 THEN 0.5 WHEN dir = -1 THEN 1 - (pos - 1) / (n_fav - 1.0) ELSE (pos - 1) / (n_fav - 1.0) END AS r
        FROM w)
      SELECT *,
        CASE location WHEN 'between' THEN least(a_prev, a_next) WHEN 'new_edge' THEN coalesce(a_prev, a_next) END AS lo,
        CASE location WHEN 'between' THEN greatest(a_prev, a_next) WHEN 'old_edge' THEN coalesce(a_prev, a_next) END AS hi,
        CAST(least(floor(r * %d), %d - 1) + 1 AS INTEGER) AS rank_bin
      FROM l", n_bins, n_bins))
    # lo / hi NULL = open side (or no bracket at all: no_anchor, edge_unknown_side)
    DBI::dbExecute(con, "
      CREATE TEMP TABLE gg AS
      SELECT g.*, coalesce(i.n_in, 0) AS n_in
      FROM g LEFT JOIN (
        SELECT g.uid, g.song_id, count(*) AS n_in
        FROM g JOIN sp ON sp.uid = g.uid AND sp.song_id = g.song_id
          AND sp.ts >= coalesce(g.lo, -1e18) AND sp.ts <= coalesce(g.hi, 1e18)
        WHERE g.location IN ('between', 'old_edge', 'new_edge')
        GROUP BY g.uid, g.song_id) i USING (uid, song_id)")
    location <- DBI::dbGetQuery(con, "
      SELECT user_class, status, location,
        CASE WHEN location NOT IN ('between', 'old_edge', 'new_edge') THEN NULL
             WHEN ts_first IS NULL THEN 'never_played' WHEN n_in > 0 THEN 'played_in_bracket'
             WHEN hi IS NOT NULL AND ts_first > hi THEN 'first_played_after'
             WHEN lo IS NOT NULL AND ts_last < lo THEN 'played_before_only'
             ELSE 'played_before_and_after' END AS play_cat,
        CASE WHEN location <> 'between' THEN NULL WHEN hi - lo <= 86400 THEN '0: 1 day or less'
             WHEN hi - lo <= 7 * 86400 THEN '1: 2-7 days'
             WHEN hi - lo <= 30 * 86400 THEN '2: 8-30 days' WHEN hi - lo <= 180 * 86400 THEN '3: 31-180 days'
             ELSE '4: more than 180 days' END AS bracket_width,
        CASE WHEN location <> 'old_edge' THEN NULL WHEN hi - user_first <= 30 * 86400 THEN '1: 30 days or less'
             WHEN hi - user_first <= 365 * 86400 THEN '2: 31-365 days' ELSE '3: more than 365 days' END AS old_edge_gap,
        CASE WHEN status = 'click' AND location IN ('between', 'old_edge', 'new_edge')
             THEN ts_like >= coalesce(lo, -1e18) AND ts_like <= coalesce(hi, 1e18) END AS like_in_bracket,
        -- dating checks (stage 0 of notes/like_routes_plan.md): the two neighbours are in the wrong order for the
        -- direction of the list; the song has several like clicks (the like date used is the first one)
        CASE WHEN location <> 'between' OR dir IS NULL THEN NULL WHEN dir = 1 THEN a_prev > a_next ELSE a_prev < a_next END
          AS neighbours_inverted,
        CASE WHEN status <> 'click' THEN NULL WHEN n_clk = 1 THEN '1: one click'
             WHEN ts_like_last - ts_like <= 86400 THEN '2: several clicks within 1 day'
             WHEN ts_like_last - ts_like <= 30 * 86400 THEN '3: several clicks within 30 days'
             ELSE '4: several clicks over more than 30 days' END AS click_count,
        CAST(count(*) AS DOUBLE) AS n_songs
      FROM gg GROUP BY ALL")
    bins <- DBI::dbGetQuery(con, "
      SELECT user_class, status, rank_bin, CAST(count(*) AS DOUBLE) AS n_songs FROM g GROUP BY ALL")
    users <- DBI::dbGetQuery(con, "
      SELECT uid, user_class, CAST(n_fav AS DOUBLE) AS n_fav, CAST(n_click AS DOUBLE) AS n_click,
        CAST(n_played_no_click AS DOUBLE) AS n_played_no_click, CAST(n_not_played AS DOUBLE) AS n_not_played, rho
      FROM usr")
    DBI::dbExecute(con, "DROP TABLE sp; DROP TABLE f; DROP TABLE usr; DROP TABLE g; DROP TABLE gg;")
    list(location = location, bins = bins, users = users)
  })
  sum_by <- function(x) x %>% group_by(across(-n_songs)) %>% summarize(n_songs = sum(n_songs), .groups = "drop")
  list(location = as_tibble(sum_by(bind_rows(purrr::map(res, "location")))),
       bins = as_tibble(sum_by(bind_rows(purrr::map(res, "bins")))),
       users = as_tibble(bind_rows(purrr::map(res, "users"))),
       params = list(min_songs = min_songs, min_anchors = min_anchors, rho_ordered = rho_ordered,
                     rho_loose = rho_loose, n_bins = n_bins))
}

fav_order_status_labels <- c(click = "Like click seen", played_no_click = "Played, no like click", not_played = "Never played")
fav_order_play_labels <- c(played_in_bracket = "Played around the like", first_played_after = "First played after the like",
                           played_before_only = "Last played before the like",
                           played_before_and_after = "Played before and after, not around",
                           never_played = "Never played")

# One long table (output/fav_order_check.csv), column `table`:
#  - users          : users and songs by user_class; share of lists whose like date grows with the position;
#                     quartiles of rho and of the size of the list;
#  - rank_bins      : songs by user_class x status x rank_bin; share_of_status (where the songs of a status sit in
#                     the list) and share_of_bin (what a part of the list is made of);
#  - location       : songs by user_class x status x location; share_of_status;
#  - play_cat       : songs by user_class x status x location x play_cat; share within user_class x status x location;
#  - play_cat_width : the same for location = between, by width of the bracket;
#  - old_edge_gap   : songs of the old edge by time between the user's first play in the data and the first anchor;
#  - benchmark      : anchors whose own like date falls in the bracket of their neighbours;
#  - benchmark_width: the same for location = between, by width of the bracket;
#  - inverted       : songs between two anchors, by whether the two anchors are in the wrong order for the list;
#  - click_count    : anchors by number of like clicks and time between the first and the last.
summarise_fav_order <- function(fav_order_check, filename = out_path("fav_order_check.csv")){
  u <- fav_order_check$users; loc <- fav_order_check$location; bins <- fav_order_check$bins
  q <- function(x, p) if(length(x)) unname(quantile(x, p, na.rm = TRUE)) else NA_real_
  users <- u %>% group_by(user_class) %>%
    summarize(n_users = n(), n_songs = sum(n_fav), n_click = sum(n_click), n_played_no_click = sum(n_played_no_click),
              n_not_played = sum(n_not_played), share_like_date_grows_with_position = mean(rho > 0, na.rm = TRUE),
              abs_rho_p25 = q(abs(rho), .25), abs_rho_median = q(abs(rho), .5), abs_rho_p75 = q(abs(rho), .75),
              n_fav_median = q(n_fav, .5), n_fav_p90 = q(n_fav, .9), n_fav_max = max(n_fav), .groups = "drop") %>%
    pivot_longer(-user_class, names_to = "metric") %>% mutate(table = "users")
  cnt <- function(d, ..., within, tab){
    d %>% group_by(...) %>% summarize(n_songs = sum(n_songs), .groups = "drop") %>%
      group_by(across(all_of(within))) %>% mutate(share = n_songs / sum(n_songs)) %>% ungroup() %>% mutate(table = tab)
  }
  rank_bins <- cnt(bins, user_class, status, rank_bin, within = c("user_class", "status"), tab = "rank_bins") %>%
    rename(share_of_status = share) %>%
    group_by(user_class, rank_bin) %>% mutate(share_of_bin = n_songs / sum(n_songs)) %>% ungroup()
  located <- filter(loc, location %in% c("between", "old_edge", "new_edge"))
  res <- bind_rows(
    users,
    rank_bins,
    cnt(loc, user_class, status, location, within = c("user_class", "status"), tab = "location"),
    cnt(located, user_class, status, location, play_cat, within = c("user_class", "status", "location"), tab = "play_cat"),
    cnt(filter(located, location == "between"), user_class, status, bracket_width, play_cat,
        within = c("user_class", "status", "bracket_width"), tab = "play_cat_width"),
    cnt(filter(located, location == "old_edge"), user_class, status, old_edge_gap,
        within = c("user_class", "status"), tab = "old_edge_gap"),
    cnt(filter(located, status == "click"), user_class, status, location, like_in_bracket,
        within = c("user_class", "status", "location"), tab = "benchmark"),
    cnt(filter(located, status == "click", location == "between"), user_class, status, bracket_width, like_in_bracket,
        within = c("user_class", "status", "bracket_width"), tab = "benchmark_width"),
    cnt(filter(located, location == "between", !is.na(neighbours_inverted)), user_class, status, neighbours_inverted,
        within = c("user_class", "status"), tab = "inverted"),
    cnt(filter(loc, status == "click"), user_class, status, click_count,
        within = c("user_class", "status"), tab = "click_count")) %>%
    select(table, user_class, any_of(c("status", "location", "play_cat", "bracket_width", "old_edge_gap", "like_in_bracket",
                                       "neighbours_inverted", "click_count",
                                       "rank_bin", "metric", "value", "n_songs", "share", "share_of_status", "share_of_bin")))
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  res
}

# What each part of the favourites list is made of, oldest likes on the left (users of one class)
plot_fav_order_rank <- function(fav_order, user_class = "ordered", filename = out_path("fav_order_rank.png")){
  set_ggplot_options()
  cl <- user_class
  d <- fav_order %>% filter(table == "rank_bins", .data$user_class == cl) %>%
    mutate(status = factor(fav_order_status_labels[status], levels = rev(fav_order_status_labels)))
  nb <- max(d$rank_bin)
  nu <- fav_order$value[fav_order$table == "users" & fav_order$user_class == cl & fav_order$metric == "n_users"]
  gg <- ggplot(d, aes(rank_bin, share_of_bin, fill = status)) +
    geom_col(width = 1, colour = "white", linewidth = .2) +
    scale_x_continuous(breaks = c(1, nb), labels = c("Oldest likes", "Most recent likes"), expand = c(0, 0)) +
    scale_y_continuous(labels = scales::percent, expand = c(0, 0)) +
    scale_fill_manual(values = setNames(c("grey85", "grey55", "grey20"), rev(fav_order_status_labels))) +
    guides(fill = guide_legend(reverse = TRUE)) +
    labs(title = "Songs of the favourites list, by position in the list",
         x = str_glue("Position in the list ({nb} equal parts)"), y = "Share of the songs at this position", fill = NULL,
         caption = str_glue("{scales::comma(nu)} users whose list follows the date of the like (class: {cl}).")) +
    theme(legend.position = "bottom", plot.caption = element_text(hjust = 0), panel.grid = element_blank(),
          plot.margin = margin(10, 30, 10, 10))
  ggsave(filename, gg, width = 9, height = 5, bg = "white")
  filename
}

# Songs between two dated likes: were they played around the date of their like? Anchors (like click seen) as benchmark
plot_fav_order_bracket <- function(fav_order, user_class = "ordered", filename = out_path("fav_order_bracket.png")){
  set_ggplot_options()
  cl <- user_class
  pl <- fav_order_play_labels[names(fav_order_play_labels) != "never_played"] # not_played songs are left out
  d <- fav_order %>% filter(table == "play_cat_width", .data$user_class == cl, status != "not_played") %>%
    mutate(status = factor(fav_order_status_labels[status], levels = fav_order_status_labels),
           play_cat = factor(pl[play_cat], levels = rev(pl)),
           bracket_width = str_remove(bracket_width, "^\\d: "),
           bracket_width = factor(bracket_width, levels = c("1 day or less", "2-7 days", "8-30 days", "31-180 days", "more than 180 days")))
  gg <- ggplot(d, aes(bracket_width, share, fill = play_cat)) +
    geom_col(width = .8, colour = "white", linewidth = .3, show.legend = TRUE) +
    facet_wrap(~status, nrow = 1) +
    scale_y_continuous(labels = scales::percent, expand = c(0, 0)) +
    scale_fill_manual(values = setNames(c("grey90", "grey70", "grey45", "grey15"), rev(pl)), drop = FALSE) +
    coord_flip() +
    labs(title = "Songs between two dated likes: when were they played?",
         x = "Time between the two dated likes", y = "Share of the songs", fill = NULL,
         caption = str_glue("Users whose list follows the date of the like (class: {cl}).\n",
                            "\"Around the like\" = between the dates of the nearest dated likes before and after in the list.")) +
    theme(legend.position = "bottom", plot.caption = element_text(hjust = 0), panel.grid = element_blank(),
          panel.spacing.x = grid::unit(2.5, "lines"), plot.margin = margin(10, 25, 10, 10)) +
    guides(fill = guide_legend(reverse = TRUE, nrow = 2))
  ggsave(filename, gg, width = 11, height = 5, bg = "white")
  filename
}

# PROVISIONAL (2026-12-18): first version of the like routes figure, drawn from the outputs of the order check.
# It will change with the rest of notes/like_routes_plan.md (narrower windows, placebo window, source of the plays).
# How songs enter the Favourites, in two steps:
#  1. share of likes clicked while playing, among all favourites after the user's first dated like (that like is
#     left out: it is a click by construction);
#  2. the other likes are split by plays around the like, on those that the neighbouring songs in the list date
#     within `windows` days (one panel per window; a window missing from the data is not drawn).
like_routes_labels <- c(first_played_after = "First played later", played_before_and_after = "Played earlier",
                        played_before_only = "Played earlier", never_played = "Never played")
summarise_like_routes_prototype <- function(fav_order, user_class = "ordered", windows = c(1, 7)){
  d <- filter(fav_order, .data$user_class == !!user_class)
  loc <- filter(d, table == "location")
  stopifnot(user_class %in% c("ordered", "loosely_ordered", "unordered")) # the other classes have no direction
  after_first <- loc$location %in% c("between", "new_edge")
  n_click <- sum(loc$n_songs[loc$status == "click" & after_first])
  n_other <- sum(loc$n_songs[loc$status != "click" & after_first])
  p_click <- n_click / (n_click + n_other)
  # upper bound in days of each width bin ("0: 1 day or less" -> 1, "1: 2-7 days" -> 7, older runs "1: 7 days or less" -> 7)
  w <- filter(d, table == "play_cat_width", status != "click") %>%
    mutate(upper = as.numeric(str_match(bracket_width, "(\\d+) days?( or less)?$")[, 2]),
           upper = if_else(str_detect(bracket_width, "more than"), Inf, upper))
  windows <- windows[windows %in% w$upper] # only windows that end a width bin of this run
  if(!length(windows)) stop("No requested window ends a bracket width bin of this run")
  purrr::map_dfr(windows, function(x){
    o <- filter(w, upper <= x) %>% group_by(play_cat) %>% summarize(n = sum(n_songs), .groups = "drop")
    o <- mutate(o, p = n / sum(n) * (1 - p_click))
    bind_rows(
      tibble(route = "click", detail = "all", p = p_click, n = n_click),
      filter(o, play_cat == "played_in_bracket") %>% transmute(route = "played_around", detail = "all", p, n),
      filter(o, play_cat != "played_in_bracket") %>% mutate(detail = like_routes_labels[play_cat]) %>%
        group_by(detail) %>% summarize(p = sum(p), n = sum(n), .groups = "drop") %>% mutate(route = "not_played_around")) %>%
      mutate(window_days = x)
  })
}

plot_like_routes_prototype <- function(fav_order, user_class = "ordered", windows = c(1, 7),
                                       filename = out_path("like_routes_prototype.png")){
  set_ggplot_options()
  routes <- c(click = "Liked\nwhile playing", played_around = "Played around\nthe like", not_played_around = "Not played\naround the like")
  details <- c("all", "First played later", "Played earlier", "Never played")
  res <- summarise_like_routes_prototype(fav_order, user_class, windows) %>%
    mutate(route = factor(routes[route], levels = routes), detail = factor(detail, levels = details),
           window = if_else(window_days == 1, "Like dated within 1 day", str_glue("Like dated within {window_days} days")),
           window = forcats::fct_reorder(window, window_days))
  tot <- res %>% group_by(window, route) %>% summarize(p = sum(p), .groups = "drop")
  seg <- res %>% filter(detail != "all") %>% arrange(window, detail) %>% group_by(window) %>%
    mutate(mid = cumsum(p) - p / 2, dark = detail == "First played later") %>% ungroup()
  gg <- ggplot(res, aes(route, p)) +
    geom_col(aes(fill = detail), width = .8, colour = "white", linewidth = .8, position = position_stack(reverse = TRUE)) +
    geom_text(data = tot, aes(label = scales::percent(p, accuracy = 1)), vjust = -.5, size = 4.5) +
    geom_text(data = seg, aes(y = mid, label = str_glue("{detail} ({scales::percent(p, accuracy = 1)})"), colour = dark),
              size = 2.6, show.legend = FALSE) +
    facet_wrap(~window, nrow = 1) +
    scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "black")) +
    scale_x_discrete(drop = FALSE) +
    scale_fill_manual(values = setNames(c("grey15", "grey35", "grey65", "grey82"), details), guide = "none") +
    scale_y_continuous(labels = scales::percent, expand = expansion(mult = c(0, .1))) +
    labs(x = NULL, y = "Share of likes", title = "How songs enter the Favourites",
         subtitle = "Provisional figure",
         caption = paste0("Likes of users whose Favourites list follows the order of the likes.\n",
                          "A like made outside a play is dated by the neighbouring songs in the list;\n",
                          "\"around the like\" = between these two dates.")) +
    theme(panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(), plot.caption = element_text(hjust = 0),
          plot.subtitle = element_text(colour = "grey40"), panel.spacing.x = grid::unit(2, "lines"))
  ggsave(filename, gg, width = max(8, 5.5 * n_distinct(res$window)), height = 5.5, bg = "white")
  filename
}
