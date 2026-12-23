# Archiving regimes from the logs — EXPLORATORY ------
#
# Revised 2026-11-19 (branch regimes-genre-v2): three-way typology agreed with
# the PI, replacing the rule "flow = own-library share < 20%" (41% "flow",
# which lumped album/artist-page listeners together with people living in the
# recommendation flow, contradicting the interviews). Thresholds are
# EXPLORATORY (parameter `regime_params` in _targets.R).
#
# Qualitative typology (interviews):
#  (i)   "cocon du flux": living in the flow, memory of one's taste delegated
#        to history / recommendations, little or no inscription;
#  (ii)  "one big playlist": everything liked goes into the favourites (one
#        main list), which is listened to as such;
#  (iii) "distillation": liked music is redistributed into several personal
#        playlists that are actually played;
#  plus, from the logs, a "catalogue" regime: self-directed listening through
#  album / artist pages, search and the collection, without much archiving.
#
# 1. Three-way family of each play (make_context_family_mapping(),
#    ctx_family_annotate_sql). From the source of the play
#    (R/analyse_like_dynamics.R: favourites / own_playlist / album_artist /
#    search / algorithmic / editorial / other) and the detailed context:
#    - archive   : favourites + the user's own playlists (context_id matches
#                  one of the user's playlists, or the loved-tracks page);
#    - catalogue : self-directed: album and artist pages, search, collection /
#                  saved albums and artists (incl. shuffled_collection: PI's
#                  decision), profile pages, history, recently played, and
#                  OTHER people's playlists chosen by the user;
#    - delegated : algorithmic + editorial (Flow, mixes, radios, editorial
#                  playlists);
#    - other     : unknown / residual (track_api, notifications, home-page
#                  tracks, "unknown"...).
#    Playlist-type contexts (detail contains "playlist": playlist_page,
#    profile_playlists, recently_played_playlist, dynamic_page_playlist,
#    playlist_api, menu_panel_playlist, search_playlist...) are resolved
#    EXPLICITLY at the play level, in this order:
#      a. context_id = one of the user's playlists / favourites -> archive
#         (except radio-type contexts, source_base algorithmic, e.g.
#         playlist_radio seeded by the favourites: delegated);
#      b. context_id = a scraped Deezer editorial playlist
#         (records_w3/playlists_editorial/deezer_editorial_playlists.csv, all
#         account types) -> delegated;
#      c. context_4 = edito -> delegated;
#      d. context_4 in unknown_id_context_4 (ext / other / NA): -> other. Check
#         on the full extract (2026-11-19, aggregate counts): for these
#         playlist contexts (e.g. other/playlist_page 6.8M plays,
#         ext/playlist_page 5.4M), the context_id matches NO playlist of any
#         respondent and no editorial playlist, so it is not interpretable;
#      e. otherwise (organic, someone else's playlist chosen by the user)
#         -> catalogue.
#    The rules per (context_4, detail) are documented in
#    output/chk_context_mapping.csv (columns family_*), and the realised
#    play counts per family in output/rq1_flow_shares_by_context.csv.
#
# 2. Features, per user, over the whole window (period "all") and per calendar
#    year ("2018".."2023"; 2023 = January to May only):
#    - share_archive / share_catalogue / share_delegated: shares among plays of
#      KNOWN family (denominator excludes "other"; main choice: "other" mixes
#      unidentifiable contexts and would mechanically lower all three shares,
#      i.e. push users to "mixed", for users whose device/app reports
#      uninformative contexts); share_*_all: same with all plays in the
#      denominator (robustness, reported with denom = "all"); share_other =
#      other / all plays;
#    - share_fav, share_own_pl (of all plays), fav_share_own = favourites plays
#      / archive plays; likes_per_1000; concentration of archive plays across
#      own playlists incl. favourites: hhi, eff_n_pl = exp(Shannon entropy),
#      n_pl_ge_N = own playlists (excl. favourites) with >= N plays;
#      n_personal_playlists; redistribution of likes (period "all").
#
# 3. Regimes (classify_regimes_3way(); users with fewer than min_plays plays,
#    all plays, are "insufficient_data"; min_plays = 1000 for the whole window,
#    min_plays_year = 500 per calendar year):
#      flow      : share_delegated >= t
#      archive   : share_archive >= t, split as before into
#                  big_playlist : fav_share_own >= t2 OR eff_n_pl < eff_big
#                  distillation : the rest of archive users, i.e. archive plays spread over several own playlists
#                  (2026-12-17: includes the former "archive_other", users between 2 and 3 effective playlists or
#                  with fewer than 3 regularly played ones; same profile as distillation on a smaller scale)
#      catalogue : share_catalogue >= t
#      mixed     : none of the three >= t.
#    If t < 0.5 two shares can both pass: the dominant one (argmax among those
#    >= t) wins; the number of users qualifying twice and of exact ties is
#    reported (output/rq1_regimes_qualification.csv). Main t = t_main (0.4); grid
#    t_grid (0.3 ... 0.5) plus "plurality" (argmax of the three shares, no
#    threshold, never "mixed"); both denominators.
# 4. Data-driven check: Gaussian mixture (mclust, if installed) or k-means on
#    standardised features, k = 3..5, cross-tabulated with the main regimes
#    (adjusted Rand index). Cheap (one row per user), kept.
# Validation against the interviewees' qualitative classification: see
# validate_regimes_interviews() (hook, needs a mapping interviewee -> panel id
# that may not exist).

regime_families <- c("archive", "catalogue", "delegated", "other")

# Track membership of the respondents' playlists (incl. favourites) ------
# Local parquet: hashed_id, pid (normalised playlist id), is_fav, song_id
# (BIGINT). Reads the tracks column of the playlists file on S3 (<= 285 MB).
make_playlist_membership_file <- function(playlists_raw, path = temp_path("playlist_membership")){
  unlink(path, recursive = TRUE)
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  # Filter to the respondents' playlists BEFORE unnesting the track lists, no
  # DISTINCT (a track repeated in a playlist is rare; downstream counts distinct)
  con <- duck_connect(memory_limit = "2GB", threads = 1)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbExecute(con, "SET http_timeout = 60000; SET http_retries = 5;")
  duckdb::duckdb_register(con, "ownpl", user_playlist_ids(playlists_raw))
  DBI::dbExecute(con, "CREATE OR REPLACE TEMP MACRO normid(x) AS
    coalesce(CAST(TRY_CAST(x AS BIGINT) AS VARCHAR), CAST(x AS VARCHAR))")
  DBI::dbExecute(con, sprintf("
    COPY (
      SELECT hashed_id, pid, is_fav, TRY_CAST(song_id AS BIGINT) AS song_id
      FROM (SELECT o.hashed_id, o.pid, o.is_fav, unnest(p.tracks.list).element AS song_id
            FROM read_parquet('%s') p
            JOIN ownpl o ON normid(p.playlist_id) = o.pid AND p.hashed_id = o.hashed_id)
      WHERE song_id IS NOT NULL
    ) TO '%s' (FORMAT parquet, COMPRESSION zstd)", s3_uri(playlists_key), file.path(path, "membership.parquet")))
  path
}

# Ids of the scraped Deezer editorial playlists (normalised strings)
read_editorial_playlist_ids <- function(file){
  readr::read_csv(file, show_col_types = FALSE, col_types = readr::cols(.default = "c")) %>%
    transmute(pid = normid_r(id)) %>% filter(!is.na(pid)) %>% distinct()
}

# Three-way family rules per (context_4, detail) ------
# Adds to the context mapping (make_context_mapping()): is_playlist_ctx,
# family_base (no id match), family_if_own_id (context_id = one of the user's
# playlists), family_if_editorial_id (context_id = an editorial playlist), and
# a readable family_rule. Writes output/chk_context_mapping.csv (the only
# writer of that file).
make_context_family_mapping <- function(context_mapping, params, filename = out_path("chk_context_mapping.csv")){
  unk <- params$unknown_id_context_4
  m <- context_mapping %>%
    mutate(is_playlist_ctx = str_detect(context_detail, regex(params$playlist_ctx, ignore_case = TRUE)) &
             source_base != "algorithmic",
           family_base = case_when(source_base == "favourites" ~ "archive",
                                   source_base %in% c("algorithmic", "editorial") ~ "delegated",
                                   is_playlist_ctx & context_4 %in% unk ~ "other",
                                   is_playlist_ctx ~ "catalogue",
                                   source_base %in% c("search", "album_artist") ~ "catalogue",
                                   TRUE ~ "other"),
           family_if_own_id = ifelse(source_base == "algorithmic", "delegated", "archive"),
           family_if_editorial_id = ifelse(is_playlist_ctx, "delegated", family_base),
           # main family of the pair given the observed id matches (plays whose
           # id matches the user's playlists / not), for reading the table
           share_id_own = (n_id_is_favourites + n_id_is_own_playlist) / n_plays,
           family_rule = str_glue("own id -> {family_if_own_id}; editorial id -> {family_if_editorial_id}; else -> {family_base}"))
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(arrange(m, desc(n_plays)), filename)
  # the counts by cell of users stay in the mapping's target: the family map must not change when users move
  # between cells (the passes that read it would run again for nothing)
  attr(m, "by_cell") <- NULL
  m
}

# SQL (over s0, from fr_bucket_loop) adding `detail` (lumped), `source` and the
# three-way `family` to each play: the one play classification of the like
# dynamics, liked listening, played playlists and regimes analyses. Needs the
# tables ctxmap, ownpl_u and edids (registered by ctx_family_setup()).
# `source` follows `family` (2026-12-12, Gemini review E2/D2): favourites /
# own_playlist only when the play counts as archive (not a radio seeded by the
# user's playlist: that stays algorithmic); a scraped editorial playlist played
# from a playlist context is editorial.
ctx_family_annotate_sql <- "
  SELECT s0.uid, s0.ts_listen, s0.song_id, s0.click_loved,
    coalesce(s0.context_4, 'NA') AS context_4,
    coalesce(s0.context_detail, 'NA') AS context_detail,
    coalesce(m.detail_lumped, '(other values)') AS detail,
    s0.context_id,
    CASE WHEN o.is_fav AND coalesce(m.own_playlist_allowed, true) AND coalesce(m.family_if_own_id, 'archive') = 'archive' THEN 'favourites'
         WHEN o.pid IS NOT NULL AND coalesce(m.own_playlist_allowed, true) AND coalesce(m.family_if_own_id, 'archive') = 'archive' THEN 'own_playlist'
         WHEN (o.pid IS NULL OR NOT coalesce(m.own_playlist_allowed, true)) AND e.pid IS NOT NULL AND coalesce(m.is_playlist_ctx, false) THEN 'editorial'
         ELSE coalesce(m.source_base, 'other') END AS source,
    CASE WHEN o.pid IS NOT NULL AND coalesce(m.own_playlist_allowed, true) THEN coalesce(m.family_if_own_id, 'archive')
         WHEN e.pid IS NOT NULL THEN coalesce(m.family_if_editorial_id, 'other')
         ELSE coalesce(m.family_base, 'other') END AS family
  FROM s0
  LEFT JOIN ctxmap m ON coalesce(s0.context_4, 'NA') = m.context_4
                    AND coalesce(s0.context_detail, 'NA') = m.context_detail
  LEFT JOIN ownpl_u o ON s0.uid = o.uid AND s0.context_id = o.pid
  LEFT JOIN edids e ON s0.context_id = e.pid"

ctx_family_setup <- function(context_family_map, playlists_raw, editorial_ids){
  force(context_family_map); force(playlists_raw); force(editorial_ids)
  function(con){
    duckdb::duckdb_register(con, "ctxmap_r", select(context_family_map, context_4, context_detail, detail_lumped, source_base,
                                                    own_playlist_allowed, is_playlist_ctx, family_base,
                                                    family_if_own_id, family_if_editorial_id))
    DBI::dbExecute(con, "CREATE TEMP TABLE ctxmap AS SELECT * FROM ctxmap_r")
    duckdb::duckdb_register(con, "ownpl_r", user_playlist_ids(playlists_raw))
    DBI::dbExecute(con, "CREATE TEMP TABLE ownpl_u AS
      SELECT uid.uid, o.pid, o.is_fav FROM ownpl_r o JOIN uid USING (hashed_id)")
    duckdb::duckdb_register(con, "edids_r", editorial_ids)
    DBI::dbExecute(con, "CREATE TEMP TABLE edids AS SELECT DISTINCT pid FROM edids_r")
  }
}

# Play profiles per user and year (one pass over the detailed-context extract,
# all plays, no censoring) ------
# With `cells`: by_ctx keeps the cell (subset_user_play_profiles() gives a sample's object).
make_user_play_profiles <- function(streams_file, context_family_map, playlists_raw, playlist_membership_file,
                                    editorial_raw_file, user_subset = NULL, cells = NULL){
  mem <- sprintf("read_parquet('%s/*.parquet')", playlist_membership_file)
  setup0 <- ctx_family_setup(context_family_map, playlists_raw, read_editorial_playlist_ids(editorial_raw_file))
  setup <- function(con){
    setup0(con)
    fr_cells_setup(con, cells)   # uid_cell: by_ctx is grouped by cell in one pass
    DBI::dbExecute(con, sprintf("CREATE TEMP TABLE mem AS
      SELECT uid.uid, m.pid, m.is_fav, m.song_id FROM %s m JOIN uid USING (hashed_id)", mem))
  }
  res <- fr_bucket_loop(streams_file, "fixed", user_subset = user_subset,
                        extra_cols = c("context_detail", "context_id"),
                        setup = setup, annotate_sql = ctx_family_annotate_sql,
                        fun = function(con, kept, b){
    yr <- "CAST(year(epoch_ms(CAST(ts_listen AS BIGINT) * 1000)) AS INTEGER)"
    q <- function(sql) tibble::as_tibble(DBI::dbGetQuery(con, sql))
    list(
      by_source = q(sprintf("
        SELECT uid.hashed_id, %s AS year, source, family, CAST(count(*) AS DOUBLE) AS n_plays,
          CAST(sum(click_loved) AS DOUBLE) AS n_likes
        FROM s JOIN uid USING (uid) GROUP BY ALL", yr)),
      # aggregate over users: realised family per context (documentation)
      by_ctx = q(sprintf("
        SELECT c.cell, context_4, context_detail, source, family, CAST(count(*) AS DOUBLE) AS n_plays
        FROM s %s GROUP BY ALL", fr_cell_join("s"))),
      pl_plays = q(sprintf("
        SELECT uid.hashed_id, %s AS year,
          CASE WHEN source = 'favourites' THEN '__favourites__' ELSE context_id END AS pid,
          source = 'favourites' AS is_fav, CAST(count(*) AS DOUBLE) AS n_plays
        FROM s JOIN uid USING (uid)
        WHERE family = 'archive' AND source IN ('favourites', 'own_playlist') GROUP BY ALL", yr)),
      liked = q("
        WITH lk AS (SELECT DISTINCT uid, TRY_CAST(song_id AS BIGINT) AS song_id FROM s WHERE click_loved = 1),
        m AS (SELECT uid, song_id, bool_or(is_fav) AS in_fav, bool_or(NOT is_fav) AS in_other
              FROM mem WHERE uid IN (SELECT uid FROM lk) GROUP BY uid, song_id)
        SELECT uid.hashed_id, CAST(count(*) AS DOUBLE) AS n_liked_songs,
          CAST(count(*) FILTER (WHERE m.in_fav) AS DOUBLE) AS n_liked_in_fav,
          CAST(count(*) FILTER (WHERE m.in_other) AS DOUBLE) AS n_liked_in_other_pl,
          CAST(count(*) FILTER (WHERE m.in_fav OR m.in_other) AS DOUBLE) AS n_liked_in_any_pl
        FROM lk LEFT JOIN m USING (uid, song_id) JOIN uid USING (uid)
        GROUP BY uid.hashed_id"))
  })
  con <- duck_connect(memory_limit = "1500MB", threads = 2)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  sub <- ""
  if(!is.null(user_subset)){
    duckdb::duckdb_register(con, "user_subset", tibble::tibble(hashed_id = user_subset))
    sub <- "WHERE hashed_id IN (SELECT hashed_id FROM user_subset)"
  }
  fav_tracks <- tibble::as_tibble(DBI::dbGetQuery(con, sprintf("
    WITH m AS (SELECT hashed_id, song_id, bool_or(is_fav) AS in_fav, bool_or(NOT is_fav) AS in_other
               FROM %s %s GROUP BY hashed_id, song_id)
    SELECT hashed_id, CAST(count(*) FILTER (WHERE in_fav) AS DOUBLE) AS n_fav_tracks,
      CAST(count(*) FILTER (WHERE in_fav AND in_other) AS DOUBLE) AS n_fav_tracks_in_other_pl,
      CAST(count(*) FILTER (WHERE in_other) AS DOUBLE) AS n_tracks_other_pl
    FROM m GROUP BY hashed_id", mem, sub)))
  # per-user tables: sorted, so that the target (and the sums of floats made from it, e.g. the concentration of
  # plays per year in compute_regime_features()) does not depend on the order in which DuckDB returns the rows
  list(by_source = bind_rows(purrr::map(res, "by_source")) %>% arrange(hashed_id, year, source, family),
       by_ctx = bind_cells(res, "by_ctx", cells) %>%
         group_by(across(any_of("cell")), context_4, context_detail, source, family) %>% summarize(n_plays = sum(n_plays), .groups = "drop"),
       pl_plays = bind_rows(purrr::map(res, "pl_plays")) %>% arrange(hashed_id, year, pid, is_fav),
       liked = bind_rows(purrr::map(res, "liked")) %>% arrange(hashed_id),
       fav_tracks = fav_tracks)
}

subset_user_play_profiles <- function(profiles, users, cells){
  list(by_source = of_users(profiles$by_source, users),
       by_ctx = in_cells(profiles$by_ctx, cells) %>%
         group_by(context_4, context_detail, source, family) %>% summarize(n_plays = sum(n_plays), .groups = "drop"),
       pl_plays = of_users(profiles$pl_plays, users),
       liked = of_users(profiles$liked, users),
       fav_tracks = of_users(profiles$fav_tracks, users))
}

# Realised plays per family, by (context_4, detail) and overall. Writes
# output/rq1_flow_shares_by_context.csv.
summarise_context_family_plays <- function(profiles, filename = out_path("rq1_flow_shares_by_context.csv")){
  d <- profiles$by_ctx
  res <- bind_rows(
    d %>% group_by(family) %>% summarize(n_plays = sum(n_plays), .groups = "drop") %>%
      mutate(table = "overall", context_4 = "(all)", context_detail = "(all)", source = "(all)"),
    d %>% group_by(source, family) %>% summarize(n_plays = sum(n_plays), .groups = "drop") %>%
      mutate(table = "by_source", context_4 = "(all)", context_detail = "(all)"),
    d %>% mutate(table = "by_context")) %>%
    group_by(table, context_4, context_detail, source) %>%
    mutate(share_within = n_plays / sum(n_plays)) %>% ungroup() %>%
    mutate(share_of_all_plays = n_plays / sum(d$n_plays)) %>%
    select(table, context_4, context_detail, source, family, n_plays, share_within, share_of_all_plays) %>%
    arrange(table, desc(n_plays))
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  res
}

# Where the plays come from (RQ1), from summarise_context_family_plays(): share of all the sample's plays by source,
# sources grouped by family (archive, catalogue, delegated, other), pooled over users (every play counts once). A
# source split over two families (search, other) is shown once per family. Writes
# output/<sample>/rq1_flow_shares_by_source.png.
flow_family_labels <- c(archive = "Archive", catalogue = "Catalogue\n(self-directed)",
                        delegated = "Delegated\n(algorithmic + editorial)", other = "Other / unknown")
plot_plays_by_source <- function(context_family_plays, filename = out_path("rq1_flow_shares_by_source.png")){
  set_ggplot_options()
  fam <- context_family_plays %>% filter(table == "overall", family %in% names(flow_family_labels)) %>%
    mutate(family = factor(family, levels = names(flow_family_labels))) %>% arrange(family) %>%
    transmute(family = as.character(family),
              family_lab = str_glue("{flow_family_labels[family]}\n{scales::percent(share_of_all_plays, accuracy = 1)}"))
  d <- context_family_plays %>% filter(table == "by_source") %>%
    group_by(family, source) %>% summarize(share = sum(share_of_all_plays), .groups = "drop") %>%
    inner_join(fam, by = "family") %>%
    mutate(family_lab = factor(family_lab, levels = fam$family_lab),
           # an organic play of a playlist that is neither the user's own nor a Deezer editorial one: another
           # user's or curator's playlist chosen by the user (catalogue), not an unknown source
           source_lab = ifelse(family == "catalogue" & source == "other", "Other users' playlists",
                               coalesce(unname(stream_source_labels[source]), source))) %>%
    filter(share >= .0005) %>%   # a source with almost no play in a family (search counted as other) is left out
    arrange(family_lab, share) %>% mutate(row = factor(paste(family, source), levels = unique(paste(family, source))))
  lab <- setNames(d$source_lab, as.character(d$row))
  gg <- ggplot(d, aes(share, row, fill = source_lab)) +
    geom_col(width = .75, show.legend = FALSE) +
    geom_text(aes(label = scales::percent(share, accuracy = .1)), hjust = -.1, size = 3.3) +
    scale_y_discrete(labels = lab) +
    scale_x_continuous(labels = scales::percent, expand = expansion(mult = c(0, .15))) +
    scale_fill_manual(values = c(source_colours, "Other users' playlists" = unname(playlist_source_colours["Other users' playlists"])),
                      na.value = "grey70") +
    facet_grid(family_lab ~ ., scales = "free_y", space = "free_y", switch = "y") +
    labs(x = "Share of all plays (pooled over users)", y = NULL,
         caption = "Every play counts once (heavy listeners weigh more).\nSources under 0.05% of plays are not drawn; family totals include them.") +
    theme(strip.placement = "outside", strip.text.y.left = element_text(angle = 0, hjust = 1),
          plot.caption = element_text(hjust = 0), plot.caption.position = "plot")
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  ggsave(filename, gg, width = 10.5, height = 5.2, bg = "white")
  filename
}

# Numbers of the flow for misc_numbers: pooled shares of all plays by family and by source within family, and by
# family among the plays of known family (other out: the denominator of the users' shares of Figure 1b).
misc_flow <- function(context_family_plays){
  ov <- context_family_plays %>% filter(table == "overall")
  known <- sum(ov$n_plays[ov$family != "other"])
  bind_rows(
    ov %>% filter(family != "other") %>%
      transmute(name = str_glue("flow_share_known_plays_{family}"), value = n_plays / known,
                description = str_glue("Share of the plays of known family (pooled over users) of family {family}")),
    context_family_plays %>% filter(table == "overall") %>%
      transmute(name = str_glue("flow_share_plays_{family}"), value = share_of_all_plays,
                description = str_glue("Share of all plays (pooled over users) of family {family}")),
    context_family_plays %>% filter(table == "by_source") %>%
      group_by(family, source) %>% summarize(value = sum(share_of_all_plays), .groups = "drop") %>%
      transmute(name = str_glue("flow_share_plays_{family}_{source}"), value,
                description = str_glue("Share of all plays (pooled over users) from source {source}, family {family}",
                                       "{ifelse(family == 'catalogue' & source == 'other', ' (organic plays of playlists of other users or curators)', '')}")),
    tibble(name = "flow_n_plays", value = sum(context_family_plays$n_plays[context_family_plays$table == "overall"]),
           description = "Number of plays of the sample (all families)")) %>%
    mutate(name = as.character(name), description = as.character(description))
}

# Features per user x period ------
compute_regime_features <- function(profiles, playlists_raw, params){
  add_all <- function(d, keys, vals) bind_rows(
    mutate(d, period = as.character(year)),
    d %>% group_by(across(all_of(keys))) %>% summarize(across(all_of(vals), sum), .groups = "drop") %>%
      mutate(period = "all")) %>% select(-any_of("year"))
  bs <- add_all(profiles$by_source, c("hashed_id", "source", "family"), c("n_plays", "n_likes"))
  wide <- bs %>% group_by(hashed_id, period) %>%
    # (n_plays is summed LAST: the specific sums need the per-row column)
    summarize(n_archive = sum(n_plays[family == "archive"]), n_catalogue = sum(n_plays[family == "catalogue"]),
              n_delegated = sum(n_plays[family == "delegated"]), n_other = sum(n_plays[family == "other"]),
              n_fav = sum(n_plays[family == "archive" & source == "favourites"]),
              n_own = sum(n_plays[family == "archive" & source == "own_playlist"]),
              n_likes = sum(n_likes), n_plays = sum(n_plays), .groups = "drop") %>%
    mutate(n_known = n_archive + n_catalogue + n_delegated,
           share_archive = n_archive / n_known, share_catalogue = n_catalogue / n_known,
           share_delegated = n_delegated / n_known,
           share_archive_all = n_archive / n_plays, share_catalogue_all = n_catalogue / n_plays,
           share_delegated_all = n_delegated / n_plays, share_other = n_other / n_plays,
           share_fav = n_fav / n_plays, share_own_pl = n_own / n_plays,
           likes_per_1000 = 1000 * n_likes / n_plays,
           fav_share_own = ifelse(n_fav + n_own > 0, n_fav / (n_fav + n_own), NA_real_))
  pp <- add_all(profiles$pl_plays, c("hashed_id", "pid", "is_fav"), "n_plays")
  conc <- pp %>% group_by(hashed_id, period) %>%
    mutate(N = ifelse(period == "all", params$n_min_plays_pl, params$n_min_plays_pl_year), p = n_plays / sum(n_plays)) %>%
    summarize(hhi = sum(p^2), eff_n_pl = exp(-sum(p * log(p))),
              n_pl_ge_N = sum(!is_fav & n_plays >= N[1]), n_own_pl_played = sum(!is_fav), .groups = "drop")
  npl <- playlists_raw %>% filter(!(title %in% favorites_playlists_titles)) %>% count(hashed_id, name = "n_personal_playlists")
  red <- profiles$liked %>% full_join(profiles$fav_tracks, by = "hashed_id") %>%
    transmute(hashed_id, period = "all", n_liked_songs,
              share_liked_in_other_pl = n_liked_in_other_pl / n_liked_songs,
              share_liked_in_fav = n_liked_in_fav / n_liked_songs,
              share_liked_in_any_pl = n_liked_in_any_pl / n_liked_songs,
              n_fav_tracks, share_fav_tracks_in_other_pl = ifelse(n_fav_tracks > 0, n_fav_tracks_in_other_pl / n_fav_tracks, NA_real_))
  wide %>% left_join(conc, by = c("hashed_id", "period")) %>%
    mutate(across(c(eff_n_pl, n_pl_ge_N, n_own_pl_played), ~coalesce(.x, 0))) %>%
    left_join(npl, by = "hashed_id") %>% mutate(n_personal_playlists = coalesce(n_personal_playlists, 0L)) %>%
    left_join(red, by = c("hashed_id", "period"))
}

# Classification ------
regime_levels <- c("flow", "catalogue", "big_playlist", "distillation", "mixed", "insufficient_data")
regime3_levels <- c("flow", "catalogue", "archive", "mixed", "insufficient_data")

rule_label <- function(t) ifelse(is.na(t), "plurality", sprintf("t%.2f", t))

# t: threshold (NA = plurality, argmax of the three shares); denom: "known"
# (shares among plays of known family; main) or "all" (all plays incl. other).
# Returns features' keys + regime, regime3, n_qualify (shares >= t), tie (the
# dominant qualifying share is tied).
classify_regimes_3way <- function(features, t, denom = "known", params){
  p <- params
  sfx <- ifelse(denom == "all", "_all", "")
  M <- as.matrix(features[, paste0(c("share_archive", "share_catalogue", "share_delegated"), sfx)])
  M[is.na(M)] <- 0
  qual <- if(is.na(t)) matrix(TRUE, nrow(M), 3) else M >= t
  masked <- ifelse(qual, M, -Inf)
  top_val <- apply(masked, 1, max)
  top <- max.col(masked, ties.method = "first")
  n_qual <- rowSums(qual)
  tie <- rowSums(masked == top_val & is.finite(masked)) > 1
  min_pl <- ifelse(features$period == "all", p$min_plays, p$min_plays_year)
  insuff <- features$n_plays < min_pl | features$n_known == 0
  regime3 <- ifelse(n_qual == 0 | !is.finite(top_val), "mixed", c("archive", "catalogue", "flow")[top])
  big <- coalesce(features$fav_share_own >= p$t2, FALSE) | features$eff_n_pl < p$eff_big
  regime <- case_when(regime3 != "archive" ~ regime3, big ~ "big_playlist", TRUE ~ "distillation")
  tibble(hashed_id = features$hashed_id, period = features$period,
         rule = rule_label(t), threshold = t, denom = denom,
         regime = factor(ifelse(insuff, "insufficient_data", regime), levels = regime_levels),
         regime3 = factor(ifelse(insuff, "insufficient_data", regime3), levels = regime3_levels),
         n_qualify = ifelse(insuff | is.na(t), NA_integer_, as.integer(n_qual)),
         tie = ifelse(insuff, NA, tie))
}

# All (threshold, denominator) variants, long; is_main flags the main rule.
classify_regimes_grid <- function(features, params){
  g <- tidyr::expand_grid(t = params$t_grid, denom = params$denoms)
  bind_rows(purrr::map2(g$t, g$denom, ~classify_regimes_3way(features, .x, .y, params))) %>%
    mutate(is_main = rule == rule_label(params$t_main) & denom == params$denom_main)
}

make_user_regimes <- function(profiles, playlists_raw, params){
  f <- compute_regime_features(profiles, playlists_raw, params)
  main <- classify_regimes_3way(f, params$t_main, params$denom_main, params) %>%
    select(hashed_id, period, regime, regime3, n_qualify, tie)
  left_join(f, main, by = c("hashed_id", "period"))
}

# (b) Clusters, whole window, classified users ------
# share_catalogue is left out: the three shares sum to 1, so one is redundant and makes every full-covariance
# mixture model singular (only diagonal models could fit). Its cluster medians are still reported (centers).
regime_cluster_features <- c("share_archive", "share_delegated", "fav_share_own0",
                             "log_likes_per_1000", "log_eff_n_pl")

adjusted_rand_index <- function(a, b){
  tab <- table(a, b); n <- sum(tab); c2 <- function(x) sum(x * (x - 1) / 2)
  idx <- c2(tab); ea <- c2(rowSums(tab)); eb <- c2(colSums(tab)); exp_ <- ea * eb / (n * (n - 1) / 2)
  (idx - exp_) / ((ea + eb) / 2 - exp_)
}

cluster_regimes <- function(user_regimes, ks = 3:5, seed = 20261118){
  d <- user_regimes %>% filter(period == "all", regime != "insufficient_data") %>%
    mutate(log_likes_per_1000 = log1p(likes_per_1000), log_eff_n_pl = log1p(eff_n_pl),
           fav_share_own0 = coalesce(fav_share_own, 0))
  X <- scale(as.matrix(d[, regime_cluster_features]))
  X[is.na(X)] <- 0
  use_mclust <- requireNamespace("mclust", quietly = TRUE)
  # Mclust() evaluates an unqualified mclustBIC() call in its caller's frame (fails when
  # mclust is not attached): bind it locally
  if(use_mclust) mclustBIC <- mclust::mclustBIC
  method <- ifelse(use_mclust, "mclust (Gaussian mixture, BIC-best model per k)", "k-means (nstart = 50)")
  assign <- d %>% select(hashed_id, regime)
  centers <- list(); xt <- list(); ari <- c()
  for(k in ks){
    if(nrow(X) <= k) next
    set.seed(seed)
    cl <- if(use_mclust) mclust::Mclust(X, G = k, verbose = FALSE)$classification else
      stats::kmeans(X, centers = k, nstart = 50, iter.max = 100)$cluster
    nm <- paste0("cluster_k", k)
    assign[[nm]] <- cl
    centers[[nm]] <- d %>% mutate(cluster = cl) %>% group_by(cluster) %>%
      summarize(n_users = n(), across(c(share_archive, share_catalogue, share_delegated, share_other,
                                         fav_share_own, likes_per_1000, eff_n_pl, n_pl_ge_N), ~median(.x, na.rm = TRUE)),
                .groups = "drop") %>% mutate(k = k, .before = 1)
    xt[[nm]] <- count(assign, regime, cluster = .data[[nm]]) %>% mutate(k = k, .before = 1)
    ari[nm] <- adjusted_rand_index(assign$regime, cl)
  }
  list(method = method, features = regime_cluster_features, assign = assign,
       centers = bind_rows(centers), crosstab = bind_rows(xt), ari = ari)
}

# Sarle's bimodality coefficient (> 5/9 suggests bi- or multimodality)
bimodality_coefficient <- function(x){
  x <- x[!is.na(x)]; n <- length(x)
  if(n < 4 || sd(x) == 0) return(NA_real_)
  m <- mean(x); s <- sqrt(mean((x - m)^2))
  g <- mean((x - m)^3) / s^3; k <- mean((x - m)^4) / s^4 - 3
  (g^2 + 1) / (k + 3 * (n - 1)^2 / ((n - 2) * (n - 3)))
}

# Summaries ------
# Writes to output/: rq1_regimes_summary.csv (shares by rule x denominator x
# variable x group, fine and coarse regimes), rq1_regimes_qualification.csv,
# rq1_regimes_features_median.csv, rq1_regimes_transitions.csv,
# rq1_regimes_transitions_stability.csv, rq1_regimes_share_distribution.csv,
# rq1_regimes_share_stats.csv, rq1_regimes_clusters.csv.
summarise_regimes <- function(user_regimes, regimes_clusters, users_playlists, params,
                              filename = out_path("rq1_regimes_summary.csv")){
  out <- function(x) str_replace(filename, "_summary\\.csv$", x)
  socdem <- users_playlists %>% select(hashed_id, gender, age_cat, degree, isei_quartile, n_play_2023) %>%
    mutate(volume_quartile = ifelse(is.na(n_play_2023), NA, paste0("Q", dplyr::ntile(n_play_2023, 4)))) %>%
    mutate(across(c(gender, age_cat, degree, isei_quartile), as.character)) %>% select(-n_play_2023)
  grid <- classify_regimes_grid(user_regimes, params) %>%
    mutate(across(c(regime, regime3), as.character))
  long <- bind_rows(mutate(grid, level = "fine"), mutate(grid, level = "coarse", regime = regime3)) %>%
    select(-regime3)
  all <- long %>% filter(period == "all") %>% left_join(socdem, by = "hashed_id")
  keys <- c("rule", "threshold", "denom", "is_main", "level")
  by_var <- function(v){
    x <- filter(all, regime != "insufficient_data")
    x <- if(v == "all") mutate(x, group = "all") else mutate(x, group = .data[[v]])
    x %>% filter(!is.na(group)) %>% count(across(all_of(keys)), group, regime, name = "n_users") %>%
      group_by(across(all_of(keys)), group) %>% mutate(share = n_users / sum(n_users)) %>% ungroup() %>%
      mutate(variable = v)
  }
  shares <- bind_rows(lapply(c("all", "gender", "age_cat", "degree", "isei_quartile", "volume_quartile"), by_var))
  shares <- bind_rows(shares,
                      count(all, across(all_of(keys)), regime, name = "n_users") %>%
                        group_by(across(all_of(keys))) %>% mutate(share = n_users / sum(n_users)) %>% ungroup() %>%
                        mutate(variable = "all_incl_insufficient", group = "all"),
                      long %>% filter(period != "all") %>% count(across(all_of(keys)), group = period, regime, name = "n_users") %>%
                        group_by(across(all_of(keys)), group) %>%
                        mutate(share = ifelse(regime == "insufficient_data", NA,
                                              n_users / sum(n_users[regime != "insufficient_data"]))) %>%
                        ungroup() %>% mutate(variable = "year")) %>%
    select(all_of(keys), variable, group, regime, n_users, share)
  # double qualification / ties
  qualif <- grid %>% filter(regime != "insufficient_data") %>%
    group_by(rule, threshold, denom, is_main, period) %>%
    summarize(n_classified = n(), n_qualify_0 = sum(n_qualify == 0, na.rm = TRUE),
              n_qualify_1 = sum(n_qualify == 1, na.rm = TRUE), n_qualify_2plus = sum(n_qualify >= 2, na.rm = TRUE),
              n_ties = sum(tie, na.rm = TRUE), any_threshold = any(!is.na(n_qualify)), .groups = "drop") %>%
    # rules without a threshold (plurality): qualification is undefined, NA rather than 0
    mutate(across(c(n_qualify_0, n_qualify_1, n_qualify_2plus), ~ ifelse(any_threshold, .x, NA_real_)),
           share_qualify_2plus = n_qualify_2plus / n_classified) %>%
    select(-any_threshold)
  # median features per regime (whole window)
  feats <- c("n_plays", "share_archive", "share_catalogue", "share_delegated", "share_other", "share_fav",
             "share_own_pl", "fav_share_own", "likes_per_1000", "eff_n_pl", "n_pl_ge_N", "n_personal_playlists",
             "share_liked_in_other_pl", "share_fav_tracks_in_other_pl")
  ura <- user_regimes %>% filter(period == "all") %>% select(hashed_id, all_of(feats))
  feat_med <- long %>% filter(period == "all", regime != "insufficient_data") %>%
    inner_join(ura, by = "hashed_id") %>%
    group_by(across(all_of(keys)), regime) %>%
    summarize(n_users = n(), across(all_of(feats), ~median(.x, na.rm = TRUE)), .groups = "drop")
  # transitions year t -> t + 1, users classified in both years (fine regimes)
  yr <- grid %>% filter(period != "all", regime != "insufficient_data") %>%
    transmute(rule, threshold, denom, is_main, hashed_id, year = as.integer(period), regime)
  tr <- inner_join(yr, mutate(yr, year = year - 1L), by = c("rule", "threshold", "denom", "is_main", "hashed_id", "year"),
                   suffix = c("_from", "_to")) %>%
    count(rule, threshold, denom, is_main, year_from = year, regime_from, regime_to, name = "n_users") %>%
    group_by(rule, threshold, denom, year_from, regime_from) %>% mutate(share_of_from = n_users / sum(n_users)) %>% ungroup()
  stab <- bind_rows(
    tr %>% group_by(rule, threshold, denom, is_main, year_from) %>%
      summarize(share_stable = sum(n_users[regime_from == regime_to]) / sum(n_users), n_users = sum(n_users),
                .groups = "drop") %>% mutate(years = paste0(year_from, "-", year_from + 1)),
    tr %>% group_by(rule, threshold, denom, is_main) %>%
      summarize(share_stable = sum(n_users[regime_from == regime_to]) / sum(n_users), n_users = sum(n_users),
                .groups = "drop") %>% mutate(years = "pooled")) %>% select(-year_from)
  # distributions of the shares (users with >= min_plays, whole window)
  dd <- user_regimes %>% filter(period == "all", n_plays >= params$min_plays, n_known > 0) %>%
    select(hashed_id, share_archive, share_catalogue, share_delegated, share_archive_all, share_catalogue_all,
           share_delegated_all, share_other) %>%
    pivot_longer(-hashed_id, names_to = "share")
  bw <- 0.02
  dist <- dd %>% mutate(bin_lo = pmin(floor(value / bw) * bw, 1 - bw)) %>%
    count(share, bin_lo, name = "n_users") %>% group_by(share) %>% mutate(density = n_users / sum(n_users) / bw) %>% ungroup()
  sstats <- dd %>% group_by(share) %>%
    summarize(n_users = n(), mean = mean(value), sd = sd(value),
              q10 = quantile(value, .1), q25 = quantile(value, .25), median = median(value),
              q75 = quantile(value, .75), q90 = quantile(value, .9),
              share_lt_10 = mean(value < .1), share_ge_40 = mean(value >= .4), share_ge_60 = mean(value >= .6),
              bimodality_coef = bimodality_coefficient(value), .groups = "drop")
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(shares, filename)
  write_csv(qualif, out("_qualification.csv"))
  write_csv(feat_med, out("_features_median.csv"))
  write_csv(tr, out("_transitions.csv"))
  write_csv(stab, out("_transitions_stability.csv"))
  write_csv(dist, out("_share_distribution.csv"))
  write_csv(sstats, out("_share_stats.csv"))
  ct <- regimes_clusters$crosstab
  if(nrow(ct)) ct <- mutate(ct, table = "crosstab_main_regime_x_cluster", regime = as.character(regime))
  write_csv(bind_rows(ct,
                      regimes_clusters$centers %>% mutate(table = "cluster_medians")) %>%
              mutate(method = regimes_clusters$method),
            out("_clusters.csv"))
  list(shares = shares, qualification = qualif, transitions = tr, stability = stab, feature_medians = feat_med,
       share_dist = dist, share_stats = sstats, ari = regimes_clusters$ari, method = regimes_clusters$method)
}

# Users in the share plots
regimes_shares_users <- function(user_regimes, params){
  filter(user_regimes, period == "all", n_plays >= params$min_plays, n_known > 0)
}

# Histograms of the shares, by user (no regime threshold: the figure describes the flow). Writes
# output/rq1_flow_shares_by_user.png.
plot_regimes_shares <- function(user_regimes, params, filename = out_path("rq1_flow_shares_by_user.png")){
  set_ggplot_options()
  lab <- c(share_archive = "Archive\n(favourites + own playlists)", share_catalogue = "Catalogue\n(self-directed)",
           share_delegated = "Delegated\n(algorithmic + editorial)")
  h <- regimes_shares_users(user_regimes, params) %>%
    select(all_of(names(lab))) %>% pivot_longer(everything(), names_to = "share") %>%
    mutate(share = factor(lab[share], levels = lab))
  gg <- ggplot(h, aes(value)) +
    geom_histogram(binwidth = .02, boundary = 0) +
    facet_wrap(~share, nrow = 1) +
    labs(x = "Share of plays (among plays of known family)", y = "Users",
         caption = str_glue("Users with >= {params$min_plays} plays, whole window."))
  ggsave(filename, gg, width = 11, height = 4)
  filename
}

# Two ternary plots of binned users, in separate figures for now (2026-12-17; to decide: one figure or two).
# Opacity = number of users; colour = share of distillation among the archive users of the cell.
ternary_users <- function(user_regimes, params){
  regimes_shares_users(user_regimes, params) %>%
    mutate(distil = case_when(regime == "distillation" ~ 1, regime == "big_playlist" ~ 0))
}

# 1. All users: the three shares of plays, with the borders, names and prevalence of the regimes
plot_regimes_shares_ternary <- function(user_regimes, params, filename = out_path("rq1_regimes_shares_ternary.png")){
  set_ggplot_options()
  d <- ternary_users(user_regimes, params)
  pct <- function(r) sprintf("%.1f%%", 100 * mean(d$regime == r))
  t <- params$t_main
  col <- archive_colours
  gg <- ternary_base(ternary_cells(d$share_archive, d$share_delegated, d$distil))
  # borders of the regimes: the central triangle (no share >= t) and, where two shares reach t, the line of equality
  if(!is.na(t) && t > 1/3 && t <= .5){
    v <- list(c(t, t), c(t, 1 - 2 * t), c(1 - 2 * t, t)); e <- list(c(.5, .5), c(.5, 0), c(0, .5)) # (archive, delegated)
    b <- bind_rows(purrr::map(1:3, ~ ternary_segment(v[[.x]], v[[.x %% 3 + 1]])), purrr::map2(v, e, ternary_segment))
    gg <- gg + geom_segment(data = b, aes(x, y, xend = xend, yend = yend), linewidth = .8)
  }
  top <- sqrt(3) / 2
  gg <- gg +
    annotate("text", x = .5, y = top + .075, label = "Archive", fontface = "bold", size = 5) +
    annotate("text", x = .5, y = top + .03, label = "favourites + own playlists", size = 3.6) +
    annotate("text", x = c(0, 1), y = -.04, label = paste0(c("Catalogue ", "Flow "), c(pct("catalogue"), pct("flow"))), fontface = "bold", size = 5) +
    annotate("text", x = c(0, 1), y = -.085, label = c("self-directed plays", "algorithmic + editorial plays"), size = 3.6) +
    annotate("text", x = .5, y = top / 3 + .015, label = paste0("Mixed\n", pct("mixed")), fontface = "bold", size = 3.8, lineheight = .9) +
    annotate("text", x = c(.2, .8), y = .68, label = paste0(names(col), "\n", c(pct("big_playlist"), pct("distillation"))),
             fontface = "bold", size = 4.5, lineheight = .9, hjust = c(1, 0)) +
    annotate("point", x = c(.225, .775), y = .68, colour = col, size = 5) +
    labs(title = "All users: where the plays come from")
  ggsave(filename, gg, width = 8.5, height = 8.5, bg = "white")
  filename
}

# 2. Archive users only: the archive split into favourites and own playlists, which is what separates one big
# playlist from distillation
plot_regimes_archive_ternary <- function(user_regimes, params, filename = out_path("rq1_regimes_archive_ternary.png")){
  set_ggplot_options()
  ar <- ternary_users(user_regimes, params) %>% filter(!is.na(distil))
  top <- sqrt(3) / 2
  fav <- ar$share_archive * coalesce(ar$fav_share_own, 0)
  gg <- ternary_base(ternary_cells(fav, ar$share_archive - fav, ar$distil)) +
    geom_segment(data = ternary_segment(c(params$t2, 1 - params$t2), c(0, 0)), aes(x, y, xend = xend, yend = yend), linewidth = .8) +
    annotate("text", x = .5, y = top + .075, label = "Favourites", fontface = "bold", size = 5) +
    annotate("text", x = 1, y = -.04, label = "Own playlists", fontface = "bold", size = 5) +
    annotate("text", x = 0, y = -.04, label = "Everything else", fontface = "bold", size = 5) +
    annotate("text", x = 0, y = -.085, label = "catalogue + delegated", size = 3.6) +
    labs(title = "Archive users: how the archive is organised",
         caption = str_glue("Line: favourites = {scales::percent(params$t2)} of archive plays. Below it, one big playlist = users with fewer than {params$eff_big} effective playlists."))
  ggsave(filename, gg, width = 8.5, height = 8.5, bg = "white")
  filename
}

# Pairwise binned counts of the three shares. Target commented out (2026-12-17).
plot_regimes_shares_pairs <- function(user_regimes, params, filename = out_path("regimes_shares_pairs.png")){
  set_ggplot_options()
  d <- regimes_shares_users(user_regimes, params)
  pr <- bind_rows(
    transmute(d, pair = "Archive vs delegated", x = share_archive, y = share_delegated),
    transmute(d, pair = "Archive vs catalogue", x = share_archive, y = share_catalogue),
    transmute(d, pair = "Catalogue vs delegated", x = share_catalogue, y = share_delegated))
  gg <- ggplot(pr, aes(x, y)) + geom_bin_2d(binwidth = c(.025, .025)) +
    scale_fill_count(trans = "log10") + facet_wrap(~pair) + coord_equal() +
    labs(x = "First share", y = "Second share", fill = "Users")
  ggsave(filename, gg, width = 13, height = 4.5)
  filename
}

# Three panels: A. prevalence of each regime, with its rule; B. the variables the rules use; C. supplementary
# variables.
# Boxes: quartiles and median; whiskers: 10th and 90th percentiles. The users beyond are not drawn: the counts are so
# right-skewed that a few extreme users would flatten every box.
# `unlikes` (summarise_unlikes(), R/analyse_unlikes.R) gives two supplementary variables measured on the favourites
# table and on all like clicks: the share of favourites also in another own playlist, and the unlike ratio
# (unliked songs / number expected for clicks of the same year; 1 = as all users). Without it, the panel shows the
# click-based share used until 2026-12-18.
plot_regimes_features <- function(user_regimes, params, unlikes = NULL, filename = out_path("rq1_regimes_features.png")){
  set_ggplot_options()
  pct <- function(x) scales::percent(x, accuracy = 1)
  t <- pct(params$t_main); t2 <- pct(params$t2)
  # name and rule of each regime (classify_regimes_3way())
  regime_names <- c(flow = "Flow", catalogue = "Catalogue", big_playlist = "One big playlist",
                    distillation = "Distillation", mixed = "Mixed")
  rules <- c(flow = str_glue("algorithmic + editorial plays ≥ {t}"),
             catalogue = str_glue("self-directed plays ≥ {t}"),
             big_playlist = str_glue("archive plays ≥ {t}; favourites ≥ {t2} of them\nor < {params$eff_big} effective playlists"),
             distillation = str_glue("archive plays ≥ {t}; favourites < {t2} of them\nand ≥ {params$eff_big} effective playlists"),
             mixed = str_glue("no share ≥ {t}"))
  used <- c(share_delegated = "Delegated share\n(algorithmic + editorial)", share_catalogue = "Catalogue share\n(self-directed)",
            share_archive = "Archive share\n(favourites + own playlists)",
            fav_share_own = "Favourites share of\narchive plays", eff_n_pl = "Effective no. of\nplaylists played")
  other <- c(n_personal_playlists = "No. of personal\nplaylists",
             n_pl_ge_N = as.character(str_glue("Own playlists with\n≥ {params$n_min_plays_pl} plays")),
             likes_per_1000 = "Likes while playing\nper 1,000 plays", share_liked_in_other_pl = "Share of liked songs also\nin another own playlist")
  d <- user_regimes %>% filter(period == "all", regime != "insufficient_data") %>%
    mutate(regime = factor(regime_names[as.character(regime)], levels = rev(regime_names)))
  note <- ""
  if(!is.null(unlikes)){
    d <- left_join(d, select(unlikes$users, hashed_id, share_fav_in_other_pl, unlike_ratio), by = "hashed_id")
    other <- c(other[setdiff(names(other), "share_liked_in_other_pl")],
               share_fav_in_other_pl = "Share of favourites also\nin another own playlist",
               unlike_ratio = "Unlikes, relative to\nall users (1 = same)")
    note <- paste0("\nUnlikes: songs liked while playing that are no longer in the favourites, over the number expected for songs\n",
                   "liked as long ago (users with >= ", unlikes$min_clicked, " such likes).")
  }

  prev <- d %>% count(regime, .drop = FALSE) %>% mutate(share = n / sum(n))
  # Labels drawn as text, not as axis labels: name in bold, rule in plain, below it
  lab <- tibble(regime = factor(regime_names, levels = rev(regime_names)), rule = as.character(rules),
                y = as.integer(regime) + ifelse(str_detect(rule, "\n"), .15, 0))
  lab_size <- 13 * .8 / .pt   # size of the axis text of theme_minimal(base_size = 13)
  g_a <- ggplot(prev, aes(share, regime)) +
    geom_col(width = .7) +
    geom_text(aes(label = sprintf("%.1f%% (%s)", 100 * share, scales::comma(n))), hjust = -.1, size = 4) +
    geom_text(data = lab, aes(x = -.003, y = y + .09, label = regime), hjust = 1, vjust = 0, size = lab_size, fontface = "bold", colour = "grey30") +
    geom_text(data = lab, aes(x = -.003, y = y - .01, label = rule), hjust = 1, vjust = 1, size = lab_size, lineheight = .9, colour = "grey30") +
    scale_x_continuous(labels = scales::percent, expand = expansion(0)) +
    coord_cartesian(xlim = c(0, max(prev$share) * 1.2), clip = "off") +
    labs(x = "Share of users (number of users)", y = NULL, title = "A. Prevalence") +
    theme(axis.text.y = element_blank())

  boxes <- function(feats, title){
    b <- d %>% select(regime, all_of(names(feats))) %>%
      pivot_longer(-regime, names_to = "feature") %>% filter(!is.na(value)) %>%
      mutate(feature = factor(feats[feature], levels = feats)) %>%
      group_by(feature, regime) %>%
      summarize(q = list(quantile(value, c(.1, .25, .5, .75, .9), names = FALSE)), .groups = "drop") %>%
      mutate(p10 = purrr::map_dbl(q, 1), p25 = purrr::map_dbl(q, 2), p50 = purrr::map_dbl(q, 3), p75 = purrr::map_dbl(q, 4), p90 = purrr::map_dbl(q, 5))
    ggplot(b, aes(y = regime)) +
      geom_boxplot(aes(xmin = p10, xlower = p25, xmiddle = p50, xupper = p75, xmax = p90),
                   stat = "identity", orientation = "y", width = .6) +
      facet_wrap(~feature, scales = "free_x", nrow = 1) +
      expand_limits(x = 0) +
      labs(x = NULL, y = NULL, title = title) +
      theme(axis.text.y = element_text(face = "bold"))
  }
  g_b <- boxes(used, "B. Variables used to build the regimes")
  g_c <- boxes(other, "C. Supplementary variables") +
    labs(caption = str_glue("Users with >= {scales::comma(params$min_plays)} plays, whole window. If several shares reach {t}, the largest one counts.\n",
                            "Boxes: quartiles and median; whiskers: 10th and 90th percentiles (more extreme users not shown).", note))
  # ggplotGrob() needs an open device to measure text: a null one (no Rplots.pdf); the margins absorb the difference
  # in text width with the png
  grDevices::pdf(NULL); on.exit(grDevices::dev.off())
  fig <- gtable::gtable(widths = grid::unit(1, "npc"), heights = grid::unit(c(1.15, 1, 1.15), "null"))
  for(i in 1:3) fig <- gtable::gtable_add_grob(fig, ggplotGrob(list(g_a, g_b, g_c)[[i]] + theme(plot.margin = margin(8, 15, 12, c(255, 30, 30)[i]))), t = i, l = 1)
  ggsave(filename, fig, width = 14, height = 12, bg = "white")
  filename
}

misc_regimes <- function(regimes_summary, user_regimes, params){
  thr <- str_glue("EXPLORATORY three-way regimes (main: t = {params$t_main}, denominator = plays of {params$denom_main} family; t2 = {params$t2}, eff_big = {params$eff_big}, N = {params$n_min_plays_pl}, min_plays = {params$min_plays}, min_plays_year = {params$min_plays_year})")
  s <- regimes_summary$shares
  main <- filter(s, is_main)
  pre <- function(level) ifelse(level == "coarse", "regime3", "regime")
  grid_all <- s %>% filter(variable %in% c("all", "year"))
  q <- regimes_summary$qualification
  st <- regimes_summary$stability
  bind_rows(
    main %>% transmute(name = str_glue("{pre(level)}_{slugify(variable)}_{slugify(group)}_{regime}_share"), value = share,
                       description = str_glue("{thr}: share of users in regime {regime} ({level}); {variable} = {group}")),
    main %>% transmute(name = str_glue("{pre(level)}_{slugify(variable)}_{slugify(group)}_{regime}_n"), value = n_users,
                       description = str_glue("{thr}: number of users in regime {regime} ({level}); {variable} = {group}")),
    grid_all %>% filter(variable == "all") %>%
      transmute(name = str_glue("{pre(level)}_grid_{rule}_{denom}_{regime}_share"), value = share,
                description = str_glue("EXPLORATORY sensitivity: share of users in regime {regime} ({level}), rule {rule}, denominator {denom} (whole window)")),
    q %>% filter(period == "all") %>%
      transmute(name = str_glue("regime_qualif_{rule}_{denom}_share_2plus"), value = share_qualify_2plus,
                description = str_glue("EXPLORATORY: share of classified users with >= 2 shares above the threshold, rule {rule}, denominator {denom} (whole window)")),
    q %>% filter(period == "all") %>%
      transmute(name = str_glue("regime_qualif_{rule}_{denom}_n_ties"), value = n_ties,
                description = str_glue("EXPLORATORY: number of users with a tied dominant share, rule {rule}, denominator {denom} (whole window)")),
    regimes_summary$feature_medians %>% filter(is_main, level == "fine") %>%
      select(-rule, -threshold, -denom, -is_main, -level, -any_of("n_users")) %>%   # n_users is a count, not a median
      pivot_longer(-regime, names_to = "feature") %>%
      transmute(name = str_glue("regime_median_{regime}_{feature}"), value,
                description = str_glue("{thr}: median of {feature} among users in regime {regime} (whole window)")),
    regimes_summary$share_stats %>% pivot_longer(-share, names_to = "stat") %>%
      transmute(name = str_glue("regime_dist_{share}_{stat}"), value,
                description = str_glue("EXPLORATORY: distribution across users (>= {params$min_plays} plays, whole window) of {share}: {stat}")),
    st %>% filter(is_main) %>%
      transmute(name = str_glue("regime_transition_{slugify(years)}_share_stable"), value = share_stable,
                description = str_glue("{thr}: share of users in the same regime in consecutive years ({years}; users classified both years)")),
    st %>% filter(years == "pooled") %>%
      transmute(name = str_glue("regime_transition_grid_{rule}_{denom}_share_stable"), value = share_stable,
                description = str_glue("EXPLORATORY sensitivity: share of year-to-year transitions staying in the same regime, rule {rule}, denominator {denom}, pooled")),
    tibble(name = str_glue("regime_cluster_ari_{names(regimes_summary$ari)}"), value = unname(regimes_summary$ari),
           description = str_glue("EXPLORATORY: adjusted Rand index, main three-way regimes vs {regimes_summary$method}, {names(regimes_summary$ari)}"))
  ) %>% mutate(name = as.character(name), description = as.character(description))
}

# Hook: validation against the interviewees' qualitative classification ------
# Needs a CSV mapping each interviewee to a panel id, with columns hashed_id
# and regime_qual (flow / big_playlist / distillation / ...). Whether such a
# mapping exists is unknown; do not build one from personal data. To use: set
# `interviewee_map_file` in _targets.R and uncomment the target
# `regimes_interview_check`.
validate_regimes_interviews <- function(user_regimes, file, filename = out_path("regimes_interview_check.csv")){
  m <- readr::read_csv(file, show_col_types = FALSE)
  if(!all(c("hashed_id", "regime_qual") %in% names(m)))
    stop("interviewee_map_file needs columns hashed_id, regime_qual; found: ", paste(names(m), collapse = ", "))
  res <- m %>% left_join(filter(user_regimes, period == "all") %>% select(hashed_id, regime), by = "hashed_id") %>%
    count(regime_qual, regime = coalesce(as.character(regime), "not_in_logs"), name = "n")
  write_csv(res, filename)
  res
}

# Regime shares by social group (main rule, fine regimes), same layout as
# output/playlist_annotations_by_socdem.png. Writes
# output/regimes_by_socdem.png.
plot_regimes_bysocdem <- function(regimes_summary, filename = out_path("regimes_by_socdem.png")){
  set_ggplot_options()
  regime_levels <- c(flow = "Flow", catalogue = "Catalogue", big_playlist = "One big playlist",
                     distillation = "Distillation", mixed = "Mixed")
  group_levels <- c("Men", "Women", "24-", "25-34", "35-44", "45-54", "55+",
                    "No high school", "High school", "College", "Graduate", "Q1", "Q2", "Q3", "Q4")
  d <- regimes_summary$shares %>%
    filter(is_main, level == "fine", variable %in% c("gender", "age_cat", "degree", "isei_quartile"),
           regime %in% names(regime_levels)) %>%
    mutate(regime = factor(regime_levels[regime], levels = regime_levels),
           group = factor(group, levels = rev(intersect(group_levels, unique(group)))),
           variable = factor(variable, levels = c("gender", "age_cat", "degree", "isei_quartile"),
                             labels = c("Gender", "Age class", "Education", "ISEI")))
  gg <- ggplot(d, aes(share, group)) +
    geom_col() +
    facet_grid(variable ~ regime, scales = "free_y", space = "free_y") +
    scale_x_continuous(labels = scales::percent, n.breaks = 3) +
    labs(x = "Share of users", y = "",
         caption = "EXPLORATORY rule-based regimes (main threshold 0.4), users with >= 1,000 plays.")
  ggsave(filename, gg, width = 12, height = 7)
  filename
}

# Ternary plots ------
# Coordinates: first share at the top, second at the bottom right, the rest at the bottom left.
ternary_xy <- function(s1, s2) list(x = s2 + s1 / 2, y = s1 * sqrt(3) / 2)
ternary_segment <- function(from, to){
  p <- ternary_xy(from[1], from[2]); q <- ternary_xy(to[1], to[2])
  tibble(x = p$x, y = p$y, xend = q$x, yend = q$y)
}

# Triangular bins (n per side), so that no cell crosses the edges of the triangle: polygons with the number of users
# and the mean of z. z is NA for the users it does not apply to; a cell where they are the majority gets NA.
ternary_cells <- function(s1, s2, z, n = 25){
  s1 <- pmin(pmax(s1, 0), 1); s2 <- pmin(pmax(s2, 0), 1 - s1)
  i <- pmin(floor(s1 * n), n - 1); j <- pmin(floor(s2 * n), n - 1 - i)
  up <- (s1 * n - i) + (s2 * n - j) >= 1 & (i + j) < (n - 1)
  tibble(i, j, up, z) %>% group_by(i, j, up) %>%
    summarize(n_users = n(), z = if(mean(is.na(z)) > .5) NA_real_ else mean(z, na.rm = TRUE), .groups = "drop") %>%
    mutate(cell = row_number()) %>% rowwise() %>%
    reframe(cell, n_users, z,
            s1 = if(up) c(i + 1, i, i + 1) / n else c(i, i + 1, i) / n,
            s2 = if(up) c(j, j + 1, j + 1) / n else c(j, j, j + 1) / n) %>%
    mutate(x = ternary_xy(s1, s2)$x, y = ternary_xy(s1, s2)$y)
}

ternary_base <- function(cells){
  ggplot() +
    geom_polygon(data = cells, aes(x, y, group = cell, fill = z, alpha = n_users)) +
    geom_path(data = tibble(x = c(0, 1, .5, 0), y = c(0, 0, sqrt(3) / 2, 0)), aes(x, y)) +
    scale_fill_gradient(low = archive_colours[["One big playlist"]], high = archive_colours[["Distillation"]], limits = c(0, 1),
                        na.value = "grey35", breaks = c(0, .5, 1),
                        labels = c("all one big playlist", "half", "all distillation"), name = "Archive users of the cell") +
    scale_alpha_continuous(trans = "log10", range = c(.25, 1), name = "Users") +
    guides(fill = guide_colourbar(order = 1, title.position = "top"), alpha = guide_legend(order = 2, title.position = "top", override.aes = list(fill = "grey35"))) +
    coord_equal(xlim = c(-.15, 1.15), ylim = c(-.1, sqrt(3) / 2 + .1), clip = "off") +
    theme_void(base_size = 13) +
    theme(legend.position = "bottom", plot.margin = margin(10, 10, 10, 10), legend.key.width = grid::unit(2.2, "lines"), legend.spacing.x = grid::unit(3, "lines"),
          plot.title = element_text(size = 16, margin = margin(b = 10)))
}
