# Playlist types for RQ2 (2026-11-30): distribution table (deck template),
# share of users with each type, share of liked tracks by type, and plays by
# playlist type (own playlists + other playlists played, incl. editorial).

type_order <- c("genre", "artist", "period", "moment", "mood", "top", "context", "person", "event")
family_short <- c("Music-centered" = "Music", "User-centered" = "User", "Context-centered" = "Context")

# Annotated personal playlists, long: hashed_id, pid, category, value (0/1)
personal_types_long <- function(playlists){
  an_cols <- grep("^an_", names(playlists), value = TRUE)
  filter_personal_playlists(playlists) %>%
    filter(if_any(all_of(an_cols), ~!is.na(.x))) %>%
    transmute(hashed_id, pid = normid_r(playlist_id), across(all_of(an_cols))) %>%
    pivot_longer(starts_with("an_"), names_to = "category", values_to = "value") %>%
    mutate(category = str_remove(category, "^an_"), value = coalesce(value, 0L))
}

# 1. Distribution table, deck template: family, category, rank (over the nine
# types), share of annotated personal playlists with the label, family total
# (= sum of the category shares, as on the slide; > family_any because of
# multi-label playlists) and family_any (share with >= 1 label of the family).
# Shares are DSL-corrected (R/annotation_dsl.R, type_shares_dsl), with their 95%
# interval (lo, hi); share_pred is the share of the production labels alone.
make_playlist_types_table <- function(desc_stats, type_shares_dsl, filename = out_path("rq2_types_playlists.csv")){
  cats <- desc_stats$cats
  dsl <- type_shares_dsl
  per_cat <- dsl %>% filter(outcome %in% type_order) %>%
    transmute(family = family_short[family], category = outcome, share = share_dsl, lo, hi, share_pred) %>%
    left_join(cats %>% select(category, n_pred = n_playlists_with_label), by = "category") %>%
    mutate(rank = rank(-share, ties.method = "min"))
  fam_any <- dsl %>% filter(str_detect(outcome, "^\\(family\\)")) %>%
    transmute(family = family_short[str_remove(outcome, "^\\(family\\) ")], family_any = share_dsl,
              family_any_lo = lo, family_any_hi = hi)
  res <- per_cat %>%
    group_by(family) %>% mutate(family_total = sum(share)) %>% ungroup() %>%
    left_join(fam_any, by = "family") %>%
    mutate(family = factor(family, levels = c("Music", "User", "Context"))) %>%
    arrange(family, desc(share)) %>%
    select(family, category, rank, share, lo, hi, share_pred, family_total, family_any, family_any_lo, family_any_hi, n_pred)
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  res %>%
    mutate(across(c(share, lo, hi, share_pred, family_total, family_any, family_any_lo, family_any_hi),
                  ~scales::percent(.x, accuracy = 0.1)),
           share = str_glue("{share} [{lo}, {hi}]"),
           family_any = str_glue("{family_any} [{family_any_lo}, {family_any_hi}]"),
           category = str_to_sentence(category),
           family_total = ifelse(duplicated(family), "", family_total),
           family_any = ifelse(duplicated(family), "", family_any),
           family = ifelse(duplicated(family), "", as.character(family))) %>%
    select(family, category, rank, share, share_pred, family_total, family_any, n_pred) %>%
    knitr::kable(format = "pipe") %>% writeLines(str_replace(filename, "\\.csv$", ".md"))
  res
}

# 2. Share of users with >= 1 playlist of each type, among users with >= 1
# annotated personal playlist; same by family; and co-occurrence of families
# (share of users with family A who also have family B).
summarise_type_prevalence <- function(playlists, filename = out_path("rq2_types_users.csv")){
  u <- personal_types_long(playlists) %>%
    group_by(hashed_id, category) %>% summarize(has = any(value == 1), .groups = "drop") %>%
    mutate(family = family_short[as.character(recode_playlists(category, .what = "large_cat"))])
  n_users <- n_distinct(u$hashed_id)
  by_type <- u %>% group_by(family, category) %>%
    summarize(n_users_with = sum(has), .groups = "drop") %>%
    mutate(share_users = n_users_with / n_users, level = "category")
  uf <- u %>% group_by(hashed_id, family) %>% summarize(has = any(has), .groups = "drop")
  by_fam <- uf %>% group_by(family) %>% summarize(n_users_with = sum(has), .groups = "drop") %>%
    mutate(share_users = n_users_with / n_users, category = paste0("(family) ", family), level = "family")
  w <- uf %>% pivot_wider(names_from = family, values_from = has, values_fill = FALSE)
  fams <- c("Music", "User", "Context")
  cooc <- tidyr::expand_grid(family_a = fams, family_b = fams) %>%
    mutate(share_b_given_a = purrr::map2_dbl(family_a, family_b, ~mean(w[[.y]][w[[.x]]])),
           n_a = purrr::map_dbl(family_a, ~sum(w[[.x]])))
  combos <- w %>% count(Music, User, Context, name = "n_users_with") %>%
    mutate(share_users = n_users_with / n_users)
  res <- list(n_users = n_users, by_type = bind_rows(by_type, by_fam), cooccurrence = cooc, combos = combos)
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res$by_type, filename)
  write_csv(cooc, str_replace(filename, "\\.csv$", "_cooccurrence.csv"))
  write_csv(combos, str_replace(filename, "\\.csv$", "_combinations.csv"))
  res
}

# 2c. Which types go together in users' repertoires (2026-12-23, notes/refactor_plan_2026-12-23.md). For each pair
# of the nine types: the number of users with >= 1 annotated personal playlist of each (n_both), against the number
# expected if, among users with the same number of annotated playlists, having one type said nothing about having the
# other: expected_both = sum over groups g of n_a,g * n_b,g / N_g. ratio = n_both / expected_both: 1 = as often as
# chance, > 1 = the two types go together, < 1 = one replaces the other. The observed prevalence of each type is kept
# exactly in every group (a type made by few heavy users stays rare), and heavy users having every type is in the
# expectation. expected_lo/hi: 95% range of n_both under that independence (sum of hypergeometric counts, normal
# approximation). A playlist labelled with both types makes its user have both: n_playlists_both_labels and
# share_users_both_same_playlist say how much of n_both comes from such playlists. Rows type_a == type_b give the
# prevalence (share_a). Main stratum: users with 2+ annotated playlists (a repertoire); also 1+, 2-4, 5-9, 10+.
# Classifier error is not in it (see type_prevalence_sim). Writes output/<sample>/rq2_types_users_pairs.csv.
type_pairs_groups <- function(n) cut(n, c(0:10, 15, 20, 30, 50, Inf))
summarise_type_cooccurrence <- function(playlists, filename = out_path("rq2_types_users_pairs.csv")){
  long <- personal_types_long(playlists) %>% distinct(hashed_id, pid, category, .keep_all = TRUE) %>%
    filter(category %in% type_order)
  pl <- long %>% distinct(hashed_id, pid)
  X <- matrix(0, nrow(pl), length(type_order), dimnames = list(NULL, type_order))   # playlist x type (0/1)
  pos <- long %>% filter(value == 1) %>% mutate(i = match(paste(hashed_id, pid), paste(pl$hashed_id, pl$pid)),
                                                j = match(category, type_order))
  X[cbind(pos$i, pos$j)] <- 1
  owner <- match(pl$hashed_id, unique(pl$hashed_id))
  H <- rowsum(X, owner) > 0                                  # user x type: >= 1 playlist of the type
  n_pl <- tabulate(owner)
  # users with A and B only on one playlist carrying both labels (no separate playlists of the two types)
  same <- function(a, b){
    sep_a <- rowsum(X[, a] * (1 - X[, b]), owner) > 0; sep_b <- rowsum(X[, b] * (1 - X[, a]), owner) > 0
    H[, a] & H[, b] & !(sep_a & sep_b)
  }
  n_both_pl <- crossprod(X)
  g_all <- type_pairs_groups(n_pl)
  pairs <- expand.grid(a = seq_along(type_order), b = seq_along(type_order)) %>% filter(a <= b)
  one <- function(label, keep){
    Hk <- H[keep, , drop = FALSE] * 1; g <- droplevels(g_all[keep]); N <- nrow(Hk)
    Ng <- tabulate(g); ng <- rowsum(Hk, g)                     # group x type
    purrr::pmap_dfr(pairs, function(a, b){
      obs <- sum(Hk[, a] * Hk[, b])
      e <- sum(ng[, a] * ng[, b] / Ng)
      v <- sum(ifelse(Ng > 1, ng[, a] * ng[, b] * (Ng - ng[, a]) * (Ng - ng[, b]) / (Ng^2 * (Ng - 1)), 0))
      tibble(stratum = label, type_a = type_order[a], type_b = type_order[b], n_users = N,
             share_a = mean(Hk[, a]), share_b = mean(Hk[, b]), n_both = obs, expected_both = e,
             expected_lo = e - 1.96 * sqrt(v), expected_hi = e + 1.96 * sqrt(v),
             share_users_both_same_playlist = if(a == b || obs == 0) NA_real_ else sum(same(a, b)[keep]) / obs,
             n_playlists_both_labels = n_both_pl[a, b])
    })
  }
  st <- list("2+" = n_pl >= 2, "1+" = n_pl >= 1, "2-4" = n_pl %in% 2:4, "5-9" = n_pl %in% 5:9, "10+" = n_pl >= 10)
  res <- purrr::imap_dfr(st, ~ one(.y, .x)) %>%
    mutate(diagonal = type_a == type_b,
           ratio = ifelse(diagonal | expected_both == 0, NA_real_, n_both / expected_both),
           beyond_chance = case_when(diagonal ~ NA_character_, n_both > expected_hi ~ "more",
                                     n_both < expected_lo ~ "less", TRUE ~ "no"),
           family_a = family_short[as.character(recode_playlists(type_a, .what = "large_cat"))],
           family_b = family_short[as.character(recode_playlists(type_b, .what = "large_cat"))]) %>%
    relocate(family_a, family_b, .after = type_b)
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  res
}

# Half-matrix of summarise_type_cooccurrence(), users with 2+ annotated playlists: colour and text = ratio of the
# users with both types to the number expected by chance (bold: outside the 95% range); axis labels give each type's
# prevalence (share of these users with >= 1 playlist of the type). Writes output/<sample>/rq2_types_users_pairs.png.
plot_type_cooccurrence <- function(type_cooccurrence, stratum = "2+",
                                   filename = out_path("rq2_types_users_pairs.png")){
  set_ggplot_options()
  d <- type_cooccurrence %>% filter(.data$stratum == !!stratum)
  prev <- d %>% filter(diagonal) %>% select(type = type_a, share = share_a)
  lab <- setNames(str_glue("{str_to_sentence(prev$type)} ({scales::percent(prev$share, accuracy = 1)})"), prev$type)
  lv <- type_order[type_order %in% names(lab)]
  # lower triangle: rows = the later type of the pair, columns = the earlier one
  p <- d %>% filter(!diagonal) %>%
    mutate(row = factor(lab[type_b], levels = rev(lab[lv])), col = factor(lab[type_a], levels = lab[lv]),
           l2 = pmax(pmin(log2(ratio), 1), -1), sig = beyond_chance != "no")
  gg <- ggplot(p, aes(col, row, fill = l2)) +
    geom_tile(colour = "white") +
    geom_text(aes(label = ifelse(is.na(ratio), "", sprintf("\u00d7%.2f", ratio)),
                  fontface = ifelse(sig, "bold", "plain")), size = 3.2) +
    scale_fill_gradient2(low = "#5B9BBD", mid = "grey97", high = "#B76271", midpoint = 0, na.value = "grey85",
                         limits = c(-1, 1), breaks = c(-1, -.5, 0, .5, 1),
                         labels = function(x) paste0("\u00d7", signif(2^x, 2)), name = "Users with both\ntypes, against\nchance") +
    scale_x_discrete(guide = guide_axis(angle = 30)) +
    labs(x = NULL, y = NULL,
         caption = paste0("Users with 2+ annotated playlists. Users with a playlist of each of the two types, divided by the number expected\n",
                          "if, among users with the same number of playlists, having one type said nothing about having the other.\n",
                          "Bold: outside the 95% range under that assumption. In brackets: share of users with a playlist of the type.")) +
    theme(panel.grid = element_blank(), plot.caption = element_text(hjust = 0))
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  ggsave(filename, gg, width = 10, height = 7.5, bg = "white")
  filename
}

# 2b. Sensitivity of the share of users with >= 1 playlist of each type to annotation errors (decision 2026-12-16:
# this user-level figure is kept as such; DSL cannot correct it, since one error among a user's playlists flips it).
# From the hand-coded own playlists (personal_ctl, simple random sample) matched to their production labels, for
# each category: PPV = P(true label | predicted) and FOR = P(true label | not predicted), drawn from Beta(x + 1/2,
# n - x + 1/2) at each replication (their uncertainty). Every own playlist's true labels are then simulated
# (Bernoulli(PPV) if predicted, Bernoulli(FOR) if not) and the shares of users (category, family, co-occurrence of
# families) recomputed. Assumes errors independent across a user's playlists and across categories: with many
# playlists per user, a small FOR already makes "at least one" likely, so this is an upper-side scenario for types
# the model misses, not a correction.
simulate_type_prevalence <- function(playlists, dsl_gold, type_prevalence, B = 200, seed = 20261216, sheets = "personal_ctl",
                                     filename = out_path("sens_rq2_types_users_classifier_error.csv")){
  long <- personal_types_long(playlists) %>% distinct(hashed_id, pid, category, .keep_all = TRUE)
  lab <- long %>% distinct(pid, category, .keep_all = TRUE) %>% select(pid, category, pred = value)
  g <- dsl_gold %>% filter(sheet %in% sheets) %>% distinct(playlist_id, .keep_all = TRUE) %>%
    select(playlist_id, starts_with("gold_")) %>%
    pivot_longer(-playlist_id, names_to = "category", values_to = "y") %>%
    mutate(category = str_remove(category, "^gold_")) %>%
    inner_join(lab, by = c(playlist_id = "pid", "category"), relationship = "many-to-one") %>% filter(!is.na(y))
  if(!nrow(g)) stop("no hand-coded own playlist matched to the production labels")
  rates <- g %>% group_by(category) %>%
    summarize(tp = sum(pred == 1 & y == 1), fp = sum(pred == 1 & y == 0), fn = sum(pred == 0 & y == 1),
              tn = sum(pred == 0 & y == 0), .groups = "drop")
  cats <- type_order
  rates <- rates[match(cats, rates$category), ]
  if(anyNA(rates$category)) stop("a category has no hand-coded own playlist")
  if(any(rates$tp + rates$fp == 0 | rates$fn + rates$tn == 0))
    warning("a category is never (or always) predicted among the hand-coded own playlists: its PPV or FOR is drawn from the prior")
  fam_of <- family_short[as.character(recode_playlists(cats, .what = "large_cat"))]
  fams <- c("Music", "User", "Context")
  ui <- match(long$hashed_id, unique(long$hashed_id)); nu <- max(ui)
  ci <- match(long$category, cats); pred <- long$value == 1
  if(anyNA(ci)) stop("unexpected category in personal_types_long()")
  cg <- tidyr::expand_grid(family_a = fams, family_b = fams)
  set.seed(seed)
  sims <- purrr::map(seq_len(B), function(b){
    ppv <- rbeta(length(cats), rates$tp + .5, rates$fp + .5); fo <- rbeta(length(cats), rates$fn + .5, rates$tn + .5)
    y <- runif(length(ci)) < ifelse(pred, ppv[ci], fo[ci])
    H <- matrix(FALSE, nu, length(cats)); H[cbind(ui[y], ci[y])] <- TRUE         # user x category: >= 1 true label
    Fm <- do.call(cbind, lapply(fams, function(f) rowSums(H[, fam_of == f, drop = FALSE]) > 0)); colnames(Fm) <- fams
    list(cat = colMeans(H), fam = colMeans(Fm),
         cooc = purrr::map2_dbl(cg$family_a, cg$family_b, ~ if(any(Fm[, .x])) mean(Fm[Fm[, .x], .y]) else NA_real_))
  })
  q <- function(x) c(sim_mean = mean(x, na.rm = TRUE), sim_lo = unname(quantile(x, .025, na.rm = TRUE)),
                     sim_hi = unname(quantile(x, .975, na.rm = TRUE)))
  by_cat <- t(sapply(seq_along(cats), function(j) q(purrr::map_dbl(sims, ~ .x$cat[j]))))
  by_fam <- t(sapply(seq_along(fams), function(j) q(purrr::map_dbl(sims, ~ .x$fam[j]))))
  sim <- bind_rows(tibble(category = cats, as_tibble(by_cat)), tibble(category = paste0("(family) ", fams), as_tibble(by_fam)))
  by_type <- type_prevalence$by_type %>% left_join(sim, by = "category") %>%
    left_join(rates %>% transmute(category, ppv_obs = if_else(tp + fp > 0, tp / (tp + fp), NA_real_),
                                  for_obs = if_else(fn + tn > 0, fn / (fn + tn), NA_real_),
                                  n_pred_pos = tp + fp, n_pred_neg = fn + tn),
              by = "category")
  cm <- t(sapply(seq_len(nrow(cg)), function(j) q(purrr::map_dbl(sims, ~ .x$cooc[j]))))
  cooc <- type_prevalence$cooccurrence %>% left_join(bind_cols(cg, as_tibble(cm)), by = c("family_a", "family_b"))
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(by_type, filename)
  write_csv(cooc, str_replace(filename, "\\.csv$", "_cooccurrence.csv"))
  list(by_type = by_type, cooccurrence = cooc, B = B, n_gold = nrow(distinct(g, playlist_id)))
}

# Bars: share of playlist makers with >= 1 playlist of the type (production labels); whiskers: 95% range of the
# sensitivity simulation (simulate_type_prevalence), point: its mean.
plot_type_prevalence <- function(type_prevalence_sim, filename = out_path("rq2_types_users.png")){
  set_ggplot_options()
  d <- type_prevalence_sim$by_type %>% filter(level == "category") %>%
    mutate(family = factor(family, levels = c("Music", "User", "Context"),
                           labels = c("Music-centered", "User-centered", "Context-centered")),
           category = str_to_sentence(category)) %>%
    arrange(family, share_users) %>%
    mutate(category = fct_inorder(category))
  gg <- ggplot(d, aes(share_users, category, fill = family)) +
    geom_col() +
    geom_errorbar(aes(xmin = sim_lo, xmax = sim_hi), orientation = "y", width = .3, colour = "black") +
    geom_point(aes(x = sim_mean), colour = "black", size = 1.2) +
    scale_fill_manual(values = family_colours) +
    facet_grid(family ~ ., scales = "free_y", space = "free_y") +
    scale_x_continuous(labels = scales::percent) +
    labs(x = "Share of playlist makers with at least one playlist of this type", y = NULL, fill = NULL,
         caption = "Bars: production labels.\nWhiskers and point: simulation of annotation errors (95% range, mean).") +
    # caption on two lines, left-aligned on the whole plot: on one line, right-aligned on the panel, it was wider
    # than the figure and cut off on the left
    theme(legend.position = "none", strip.text.y = element_text(angle = 0, hjust = 0),
          plot.caption = element_text(hjust = 0), plot.caption.position = "plot")
  ggsave(filename, gg, width = 8, height = 5)
  filename
}

# 3. Share of tracks of each playlist type that the user has liked (song in the
# user's favourites, favourites file snapshot). Per playlist share, then
# averaged by type (mean, median), and pooled (all tracks of the type).
# With like_clicks_file (make_like_clicks_file(), R/analyse_unlikes.R): also the share of tracks once liked and
# since unliked (a like click on the song, and the song is no longer in the favourites). Only likes made while
# playing can be seen as unliked: a lower bound.
summarise_liked_share_by_type <- function(playlists, playlist_membership_file, favorites, like_clicks_file = NULL,
                                          filename = out_path("rq2_types_liked_share.csv")){
  con <- duck_connect(memory_limit = "1500MB", threads = 2)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  ptl <- personal_types_long(playlists)
  duckdb::duckdb_register(con, "types", ptl %>% filter(value == 1) %>% select(hashed_id, pid, category))
  # every annotated personal playlist, with or without a label (for the "all" row)
  duckdb::duckdb_register(con, "ann", ptl %>% distinct(hashed_id, pid))
  duckdb::duckdb_register(con, "fav", favorites %>% filter(item_type == "song") %>%
                            transmute(hashed_id, song_id = as.numeric(item_id)) %>% distinct())
  unl <- if(is.null(like_clicks_file)) "SELECT NULL AS hashed_id, CAST(NULL AS BIGINT) AS song_id WHERE FALSE" else
    sprintf("SELECT DISTINCT hashed_id, song_id FROM read_parquet('%s/*.parquet') WHERE NOT in_fav", like_clicks_file)
  per_pl <- tibble::as_tibble(DBI::dbGetQuery(con, sprintf("
    WITH m AS (SELECT DISTINCT hashed_id, pid, song_id FROM read_parquet('%s/*.parquet') WHERE NOT is_fav),
    f AS (SELECT DISTINCT hashed_id, CAST(song_id AS BIGINT) AS song_id FROM fav),
    u AS (%s)
    SELECT m.hashed_id, m.pid, CAST(count(*) AS DOUBLE) AS n_tracks,
      CAST(count(f.song_id) AS DOUBLE) AS n_liked,
      CAST(count(u.song_id) FILTER (WHERE f.song_id IS NULL) AS DOUBLE) AS n_unliked
    FROM m LEFT JOIN f ON m.hashed_id = f.hashed_id AND m.song_id = f.song_id
    LEFT JOIN u ON m.hashed_id = u.hashed_id AND m.song_id = u.song_id
    SEMI JOIN ann a ON m.hashed_id = a.hashed_id AND m.pid = a.pid
    GROUP BY m.hashed_id, m.pid", playlist_membership_file, unl)))
  if(is.null(like_clicks_file)) per_pl$n_unliked <- NA_real_
  d <- per_pl %>% inner_join(DBI::dbGetQuery(con, "SELECT * FROM types"), by = c("hashed_id", "pid")) %>%
    mutate(family = family_short[as.character(recode_playlists(category, .what = "large_cat"))],
           share = n_liked / n_tracks, share_u = n_unliked / n_tracks)
  summ <- function(x) summarize(x, n_playlists = n(), mean_share_liked = mean(share), median_share_liked = median(share),
                                pooled_share_liked = sum(n_liked) / sum(n_tracks),
                                share_playlists_no_liked = mean(n_liked == 0),
                                mean_share_unliked = mean(share_u), pooled_share_unliked = sum(n_unliked) / sum(n_tracks),
                                .groups = "drop")
  res <- bind_rows(d %>% group_by(family, category) %>% summ() %>% mutate(level = "category"),
                   d %>% distinct(hashed_id, pid, family, .keep_all = TRUE) %>% group_by(family) %>% summ() %>%
                     mutate(category = paste0("(family) ", family), level = "family"),
                   per_pl %>% filter(n_tracks > 0) %>% mutate(share = n_liked / n_tracks, share_u = n_unliked / n_tracks) %>% summ() %>%
                     mutate(family = NA, category = "(all annotated personal playlists)", level = "all"))
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  res
}

plot_liked_share_by_type <- function(liked_share, filename = out_path("rq2_types_liked_share.png")){
  set_ggplot_options()
  d <- liked_share %>% filter(level == "category") %>%
    mutate(family = factor(family, levels = c("Music", "User", "Context"),
                           labels = c("Music-centered", "User-centered", "Context-centered")),
           category = str_to_sentence(category)) %>%
    arrange(family, mean_share_liked) %>% mutate(category = fct_inorder(category))
  has_unliked <- "mean_share_unliked" %in% names(d) && any(!is.na(d$mean_share_unliked))
  if(!has_unliked){
    gg <- ggplot(d, aes(mean_share_liked, category, fill = family)) +
      geom_col() +
      scale_fill_manual(values = family_colours) +
      facet_grid(family ~ ., scales = "free_y", space = "free_y") +
      scale_x_continuous(labels = scales::percent) +
      labs(x = "Average share of the playlist's tracks that the user has liked", y = NULL) +
      theme(legend.position = "none", strip.text.y = element_text(angle = 0, hjust = 0))
  } else {
    # two segments per bar: in the favourites (colour of the family), once liked then unliked (same colour, pale)
    st <- c(liked = "In the favourites", unliked = "Once liked, since unliked")
    dl <- d %>% select(family, category, liked = mean_share_liked, unliked = mean_share_unliked) %>%
      pivot_longer(c(liked, unliked), names_to = "status", values_to = "share") %>%
      mutate(status = factor(st[status], levels = rev(st)))
    gg <- ggplot(dl, aes(share, category, fill = family, alpha = status)) +
      geom_col(colour = "white", linewidth = .4) +
      scale_fill_manual(values = family_colours, guide = "none") +
      scale_alpha_manual(values = setNames(c(1, .4), st), breaks = unname(st), name = NULL,
                         guide = guide_legend(override.aes = list(fill = "grey30"))) +
      facet_grid(family ~ ., scales = "free_y", space = "free_y") +
      scale_x_continuous(labels = scales::percent) +
      labs(x = "Average share of the playlist's tracks", y = NULL,
           caption = "Unliked: the song was liked while playing and is no longer in the favourites.\nLikes made outside a play and removed since cannot be seen.") +
      theme(legend.position = "bottom", strip.text.y = element_text(angle = 0, hjust = 0), plot.caption = element_text(hjust = 0))
  }
  ggsave(filename, gg, width = 8, height = ifelse(has_unliked, 5.8, 5))
  filename
}

# 4. Plays from playlists (one pass over the detailed-context extract, all
# plays). A play is a playlist play if its context_id is one of the user's
# playlists (favourites or own), or if its detailed context is a playlist
# context (is_playlist_ctx, see make_context_family_mapping()). Returns:
#  - own: hashed_id, pid, is_fav, n_plays (the user's own playlists);
#  - other: pid, n_plays, n_users (playlists that are not the user's own, any
#    owner: Deezer editorial, brands, other users), with is_editorial_scraped.
#    Plays of family "other" are left out (context_4 ext / other / NA with an id
#    that is neither the user's nor a scraped editorial playlist; see
#    R/analyse_regimes.R, rule d), as in the regimes analysis.
# Only aggregates by public playlist id leave the bucket loop.
# With `cells`: `other` keeps the cell and n_plays_total is a table by cell (subset_played_playlists() gives a
# sample's object).
make_played_playlists <- function(streams_file, context_family_map, playlists_raw, editorial_raw_file,
                                  user_subset = NULL, cells = NULL){
  setup0 <- ctx_family_setup(context_family_map, playlists_raw, read_editorial_playlist_ids(editorial_raw_file))
  setup <- function(con){
    setup0(con)
    fr_cells_setup(con, cells)   # uid_cell: `other` and the total are grouped by cell in one pass
    duckdb::duckdb_register(con, "plctx_r", context_family_map %>% filter(is_playlist_ctx) %>%
                              distinct(context_4, context_detail))
    DBI::dbExecute(con, "CREATE TEMP TABLE plctx AS SELECT * FROM plctx_r")
  }
  res <- fr_bucket_loop(streams_file, "fixed", user_subset = user_subset,
                        extra_cols = c("context_detail", "context_id"),
                        setup = setup, annotate_sql = ctx_family_annotate_sql,
                        fun = function(con, kept, b){
    q <- function(sql) tibble::as_tibble(DBI::dbGetQuery(con, sql))
    list(
      own = q("
        SELECT uid.hashed_id, s.context_id AS pid, s.source = 'favourites' AS is_fav, CAST(count(*) AS DOUBLE) AS n_plays
        FROM s JOIN uid USING (uid)
        WHERE s.source IN ('favourites', 'own_playlist') GROUP BY ALL"),
      other = q(sprintf("
        SELECT c.cell, s.context_id AS pid, CAST(count(*) AS DOUBLE) AS n_plays, CAST(count(DISTINCT s.uid) AS DOUBLE) AS n_users,
          bool_or(e.pid IS NOT NULL) AS is_editorial_scraped
        FROM s SEMI JOIN plctx p ON s.context_4 = p.context_4 AND s.context_detail = p.context_detail
        LEFT JOIN edids e ON s.context_id = e.pid
        %s
        WHERE s.source NOT IN ('favourites', 'own_playlist') AND s.context_id IS NOT NULL
          AND s.family <> 'other'      -- as the family rule: ids under ext/other/NA contexts match no known playlist
        GROUP BY c.cell, s.context_id", fr_cell_join("s"))),
      total = q(sprintf("SELECT c.cell, CAST(count(*) AS DOUBLE) AS n_plays FROM s %s GROUP BY c.cell", fr_cell_join("s"))))
  })
  # per-user table: sorted, so that the target does not depend on the order in which DuckDB returns the rows
  own <- bind_rows(purrr::map(res, "own")) %>% arrange(hashed_id, pid, is_fav)
  if(!is.null(cells))
    return(list(own = own,
                other = bind_cells(res, "other", cells) %>% group_by(cell, pid) %>%
                  summarize(n_plays = sum(n_plays), n_users = sum(n_users),
                            is_editorial_scraped = any(is_editorial_scraped), .groups = "drop"),
                n_plays_total = bind_cells(res, "total", cells) %>% group_by(cell) %>% summarize(n_plays = sum(n_plays), .groups = "drop")))
  list(own = own,
       # users are disjoint across buckets, so n_users adds up
       other = bind_rows(purrr::map(res, "other")) %>% group_by(pid) %>%
         summarize(n_plays = sum(n_plays), n_users = sum(n_users),
                   is_editorial_scraped = any(is_editorial_scraped), .groups = "drop"),
       n_plays_total = sum(purrr::map_dbl(res, ~sum(.x$total$n_plays))))
}
# users: the users of the sample (hashed_id); cells: its cells. Users are disjoint across cells, so n_users adds up.
subset_played_playlists <- function(played_playlists, users, cells){
  list(own = of_users(played_playlists$own, users),
       other = in_cells(played_playlists$other, cells) %>% group_by(pid) %>%
         summarize(n_plays = sum(n_plays), n_users = sum(n_users),
                   is_editorial_scraped = any(is_editorial_scraped), .groups = "drop"),
       n_plays_total = sum(in_cells(played_playlists$n_plays_total, cells)$n_plays))
}

# How much of playlist listening we can type today, and how many playlist ids
# we would need to fetch (titles via the Deezer API) and annotate to cover the
# rest. Writes output/chk_annot_played_scope.csv.
summarise_played_playlists_scope <- function(played_playlists, playlists, editorial,
                                             filename = out_path("chk_annot_played_scope.csv")){
  own <- played_playlists$own
  ann <- personal_types_long(playlists) %>% distinct(hashed_id, pid)
  own_typed <- own %>% filter(!is_fav) %>% semi_join(ann, by = c("hashed_id", "pid"))
  oth <- played_playlists$other %>%
    mutate(is_editorial_annotated = pid %in% normid_r(editorial$id)) %>%
    arrange(desc(n_plays)) %>% mutate(cum_share = cumsum(n_plays) / sum(n_plays))
  todo <- oth %>% filter(!is_editorial_annotated)
  todo <- mutate(todo, cum_share = cumsum(n_plays) / sum(n_plays))
  n_for <- function(p) sum(todo$cum_share < p) + 1
  tot <- played_playlists$n_plays_total
  res <- tribble(~name, ~value, ~description,
    "pl_plays_total", tot, "All plays in the detailed-context extract",
    "pl_plays_favourites", sum(own$n_plays[own$is_fav]), "Plays from the user's favourites",
    "pl_plays_own", sum(own$n_plays[!own$is_fav]), "Plays from the user's own (personal) playlists",
    "pl_plays_own_typed", sum(own_typed$n_plays), "  of which from annotated personal playlists",
    "pl_plays_other", sum(oth$n_plays), "Plays from other playlists (playlist contexts, not the user's own)",
    "pl_plays_other_editorial_annotated", sum(oth$n_plays[oth$is_editorial_annotated]), "  of which from already annotated editorial playlists",
    "pl_n_other_ids", nrow(oth), "Distinct other playlist ids played",
    "pl_n_other_ids_todo", nrow(todo), "  of which not annotated yet",
    "pl_n_todo_ids_50pct", n_for(.5), "Not-annotated ids needed to cover 50% of their plays",
    "pl_n_todo_ids_80pct", n_for(.8), "  ... 80%",
    "pl_n_todo_ids_90pct", n_for(.9), "  ... 90%",
    "pl_n_todo_ids_95pct", n_for(.95), "  ... 95%",
    "pl_n_todo_ids_ge5users", sum(todo$n_users >= 5), "Not-annotated ids played by >= 5 users",
    "pl_share_todo_plays_ge5users", sum(todo$n_plays[todo$n_users >= 5]) / sum(todo$n_plays), "  share of their plays")
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  res
}

# Numbers quoted in the deck/paper, for misc_numbers
misc_playlist_types <- function(types_table, type_prevalence, liked_share, played_scope, type_prevalence_sim){
  bind_rows(
    types_table %>% transmute(name = str_glue("types_share_{category}"), value = share,
                              description = str_glue("Share of annotated personal playlists with label {category} (DSL-corrected)")),
    types_table %>% pivot_longer(c(lo, hi, share_pred), names_to = "m") %>%
      transmute(name = str_glue("types_share_{category}_{m}"), value,
                description = str_glue("Share of annotated personal playlists with label {category}: {c(lo = 'DSL 95% interval, low', hi = 'DSL 95% interval, high', share_pred = 'production labels, uncorrected')[m]}")),
    types_table %>% transmute(name = str_glue("types_rank_{category}"), value = rank,
                              description = str_glue("Rank of {category} among the nine types (share of playlists)")),
    types_table %>% distinct(family, family_total, family_any, family_any_lo, family_any_hi) %>%
      pivot_longer(c(family_total, family_any, family_any_lo, family_any_hi), names_to = "m") %>%
      transmute(name = str_glue("types_{m}_{tolower(family)}"), value,
                description = str_glue("{family}-centered: {c(family_total = 'sum of category shares (slide Total)', family_any = 'share of playlists with >= 1 label of the family (DSL)', family_any_lo = 'same, DSL 95% interval, low', family_any_hi = 'same, DSL 95% interval, high')[m]}")),
    tibble(name = "prev_n_users", value = type_prevalence$n_users,
           description = "Users with >= 1 annotated personal playlist (denominator of prevalence)"),
    type_prevalence$by_type %>% transmute(name = str_glue("prev_share_users_{slugify(category)}"), value = share_users,
                                          description = str_glue("Share of playlist makers with >= 1 playlist: {category}")),
    type_prevalence_sim$by_type %>% pivot_longer(c(sim_mean, sim_lo, sim_hi), names_to = "m") %>%
      transmute(name = str_glue("prev_share_users_{slugify(category)}_{m}"), value,
                description = str_glue("Share of playlist makers with >= 1 playlist: {category}, simulation of annotation errors ({c(sim_mean = 'mean', sim_lo = '2.5th percentile', sim_hi = '97.5th percentile')[m]}, {type_prevalence_sim$B} replications)")),
    type_prevalence$cooccurrence %>% filter(family_a != family_b) %>%
      transmute(name = str_glue("prev_share_{tolower(family_b)}_given_{tolower(family_a)}"), value = share_b_given_a,
                description = str_glue("Among users with a {family_a}-centered playlist, share who also have a {family_b}-centered one")),
    liked_share %>% pivot_longer(c(mean_share_liked, median_share_liked, pooled_share_liked, share_playlists_no_liked, n_playlists),
                                 names_to = "m") %>%
      transmute(name = str_glue("liked_{slugify(category)}_{m}"), value,
                description = str_glue("Liked tracks in personal playlists, {category}: {m}")),
    played_scope %>% mutate(value = as.numeric(value)))
}
