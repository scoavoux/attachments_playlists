# Playlist types of the plays (RQ1, 2026-12-16): share of the plays from playlists that come from each type of
# playlist, for the control group, weighted by plays (number of streams; listening time is not in played_playlists).
# Three sources, each a stratum with its own hand-coded sample for the DSL correction (R/annotation_dsl.R):
#   own        the members' own playlists, played by their owner (played_playlists$own, favourites excluded);
#              gold personal_ctl (simple random sample of the own playlists: d = 1)
#   friends    other users' playlists they played from (played_playlists$other, stratum friends of the production
#              input); gold friends_ctl (proportional to plays: d = plays)
#   editorial  Deezer-side playlists they played from (stratum editorial); gold editorial + pilot (d = plays)
# A playlist's stratum is the one of the production input. Not counted: favourites, plays outside playlists
# (albums, radio, algorithmic mixes), played-from playlists without a usable title (not annotated), and plays by
# other members of a member's own playlist (it is in the own stratum, whose weights are the owner's plays).

played_sources <- c(own = "Own playlists", friends = "Other users' playlists", editorial = "Editorial playlists",
                    others = "All played-from playlists", all = "All playlists")

played_type_populations <- function(played_playlists, production_input_file, production_labels){
  an_cols <- paste0("an_", type_order)
  inp <- read_csv(production_input_file, col_types = cols(.default = "c")) |>
    transmute(playlist_id = normid_r(playlist_id), stratum) |> filter(!is.na(playlist_id)) |> distinct(playlist_id, stratum)
  if(anyDuplicated(inp$playlist_id)) stop("a playlist is in two strata of the production input")
  lab <- production_labels |> filter(if_all(all_of(an_cols), ~ !is.na(.x))) |>
    transmute(playlist_id = normid_r(playlist_id), across(all_of(an_cols))) |> filter(!is.na(playlist_id))
  own_all <- played_playlists$own |> filter(!is_fav)
  agg <- function(x) x |> filter(!is.na(pid)) |> mutate(playlist_id = normid_r(pid)) |> filter(!is.na(playlist_id)) |>
    group_by(playlist_id) |> summarize(w = sum(n_plays), .groups = "drop")
  own <- agg(own_all); oth <- agg(played_playlists$other)
  mk <- function(x, s, size) x |>
    inner_join(filter(inp, stratum == s), by = "playlist_id", relationship = "one-to-one", na_matches = "never") |>
    inner_join(lab, by = "playlist_id", relationship = "one-to-one", na_matches = "never") |>
    transmute(playlist_id, w, d = if(size == "plays") w else 1, across(all_of(an_cols)))
  pops <- list(own = mk(own, "personal", "srs"), friends = mk(oth, "friends", "plays"), editorial = mk(oth, "editorial", "plays"))
  oth_strat <- oth |> left_join(inp, by = "playlist_id", relationship = "one-to-one", na_matches = "never")
  coverage <- tibble(
    source = c("own", "friends", "editorial", "others"),
    plays_total = c(sum(own_all$n_plays), NA, NA, sum(oth$w)),
    plays_typed = c(sum(pops$own$w), sum(pops$friends$w), sum(pops$editorial$w), sum(pops$friends$w) + sum(pops$editorial$w)),
    n_playlists_typed = c(nrow(pops$own), nrow(pops$friends), nrow(pops$editorial), nrow(pops$friends) + nrow(pops$editorial))) |>
    mutate(share_typed = plays_typed / plays_total)
  attr(pops, "coverage") <- coverage
  attr(pops, "plays_other_of_own") <- sum(oth_strat$w[oth_strat$stratum %in% "personal"])
  pops
}

# Design strata of the own playlists, with their hand-coded sample (shares of plays). `sheets$own_plays` names the
# samples drawn proportional to the owner's plays (round 3), one per design stratum of the frame file (own_ns: the
# non-sharers' own playlists; own_sh: the sharers'). A stratum whose sheet has hand codes is corrected with it
# (stored inclusion probabilities); a stratum without codes yet, or a sample without such sheets (control group),
# falls back on the simple random sample of own playlists `sheets$own` (pi = n / N within the stratum).
# Own playlists that were not in the frame of the draw (none, unless the plays or the input changed since) are put
# in the last stratum: stops if they hold more than max_noframe of the own plays.
played_own_strata <- function(pop, dsl_gold, sheets, round3_frame_file = character(0), max_noframe = 0.01){
  srs <- function(p){
    g <- dsl_gold_in_pop(dsl_gold |> mutate(pi = NA_real_), p, sheets$own)   # simple random sample: stored pi not used
    list(pop = p, gold = g, sheets = sheets$own, pi_source = if(nrow(g)) "population" else "none (not corrected)")
  }
  ps <- sheets$own_plays
  if(!length(ps) || !length(round3_frame_file)) return(list(own = srs(pop)))
  fr <- read_csv(round3_frame_file, col_types = cols(.default = "c")) |> filter(sheet %in% ps) |>
    transmute(playlist_id = normid_r(playlist_id), design = sheet)
  if(anyDuplicated(fr$playlist_id)) stop("an own playlist is in two frames of the round-3 draw")
  pop <- left_join(pop, fr, by = "playlist_id", relationship = "one-to-one")
  no_frame <- is.na(pop$design)
  if(any(no_frame)){
    message(sprintf("DSL plays, own: %d playlists (%.2f%% of the plays) were not in the frame of the round-3 draw: put in stratum %s",
                    sum(no_frame), 100 * sum(pop$w[no_frame]) / sum(pop$w), ps[length(ps)]))
    if(sum(pop$w[no_frame]) > max_noframe * sum(pop$w)) stop("too many own plays outside the frame of the round-3 draw")
    pop$design[no_frame] <- ps[length(ps)]
  }
  out <- purrr::map(setNames(ps, ps), function(sh){
    p <- pop |> filter(design == sh) |> select(-design)
    if(!nrow(p)) return(NULL)
    if(!any(dsl_gold$sheet == sh & dsl_gold$coded)) return(srs(p))
    g <- dsl_gold_in_pop(dsl_gold, p, sh)
    list(pop = p, gold = g, sheets = sh, pi_source = attr(g, "pi_source"))
  })
  purrr::compact(out)
}

# DSL-corrected shares of plays by type, for each source and pooled (all played-from; all playlists).
# sheets: the validation sheets of each source for this sample (dsl_sheets_by_sample). frame_pi: optional table
# (sheet, playlist_id, pi) of inclusion probabilities in the frame of the draws proportional to plays, for a sample
# that is a subpopulation of that frame (non-sharers; see R/annotation_dsl.R). round3_frame_file: the frames of the
# round-3 draw (design strata of the own playlists, played_own_strata()).
summarise_played_type_shares <- function(played_playlists, production_input_file, production_labels, dsl_gold,
                                         sheets = dsl_sheets_by_sample$control, frame_pi = NULL,
                                         round3_frame_file = character(0),
                                         filename = out_path("played_types_shares.csv")){
  pops <- played_type_populations(played_playlists, production_input_file, production_labels)
  if(!"coded" %in% names(dsl_gold)) dsl_gold$coded <- TRUE
  # by source, the list of its design strata (one, except the own playlists of a sample with several round-3 sheets)
  by_source <- purrr::imap(pops, function(p, s){
    if(s == "own") return(played_own_strata(p, dsl_gold, sheets, round3_frame_file))
    g <- dsl_gold_in_pop(dsl_gold, p, sheets[[s]], pi = frame_pi)
    setNames(list(list(pop = p, gold = g, sheets = sheets[[s]],
                       pi_source = if(nrow(g)) attr(g, "pi_source") else "none (not corrected)")), s)
  })
  design <- purrr::imap_dfr(by_source, function(l, s) purrr::imap_dfr(l, function(x, nm){
    k <- if("coded" %in% names(x$gold)) sum(x$gold$coded) else nrow(x$gold)
    message(sprintf("DSL plays, %s, stratum %s (%s): %d playlists, %d drawn playlists coded, %d drawn not coded yet (%d outside the population kept with weight 0, %d dropped); pi from the %s",
                    s, nm, paste(x$sheets, collapse = " + "), nrow(x$pop), k, nrow(x$gold) - k,
                    attr(x$gold, "n_outside") %||% 0L, attr(x$gold, "n_dropped") %||% 0L, x$pi_source))
    tibble(source = s, stratum = nm, sheets = paste(x$sheets, collapse = " + "), n_gold = k, n_drawn_not_coded = nrow(x$gold) - k,
           n_playlists = nrow(x$pop), plays = sum(x$pop$w), pi_source = x$pi_source)
  }))
  by_source <- purrr::map(by_source, ~ purrr::map(.x, ~ .x[c("pop", "gold")]))
  flat <- function(src) unname(purrr::list_flatten(unname(by_source[src])))
  res <- bind_rows(
    purrr::map(setNames(names(by_source), names(by_source)), ~ dsl_shares(flat(.x)) |> mutate(source = .x)) |> bind_rows(),
    dsl_shares(flat(c("friends", "editorial"))) |> mutate(source = "others"),
    dsl_shares(flat(names(by_source))) |> mutate(source = "all")) |>
    mutate(source_label = unname(played_sources[source])) |>
    select(source, source_label, everything())
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  cov <- attr(pops, "coverage") |> mutate(plays_other_of_own = attr(pops, "plays_other_of_own"))
  write_csv(cov, paste0(tools::file_path_sans_ext(filename), "_coverage.csv"))
  write_csv(design, paste0(tools::file_path_sans_ext(filename), "_design.csv"))
  attr(res, "coverage") <- cov
  attr(res, "design") <- design
  res
}

# Share of plays by type (DSL estimate, 95% interval): one column per source, categories grouped by family. The
# aggregate ("All playlists") is the first column, set apart, and is repeated as a vertical mark in the columns of
# the three sources. Column headers give the share of the typed plays that each source holds (coverage).
plot_played_type_shares <- function(played_type_shares, filename = out_path("played_types_shares.png")){
  set_ggplot_options()
  src <- c("own", "friends", "editorial")
  w <- attr(played_type_shares, "coverage") |> filter(source %in% src) |> mutate(p = plays_typed / sum(plays_typed))
  hdr <- c(all = unname(played_sources[["all"]]),
           setNames(sprintf("%s\n%s of plays", played_sources[w$source], scales::percent(w$p, accuracy = 1)), w$source))
  d <- played_type_shares |> filter(outcome %in% type_order, source %in% c("all", src)) |>
    mutate(family = factor(family_short[family], levels = c("Music", "User", "Context"),
                           labels = c("Music-centered", "User-centered", "Context-centered")),
           category = str_to_sentence(outcome)) |>
    group_by(category) |> mutate(overall = share_dsl[source == "all"]) |> ungroup() |>
    arrange(family, overall) |>
    mutate(category = fct_inorder(category),
           panel = factor(hdr[source], levels = hdr[c("all", src)]))
  gg <- ggplot(d, aes(share_dsl, category)) +
    geom_col(aes(fill = family), width = .75) +
    geom_point(data = filter(d, source != "all"), aes(x = overall), shape = "|", size = 5, colour = "grey15") +
    geom_errorbar(aes(xmin = lo, xmax = hi), orientation = "y", width = .25, colour = "grey15", linewidth = .4) +
    facet_grid(family ~ panel, scales = "free_y", space = "free_y", switch = "y") +
    scale_x_continuous(labels = scales::percent, breaks = c(0, .2, .4)) +
    scale_fill_manual(values = family_colours) +
    labs(x = "Share of plays from playlists (DSL-corrected, 95% interval)", y = NULL,
         caption = "Plays from typed playlists, favourites excluded. A play can count for several types;\nan estimate can fall below 0 for a rare type. Vertical mark: share over all playlists (first column).") +
    theme(legend.position = "none", strip.placement = "outside",
          strip.text.y.left = element_text(angle = 90), strip.text.x = element_text(face = "bold", vjust = 0),
          panel.spacing.x = unit(c(2.2, .8, .8), "lines"), panel.grid.major.y = element_blank(),
          plot.caption = element_text(hjust = 0, size = 9))
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  ggsave(filename, gg, width = 10, height = 6)
  filename
}

# Numbers for misc_numbers: share of plays by type and source (DSL, bounds, uncorrected) and coverage.
misc_played_types <- function(played_type_shares){
  cov <- attr(played_type_shares, "coverage")
  out <- bind_rows(
    played_type_shares |> pivot_longer(c(share_dsl, lo, hi, share_pred), names_to = "m") |>
      transmute(name = str_glue("played_share_{source}_{slugify(outcome)}_{m}"), value,
                description = str_glue("Share of plays from playlists, {source_label}, {outcome}: {c(share_dsl = 'DSL-corrected', lo = 'DSL 95% interval, low', hi = 'DSL 95% interval, high', share_pred = 'production labels, uncorrected')[m]}{ifelse(m != 'share_pred' & weight_corrected < 1, sprintf(' [ONLY %.0f%% of the plays are in strata with hand codes: the rest is NOT corrected, no interval]', 100 * weight_corrected), '')}")),
    played_type_shares |> distinct(source, weight_corrected) |>
      transmute(name = str_glue("played_cov_{source}_weight_corrected"), value = weight_corrected,
                description = str_glue("Plays from playlists, {source}: share of the typed plays in strata with hand codes (1 = fully DSL-corrected)")),
    cov |> pivot_longer(c(plays_total, plays_typed, n_playlists_typed, share_typed), names_to = "m") |>
      filter(!is.na(value)) |>
      transmute(name = str_glue("played_cov_{source}_{m}"), value, description = str_glue("Plays from playlists, {source}: {m}")),
    tibble(name = "played_cov_plays_other_of_own", value = cov$plays_other_of_own[1],
           description = "Plays by other members of a member's own playlist (not counted)"))
  mutate(out, across(c(name, description), as.character))
}
