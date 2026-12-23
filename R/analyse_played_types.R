# Playlist types of the plays (RQ1, 2026-12-16): share of the plays from playlists that come from each type of
# playlist, for the control group, weighted by plays (number of streams; listening time is not in played_playlists).
# Three sources, each a stratum with its own hand-coded sample for the DSL correction (R/annotation_dsl.R):
#   own        the members' own playlists, played by their owner (played_playlists$own, favourites excluded);
#              gold personal_ctl (simple random sample of the own playlists: d = 1)
#   friends    other users' playlists they played from (played_playlists$other, stratum friends of the production
#              input); gold friends_ctl (proportional to plays: d = plays). Also given by creator, institution or
#              individual (sources friends_inst and friends_ind, read_creator_types()): they add up to friends
#   editorial  Deezer-side playlists they played from (stratum editorial); gold editorial + pilot (d = plays)
# A playlist's stratum is the one of the production input. Not counted: favourites, plays outside playlists
# (albums, radio, algorithmic mixes), played-from playlists without a usable title (not annotated), and plays by
# other members of a member's own playlist (it is in the own stratum, whose weights are the owner's plays).

# Labels (2026-12-22): the stratum "friends" is shown as "Other playlist creators" (neither the member nor Deezer),
# of two kinds: users (friends_ind) and independent curators (friends_inst: labels, media, brands, professional
# curators; "institution" in the code and the hand codes). The keys keep the names of the strata of the
# validation samples and of the numbers file.
played_sources <- c(own = "Own playlists", friends = "Other playlist creators", editorial = "Editorial playlists",
                    others = "All played-from playlists", all = "All playlists",
                    friends_inst = "Other creators: independent curators",
                    friends_ind = "Other creators: users")

# The creator of a played-from playlist of another creator: an institution (label, media, brand, professional curator
# that is not Deezer: an "independent curator" in the paper) or an individual (a "user"). Decision 2026-12-21 (notes/editorial_file_audit.md, section 7): a creator is
# an institution when its ACCOUNT has more than min_followers followers AND more than min_ratio followers per
# account it follows (followees; at least 1). The ratio sets apart the "social" users, who have followers because
# they follow many accounts. Chosen against 545 creators coded by hand: 22 errors (4.0%). A playlist's number of
# fans was rejected: it tells how popular the playlist is, not who made it.
# creator_file: one row per playlist (scripts/build_creator_followers.py): playlist_id, creator_key (salted hash),
# profile, followers, followees (fetched only above 10 followers). A hidden or deleted profile is an individual.
# Returns playlist_id, creator ("institution" / "individual"). A playlist that is not in the file is an individual's
# for the analysis (playlists of the panel's own users, never looked up).
read_creator_types <- function(creator_file, min_followers, min_ratio){
  d <- read_csv(creator_file, col_types = cols(playlist_id = "c", creator_key = "c", profile = "c", followers = "d", followees = "d")) |>
    mutate(playlist_id = normid_r(playlist_id)) |> filter(!is.na(playlist_id))
  if(anyDuplicated(d$playlist_id)) stop("a playlist is twice in the creator file")
  if(any(!is.na(d$followers) & d$followers > min_followers & is.na(d$followees)))
    stop("the creator file has no followee count for some creators above ", min_followers, " followers: fetch them (scripts/fetch_creator_followings.py)")
  d |> transmute(playlist_id, creator_key,
                 creator = if_else(!is.na(followers) & followers > min_followers & followers / pmax(followees, 1) > min_ratio,
                                   "institution", "individual", missing = "individual"))
}

# Check of the rule against hand codes (appendix). coding_file: 600 creators coded institution / individual by hand
# from the account's name and playlists (records_w3/playlists_played/creator_coding.csv: one row per creator, with
# one of its playlists, playlist_id, the link to the creator file). set: top500 = the 500 creators with the most
# plays over the three samples (they hold about three quarters of the plays of other users' playlists); tail_pps =
# 100 of the other creators, drawn with probability proportional to plays.
# Every rule "more than f followers [and more than r followers per followee]" of the grid is scored: institutions
# missed, individuals taken as institutions, error rate (unweighted, over creators). chosen: the pipeline's rule.
# Followees are in the file above 10 followers only, so the grid starts there.
validate_creator_rule <- function(coding_file, creator_file, min_followers, min_ratio,
                                  followers_grid = c(10, 25, 50, 100, 200), ratio_grid = c(NA, 2, 5, 10),
                                  filename = out_path("meth_annot_creator_rule.csv")){
  cr <- read_csv(creator_file, col_types = cols(playlist_id = "c", creator_key = "c", profile = "c", followers = "d", followees = "d")) |>
    mutate(playlist_id = normid_r(playlist_id))
  d <- read_csv(coding_file, col_types = cols(.default = "c")) |>
    transmute(set, code, playlist_id = normid_r(playlist_id)) |>
    left_join(cr, by = "playlist_id", relationship = "one-to-one")
  if(anyNA(d$profile)) stop(sum(is.na(d$profile)), " coded creators are not in the creator file")
  if(any(!d$code %in% c("institution", "individual"))) stop("creators without code (institution / individual)")
  if(anyDuplicated(d$creator_key)) stop("a creator is coded twice")
  if(!min_followers %in% followers_grid || !min_ratio %in% ratio_grid) stop("the pipeline's rule is not in the grid")
  d <- d |> mutate(f = coalesce(followers, -1), ratio = f / pmax(coalesce(followees, 0), 1), inst = code == "institution")
  grid <- tidyr::expand_grid(followers_gt = followers_grid, ratio_gt = ratio_grid)
  res <- purrr::pmap_dfr(grid, function(followers_gt, ratio_gt){
    p <- d$f > followers_gt & (is.na(ratio_gt) | d$ratio > ratio_gt)
    bind_rows(mutate(d, set = "all", p = p), mutate(d, p = p)) |> group_by(set) |>
      summarise(n = n(), n_institution = sum(inst), n_hidden = sum(profile != "visible"), missed = sum(inst & !p), false = sum(!inst & p),
                .groups = "drop") |>
      mutate(followers_gt = followers_gt, ratio_gt = ratio_gt, errors = missed + false, error_rate = errors / n,
             chosen = followers_gt == min_followers & ratio_gt %in% min_ratio)
  }) |> select(followers_gt, ratio_gt, chosen, set, everything())
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  res
}

# Numbers for misc_numbers: the chosen rule against the hand codes, and the best rule on followers alone.
misc_creator_rule <- function(v){
  ch <- filter(v, chosen)
  fo <- v |> filter(is.na(ratio_gt), set == "all") |> slice_min(errors, n = 1, with_ties = FALSE)
  lab <- c(all = "all 600 coded creators", top500 = "the 500 creators with the most plays", tail_pps = "100 other creators drawn proportional to plays")
  bind_rows(
    ch |> pivot_longer(c(n, n_institution, n_hidden, missed, false, errors, error_rate), names_to = "m") |>
      transmute(name = str_glue("creator_rule_{set}_{m}"), value,
                description = str_glue("Creator rule (institution: > {followers_gt} followers and > {ratio_gt} per followee) against hand codes, {lab[set]}: {c(n = 'creators coded', n_institution = 'coded institution', n_hidden = 'hidden profiles (individuals by rule)', missed = 'institutions missed', false = 'individuals taken as institutions', errors = 'errors', error_rate = 'error rate')[m]}")),
    tibble(name = c("creator_rule_min_followers", "creator_rule_min_ratio", "creator_rule_followers_only_best_cut", "creator_rule_followers_only_errors",
                    "creator_rule_followers_only_error_rate"),
           value = c(ch$followers_gt[1], ch$ratio_gt[1], fo$followers_gt, fo$errors, fo$error_rate),
           description = c("Creator rule: followers above which a creator can be an institution", "Creator rule: followers per followee above which a creator is an institution",
                           "Best rule on followers alone (fewest errors against hand codes): cut", "Best rule on followers alone: errors of 600",
                           "Best rule on followers alone: error rate"))) |>
    mutate(across(c(name, description), as.character))
}

# The stratum of other users' playlists (friends) split by creator, as two DOMAINS of that stratum: the sample of
# hand codes was drawn in the whole stratum, so each domain keeps the whole draw with its inclusion probabilities,
# and the drawn playlists outside the domain get weight 0 (as dsl_gold_in_pop() does for a subpopulation). The
# stratum itself is not changed: the validation samples and their frames were drawn in it.
# x: list(pop, gold) of the friends stratum; inst: playlist ids of institutions. Returns list(friends_inst, friends_ind).
played_creator_domains <- function(x, inst){
  g <- x$gold
  if(nrow(g) && (!"pi" %in% names(g) || anyNA(g$pi))){
    # older sample without stored probabilities: those of the draw in the whole stratum (as dsl_shares() computes them)
    if("pi" %in% names(g) && any(!is.na(g$pi))) stop("some drawn playlists have a stored inclusion probability and others not")
    g$pi <- dsl_inclusion(x$pop$d, nrow(g))[match(g$playlist_id, x$pop$playlist_id)]
    if(anyNA(g$pi)) stop("drawn playlists outside the population")
  }
  dom <- function(is_in){
    gd <- g; out <- !is_in(gd$playlist_id)
    gd$w[out] <- 0
    for(k in grep("^(an|gold)_", names(gd), value = TRUE)) gd[[k]][out] <- 0L
    list(pop = x$pop[is_in(x$pop$playlist_id), ], gold = gd)
  }
  list(friends_inst = dom(function(id) id %in% inst), friends_ind = dom(function(id) !id %in% inst))
}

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
# in the last stratum: stops if they hold more than max_noframe of the own plays. They could not be drawn, so their
# labels are not corrected: each stratum's element plays_noframe gives their plays (written to the design file).
played_own_strata <- function(pop, dsl_gold, sheets, round3_frame_file = character(0), max_noframe = 0.01){
  srs <- function(p, plays_noframe = NA_real_){
    g <- dsl_gold_in_pop(dsl_gold |> mutate(pi = NA_real_), p, sheets$own)   # simple random sample: stored pi not used
    list(pop = p, gold = g, sheets = sheets$own, pi_source = if(nrow(g)) "population" else "none (not corrected)",
         plays_noframe = plays_noframe)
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
  pop$.noframe <- no_frame
  out <- purrr::map(setNames(ps, ps), function(sh){
    p <- pop |> filter(design == sh) |> select(-design)
    if(!nrow(p)) return(NULL)
    nf <- sum(p$w[p$.noframe]); p <- select(p, -.noframe)
    if(!any(dsl_gold$sheet == sh & dsl_gold$coded)) return(srs(p, nf))
    g <- dsl_gold_in_pop(dsl_gold, p, sh)
    list(pop = p, gold = g, sheets = sh, pi_source = attr(g, "pi_source"), plays_noframe = nf)
  })
  purrr::compact(out)
}

# DSL-corrected shares of plays by type, for each source and pooled (all played-from; all playlists).
# sheets: the validation sheets of each source for this sample (dsl_sheets_by_sample). frame_pi: optional table
# (sheet, playlist_id, pi) of inclusion probabilities in the frame of the draws proportional to plays, for a sample
# that is a subpopulation of that frame (non-sharers; see R/annotation_dsl.R). round3_frame_file: the frames of the
# round-3 draw (design strata of the own playlists, played_own_strata()).
# The design file (<filename>_design.csv) has one row per design stratum, with two warnings in figures:
# - plays_noframe: plays of the stratum's playlists that were NOT in the frozen frame of its round-3 sheet (the
#   input or the plays changed since the draw: a new fetch of titles, a rule that moves playlists between strata).
#   They could not be drawn: their labels are not corrected and the interval ignores them. NA for a sheet without
#   frozen frame. A warning is raised above max_noframe of the stratum's plays (own playlists: it stops, see
#   played_own_strata()).
# - n_drawn_not_coded: a sheet coded in part. The estimate is unbiased (batches are random parts of the sheet) but
#   its interval is NOT reliable while the plays are concentrated on a few playlists: on made-up data with the
#   concentration of the plays, the 95% interval covered the truth 40 to 94% of the time
#   (notes/review_gemini_2026-12-20_round3/verdicts.md). Quote a share of plays only from sheets coded in full.
summarise_played_type_shares <- function(played_playlists, production_input_file, production_labels, dsl_gold,
                                         sheets = dsl_sheets_by_sample$control, frame_pi = NULL,
                                         round3_frame_file = character(0), max_noframe = 0.01,
                                         creator_types = NULL,
                                         filename = out_path("rq2_types_plays_by_source.csv")){
  pops <- played_type_populations(played_playlists, production_input_file, production_labels)
  if(!"coded" %in% names(dsl_gold)) dsl_gold$coded <- TRUE
  frame3 <- if(length(round3_frame_file)) read_csv(round3_frame_file, col_types = cols(.default = "c")) |>
    transmute(sheet, playlist_id = normid_r(playlist_id)) else tibble(sheet = character(), playlist_id = character())
  # by source, the list of its design strata (one, except the own playlists of a sample with several round-3 sheets)
  by_source <- purrr::imap(pops, function(p, s){
    if(s == "own") return(played_own_strata(p, dsl_gold, sheets, round3_frame_file))
    g <- dsl_gold_in_pop(dsl_gold, p, sheets[[s]], pi = frame_pi)
    # playlists of the population that were not in the frozen frame of the stratum's round-3 sheet
    fr <- frame3$playlist_id[frame3$sheet %in% sheets[[s]]]
    nf <- if(length(fr)) sum(p$w[!p$playlist_id %in% fr]) else NA_real_
    if(!is.na(nf) && nf > max_noframe * sum(p$w))
      warning(sprintf("DSL plays, %s: %.1f%% of the plays come from playlists that were not in the frame of the round-3 draw (%s): they could not be drawn, their labels are NOT corrected",
                      s, 100 * nf / sum(p$w), paste(sheets[[s]], collapse = " + ")))
    setNames(list(list(pop = p, gold = g, sheets = sheets[[s]],
                       pi_source = if(nrow(g)) attr(g, "pi_source") else "none (not corrected)", plays_noframe = nf)), s)
  })
  design <- purrr::imap_dfr(by_source, function(l, s) purrr::imap_dfr(l, function(x, nm){
    k <- if("coded" %in% names(x$gold)) sum(x$gold$coded) else nrow(x$gold)
    message(sprintf("DSL plays, %s, stratum %s (%s): %d playlists, %d drawn playlists coded, %d drawn not coded yet (%d outside the population kept with weight 0, %d dropped); pi from the %s",
                    s, nm, paste(x$sheets, collapse = " + "), nrow(x$pop), k, nrow(x$gold) - k,
                    attr(x$gold, "n_outside") %||% 0L, attr(x$gold, "n_dropped") %||% 0L, x$pi_source))
    if(k > 0 && nrow(x$gold) > k)
      warning(sprintf("DSL plays, %s, stratum %s: sheet coded in part (%d of %d drawn playlists): the interval is not reliable until the sheet is coded in full",
                      s, nm, k, nrow(x$gold)))
    tibble(source = s, stratum = nm, sheets = paste(x$sheets, collapse = " + "), n_gold = k, n_drawn_not_coded = nrow(x$gold) - k,
           n_playlists = nrow(x$pop), plays = sum(x$pop$w), plays_noframe = x$plays_noframe %||% NA_real_, pi_source = x$pi_source)
  }))
  by_source <- purrr::map(by_source, ~ purrr::map(.x, ~ .x[c("pop", "gold")]))
  main <- names(by_source)   # own, friends, editorial: the strata that add up to all the playlists
  cov_creator <- NULL
  if(!is.null(creator_types)){
    # other users' playlists by creator (institution / individual): two domains of the friends stratum
    inst <- creator_types$playlist_id[creator_types$creator == "institution"]
    fr <- by_source$friends[[1]]
    doms <- played_creator_domains(fr, inst)
    message(sprintf("other users' playlists by creator: %d of %d playlists are in the creator file; institutions hold %.1f%% of the stratum's plays",
                    sum(fr$pop$playlist_id %in% creator_types$playlist_id), nrow(fr$pop), 100 * sum(doms$friends_inst$pop$w) / sum(fr$pop$w)))
    for(s in names(doms)) by_source[[s]] <- setNames(list(doms[[s]]), s)
    drawn_in <- function(x) x$gold$w != 0
    design <- bind_rows(design, purrr::imap_dfr(doms, function(x, s){
      coded <- if("coded" %in% names(x$gold)) x$gold$coded else rep(TRUE, nrow(x$gold))
      tibble(source = s, stratum = s, sheets = paste(sheets$friends, collapse = " + "), n_gold = sum(coded & drawn_in(x)),
             n_drawn_not_coded = sum(!coded & drawn_in(x)), n_playlists = nrow(x$pop), plays = sum(x$pop$w),
             plays_noframe = NA_real_, pi_source = "domain of the friends stratum") }))
    cov_creator <- purrr::imap_dfr(doms, ~ tibble(source = .y, plays_total = NA_real_, plays_typed = sum(.x$pop$w),
                                                  n_playlists_typed = nrow(.x$pop), share_typed = NA_real_))
  }
  flat <- function(src) unname(purrr::list_flatten(unname(by_source[src])))
  res <- bind_rows(
    purrr::map(setNames(names(by_source), names(by_source)), ~ dsl_shares(flat(.x)) |> mutate(source = .x)) |> bind_rows(),
    dsl_shares(flat(c("friends", "editorial"))) |> mutate(source = "others"),
    dsl_shares(flat(main)) |> mutate(source = "all")) |>
    mutate(source_label = unname(played_sources[source])) |>
    select(source, source_label, everything())
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  cov <- bind_rows(attr(pops, "coverage"), cov_creator) |> mutate(plays_other_of_own = attr(pops, "plays_other_of_own"))
  write_csv(cov, paste0(tools::file_path_sans_ext(filename), "_coverage.csv"))
  write_csv(design, paste0(tools::file_path_sans_ext(filename), "_design.csv"))
  attr(res, "coverage") <- cov
  attr(res, "design") <- design
  res
}

# Share of plays by type (DSL estimate, 95% interval): one column per source, categories grouped by family. The
# aggregate ("All playlists") is the first column, set apart, and is repeated as a vertical mark in the columns of
# the sources. Column headers give the share of the typed plays that each source holds (coverage).
# The other playlist creators are shown by kind, users and independent curators, when the shares have them
# (split = TRUE and creator_types given to summarise_played_type_shares()); else as one column.
plot_played_type_shares <- function(played_type_shares, split = TRUE, filename = out_path("rq2_types_plays_by_source.png")){
  set_ggplot_options()
  split <- split && all(c("friends_ind", "friends_inst") %in% played_type_shares$source)
  src <- if(split) c("own", "friends_ind", "friends_inst", "editorial") else c("own", "friends", "editorial")
  w <- attr(played_type_shares, "coverage") |> filter(source %in% src) |> mutate(p = plays_typed / sum(plays_typed))
  # under 1%: one decimal (the other creators hold about 1% of the plays each)
  pct <- ifelse(w$p < .01, scales::percent(w$p, accuracy = .1), scales::percent(w$p, accuracy = 1))
  hdr <- c(all = unname(played_sources[["all"]]),
           setNames(sprintf("%s\n%s of plays", sub(": ", ":\n", played_sources[w$source]), pct), w$source))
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
         caption = paste0("Plays from typed playlists, favourites excluded. A play can count for several types;\nan estimate can fall below 0 for a rare type. Vertical mark: share over all playlists (first column).",
                          if(split) "\nOther creators: neither the listener nor Deezer. Independent curators: accounts with more than 25 followers and more than 5 followers per account followed." else "")) +
    theme(legend.position = "none", strip.placement = "outside",
          strip.text.y.left = element_text(angle = 90), strip.text.x = element_text(face = "bold", vjust = 0),
          panel.spacing.x = unit(c(2.2, rep(.8, length(src) - 1)), "lines"), panel.grid.major.y = element_blank(),
          plot.caption = element_text(hjust = 0, size = 9))
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  ggsave(filename, gg, width = if(split) 12 else 10, height = 6)
  filename
}

# Numbers for misc_numbers: share of plays by type and source (DSL, bounds, uncorrected) and coverage.
misc_played_types <- function(played_type_shares){
  cov <- attr(played_type_shares, "coverage")
  # sources with a sheet coded in part: said in the description of their numbers (the interval is not reliable)
  des <- attr(played_type_shares, "design")
  part <- if(is.null(des)) character() else unique(des$source[des$n_gold > 0 & des$n_drawn_not_coded > 0])
  if(length(part)) part <- c(part, "all", if(any(part %in% c("friends", "editorial"))) "others",
                             if("friends" %in% part) c("friends_inst", "friends_ind"))
  out <- bind_rows(
    played_type_shares |> pivot_longer(c(share_dsl, lo, hi, share_pred), names_to = "m") |>
      transmute(name = str_glue("played_share_{source}_{slugify(outcome)}_{m}"), value,
                description = str_glue("Share of plays from playlists, {source_label}, {outcome}: {c(share_dsl = 'DSL-corrected', lo = 'DSL 95% interval, low', hi = 'DSL 95% interval, high', share_pred = 'production labels, uncorrected')[m]}{ifelse(m != 'share_pred' & weight_corrected < 1, sprintf(' [ONLY %.1f%% of the plays are in strata with hand codes: the rest is NOT corrected, no interval]', floor(1000 * weight_corrected) / 10), '')}{ifelse(m != 'share_pred' & source %in% part, ' [a validation sheet is coded in part: interval NOT reliable]', '')}")),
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
