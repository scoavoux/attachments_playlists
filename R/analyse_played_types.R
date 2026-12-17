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

# DSL-corrected shares of plays by type, for each source and pooled (all played-from; all playlists).
summarise_played_type_shares <- function(played_playlists, production_input_file, production_labels, dsl_gold,
                                         filename = "output/played_types_shares.csv"){
  pops <- played_type_populations(played_playlists, production_input_file, production_labels)
  sheets <- list(own = "personal_ctl", friends = "friends_ctl", editorial = c("editorial", "pilot"))
  strata <- purrr::imap(pops, function(p, s){
    g <- dsl_gold_in_pop(dsl_gold, p, sheets[[s]])
    message(sprintf("DSL plays, %s: %d playlists, %d drawn playlists coded in it (%d drawn outside, dropped)",
                    s, nrow(p), nrow(g), attr(g, "n_dropped")))
    list(pop = p, gold = g)
  })
  res <- bind_rows(
    purrr::imap(strata, ~ dsl_shares(list(.x)) |> mutate(source = .y)) |> bind_rows(),
    dsl_shares(strata[c("friends", "editorial")]) |> mutate(source = "others"),
    dsl_shares(strata) |> mutate(source = "all")) |>
    mutate(source_label = unname(played_sources[source])) |>
    select(source, source_label, everything())
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  cov <- attr(pops, "coverage") |> mutate(plays_other_of_own = attr(pops, "plays_other_of_own"))
  write_csv(cov, paste0(tools::file_path_sans_ext(filename), "_coverage.csv"))
  attr(res, "coverage") <- cov
  res
}

# Share of plays by type: one point per source (DSL estimate, 95% interval), categories grouped by family.
plot_played_type_shares <- function(played_type_shares, filename = "output/played_types_shares.png"){
  set_ggplot_options()
  d <- played_type_shares |> filter(outcome %in% type_order) |>
    mutate(family = factor(family_short[family], levels = c("Music", "User", "Context"),
                           labels = c("Music-centered", "User-centered", "Context-centered")),
           category = str_to_sentence(outcome),
           source_label = factor(source_label, levels = rev(unname(played_sources)))) |>
    group_by(category) |> mutate(o = share_dsl[source == "all"]) |> ungroup() |>
    arrange(family, o) |> mutate(category = fct_inorder(category))
  gg <- ggplot(d, aes(share_dsl, category, colour = source_label)) +
    geom_pointrange(aes(xmin = lo, xmax = hi), position = position_dodge(width = .7), size = .25) +
    facet_grid(family ~ ., scales = "free_y", space = "free_y") +
    scale_x_continuous(labels = scales::percent) +
    scale_colour_manual(values = playlist_source_colours) +
    guides(colour = guide_legend(reverse = TRUE, nrow = 2)) +
    labs(x = "Share of plays from playlists (DSL-corrected, 95% interval)", y = NULL, colour = NULL,
         caption = "Plays of the control group from typed playlists, favourites excluded.\nA play can count for several types; an estimate can fall below 0 for a rare type.") +
    theme(legend.position = "bottom", strip.text.y = element_text(angle = 0, hjust = 0))
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  ggsave(filename, gg, width = 8, height = 7)
  filename
}

# Numbers for misc_numbers: share of plays by type and source (DSL, bounds, uncorrected) and coverage.
misc_played_types <- function(played_type_shares){
  cov <- attr(played_type_shares, "coverage")
  out <- bind_rows(
    played_type_shares |> pivot_longer(c(share_dsl, lo, hi, share_pred), names_to = "m") |>
      transmute(name = str_glue("played_share_{source}_{slugify(outcome)}_{m}"), value,
                description = str_glue("Share of plays from playlists, {source_label}, {outcome}: {c(share_dsl = 'DSL-corrected', lo = 'DSL 95% interval, low', hi = 'DSL 95% interval, high', share_pred = 'production labels, uncorrected')[m]}")),
    cov |> pivot_longer(c(plays_total, plays_typed, n_playlists_typed, share_typed), names_to = "m") |>
      filter(!is.na(value)) |>
      transmute(name = str_glue("played_cov_{source}_{m}"), value, description = str_glue("Plays from playlists, {source}: {m}")),
    tibble(name = "played_cov_plays_other_of_own", value = cov$plays_other_of_own[1],
           description = "Plays by other members of a member's own playlist (not counted)"))
  mutate(out, across(c(name, description), as.character))
}
