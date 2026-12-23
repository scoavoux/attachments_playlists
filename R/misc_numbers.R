# Classifier diagnostics: see R/classifier_diagnostics.R.

# Size of the hand-coded ground truth (long file: title, cat, valeur). The test
# set used for the diagnostics is the titles coded on every category
# (test_annotation_strategy_ellmer.R keeps titles with non-missing "person").
summarise_groundtruth <- function(file){
  g <- readr::read_csv(file, show_col_types = FALSE)
  w <- tidyr::pivot_wider(g, names_from = cat, values_from = valeur, values_fn = dplyr::first)
  tibble(name = c("groundtruth_n_titles", "groundtruth_n_titles_testset", "groundtruth_n_codes"),
         value = c(n_distinct(g$title), sum(!is.na(w$person)), nrow(g)),
         description = c("Hand-coded ground truth: number of distinct titles",
                         "Hand-coded ground truth: titles coded on all categories (test set of the F1 table)",
                         "Hand-coded ground truth: number of (title, category) codes"))
}

# Misc numbers ------
# One tidy table holding every number quoted in the papers/slides that comes
# from the data: name / value / description / source (target). See
# notes/numbers_provenance.md for the mapping from quoted numbers to names.
# Names are built programmatically from the source tables, so new rows in a
# source table show up here automatically.
slugify <- function(x){
  x %>% tolower() %>%
    str_replace_all(">=", "ge") %>%
    str_replace_all("[^a-z0-9]+", "_") %>%
    str_remove_all("^_|_$")
}

subset_slug <- c("all songs" = "all", "3 contexts (as in figures)" = "3ctx",
                 "first play: organic" = "organic", "first play: editorial" = "edito",
                 "first play: algorithmic" = "algo")

make_misc_numbers <- function(desc_stats, ltfs_summary_file, ltfs_censoring, streams_overview,
                              context_around_like, poisson_negbin_files, annotation_strategy_scores,
                              annotation_validation_scores, annotation_intercoder,
                              groundtruth_summary, editorial_shares, editorial_accounts, editorial_misc,
                              genre_div, playlists_socdem,
                              like_dynamics_numbers = NULL, regimes_numbers = NULL, flow_numbers = NULL,
                              sorting_numbers = NULL, playlist_types_numbers = NULL,
                              liked_listening_numbers = NULL, sample_numbers = NULL,
                              like_routes_numbers = NULL, headline_numbers = NULL, double_coding_numbers = NULL,
                              sharing_numbers = NULL, first_names_numbers = NULL){
  out <- list()
  add <- function(df, source) out[[length(out) + 1]] <<-
    mutate(df, name = as.character(name), value = as.numeric(value), description = as.character(description),
           source = source) %>% select(name, value, description, source)

  # Analysis sample (control group, France rule; see make_sample_candidates())
  if(!is.null(sample_numbers)) add(sample_numbers, "sample_numbers")
  # Descriptive statistics (sample users, playlists, titles, per-user counts)
  add(desc_stats$res %>% transmute(name = paste0("desc_", slugify(Var)), value = Val, description = Var),
      "desc_stats$res")
  add(tibble(name = "desc_mean_labels_per_annotated_playlist", value = desc_stats$mean_labels,
             description = "Mean number of labels per annotated personal playlist"), "desc_stats$mean_labels")
  cats <- desc_stats$cats %>% mutate(slug = slugify(category))
  add(bind_rows(
    transmute(cats, name = paste0("cat_share_playlists_", slug), value = share_of_playlists,
              description = str_glue("Share of annotated personal playlists with label: {category}")),
    transmute(cats, name = paste0("cat_n_playlists_", slug), value = n_playlists_with_label,
              description = str_glue("Number of annotated personal playlists with label: {category}")),
    transmute(filter(cats, !is.na(peruser_avg_share_of_labels)), name = paste0("cat_peruser_avg_share_", slug),
              value = peruser_avg_share_of_labels,
              description = str_glue("Per-user average share of labels (plot_pl_annotations metric): {category}"))),
    "desc_stats$cats")

  # Like at first sight, no right-censoring correction (left-censoring logic "fixed")
  ltfs_rule <- paste("songs liked before their first listened play out; rank metrics on likes clicked during a listened play",
                     "(n_liked_in_play; share_later_nl = liked songs whose first click was on a later non-listened play);",
                     "undated favourites (no click) count as not liked")
  ls <- readr::read_csv(ltfs_summary_file[1], show_col_types = FALSE) %>%
    mutate(sub = subset_slug[subset]) %>%
    pivot_longer(-c(logic, subset, sub), names_to = "metric")
  add(transmute(ls, name = str_glue("ltfs_{logic}_{sub}_{metric}"), value,
                description = str_glue("{metric}; {subset}; left-censoring logic {logic}; no right-censoring correction; {ltfs_rule}")),
      "ltfs_summary (output/chk_like_rank_uncensored.csv)")

  # Right-censoring variants; "ltfs_main_*" = the variant flagged main
  lc <- ltfs_censoring %>%
    mutate(sub = subset_slug[subset]) %>%
    select(-horizon_months, -window_end) %>%
    pivot_longer(-c(variant, subset, sub, main), names_to = "metric") %>%
    filter(!is.na(value))
  add(transmute(lc, name = str_glue("ltfs_cens_{variant}_{sub}_{metric}"), value,
                description = str_glue("{metric}; {subset}; right-censoring variant {variant}; left-censoring fixed; {ltfs_rule}")),
      "ltfs_censoring (output/sens_rq1_like_rank_censoring.csv)")
  add(transmute(filter(lc, main), name = str_glue("ltfs_main_{sub}_{metric}"), value,
                description = str_glue("MAIN ESTIMATE ({variant}): {metric}; {subset}; {ltfs_rule}")),
      "ltfs_censoring (main variant)")

  # Observation window, plays by context
  add(transmute(streams_overview, name = paste0("streams_", name), value,
                description = paste0("Stream extract (analysis sample, songs, 2018+): ", name,
                                     ifelse(is.na(label), "", paste0(" = ", label)))),
      "streams_overview")

  # Context of plays around the like
  cal <- context_around_like %>%
    mutate(window = case_when(rel_rank < 0 ~ "before", rel_rank == 0 ~ "at", TRUE ~ "after")) %>%
    group_by(like_type, window, context_4) %>% summarize(n = sum(n), .groups = "drop_last") %>%
    mutate(value = n / sum(n)) %>% ungroup()
  cal1 <- context_around_like %>% filter(rel_rank %in% c(-1, 1))
  add(bind_rows(
    transmute(cal, name = str_glue("like_ctx_{slugify(like_type)}_{window}_{slugify(context_4)}"), value,
              description = str_glue("Share of plays in context {context_4}, {window} the like (ranks -10..-1 / 0 / 1..10), likes {like_type}")),
    transmute(cal1, name = str_glue("like_ctx_{slugify(like_type)}_rel{ifelse(rel_rank < 0, 'm1', 'p1')}_{slugify(context_4)}"),
              value = share,
              description = str_glue("Share of plays in context {context_4} at relative rank {rel_rank} from the like, likes {like_type}")),
    context_around_like %>% filter(like_type == "later", rel_rank < 0, context_4 == "reco_algo") %>%
      summarize(value = max(share)) %>%
      transmute(name = "like_ctx_later_max_reco_share_before_like", value,
                description = "Max share of algorithmic plays at any rank before the like (likes after play 1)")),
    "context_around_like")

  # Poisson vs negative binomial (respondents sample only: models with survey covariates)
  if(!is.null(poisson_negbin_files)){
    mods <- readr::read_csv(poisson_negbin_files[1], show_col_types = FALSE)
    coefs <- readr::read_csv(poisson_negbin_files[2], show_col_types = FALSE)
    add(mods %>% pivot_longer(-outcome, names_to = "metric") %>%
          transmute(name = str_glue("model_{outcome}_{metric}"), value,
                    description = str_glue("Count model of {outcome}: {metric}")),
        "tbl_poisson_negbin (output/poisson_vs_negbin_models.csv)")
    add(coefs %>% select(outcome, term, est_poisson, p_poisson, est_negbin, p_negbin) %>%
          pivot_longer(-c(outcome, term), names_to = "metric") %>%
          transmute(name = str_glue("coef_{outcome}_{slugify(term)}_{metric}"), value,
                    description = str_glue("Count model of {outcome}, term {term}: {metric}")),
        "tbl_poisson_negbin (output/poisson_vs_negbin_coefficients.csv)")
    vol <- coefs %>% filter(outcome == "n_playlists", term == "log(n_play_2023)")
    add(tibble(name = c("derived_nplaylists_pct_per_10pct_volume_negbin", "derived_nplaylists_pct_per_10pct_volume_poisson"),
               value = c(1.1^vol$est_negbin - 1, 1.1^vol$est_poisson - 1),
               description = c("Number of playlists: % change for +10% plays (1.1^beta - 1), NB",
                               "Number of playlists: % change for +10% plays (1.1^beta - 1), Poisson")),
        "tbl_poisson_negbin (derived)")
    add(tibble(name = c("models_n_coefficients", "models_n_sign_changes", "models_n_significance_changes",
                        "models_n_sig_poisson_to_nonsig_negbin"),
               value = c(nrow(coefs), sum(coefs$sign_change), sum(coefs$significance_change),
                         sum(coefs$sig_poisson & !coefs$sig_negbin)),
               description = c("Poisson vs NB: number of non-intercept coefficients compared",
                               "Poisson vs NB: sign changes", "Poisson vs NB: significance changes (p < .05)",
                               "Poisson vs NB: significant under Poisson, not under NB")),
        "tbl_poisson_negbin")
  }

  # Classifier quality: the annotation strategies (R/annotation_strategies.R) on
  # the hand-coded titles of the search set (tuning), rules applied. The main strategy
  # (family "Main strategy" in _targets.R) is also under the name "main", so the
  # quoted numbers follow it when it changes.
  asc <- annotation_strategy_scores %>%
    mutate(cat = if_else(str_detect(category, "^Lowest"), "lowest", slugify(category)))
  asc <- bind_rows(asc %>% mutate(slug = slugify(id)),
                   asc %>% filter(family == "Main strategy") %>% mutate(slug = "main"))
  m_lab <- c(f1 = "F1", lo = "F1 95% interval, low", hi = "F1 95% interval, high", n_coded = "titles coded",
             ratio = "predicted / true prevalence", ratio_lo = "predicted / true prevalence, 95% interval, low",
             ratio_hi = "predicted / true prevalence, 95% interval, high",
             diff = "F1 of the main strategy minus this one (paired)", diff_lo = "paired F1 difference, 95% interval, low",
             diff_hi = "paired F1 difference, 95% interval, high")
  add(asc %>% pivot_longer(any_of(names(m_lab)), names_to = "metric") %>% filter(!is.na(value)) %>%
        transmute(name = str_glue("annotation_{slug}_{cat}_{metric}"), value,
                  description = str_glue("Annotation strategy {label} ({id}), search set (tuning), ",
                                         "{category}: {m_lab[metric]}")),
      "annotation_strategy_scores (output/meth_annot_strategies_search.csv)")
  add(asc %>% filter(cat == "mean") %>%
        transmute(name = str_glue("annotation_{slug}_n_titles"), value = n_titles,
                  description = str_glue("Annotation strategy {id}: titles scored (search set, predicted by every strategy)")),
      "annotation_strategy_scores")
  # Validation (the numbers the paper reports): every validation sample and the pooled sets
  # (R/annotation_strategies.R, annotation_validation_samples / _pools), same metrics.
  # Names: validation_<sample>_<strategy>_<category>_<metric>; the main strategy also as "main".
  vsc <- annotation_validation_scores %>%
    mutate(sample = as.character(sample),
           cat = if_else(str_detect(category, "^Lowest"), "lowest", slugify(category)))
  vsc <- bind_rows(vsc %>% mutate(slug = slugify(id)),
                   vsc %>% filter(family == "Main strategy") %>% mutate(slug = "main"))
  add(vsc %>% pivot_longer(any_of(names(m_lab)), names_to = "metric") %>% filter(!is.na(value)) %>%
        transmute(name = str_glue("validation_{sample}_{slug}_{cat}_{metric}"), value,
                  description = str_glue("Validation sample {sample}, {label} ({id}), {category}: {m_lab[metric]}")),
      "annotation_validation_scores")
  add(vsc %>% filter(cat == "mean") %>%
        transmute(name = str_glue("validation_{sample}_{slug}_n_titles"), value = n_titles,
                  description = str_glue("Validation sample {sample}, {id}: titles scored (predicted by every strategy of that sample)")),
      "annotation_validation_scores")
  ic_lab <- c(all_agree = "share of titles where the 3 coders agreed", fleiss_kappa = "Fleiss' kappa",
              pair_kappa = "mean pairwise Cohen's kappa", pair_f1 = "mean pairwise F1 (positive agreement)",
              coder_f1 = "mean F1 of a coder against the reconciled gold", overturned = "share of 2-1 votes settled for the minority")
  add(annotation_intercoder %>% mutate(cat = slugify(category)) %>%
        pivot_longer(c(value, lo, hi), names_to = "stat") %>%
        transmute(name = str_glue("intercoder_{cat}_{measure}{if_else(stat == 'value', '', paste0('_', stat))}"), value,
                  description = str_glue("Gold standard, {n_titles} titles coded by 3 coders ({coders}), {category}: ",
                                         "{ic_lab[measure]}{c(value = '', lo = ' (95% interval, low)', hi = ' (95% interval, high)')[stat]}")),
      "annotation_intercoder (inputs/groundtruth_coders.csv)")
  add(groundtruth_summary, "groundtruth_summary (data/groundtruth_reconciliation.csv)")

  # Editorial playlists
  add(editorial_accounts %>% transmute(name = paste0("editorial_n_", slugify(account_type)), value = n_playlists,
                                       description = str_glue("Scraped Deezer editorial playlists, account type {account_type}")),
      "editorial_accounts (data/editorial/deezer_editorial_playlists.csv, from S3)")
  es <- editorial_shares %>% mutate(slug = slugify(category))
  add(bind_rows(
    es %>% distinct(group, top_coding, n_playlists, total_fans, mean_labels) %>% filter(top_coding == "as_is") %>%
      pivot_longer(c(n_playlists, total_fans, mean_labels), names_to = "metric") %>%
      transmute(name = str_glue("editorial_{group}_{metric}"), value,
                description = str_glue("Editorial playlists, {group}: {metric}")),
    es %>% pivot_longer(c(share_raw, share_fans_weighted, n_with_label), names_to = "metric") %>%
      filter(!is.na(value)) %>%
      transmute(name = str_glue("editorial_{group}_{top_coding}_{slug}_{metric}"), value,
                description = str_glue("Editorial playlists, {group}, top coded {top_coding}: {category}, {metric}"))),
    "editorial_shares (data/editorial/editorial_annotated.csv, from S3)")
  add(editorial_misc, "editorial_misc")

  # Genre diversity by playlist type, one block per genre definition
  # (genre_def: main = song-level Deezer item genre; song_only; style_tags;
  # deezer_album_old = previous album-genre version). Names of the main
  # definition are unchanged (genrediv_...); the others are prefixed
  # (genrediv_<genre_def>_...).
  gs <- genre_div$summary
  gpre <- function(gd) ifelse(gd == "main", "genrediv", paste0("genrediv_", gd))
  add(gs %>% select(-min_tracks, -max_tracks, -min_coverage) %>%
        pivot_longer(-c(genre_def, subset, category), names_to = "metric") %>%
        filter(!is.na(value)) %>%
        transmute(name = str_glue("{gpre(genre_def)}_{slugify(subset)}_{slugify(category)}_{metric}"), value,
                  description = str_glue("Genre diversity of personal playlists, genre definition {genre_def} ({genre_div$params$min_tracks}-{genre_div$params$max_tracks} tracks, coverage >= {genre_div$params$min_coverage}); {subset}; {category}: {metric}")),
      "genre_div$summary (output/rq2_genre_diversity.csv)")
  add(genre_div$models %>% filter(str_detect(term, "^category")) %>%
        pivot_longer(c(estimate, p), names_to = "metric") %>%
        transmute(name = str_glue("{gpre(genre_def)}_model_{outcome}_{slugify(term)}_{metric}"), value,
                  description = str_glue("OLS of {outcome} on type (ref. genre) + log(n_tracks), single-label playlists, genre definition {genre_def}: {term}, {metric}")),
      "genre_div$models (output/rq2_genre_diversity_models.csv)")

  # Who makes playlists (respondents sample only)
  if(!is.null(playlists_socdem)) add(playlists_socdem %>%
        transmute(name = str_glue("socdem_{slugify(variable)}_{ifelse(is.na(group), slugify(coalesce(term, '')), slugify(group))}_{statistic}"),
                  value, description = str_glue("{variable} {coalesce(group, term, '')}: {statistic}")),
      "playlists_socdem")

  # Playlist types for RQ2 (R/analyse_playlist_types.R)
  if(!is.null(playlist_types_numbers)) add(playlist_types_numbers, "playlist_types_numbers (types_table, type_prevalence, liked_share, played_scope)")
  # Dynamics of the like, sources of replays (R/analyse_like_dynamics.R)
  if(!is.null(like_dynamics_numbers))
    add(like_dynamics_numbers, "like_dynamics_numbers (like_hazard, never_liked_survival, first_play_like_rates, replays_by_source, context_mapping)")
  # Share of listening going to liked songs (R/analyse_like_dynamics.R, D)
  if(!is.null(liked_listening_numbers))
    add(liked_listening_numbers, "liked_listening_numbers (liked_listening_share)")
  # Where the plays come from (R/analyse_regimes.R, context_family_plays)
  if(!is.null(flow_numbers)) add(flow_numbers, "flow_numbers (context_family_plays)")
  # Archiving regimes, EXPLORATORY (R/analyse_regimes.R)
  if(!is.null(regimes_numbers))
    add(regimes_numbers, "regimes_numbers (user_regimes, regimes_summary, unlikes; EXPLORATORY)")
  # How songs enter the favourites (R/analyse_like_routes.R)
  if(!is.null(like_routes_numbers)) add(like_routes_numbers, "like_routes_numbers (like_routes_summary)")
  # Inscription (sorting) regimes, EXPLORATORY (R/analyse_sorting.R)
  if(!is.null(sorting_numbers))
    add(sorting_numbers, "sorting_numbers (user_sorting, sorting_mixture, sorting_summary; EXPLORATORY)")

  # Headline statistics by group of users and by common stratum (R/analyse_sample_comparison.R)
  if(!is.null(headline_numbers)) add(headline_numbers, "headline_numbers (headline_by_group)")

  # Types of own playlists by declared number of users of the account (R/analyse_sample_comparison.R)
  if(!is.null(sharing_numbers)) add(sharing_numbers, "sharing_numbers (sharing_types)")
  # Recurring first names in person playlists (R/analyse_first_names.R)
  if(!is.null(first_names_numbers)) add(first_names_numbers, "first_names_numbers (first_names_summary, first_names_sharing, first_names_gold_check)")
  # Agreement with the second coder (R/annotation_double_coding.R); absent until the filled sheet is on S3
  if(!is.null(double_coding_numbers)) add(double_coding_numbers, "double_coding_numbers (annotation_double_coding_agreement)")

  res <- bind_rows(out)
  dups <- res$name[duplicated(res$name)]
  if(length(dups)) warning("Duplicated misc number names: ", paste(head(unique(dups), 10), collapse = ", "))
  res
}

write_misc_numbers <- function(misc_numbers, filename = out_path("misc_numbers.csv")){
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(misc_numbers, filename)
  filename
}
