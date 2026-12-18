# Comparison of the analysis samples (decision 2026-12-18, notes/sample_switch_plan.md sections 3 and 5).
#
# Three samples, each with its own targets project: "nonsharers" (main), "respondents" (all respondents) and
# "control". Two tools:
#
# 1. summarise_headline_by_group(): inside ONE sample, a short list of headline statistics computed for the whole
#    sample and for groups of its users defined by the declared number of users of the account (survey; no group
#    in the control group). In the "respondents" sample this gives, from the same run: all respondents, declared
#    single users (= the "nonsharers" sample), declared several users, and each answer (1 / 2 / 3 / more than 3).
#    Only statistics that are per user or per own playlist: they can be split by group without a new pass over the
#    plays. The share of plays by type of friends' and editorial playlists, the like routes and the like dynamics
#    are sums over users inside the loops: they exist per sample only (see 2).
#    Also, within strata that exist in every sample (paying offer; terciles of the number of plays), so that a gap
#    between samples can be read at equal composition (no weighting).
#
# 2. publish_misc_numbers() and compare_samples(): each sample uploads its table of numbers (misc_numbers: every
#    number quoted in the paper, the headline statistics included) to S3 with a manifest (commit, date, number of
#    users, parameters); compare_samples() reads the tables that exist and puts them side by side, one column per
#    sample. A table built by another commit or with other parameters is flagged, not hidden.

comparison_s3_folder <- "records_w3/playlists_sample_comparison"

# Groups of users of the sample: a named list of hashed_id vectors. "all", then (when the survey variable exists)
# single_user / several_users and users_1 / users_2 / users_3 / users_more_than_3.
headline_groups <- function(users, user_groups){
  g <- list(all = users$hashed_id)
  ug <- user_groups %>% filter(hashed_id %in% users$hashed_id, !is.na(account_users))
  if(nrow(ug)){
    g$single_user   <- ug$hashed_id[ug$single_user %in% TRUE]
    g$several_users <- ug$hashed_id[!ug$single_user %in% TRUE]
    for(l in levels(ug$account_users)) g[[paste0("users_", gsub(" ", "_", l))]] <- ug$hashed_id[ug$account_users == l]
  }
  g
}

# Strata that exist in every sample: paying offer, and terciles of the number of plays (cut points computed on
# THIS sample's users with at least one play; the cut points are returned as numbers so that they can be compared).
# LIMIT: the cut points are each sample's own, so low / mid / high are not the same ranges of plays in two samples;
# only the paying-offer strata are strictly the same. Fixed cut points (plays_cuts, e.g. those of the control group
# once it has run) make them comparable. Users without any play are in no plays stratum.
headline_strata <- function(users, user_regimes, plays_cuts = NULL){
  np <- user_regimes %>% filter(period == "all") %>% select(hashed_id, n_plays)
  u <- users %>% select(hashed_id, pay_offer) %>% left_join(np, by = "hashed_id")
  cuts <- if(!is.null(plays_cuts)) plays_cuts else unname(quantile(u$n_plays[!is.na(u$n_plays) & u$n_plays > 0], c(1/3, 2/3)))
  list(groups = list(pay_offer_yes = u$hashed_id[u$pay_offer %in% TRUE], pay_offer_no = u$hashed_id[!u$pay_offer %in% TRUE],
                     plays_low = u$hashed_id[!is.na(u$n_plays) & u$n_plays <= cuts[1]],
                     plays_mid = u$hashed_id[!is.na(u$n_plays) & u$n_plays > cuts[1] & u$n_plays <= cuts[2]],
                     plays_high = u$hashed_id[!is.na(u$n_plays) & u$n_plays > cuts[2]]),
       cuts = cuts)
}

# Headline statistics of one set of users. Returns tibble(stat, value, description).
headline_stats_one <- function(ids, users, user_regimes, liked_users, uid_map, playlists, users_playlists,
                               favourite_songs, played_own, dsl_gold, sheets_own, regime_params, min_plays_liked){
  ids <- unique(ids)
  out <- list()
  add <- function(stat, value, description) out[[length(out) + 1]] <<- tibble(stat = stat, value = as.numeric(value), description = description)
  u <- users %>% filter(hashed_id %in% ids)
  add("n_users", nrow(u), "Users")
  add("share_pay_offer", mean(u$pay_offer %in% TRUE), "Share of users on a paying offer")
  if(!nrow(u)) return(bind_rows(out))

  # plays by family (archive / catalogue / delegated), whole window
  r <- user_regimes %>% filter(period == "all", hashed_id %in% ids)
  add("n_users_with_plays", sum(r$n_plays > 0, na.rm = TRUE), "Users with at least one play in the window")
  add("share_users_min_plays", sum(r$n_plays >= regime_params$min_plays, na.rm = TRUE) / nrow(u),
      sprintf("Share of users with at least %d plays (classified in a regime)", regime_params$min_plays))
  add("plays_per_user_median", median(r$n_plays[r$n_plays > 0], na.rm = TRUE), "Median number of plays per user (users with plays)")
  rr <- r %>% filter(regime != "insufficient_data")
  for(f in c("archive", "catalogue", "delegated")){
    x <- rr[[paste0("share_", f)]]
    add(paste0("share_plays_", f, "_user_median"), median(x, na.rm = TRUE),
        sprintf("Share of plays from the %s (plays of known family): median over classified users", f))
    add(paste0("share_plays_", f, "_user_mean"), mean(x, na.rm = TRUE),
        sprintf("Share of plays from the %s (plays of known family): mean over classified users", f))
  }
  for(k in setdiff(regime_levels, "insufficient_data"))
    add(paste0("regime_", k), if(nrow(rr)) mean(rr$regime == k) else NA_real_, sprintf("Share of classified users in regime: %s", k))

  # share of listening going to liked songs (favourites or like click), all plays
  lu <- liked_users %>% filter(uid %in% uid_map$uid[uid_map$hashed_id %in% ids])
  if(nrow(lu)){
    ok <- lu$n_plays >= min_plays_liked
    add("liked_share_plays_pooled", sum(lu$n_plays_fav_or_click) / sum(lu$n_plays),
        "Share of plays going to liked songs (in the favourites or like click seen), pooled over users, all plays")
    add("liked_share_plays_user_median", median((lu$n_plays_fav_or_click / lu$n_plays)[ok]),
        sprintf("Share of plays going to liked songs: median over users with at least %d plays", min_plays_liked))
    add("liked_n_users_min_plays", sum(ok), sprintf("Users with at least %d plays (liked listening)", min_plays_liked))
  }

  # favourites
  nf <- favourite_songs %>% filter(hashed_id %in% ids) %>% count(hashed_id)
  nfav <- c(nf$n, rep(0, nrow(u) - nrow(nf)))
  add("share_users_with_favourites", mean(nfav > 0), "Share of users with at least one song in the favourites")
  add("favourites_per_user_median", median(nfav), "Median number of songs in the favourites per user (zeros included)")

  # personal playlists
  up <- users_playlists %>% filter(hashed_id %in% ids)
  add("share_users_with_playlist", mean(up$n_playlists > 0), "Share of users with at least one personal playlist")
  add("playlists_per_user_median", median(up$n_playlists), "Median number of personal playlists per user (zeros included)")
  add("playlists_per_user_mean", mean(up$n_playlists), "Mean number of personal playlists per user (zeros included)")

  # types of own playlists
  pl <- playlists %>% filter(hashed_id %in% ids)
  long <- personal_types_long(pl)
  add("n_playlists_typed", n_distinct(long$pid), "Personal playlists with production labels")
  add("n_users_typed", n_distinct(long$hashed_id), "Users with at least one labelled personal playlist")
  if(nrow(long)){
    prev <- long %>% group_by(hashed_id, category) %>% summarize(has = any(value == 1), .groups = "drop") %>%
      group_by(category) %>% summarize(v = mean(has), .groups = "drop")
    for(i in seq_len(nrow(prev)))
      add(paste0("type_share_users_", prev$category[i]), prev$v[i],
          sprintf("Share of playlist makers with at least one playlist of type %s (production labels, not corrected)", prev$category[i]))
    # share of playlists: DSL-corrected where this group has hand-coded playlists, else production labels only
    dsl <- suppressMessages(withCallingHandlers(dsl_playlist_shares(pl, dsl_gold, sheets = sheets_own),
             warning = function(w) if(grepl("no hand-coded playlist", conditionMessage(w))) invokeRestart("muffleWarning")))
    if(dsl$n_gold[1] == 0) dsl <- NULL   # no hand-coded playlist in this group: production labels only, no _dsl number
    sp <- long %>% distinct(pid, category, .keep_all = TRUE) %>% group_by(category) %>% summarize(v = mean(value == 1), .groups = "drop")
    for(i in seq_len(nrow(sp)))
      add(paste0("type_share_playlists_", sp$category[i], "_pred"), sp$v[i],
          sprintf("Share of labelled personal playlists of type %s (production labels, not corrected)", sp$category[i]))
    if(!is.null(dsl)){
      d <- dsl %>% filter(outcome %in% type_order)
      for(i in seq_len(nrow(d))){
        add(paste0("type_share_playlists_", d$outcome[i], "_dsl"), d$share_dsl[i],
            sprintf("Share of labelled personal playlists of type %s (DSL-corrected)", d$outcome[i]))
        add(paste0("type_share_playlists_", d$outcome[i], "_dsl_se"), d$se[i],
            sprintf("Share of labelled personal playlists of type %s (DSL-corrected): standard error", d$outcome[i]))
      }
      add("type_share_playlists_n_gold", d$n_gold[1], "Hand-coded playlists of this group used by the DSL correction")
    }
    # plays from own playlists by type (owner's plays; production labels, not corrected)
    po <- played_own %>% filter(hashed_id %in% ids, !is_fav) %>% mutate(pid = normid_r(pid)) %>%
      group_by(hashed_id, pid) %>% summarize(n_plays = sum(n_plays), .groups = "drop") %>%
      inner_join(long, by = c("hashed_id", "pid"), relationship = "one-to-many")
    if(nrow(po)){
      tot <- sum(po$n_plays[po$category == po$category[1]])
      pt <- po %>% group_by(category) %>% summarize(v = sum(n_plays[value == 1]) / tot, .groups = "drop")
      for(i in seq_len(nrow(pt)))
        add(paste0("type_share_own_plays_", pt$category[i], "_pred"), pt$v[i],
            sprintf("Share of the plays from own labelled playlists going to type %s (production labels, not corrected)", pt$category[i]))
      add("own_plays_typed", tot, "Plays from own labelled playlists (owner's plays)")
    }
  }
  bind_rows(out)
}

# Headline statistics for the whole sample, the groups of declared sharing and the common strata.
# Returns tibble(group, stat, value, description, kind = "group" | "stratum").
summarise_headline_by_group <- function(users, user_groups, user_regimes, liked_listening, streams_file, playlists,
                                        users_playlists, favourite_songs, played_playlists, dsl_gold, sheets_own,
                                        regime_params, min_plays_liked = 100, plays_cuts = NULL,
                                        filename = out_path("headline_by_group.csv")){
  con <- duck_connect(); on.exit(DBI::dbDisconnect(con, shutdown = TRUE)); set_s3_options(con)
  uid_map <- tibble::as_tibble(DBI::dbGetQuery(con, sprintf("SELECT hashed_id, CAST(uid AS INTEGER) AS uid FROM %s",
                                                            streams_users_sql(streams_file))))
  if(anyDuplicated(uid_map$uid) || anyDuplicated(uid_map$hashed_id)) stop("the users file of the stream extract has duplicates")
  liked_users <- liked_listening$users %>% filter(variant == "all_plays", dim == "all", level == "all")
  if(anyDuplicated(liked_users$uid)) stop("liked_listening has several rows per user for all plays")
  groups <- headline_groups(users, user_groups)
  strata <- headline_strata(users, user_regimes, plays_cuts)
  one <- function(ids) headline_stats_one(ids, users, user_regimes, liked_users, uid_map, playlists, users_playlists,
                                          favourite_songs, played_playlists$own, dsl_gold, sheets_own, regime_params, min_plays_liked)
  res <- bind_rows(
    purrr::imap(groups, ~ one(.x) %>% mutate(group = .y, kind = "group")) %>% bind_rows(),
    purrr::imap(strata$groups, ~ one(.x) %>% mutate(group = .y, kind = "stratum")) %>% bind_rows(),
    tibble(group = "all", kind = "group", stat = c("plays_tercile_cut_1", "plays_tercile_cut_2"), value = strata$cuts,
           description = c("Number of plays: first tercile cut point of this sample (users with plays)",
                           "Number of plays: second tercile cut point of this sample (users with plays)"))) %>%
    select(group, kind, stat, value, description)
  # single user must be the answer "1" (single_user_values of the sample's parameters), and nothing else
  n <- function(g) res$value[res$group == g & res$stat == "n_users"]
  if("single_user" %in% names(groups) && n("single_user") != n("users_1"))
    stop("the single users are not the users who answered 1")
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  res
}

# For misc_numbers: hl_<group>_<stat>
misc_headline <- function(headline_by_group){
  headline_by_group %>%
    transmute(name = paste0("hl_", group, "_", stat), value,
              description = paste0(description, " [", ifelse(kind == "stratum", "stratum", "group"), ": ", group, "]"))
}

# Upload this sample's numbers and a manifest to S3 (one object each per sample, replaced at each run).
# analysis_params: the parameters that must be the same in every sample (everything but the sample's name).
# inputs: state of the inputs shared by the samples (ETags of the production labels, checksums of the finalized codes)
publish_misc_numbers <- function(misc_numbers, sample, analysis_params, n_users, inputs = NULL, dest_dir = out_path("published")){
  if(anyDuplicated(misc_numbers$name)) stop("duplicated names in misc_numbers: ", paste(head(unique(misc_numbers$name[duplicated(misc_numbers$name)]), 5), collapse = ", "))
  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
  git <- function(args) tryCatch(suppressWarnings(system2("git", args, stdout = TRUE, stderr = FALSE)), error = function(e) character())
  manifest <- list(sample = sample, built_at_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
                   git_sha = paste(git(c("rev-parse", "HEAD")), collapse = ""),
                   git_dirty = length(git(c("status", "--porcelain", "--untracked-files=no"))) > 0,
                   n_users = n_users, n_numbers = nrow(misc_numbers),
                   params_hash = rlang::hash(analysis_params), inputs_hash = rlang::hash(inputs))
  f <- file.path(dest_dir, paste0("misc_numbers_", sample, ".csv")); m <- file.path(dest_dir, paste0("manifest_", sample, ".json"))
  write_csv(misc_numbers, f)
  jsonlite::write_json(manifest, m, auto_unbox = TRUE, pretty = TRUE)
  s3 <- initialize_s3()
  s3$put_object(Bucket = "scoavoux", Key = paste0(comparison_s3_folder, "/", basename(f)), Body = f)
  s3$put_object(Bucket = "scoavoux", Key = paste0(comparison_s3_folder, "/", basename(m)), Body = m)
  c(f, m)
}

# Side by side: one row per number, one column per sample that has published its numbers. Reads S3 at every run.
# attr "manifests": one row per sample (commit, date, users, parameters hash); a warning lists the samples built by
# another commit or with other parameters than this one, and the samples missing.
compare_samples <- function(published_files, this_sample, samples = sample_names,
                            filename = out_path("sample_comparison.csv"), dest_dir = temp_path("sample_comparison")){
  force(published_files)   # this sample's upload comes first
  have <- list_s3_objects(paste0(comparison_s3_folder, "/"))$Key
  dir.create(dest_dir, recursive = TRUE, showWarnings = FALSE)
  got <- purrr::map(samples, function(s){
    kf <- paste0(comparison_s3_folder, "/misc_numbers_", s, ".csv"); km <- paste0(comparison_s3_folder, "/manifest_", s, ".json")
    if(!all(c(kf, km) %in% have)) return(NULL)
    list(numbers = read_csv(fetch_s3_file(kf, file.path(dest_dir, basename(kf))), col_types = "cdcc"),
         manifest = jsonlite::fromJSON(fetch_s3_file(km, file.path(dest_dir, basename(km))), simplifyVector = FALSE))
  }) %>% setNames(samples)
  missing <- names(got)[purrr::map_lgl(got, is.null)]
  got <- purrr::compact(got)
  man <- purrr::imap(got, ~ tibble(sample = .y, built_at_utc = .x$manifest$built_at_utc, git_sha = .x$manifest$git_sha,
                                   git_dirty = isTRUE(.x$manifest$git_dirty), n_users = .x$manifest$n_users,
                                   n_numbers = .x$manifest$n_numbers, params_hash = .x$manifest$params_hash,
                                   inputs_hash = .x$manifest$inputs_hash %||% NA_character_)) %>% bind_rows()
  if(!this_sample %in% man$sample) stop("this sample's numbers are not on S3: publish_misc_numbers() must run first")
  ref <- man[man$sample == this_sample, ]
  man$same_commit <- nzchar(man$git_sha) & man$git_sha == ref$git_sha & !man$git_dirty & !ref$git_dirty
  man$same_analysis_params <- man$params_hash == ref$params_hash
  man$same_inputs <- man$inputs_hash %in% ref$inputs_hash
  if(any(!man$same_inputs)) warning("sample comparison: built with other production labels or hand codes: ",
                                    paste(man$sample[!man$same_inputs], collapse = ", "))
  if(length(missing)) warning("sample comparison: no published numbers for ", paste(missing, collapse = ", "))
  if(any(!man$same_commit)) warning("sample comparison: built by another commit (or uncommitted code): ",
                                    paste(man$sample[!man$same_commit], collapse = ", "))
  if(any(!man$same_analysis_params)) warning("sample comparison: built with other analysis parameters: ",
                                             paste(man$sample[!man$same_analysis_params], collapse = ", "))
  wide <- purrr::imap(got, ~ .x$numbers %>% select(name, value, description) %>% mutate(sample = .y)) %>% bind_rows() %>%
    group_by(name) %>% mutate(description = first(description)) %>% ungroup() %>%
    pivot_wider(names_from = sample, values_from = value)
  # the same people two ways: the non-sharers' sample and the declared single users of the respondents' sample
  if(all(c("nonsharers", "respondents") %in% names(wide))){
    a <- wide$nonsharers[wide$name == "hl_all_n_users"]; b <- wide$respondents[wide$name == "hl_single_user_n_users"]
    if(length(a) && length(b) && !is.na(a) && !is.na(b) && a != b)
      warning(sprintf("sample comparison: %s users in the non-sharers' sample but %s declared single users in the respondents' sample: the two runs do not use the same definition", a, b))
  }
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(wide, filename)
  write_csv(man, sub("\\.csv$", "_manifests.csv", filename))
  attr(wide, "manifests") <- man
  wide
}

# Types of own playlists by declared number of users of the account ------
# (decision 2026-12-18: are the "person" playlists, and the others, a product of shared accounts?)
# Run in a sample that holds sharers and non-sharers (the "respondents" project); NULL elsewhere.
# Unit: the playlist makers (users with at least one labelled personal playlist) with an answer to the question.
#   by_users   share of makers with at least one playlist of each type, and share of their labelled playlists of
#              each type (production labels, NOT corrected: a comparison between groups, the same classifier for all),
#              by declared number of users (1 / 2 / 3 / more than 3) and single against several;
#   models     per type, logistic regression of "has at least one playlist of the type" on the declared number of
#              users (reference: 1), in four nested specifications, ALL fitted on the same makers (those with
#              every variable of m3):
#                m0  nothing else: the total association, as in by_users
#                m1  + log(number of labelled playlists)   (more playlists, more chances of each type; but several
#                    users may also MAKE more playlists: m1 then takes out a part of what sharing does, so m0 and
#                    m1 are to be read together)
#                m2  + paying offer, age, household size
#                m3  + children in the household, and an indicator for the question left blank
#              odds ratios with 95% Wald intervals; the average difference in probability against 1 user
#              (ame: mean predicted probability with everyone set to the level, minus the same with everyone at 1).
#   household  number of makers by declared users x household size (the question may be misread by members of a
#              family offer: a respondent who lives alone and declares several users is a flag of that).
# Survey variables: E_nPeople_household (1, 2, 3, 4, "5 et +"), E_nKids_household (blank = not asked or not
# answered: counted as no child, with an indicator), E_birth_year (age in 2023).
sharing_survey_vars <- function(survey){
  kids <- as.character(survey$E_nKids_household)
  bad <- function(v, ok) setdiff(unique(v[!is.na(v) & v != ""]), ok)
  if(length(b <- bad(as.character(survey$E_nPeople_household), c("1", "2", "3", "4", "5 et +"))))
    stop("unexpected values of E_nPeople_household: ", paste(b, collapse = ", "))
  if(length(b <- bad(kids, c("0", "1", "2", "3", "4 et +")))) stop("unexpected values of E_nKids_household: ", paste(b, collapse = ", "))
  tibble(hashed_id = survey$hashed_id,
         household = factor(as.character(survey$E_nPeople_household), levels = c("1", "2", "3", "4", "5 et +"),
                            labels = c("1", "2", "3", "4", "5+")),
         kids = !is.na(kids) & kids %in% c("1", "2", "3", "4 et +"),
         kids_missing = is.na(kids) | kids == "",
         age = 2023 - suppressWarnings(as.integer(survey$E_birth_year)))
}

analyse_sharing_types <- function(playlists, users, user_groups, survey, filename = out_path("sharing_types.csv")){
  ug <- user_groups %>% filter(!is.na(account_users))
  if(!nrow(ug) || n_distinct(ug$single_user) < 2){
    message("sharing analysis: this sample has no variation in the declared number of users")
    return(NULL)
  }
  long <- personal_types_long(playlists)
  u <- long %>% group_by(hashed_id, category) %>% summarize(has = any(value == 1), n_type = sum(value == 1), .groups = "drop") %>%
    left_join(long %>% group_by(hashed_id) %>% summarize(n_pl = n_distinct(pid), .groups = "drop"), by = "hashed_id") %>%
    inner_join(ug, by = "hashed_id") %>%
    left_join(users %>% select(hashed_id, pay_offer), by = "hashed_id") %>%
    left_join(sharing_survey_vars(survey), by = "hashed_id") %>%
    mutate(users_f = factor(as.character(account_users), levels = levels(account_users)),
           sharing = ifelse(single_user, "single_user", "several_users"))
  desc <- function(g) u %>% group_by(group = .data[[g]], category) %>%
    summarize(n_makers = n(), share_makers_with = mean(has), n_playlists = sum(n_pl),
              share_playlists = sum(n_type) / sum(n_pl), .groups = "drop") %>%
    mutate(group = as.character(group), se_makers = sqrt(share_makers_with * (1 - share_makers_with) / n_makers))
  by_users <- bind_rows(desc("users_f") %>% mutate(group = paste0("users_", gsub(" ", "_", group))), desc("sharing"))
  makers <- u %>% distinct(hashed_id, users_f, household)
  household <- makers %>% count(users = users_f, household, name = "n_makers")

  specs <- list(m0 = "has ~ users_f",
                m1 = "has ~ users_f + log(n_pl)",
                m2 = "has ~ users_f + log(n_pl) + pay_offer + age + household",
                m3 = "has ~ users_f + log(n_pl) + pay_offer + age + household + kids + kids_missing")
  n_before <- n_distinct(u$hashed_id)
  u <- u[complete.cases(u[, all.vars(as.formula(specs$m3))]), ]
  message(sprintf("sharing analysis: %d of the %d playlist makers with an answer have every variable of the models",
                  n_distinct(u$hashed_id), n_before))
  fit <- function(d, f){
    d <- d[complete.cases(d[, all.vars(as.formula(f))]), ]
    m <- tryCatch(suppressWarnings(glm(as.formula(f), data = d, family = binomial())), error = function(e) NULL)
    if(is.null(m) || !m$converged) return(NULL)
    co <- summary(m)$coefficients
    k <- grep("^users_f", rownames(co), value = TRUE)
    mf <- d
    p_at <- function(l) mean(predict(m, newdata = mutate(mf, users_f = factor(l, levels = levels(d$users_f))), type = "response"))
    p1 <- p_at(levels(d$users_f)[1])
    tibble(term = sub("^users_f", "users_", k), estimate = co[k, 1], se = co[k, 2],
           odds_ratio = exp(co[k, 1]), or_lo = exp(co[k, 1] - 1.96 * co[k, 2]), or_hi = exp(co[k, 1] + 1.96 * co[k, 2]),
           p_value = co[k, 4], ame = purrr::map_dbl(sub("^users_f", "", k), p_at) - p1, p_ref = p1, n = nrow(mf))
  }
  models <- purrr::map_dfr(split(u, u$category), function(d)
    purrr::imap_dfr(specs, function(f, s){ r <- fit(d, f); if(is.null(r)) NULL else mutate(r, category = d$category[1], spec = s) })) %>%
    select(category, spec, term, everything())
  res <- list(by_users = by_users, models = models, household = household, n_makers = nrow(makers), n_makers_with_answer = n_before)
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(by_users, filename)
  write_csv(models, sub("\\.csv$", "_models.csv", filename))
  write_csv(household, sub("\\.csv$", "_household.csv", filename))
  res
}

# For misc_numbers: sharing_<group>_<type>_share_makers / _share_playlists; sharing_<spec>_<type>_<term>_or (+ lo, hi, ame)
misc_sharing_types <- function(sharing_types){
  if(is.null(sharing_types) || is.data.frame(sharing_types)) return(NULL)
  b <- sharing_types$by_users; m <- sharing_types$models
  bind_rows(
    b %>% transmute(name = paste0("sharing_", group, "_", category, "_share_makers"), value = share_makers_with,
                    description = paste0("Share of playlist makers with at least one playlist of type ", category, " (production labels), declared users: ", group)),
    b %>% transmute(name = paste0("sharing_", group, "_", category, "_share_playlists"), value = share_playlists,
                    description = paste0("Share of labelled personal playlists of type ", category, " (production labels), declared users: ", group)),
    b %>% distinct(group, n_makers) %>% transmute(name = paste0("sharing_", group, "_n_makers"), value = n_makers,
                                                  description = paste0("Playlist makers, declared users: ", group)),
    m %>% pivot_longer(c(odds_ratio, or_lo, or_hi, ame, p_value), names_to = "q") %>%
      transmute(name = paste0("sharing_", spec, "_", category, "_", gsub(" ", "_", term), "_", q), value,
                description = paste0("Has a playlist of type ", category, " on declared users (ref. 1), ", spec, ": ", q, " of ", term)))
}
