# Comparison of the analysis samples (decision 2026-12-18, notes/sample_switch_plan.md sections 3 and 5).
#
# The three samples ("nonsharers", main; "respondents"; "control") are computed in one pipeline run, each with its
# own targets (<name>_<sample>). Two tools:
#
# 1. summarise_headline_by_group(): inside ONE sample, a short list of headline statistics computed for the whole
#    sample and for groups of its users defined by the declared number of users of the account (survey; no group
#    in the control group). In the "respondents" sample this gives: all respondents, declared single users (= the
#    "nonsharers" sample), declared several users, and each answer (1 / 2 / 3 / more than 3).
#    Only statistics that are per user or per own playlist. Also within strata that exist in every sample (paying
#    offer; terciles of the number of plays), so that a gap between samples can be read at equal composition (no
#    weighting).
#
# 2. compare_samples(): the tables of numbers of the samples (misc_numbers_<sample>: every number quoted in the
#    paper, the headline statistics included) side by side, one column per sample. Same code, same parameters and
#    same inputs for the three by construction (one run).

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
  add("share_pay_offer", if(nrow(u)) mean(u$pay_offer %in% TRUE) else NA_real_,   # NA, not NaN, for a group without users
      "Share of users on a paying offer")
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
    add(paste0("share_plays_", f, "_user_mean"), if(any(!is.na(x))) mean(x, na.rm = TRUE) else NA_real_,   # NA, not NaN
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
# stream_users: hashed_id and uid of the stream extract (read_stream_users()); liked_listening: the sample's.
# Returns tibble(group, stat, value, description, kind = "group" | "stratum").
summarise_headline_by_group <- function(users, user_groups, user_regimes, liked_listening, stream_users, playlists,
                                        users_playlists, favourite_songs, played_playlists, dsl_gold, sheets_own,
                                        regime_params, min_plays_liked = 100, plays_cuts = NULL,
                                        filename = out_path("meth_sample_headline.csv")){
  uid_map <- stream_users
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

# Side by side: one row per number, one column per sample. numbers: named list (by sample) of misc_numbers tables.
compare_samples <- function(numbers, filename = out_path("num_sample_comparison.csv")){
  names(numbers) <- sub("^misc_numbers_", "", names(numbers))   # tar_combine() names them by target
  if(!all(names(numbers) %in% sample_names) || anyDuplicated(names(numbers))) stop("numbers: one table per sample, named by sample")
  for(s in names(numbers)) if(anyDuplicated(numbers[[s]]$name)) stop("duplicated names in the numbers of ", s)
  wide <- purrr::imap(numbers, ~ .x %>% select(name, value, description) %>% mutate(sample = .y)) %>% bind_rows() %>%
    group_by(name) %>% mutate(description = first(description)) %>% ungroup() %>%
    pivot_wider(names_from = sample, values_from = value)
  # the same people two ways: the non-sharers' sample and the declared single users of the respondents' sample
  if(all(c("nonsharers", "respondents") %in% names(wide))){
    a <- wide$nonsharers[wide$name == "hl_all_n_users"]; b <- wide$respondents[wide$name == "hl_single_user_n_users"]
    if(length(a) && length(b) && !is.na(a) && !is.na(b) && a != b)
      stop(sprintf("%s users in the non-sharers' sample but %s declared single users in the respondents' sample", a, b))
  }
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(wide, filename)
  wide
}

# Types of own playlists by declared number of users of the account ------
# (decision 2026-12-18: are the "person" playlists, and the others, a product of shared accounts?)
# Run in a sample that holds sharers and non-sharers (the respondents); NULL elsewhere.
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
#              m1 to m3 HOLD THE TOTAL NUMBER OF PLAYLISTS FIXED, and the total contains the outcome (column
#              holds_total_fixed; notes/person_sharing_test.md section 3.2): kept for the record, not for reading
#              how far a type stands apart. The specifications to read are in `fits` below.
#   household  number of makers by declared users x household size (the question may be misread by members of a
#              family offer: a respondent who lives alone and declares several users is a flag of that).
# Step 1 of notes/person_sharing_test.md (2026-12-21; functions in R/analyse_sharing.R), on the respondents with an
# answer (sharing_user_table(): one row per user and type, non-makers included):
#   fits        "has at least one" (logit) on all respondents (non-makers = 0) and on makers; share of labelled
#               playlists of the type (fractional logit) on makers; share of own-playlist plays of the type
#               (fractional logit) on users with >= 1 such play, and >= 20 (sensitivity). Specifications m0, m_demo
#               (paying offer, age, household size, children as a category with the blank answers apart from 0:
#               routed blanks = 0, other blanks a class of their own; NO number of playlists), m_sens
#               (m_demo + log(1 + playlists NOT of the type)), all on the users with every m_demo variable. Robust
#               (HC1) standard errors; average differences against 1 user (ame, in proportion: 0.05 = 5 points).
#   pooled      pooled shares of playlists and of plays by group, bootstrap over users (B; stratified by declared
#               users for one level and the differences between levels, plain where the mix of groups matters), and
#               for plays without the top 1% of users by plays; differences against 1 user and several against single;
#   excess      excess share and count share (share of the type's playlists / plays owned by sharers), plain bootstrap;
#   excess_model  the excess share on m0 and m_demo (sharers' predicted share at 1 declared user), plain bootstrap
#               (B_contrast draws refitted);
#   contrasts   `person` against each other type, difference of log odds ratios and of ame per level, m0 and
#               m_demo, has1 (all), share of playlists (makers), share of plays (>= 1 play), bootstrap over users
#               (B_contrast; failed draws counted, interval NA above 5% failed);
#   cells       declared users x household x children, `person` only, shares not shown under min_cell (stability);
#   pay_offer   every type by declared users and paying offer (shares not shown under min_cell);
#   interaction declared users x household size, likelihood-ratio test per type;
#   kids_by_household  counts of the children answer by household size (is a blank a skip for people living alone?);
#   params      bootstrap sizes, trim threshold, users in the models, draws used / failed (also _params.csv).
# Survey variables: E_nPeople_household (1, 2, 3, 4, "5 et +"), E_nKids_household (a blank routed by the
# questionnaire is no child, see survey_kids_routed_zero(); another blank is counted as no child, with an indicator,
# in m3, and is a category of its own in m_demo), E_birth_year (age in 2023).
# Birth year: a year outside birth_years (default 1920 to 2010: aged 13 to 103 in 2023), or not a number, is taken as
# a sentinel or a typing error and set to NA (the respondent leaves the models with age), with a message giving the
# count; more than max_bad_birth (default 5%) of the non-blank answers outside the range stops: the coding of the
# question would have changed, to look at before any model.
# Children question, routing of the questionnaire (checked 2026-12-21 on counts of blanks by household size and
# marital situation; the dictionary on S3 gives labels only): the question was not shown to respondents who live
# alone, nor to those in a household of two who live with their partner: a blank there means no child (all 2,877
# and 2,687 such respondents have a blank, none of the single or not-cohabiting in a household of two). It was not
# shown either when the marital situation is blank or "Ne souhaite pas répondre" (about 530 respondents, every
# household size): those blanks stay unknown. TRUE = blank that is a routed zero.
survey_kids_routed_zero <- function(survey){
  if(!"E_marital_situation" %in% names(survey)) stop("the survey table has no E_marital_situation: needed to read blanks of the children question")
  kids <- as.character(survey$E_nKids_household); hh <- as.character(survey$E_nPeople_household)
  (is.na(kids) | kids == "") & (hh %in% "1" | (hh %in% "2" & as.character(survey$E_marital_situation) %in% "En couple, sous le même toit"))
}

sharing_survey_vars <- function(survey, birth_years = c(1920, 2010), max_bad_birth = .05){
  kids <- as.character(survey$E_nKids_household)
  bad <- function(v, ok) setdiff(unique(v[!is.na(v) & v != ""]), ok)
  if(length(b <- bad(as.character(survey$E_nPeople_household), c("1", "2", "3", "4", "5 et +"))))
    stop("unexpected values of E_nPeople_household: ", paste(b, collapse = ", "))
  if(length(b <- bad(kids, c("0", "1", "2", "3", "4 et +")))) stop("unexpected values of E_nKids_household: ", paste(b, collapse = ", "))
  by_raw <- trimws(as.character(survey$E_birth_year))
  given <- !is.na(by_raw) & by_raw != ""
  by <- suppressWarnings(as.integer(by_raw))
  out <- given & (is.na(by) | by < birth_years[1] | by > birth_years[2])
  if(any(out)){
    message(sprintf("survey: %d birth years outside %d-%d or not a number set to NA", sum(out), birth_years[1], birth_years[2]))
    if(sum(out) > max_bad_birth * sum(given))
      stop(sprintf("survey: %d of %d birth years outside %d-%d: check the coding of E_birth_year", sum(out), sum(given), birth_years[1], birth_years[2]))
    by[out] <- NA_integer_
  }
  # computed before tibble(): inside it, `kids` would be the logical column defined just above (that made the
  # indicator always FALSE until 2026-12-21)
  kids_missing <- (is.na(kids) | kids == "") & !survey_kids_routed_zero(survey)
  tibble(hashed_id = survey$hashed_id,
         household = factor(as.character(survey$E_nPeople_household), levels = c("1", "2", "3", "4", "5 et +"),
                            labels = c("1", "2", "3", "4", "5+")),
         kids = !is.na(kids) & kids %in% c("1", "2", "3", "4 et +"),
         kids_missing = kids_missing,
         age = 2023 - by)
}

analyse_sharing_types <- function(playlists, users, user_groups, survey, played_own = NULL, B = 500, B_contrast = 500,
                                  seed = 20261221, min_cell = 20, filename = out_path("meth_sample_person_by_sharing.csv")){
  ug <- user_groups %>% filter(!is.na(account_users))
  if(!nrow(ug) || n_distinct(ug$single_user) < 2){
    message("sharing analysis: this sample has no variation in the declared number of users")
    return(NULL)
  }
  long <- personal_types_long(playlists) %>% distinct(hashed_id, pid, category, .keep_all = TRUE)   # a playlist on two rows counts once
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
    select(category, spec, term, everything()) %>%
    mutate(holds_total_fixed = spec %in% c("m1", "m2", "m3"))

  # Step 1 (R/analyse_sharing.R): all respondents with an answer, one row per user and type
  d <- sharing_user_table(playlists, users, user_groups, survey, played_own)
  dm <- d[complete.cases(d[, c("pay_offer", "age", "household")]), ]   # every m_demo variable: the same users in every specification
  message(sprintf("sharing analysis, step 1: %d respondents with an answer, %d with every variable of m_demo (%d makers)",
                  n_distinct(d$hashed_id), n_distinct(dm$hashed_id), n_distinct(dm$hashed_id[dm$maker])))
  fits <- bind_rows(sharing_fit_table(dm, "has1", "all"),
                    sharing_fit_table(dm[dm$maker, ], "has1", "makers"),
                    sharing_fit_table(dm[dm$maker, ], "share_pl", "makers"),
                    sharing_fit_table(dm[dm$plays_tot >= 1, ], "share_plays", "plays_ge1"),
                    sharing_fit_table(dm[dm$plays_tot >= 20, ], "share_plays", "plays_ge20"))
  pooled <- sharing_pooled(d, B, seed)
  t0 <- Sys.time()
  contrasts <- sharing_contrasts(dm, B_contrast, seed)
  excess_model <- sharing_excess_model(dm, B_contrast, seed)
  message(sprintf("sharing analysis: contrasts and excess on models, %d draws, %.0f s", B_contrast, as.numeric(Sys.time() - t0, units = "secs")))
  cells <- sharing_cells(d, min_cell)
  pay <- sharing_pay_offer(d, min_cell)
  interaction <- sharing_interaction(dm)
  kids <- sharing_kids_by_household(d)
  # per-user descriptive by group: has at least one / two, mean of the per-user shares (the "typical user")
  per_user <- bind_rows(d %>% mutate(group = sharing_level_name(users_f)), d %>% mutate(group = sharing)) %>%
    group_by(group, category) %>%
    summarize(n_users = n(), n_makers = sum(maker), share_users_has1 = mean(has1), share_users_has2 = mean(has2),
              share_makers_has1 = if(any(maker)) mean(has1[maker]) else NA_real_,
              share_makers_has2 = if(any(maker)) mean(has2[maker]) else NA_real_,
              mean_share_pl = if(any(maker)) mean(share_pl, na.rm = TRUE) else NA_real_, n_users_plays = sum(plays_tot > 0),
              mean_share_plays = if(any(plays_tot > 0)) mean(share_plays, na.rm = TRUE) else NA_real_, .groups = "drop")
  nf <- function(x) if(is.null(x) || !nrow(x)) NA_real_ else max(x$n_failed)
  res <- list(by_users = by_users, models = models, household = household, n_makers = nrow(makers), n_makers_with_answer = n_before,
              per_user = per_user, fits = fits, pooled = pooled$shares, excess = pooled$excess, excess_model = excess_model,
              contrasts = contrasts, cells = cells, pay_offer = pay, interaction = interaction, kids_by_household = kids,
              params = list(B = B, B_contrast = B_contrast, seed = seed, min_cell = min_cell,
                            top1pct_plays_threshold = pooled$top1pct_plays_threshold, n_users_trimmed = pooled$n_users_trimmed,
                            n_users_answer = n_distinct(d$hashed_id), n_users_models = n_distinct(dm$hashed_id),
                            pooled_B_used_min = min(c(pooled$shares$B_used, pooled$excess$B_used)),
                            contrasts_n_failed_max = nf(contrasts), excess_model_n_failed_max = nf(excess_model)))
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(by_users, filename)
  write_csv(models, sub("\\.csv$", "_models.csv", filename))
  write_csv(household, sub("\\.csv$", "_household.csv", filename))
  for(nm in c("per_user", "fits", "pooled", "excess", "excess_model", "contrasts", "cells", "pay_offer", "interaction", "kids_by_household"))
    write_csv(if(is.null(res[[nm]])) tibble() else res[[nm]], sub("\\.csv$", paste0("_", nm, ".csv"), filename))
  write_csv(as_tibble(res$params), sub("\\.csv$", "_params.csv", filename))
  res
}

# For misc_numbers: sharing_<group>_<type>_share_makers / _share_playlists; sharing_<spec>_<type>_<term>_or (+ lo, hi, ame)
# (the first test; these names are unchanged since commit ccd8bca). Step 1 (notes/person_sharing_test.md), headline
# rows only (every type and every row is in the CSV files of sharing_types*):
#   sharing_pooled_<all|trim1>_<unit>_<group>_person (+ _lo, _hi)   pooled shares; differences named <a>_minus_<b>
#   sharing_<excess|countshare>_[trim1_]<unit>_person (+ _lo, _hi), sharing_excess_model_<unit>_<spec>_person (+ _lo, _hi)
#   sharing_fit_<outcome>_<base>_<spec>_<type>_<term>_<ame|ame_lo|ame_hi|or|or_lo|or_hi|p>, one
#     sharing_fit_<outcome>_<base>_<spec>_<type>_n per model: `person` in every specification, and "has at least one"
#     of the other types in m0 and m_demo
#   sharing_contrast_<outcome>_<base>_<spec>_person_vs_<type>_<term>_<dlor|dame> (+ _lo, _hi)
#   sharing_interaction_household_person_p
#   sharing_peruser_<group>_person_<has1|has2|mean_share_pl|mean_share_plays|n_users>
#   sharing_params_<B|B_contrast|top1pct_plays_threshold|...>
#   sharing_dsl_<unit>_<single|several|several_minus_single|excess>_person (+ _se, _lo, _hi, unclustered se,
#     clusters, gold counts), sharing_dsl_personal_share_drawn_single...
#   sharing_confusion_<sheet>_<group>_person_<tp|fp|fn|tn>
#   sharing_prevsim_<group>_person_<obs|sim_mean|sim_lo|sim_hi>
#   sharing_content_<overlap>_<group>_<value> (+ _lo, _hi), sharing_liked_<group>_<person|all>_<mean|pooled>
# Every block is skipped when its table is absent or empty.
misc_sharing_types <- function(sharing_types, sharing_types_dsl = NULL, sharing_confusion = NULL,
                               type_prevalence_sim_by_sharing = NULL, sharing_content = NULL){
  if(is.null(sharing_types) || is.data.frame(sharing_types)) return(NULL)
  b <- sharing_types$by_users; m <- sharing_types$models
  has <- function(x) !is.null(x) && is.data.frame(x) && nrow(x) > 0
  sl <- function(x) gsub("[^a-z0-9]+", "_", tolower(gsub(" - ", "_minus_", x)))
  rows <- function(name, value, description) tibble(name = name, value = as.numeric(value), description = description)
  with_ci <- function(name, value, lo, hi, description)
    bind_rows(rows(name, value, description), rows(paste0(name, "_lo"), lo, paste0(description, ": 95% interval, low")),
              rows(paste0(name, "_hi"), hi, paste0(description, ": 95% interval, high")))
  diff_txt <- function(g) ifelse(grepl(" - ", g), paste0("difference in pooled share (proportion), ", sub(" - ", " minus ", g)), g)
  per_unit <- function(u, pl, pa) ifelse(u == "playlists", pl, pa)
  new <- list()
  p <- sharing_types$pooled
  if(has(p)) p <- filter(p, category == "person")
  if(has(p)) new$pooled <- with_ci(paste0("sharing_pooled_", ifelse(p$trim == "none", "all", "trim1"), "_", p$unit, "_", sl(p$group), "_person"),
                                   p$estimate, p$lo, p$hi,
                                   paste0(ifelse(grepl(" - ", p$group), "Difference in pooled share (proportion) of ", "Pooled share of "),
                                          per_unit(p$unit, "labelled own playlists", "plays from labelled own playlists (owner's, favourites excluded)"),
                                          " of type person (production labels), declared users: ", sub(" - ", " minus ", p$group),
                                          ifelse(p$trim == "none", "", " [without the top 1% of users by plays]"),
                                          " (", p$bootstrap, " bootstrap over users)"))
  e <- sharing_types$excess
  if(has(e)) e <- filter(e, category == "person")
  if(has(e)) new$excess <- with_ci(paste0("sharing_", ifelse(e$measure == "excess_share", "excess", "countshare"), "_",
                                          ifelse(e$trim == "none", "", "trim1_"), e$unit, "_person"), e$estimate, e$lo, e$hi,
                                   paste0(ifelse(e$measure == "excess_share", "Excess share: share of the respondents' person ", "Share of the respondents' person "),
                                          e$unit, ifelse(e$measure == "excess_share",
                                                         paste0(" above what the single users' rate would give (counterfactual: sharers keep their number of ",
                                                                per_unit(e$unit, "playlists", "plays from own playlists"), "; not a bound)"),
                                                         " owned by sharers (declared several users)"),
                                          ifelse(e$trim == "none", "", " [without the top 1% of users by plays]"), " (plain bootstrap over users)"))
  em <- sharing_types$excess_model
  if(has(em)) em <- filter(em, category == "person")
  if(has(em)) new$excess_model <- with_ci(paste0("sharing_excess_model_", em$unit, "_", em$spec, "_person"), em$estimate, em$lo, em$hi,
                                          paste0("Excess share on ", em$spec, ": sharers' person ", em$unit, " above their prediction at 1 declared user (",
                                                 per_unit(em$unit, "fractional logit of the share of playlists, makers", "fractional logit of the share of plays, users with >= 1 own-playlist play"),
                                                 "; counterfactual: sharers keep their number of ", em$unit, "), over all the respondents' person ", em$unit,
                                                 " (plain bootstrap over users)"))
  f <- sharing_types$fits
  if(has(f)) f <- filter(f, category == "person" | (outcome == "has1" & spec %in% c("m0", "m_demo")))
  if(has(f)){
    f <- f %>% mutate(what = c(has1 = "has at least one playlist", share_pl = "share of the labelled own playlists",
                               share_plays = "share of the own-playlist plays (favourites excluded)")[outcome],
                      stem = paste0("sharing_fit_", outcome, "_", base, "_", spec, "_", category),
                      dsc = paste0(what, " of type ", category, ", ", spec, " (no total held fixed), base ", base))
    or_what <- ifelse(f$outcome == "has1", "Odds ratio", "Ratio of the odds of the share (fractional logit)")
    fn <- f %>% distinct(stem, .keep_all = TRUE)
    new$fits <- bind_rows(
      with_ci(paste0(f$stem, "_", f$term, "_ame"), f$ame, f$ame_lo, f$ame_hi,
              paste0("Average difference against 1 user (proportion; 0.05 = 5 points), ", f$dsc, ": ", f$term)),
      with_ci(paste0(f$stem, "_", f$term, "_or"), f$odds_ratio, f$or_lo, f$or_hi, paste0(or_what, " against 1 user, ", f$dsc, ": ", f$term)),
      rows(paste0(f$stem, "_", f$term, "_p"), f$p_value, paste0("p-value (robust), ", f$dsc, ": ", f$term, " against 1 user")),
      rows(paste0(fn$stem, "_n"), fn$n, paste0("Users in the model, ", fn$dsc)))
  }
  k <- sharing_types$contrasts
  if(has(k)) new$contrasts <- with_ci(paste0("sharing_contrast_", k$outcome, "_", k$base, "_", k$spec, "_person_vs_", k$other, "_", k$term, "_",
                                             ifelse(k$measure == "diff_log_odds_ratio", "dlor", "dame")), k$estimate, k$lo, k$hi,
                                      paste0("Person minus ", k$other, ": ", ifelse(k$measure == "diff_log_odds_ratio", "difference of log odds ratios", "difference of average differences (proportion)"),
                                             " against 1 user, ", k$outcome, " (base ", k$base, "), ", k$spec, ", ", k$term,
                                             " (bootstrap over users, ", k$B, " draws, ", k$n_failed, " failed)"))
  i <- sharing_types$interaction
  if(has(i)) i <- filter(i, category == "person")
  if(has(i)) new$interaction <- rows("sharing_interaction_household_person_p", i$p_value,
                                     paste0("Has a person playlist: p-value of the interaction declared users x household size (likelihood ratio, m_demo, all respondents with an answer)",
                                            ifelse(nzchar(coalesce(i$note, "")), paste0(" [", i$note, "]"), "")))
  pu <- sharing_types$per_user
  if(has(pu)) pu <- filter(pu, category == "person") %>%
    pivot_longer(c(share_users_has1, share_users_has2, mean_share_pl, mean_share_plays, n_users), names_to = "q")
  if(has(pu)) new$per_user <- rows(paste0("sharing_peruser_", pu$group, "_person_", sub("^share_users_", "", pu$q)), pu$value,
                                   paste0(c(share_users_has1 = "Share of users with >= 1 person playlist (all respondents with an answer)",
                                            share_users_has2 = "Share of users with >= 2 person playlists (all respondents with an answer)",
                                            mean_share_pl = "Mean over makers of the share of their labelled own playlists of type person (typical user)",
                                            mean_share_plays = "Mean over users with an own-playlist play of the share of those plays of type person (typical user)",
                                            n_users = "Respondents with an answer")[pu$q], ", declared users: ", pu$group))
  pr <- sharing_types$params
  if(length(pr)){
    pr <- pr[purrr::map_lgl(pr, ~ length(.x) == 1 && is.numeric(.x))]
    new$params <- rows(paste0("sharing_params_", names(pr)), unlist(pr),
                       paste0("Run parameter of the sharing analysis (step 1): ", gsub("_", " ", names(pr))))
  }
  if(!is.null(sharing_types_dsl) && has(sharing_types_dsl$shares)){
    s <- sharing_types_dsl$shares %>% filter(outcome == "person")
    for(j in seq_len(nrow(s))){
      u <- s$unit[j]
      sh <- if(is.na(s$sheets[j]) || !nzchar(s$sheets[j])) "no sheet" else s$sheets[j]
      nt <- if(nzchar(coalesce(s$note[j], ""))) paste0(" [", s$note[j], "]") else ""
      lab <- paste0("type person, own ", u, " (DSL-corrected, ", sh, ")")
      stem <- paste0("sharing_dsl_", u, "_")
      new[[paste0("dsl_", u)]] <- bind_rows(
        rows(paste0(stem, c("single", "several"), "_person"), c(s$dsl_single[j], s$dsl_several[j]),
             paste0("Share of ", lab, ", ", c("single users", "sharers"), nt)),
        rows(paste0(stem, c("single", "several"), "_person_se"), c(s$se_single[j], s$se_several[j]),
             paste0("Share of ", lab, ", ", c("single users", "sharers"), ": standard error", nt)),
        rows(paste0(stem, c("single", "several"), "_person_pred"), c(s$pred_single[j], s$pred_several[j]),
             paste0("Share of type person, own ", u, ", production labels (not corrected), ", c("single users", "sharers"), nt)),
        with_ci(paste0(stem, "several_minus_single_person"), s$diff[j], s$lo[j], s$hi[j],
                paste0("Difference sharers minus single users, share of ", lab,
                       if(u == "playlists") ", variance clustered by title" else ", variances of the two sheets added", nt)),
        rows(paste0(stem, "several_minus_single_person_se"), s$se_diff[j], paste0("Standard error of the difference sharers minus single users, ", lab, nt)),
        with_ci(paste0(stem, "excess_person"), s$dsl_excess[j], s$excess_lo[j], s$excess_hi[j],
                paste0("Excess share on hand codes: share of the respondents' person ", u, " above the single users' corrected rate (delta method)", nt)),
        if(u == "playlists") rows(paste0(stem, c("several_minus_single_person_se_unclustered", "n_clusters", "n_gold_single", "n_gold_several")),
                                  c(s$se_diff_unclustered[j], s$n_clusters[j], s$n_gold_single[j], s$n_gold_several[j]),
                                  paste0(c("Standard error of the difference, one cluster per drawn playlist (unclustered)",
                                           "Titles (clusters) among the hand-coded drawn playlists", "Hand-coded drawn playlists of single users",
                                           "Hand-coded drawn playlists of sharers"), ", ", lab, nt)),
        if(u == "plays") rows(paste0(stem, c("n_gold_single", "n_gold_several", "n_no_frame", "n_mismatch")),
                              c(s$n_gold_single[j], s$n_gold_several[j], s$n_plays_no_frame[j], s$n_plays_mismatch[j]),
                              paste0(c("Hand-coded drawn playlists, own_ns", "Hand-coded drawn playlists, own_sh",
                                       "Own playlists absent from the round-3 frame, left out", "Own playlists in the sheet of the other group (sharing declared today), left out"),
                                     ", ", lab, nt)))
    }
    ck <- sharing_types_dsl$sheet_check
    if(has(ck)) new$dsl_check <- rows(c("sharing_dsl_personal_share_drawn_single", "sharing_dsl_personal_share_pop_single", "sharing_dsl_personal_check_p"),
                                      c(ck$share_drawn_single, ck$share_pop_single, ck$p_value),
                                      c("Sheet personal: share of the drawn own playlists owned by single users",
                                        "Respondents' labelled own playlists: share owned by single users",
                                        "Sheet personal against the population: p-value of the binomial test of the share owned by single users"))
  }
  if(has(sharing_confusion)){
    cf <- sharing_confusion %>% filter(category == "person") %>% pivot_longer(c(tp, fp, fn, tn), names_to = "q")
    if(has(cf)) new$confusion <- rows(paste0("sharing_confusion_", cf$sheet, "_", cf$sharing, "_person_", cf$q), cf$value,
                                      paste0("Hand codes against production labels, type person, sheet ", cf$sheet, ", group ", cf$sharing, ": ", cf$q))
  }
  if(!is.null(type_prevalence_sim_by_sharing) && has(type_prevalence_sim_by_sharing$by_type)){
    ps <- type_prevalence_sim_by_sharing$by_type %>% filter(category == "person") %>%
      select(group, obs = share_users, sim_mean, sim_lo, sim_hi) %>% pivot_longer(-group, names_to = "q")
    if(has(ps)) new$prevsim <- rows(paste0("sharing_prevsim_", ps$group, "_person_", ps$q), ps$value,
                                    paste0("Share of playlist makers with >= 1 person playlist, ", ps$group, ": ",
                                           c(obs = "production labels", sim_mean = "simulation of annotation errors, mean",
                                             sim_lo = "simulation, 2.5th percentile", sim_hi = "simulation, 97.5th percentile")[ps$q]))
  }
  if(!is.null(sharing_content)){
    w <- sharing_content$within
    if(has(w)) new$content <- with_ci(paste0("sharing_content_", w$overlap, "_", sl(w$group), "_", w$value), w$estimate, w$lo, w$hi,
                                      paste0("Within-account ", ifelse(w$overlap == "songs_jaccard", "song overlap (Jaccard)", "genre overlap"),
                                             ", accounts with a person playlist and >= 2 others, ", w$value,
                                             " (person-other minus other-other for diff), group ", sub(" - ", " minus ", w$group)))
    lk <- sharing_content$liked
    if(has(lk)) lk <- filter(lk, category %in% c("person", "(all)")) %>% pivot_longer(c(mean_share_liked, pooled_share_liked), names_to = "q")
    if(has(lk)) new$liked <- rows(paste0("sharing_liked_", lk$group, "_", ifelse(lk$category == "person", "person", "all"), "_",
                                         sub("_share_liked$", "", lk$q)), lk$value,
                                  paste0(ifelse(lk$q == "mean_share_liked", "Mean over playlists", "Pooled over songs"),
                                         " of the share of the songs liked by the owner, ",
                                         ifelse(lk$category == "person", "person playlists", "all labelled own playlists"), ", declared users: ", lk$group))
  }
  bind_rows(
    b %>% transmute(name = paste0("sharing_", group, "_", category, "_share_makers"), value = share_makers_with,
                    description = paste0("Share of playlist makers with at least one playlist of type ", category, " (production labels), declared users: ", group)),
    b %>% transmute(name = paste0("sharing_", group, "_", category, "_share_playlists"), value = share_playlists,
                    description = paste0("Share of labelled personal playlists of type ", category, " (production labels), declared users: ", group)),
    b %>% distinct(group, n_makers) %>% transmute(name = paste0("sharing_", group, "_n_makers"), value = n_makers,
                                                  description = paste0("Playlist makers, declared users: ", group)),
    m %>% pivot_longer(c(odds_ratio, or_lo, or_hi, ame, p_value), names_to = "q") %>%
      transmute(name = paste0("sharing_", spec, "_", category, "_", gsub(" ", "_", term), "_", q), value,
                description = paste0("Has a playlist of type ", category, " on declared users (ref. 1), ", spec, ": ", q, " of ", term,
                                     ifelse(spec %in% c("m1", "m2", "m3"), " [makers only; HOLDS THE TOTAL NUMBER OF PLAYLISTS FIXED, which contains the outcome]", " [makers only]"))),
    bind_rows(new))
}
