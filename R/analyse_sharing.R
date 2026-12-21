# Are `person` playlists linked with account sharing? Step 1 of notes/person_sharing_test.md (2026-12-21).
#
# The respondents declare how many people use their account (survey, C_account_nUsers: 1 / 2 / 3 / more than 3).
# Functions here extend the first test (analyse_sharing_types(), R/analyse_sample_comparison.R) along the design note:
#   T1  per-user outcomes (share of playlists and of own-playlist plays of each type, "at least one", "at least
#       two"), models without the total number of playlists (m0, m_demo; m_sens adds the number of playlists NOT of
#       the type), pooled shares with a bootstrap over users, `person` against each other type, cells by household,
#       paying offer, "excess share" (raw and on m_demo), interaction declared users x household;
#                                                                                     -> analyse_sharing_types()
#   T2  the same comparison on hand codes (sheet `personal` as two domains, variance clustered by title; plays from
#       the round-3 sheets own_ns / own_sh), confusion counts by group, "at least one" under classifier error by
#       group;                       -> dsl_sharing_difference(), count_sharing_confusion(), simulate_type_prevalence_by_group()
#   T4-light a, b  liked songs by group; song and genre overlap of a `person` playlist with the account's other
#       playlists;                                                                    -> summarise_sharing_content()
#   T5 a, b  control group side by side with respondents, single users and sharers, within paying offer and size of
#       the collection; respondents who are also in the control sample;              -> summarise_sharing_control_strata()
# Shares, not counts over the whole period (counts follow the age of the account). No reweighting of the
# respondents to the control group: tables side by side, within groups.
# Small cells: a share computed on fewer than min_cell users (default 20) is not shown, for statistical stability
# (such a share moves a lot with one user); the counts are kept. This is not disclosure control.

# Declared users of the respondents with an answer: users_f (1 / 2 / 3 / more than 3, reference 1) and
# sharing (single_user / several_users).
sharing_user_groups <- function(user_groups){
  user_groups %>% filter(!is.na(account_users)) %>%
    transmute(hashed_id, users_f = factor(as.character(account_users), levels = levels(account_users)),
              sharing = ifelse(single_user %in% TRUE, "single_user", "several_users"))
}

# Group label of a level of declared users ("more than 3" -> users_more_than_3).
sharing_level_name <- function(l) paste0("users_", gsub(" ", "_", as.character(l)))

# Survey controls of the models without the number of playlists (m_demo): household size, age, and the number of
# children as a category, the blank answer kept apart from 0 (decision of the design, T1b). The answer file does not
# say whether a blank was "not asked" or "not answered"; a blank of someone who lives alone is most likely the
# survey skipping the question (blank_household1), a blank in a larger household (or with the household size
# missing) a non-answer (blank). sharing_kids_by_household() gives the counts behind that reading.
# When EVERY respondent living alone has a blank (a skip of the question), blank_household1 is the same people as
# household size 1: its column is collinear with the household columns and sharing_design() drops it (with a
# message), its effect absorbed by the household size. The six classes are kept so that the data, not the code,
# decide.
sharing_kids_levels <- c("0", "1", "2", "3+", "blank_household1", "blank")
sharing_demo_vars <- function(survey){
  v <- sharing_survey_vars(survey)   # checks the values of the household and children questions, and the birth year
  kids <- as.character(survey$E_nKids_household)
  v$kids_cat <- factor(case_when((is.na(kids) | kids == "") & v$household %in% "1" ~ "blank_household1",
                                 is.na(kids) | kids == "" ~ "blank", kids %in% c("3", "4 et +") ~ "3+", TRUE ~ kids),
                       levels = sharing_kids_levels)
  v
}

# Counts of the children answer by household size, respondents with an answer to the sharing question (aggregate:
# to see whether blanks follow a skip of the question for people living alone).
sharing_kids_by_household <- function(d){
  d %>% filter(category == type_order[1]) %>%
    count(household = coalesce(as.character(household), "no answer"), kids_cat, name = "n_users")
}

# One row per respondent with an answer to the sharing question who is in `users`: users_f, sharing, pay_offer
# (group file), household, kids_cat, age (survey). The covariates of every model of declared sharing.
sharing_user_covariates <- function(users, user_groups, survey){
  g <- sharing_user_groups(user_groups) %>% filter(hashed_id %in% users$hashed_id)
  if(anyDuplicated(g$hashed_id)) stop("a user is on two rows of user_groups")
  demo <- sharing_demo_vars(survey) %>% select(hashed_id, household, kids_cat, age)
  if(anyDuplicated(demo$hashed_id)) stop("a respondent is on two rows of the survey")
  g %>% left_join(users %>% select(hashed_id, pay_offer), by = "hashed_id") %>%
    left_join(demo, by = "hashed_id") %>%
    mutate(kids_cat = replace(kids_cat, is.na(kids_cat), "blank")) %>%   # not in the survey table: blank as well
    arrange(hashed_id)
}

# One row per respondent with an answer x type (nine rows per user, non-makers included):
#   n_pl, n_type        labelled own playlists, and those of the type;
#   plays_tot, plays_type  owner's plays of their labelled own playlists (favourites excluded), and of the type;
#   share_pl            n_type / n_pl (NA for a user without labelled playlist);
#   share_plays         plays_type / plays_tot (NA without such a play);
#   has1, has2          at least one, at least two playlists of the type; n_other = n_pl - n_type;
# with users_f, sharing, pay_offer, household, kids_cat, age.
sharing_user_table <- function(playlists, users, user_groups, survey, played_own = NULL){
  g <- sharing_user_covariates(users, user_groups, survey)
  long <- personal_types_long(playlists) %>% filter(hashed_id %in% g$hashed_id) %>%
    distinct(hashed_id, pid, category, .keep_all = TRUE)
  pl <- long %>% group_by(hashed_id, category) %>% summarize(n_pl = n(), n_type = sum(value == 1), .groups = "drop")
  if(is.null(played_own)) played_own <- tibble(hashed_id = character(), pid = character(), is_fav = logical(), n_plays = numeric())
  po <- played_own %>% filter(!is_fav, hashed_id %in% g$hashed_id) %>% mutate(pid = as.character(normid_r(pid))) %>%
    group_by(hashed_id, pid) %>% summarize(n_plays = sum(n_plays), .groups = "drop") %>%
    inner_join(long, by = c("hashed_id", "pid"), relationship = "one-to-many") %>%
    group_by(hashed_id, category) %>%
    summarize(plays_tot = sum(n_plays), plays_type = sum(n_plays[value == 1]), .groups = "drop")
  tidyr::expand_grid(hashed_id = sort(g$hashed_id), category = type_order) %>%
    left_join(pl, by = c("hashed_id", "category")) %>%
    left_join(po, by = c("hashed_id", "category")) %>%
    mutate(across(c(n_pl, n_type, plays_tot, plays_type), ~ coalesce(as.numeric(.x), 0))) %>%
    left_join(g, by = "hashed_id") %>%
    mutate(maker = n_pl > 0, has1 = as.numeric(n_type >= 1), has2 = as.numeric(n_type >= 2), n_other = n_pl - n_type,
           share_pl = ifelse(maker, n_type / n_pl, NA_real_),
           share_plays = ifelse(plays_tot > 0, plays_type / plays_tot, NA_real_))
}

# Specifications (T1b). None holds the total number of playlists fixed (the total contains the outcome: section 3.2
# of the design note); m_sens, a sensitivity only, adds the playlists that are NOT of the type.
sharing_specs <- list(m0     = ~ users_f,
                      m_demo = ~ users_f + pay_offer + age + household + kids_cat,
                      m_sens = ~ users_f + pay_offer + age + household + kids_cat + log1p(n_other))

# A logit whose declared-users coefficient is above this in absolute value is taken as separated (some level has
# all 0 or all 1 given the other variables): its estimates are not usable, the fit counts as failed.
sharing_sep_max <- 15

# Logit of a 0/1 outcome or fractional logit of a share: quasi-binomial (the same estimating equations for both),
# one observation per user, with a heteroskedasticity-robust covariance (HC1 sandwich, computed here: no extra
# package). Aliased columns (a level without users, a constant variable) are dropped. NULL (failed) when there are
# no more users than columns, when the fit does not converge or stops on the boundary, or when a declared-users
# coefficient (columns matching sep_cols) is separated (above sharing_sep_max in absolute value).
fit_logit_robust <- function(X, y, sep_cols = "^users_f"){
  if(nrow(X) <= ncol(X)) return(NULL)
  m <- tryCatch(suppressWarnings(glm.fit(X, y, family = quasibinomial())), error = function(e) NULL)
  if(is.null(m) || !m$converged || isTRUE(m$boundary)) return(NULL)
  ok <- !is.na(m$coefficients)
  X <- X[, ok, drop = FALSE]; b <- m$coefficients[ok]
  if(any(abs(b[grepl(sep_cols, names(b))]) > sharing_sep_max)) return(NULL)
  n <- nrow(X)
  if(n <= ncol(X)) return(NULL)
  mu <- plogis(drop(X %*% b))
  bread <- tryCatch(solve(crossprod(X * (mu * (1 - mu)), X)), error = function(e) NULL)
  if(is.null(bread)) return(NULL)
  list(b = b, V = bread %*% crossprod(X * (y - mu)) %*% bread * n / (n - ncol(X)), cols = colnames(X))
}

# Average difference in probability (or in expected share) between everyone set to a level and everyone set to the
# reference: mean of the predictions over the same users. Delta-method standard error with the robust covariance.
# Xl, X1: the model matrices with users_f set to the level and to the reference. NA when the level's coefficient
# is not in the fit (aliased): the two sets of predictions would then be the same, and the difference a false 0.
logit_ame <- function(fit, Xl, X1, term){
  if(!term %in% fit$cols) return(c(ame = NA_real_, se = NA_real_, p_ref = NA_real_))
  Xl <- Xl[, fit$cols, drop = FALSE]; X1 <- X1[, fit$cols, drop = FALSE]
  pl <- plogis(drop(Xl %*% fit$b)); p1 <- plogis(drop(X1 %*% fit$b))
  g <- colMeans(Xl * (pl * (1 - pl))) - colMeans(X1 * (p1 * (1 - p1)))
  c(ame = mean(pl) - mean(p1), se = sqrt(drop(t(g) %*% fit$V %*% g)), p_ref = mean(p1))
}

# Model matrices of a specification: the data's own, and one per level of users_f with every user set to it.
# Stops on a missing value of a variable of the formula (model.matrix() would drop the row silently: keep the users
# with every variable before). Columns collinear with earlier ones (e.g. blank_household1 when everyone living alone
# left the children question blank) are dropped, with a message naming them; `dropped` lists them.
sharing_design <- function(d, f, lev){
  v <- all.vars(f)
  bad <- v[purrr::map_lgl(v, ~ anyNA(d[[.x]]))]
  if(length(bad)) stop("sharing models: missing values in ", paste(bad, collapse = ", "),
                       ": keep the users with every variable of the specification before fitting")
  if(length(lev) < 2) stop("sharing models: fewer than two levels of declared users")
  d$users_f <- factor(as.character(d$users_f), levels = lev)
  X <- model.matrix(f, d)
  q <- qr(X)
  keep <- sort(q$pivot[seq_len(q$rank)])
  dropped <- colnames(X)[-keep]
  key <- paste(dropped, collapse = ", ")
  seen <- getOption("playlists_sharing_dropped", character())   # message once per set of columns in a session (the fits are many)
  if(length(dropped) && !key %in% seen){
    message("sharing models: collinear column(s) dropped: ", key)
    options(playlists_sharing_dropped = c(seen, key))
  }
  X <- X[, keep, drop = FALSE]
  list(X = X, dropped = dropped,
       at = setNames(lapply(lev, function(l) model.matrix(f, mutate(d, users_f = factor(l, levels = lev)))[, colnames(X), drop = FALSE]), lev))
}

# Levels of declared users of a base, and whether models against 1 user can run on it (>= 2 levels, "1" present).
sharing_levels_ok <- function(users_f){
  lev <- levels(droplevels(users_f))
  list(lev = lev, ok = length(lev) >= 2 && lev[1] == "1")
}

# Models of one outcome (a 0/1 or a share, one row per user) on declared users, in each specification: for each
# level against 1 user, the coefficient (log odds ratio), its robust standard error and 95% interval as an odds
# ratio, and the average difference (ame, in proportion: 0.05 = 5 points) with its interval. Levels without users
# in the base are left out; a base without two levels or without users declaring 1 user gives no row (message).
# A level whose coefficient is aliased gives NA (never 0).
sharing_fit_outcome <- function(dk, outcome, base, specs = sharing_specs, label = outcome){
  lv <- sharing_levels_ok(dk$users_f)
  if(!nrow(dk) || !lv$ok){
    message(sprintf("sharing models: %s, base %s has fewer than two levels of declared users or none at 1 user (%d users): no model",
                    label, base, nrow(dk)))
    return(NULL)
  }
  lev <- lv$lev
  purrr::imap_dfr(specs, function(f, s){
    ds <- sharing_design(dk, f, lev)
    fit <- fit_logit_robust(ds$X, dk[[outcome]])
    if(is.null(fit)) { message(sprintf("sharing models: %s, %s, %s failed (no convergence, separation or too few users)", label, base, s)); return(NULL) }
    purrr::map_dfr(lev[-1], function(l){
      term <- paste0("users_f", l)
      est <- if(term %in% fit$cols) unname(fit$b[term]) else NA_real_
      se <- if(term %in% fit$cols) sqrt(fit$V[term, term]) else NA_real_
      a <- logit_ame(fit, ds$at[[l]], ds$at[[lev[1]]], term)
      tibble(outcome = outcome, base = base, spec = s, term = sharing_level_name(l),
             estimate = est, se = se, odds_ratio = exp(est), or_lo = exp(est - 1.96 * se), or_hi = exp(est + 1.96 * se),
             p_value = 2 * pnorm(-abs(est / se)), ame = a[["ame"]], ame_se = a[["se"]],
             ame_lo = a[["ame"]] - 1.96 * a[["se"]], ame_hi = a[["ame"]] + 1.96 * a[["se"]],
             p_ref = a[["p_ref"]], n = nrow(dk))
    })
  })
}

# The same per type (nine models per specification), with a column category.
sharing_fit_table <- function(d, outcome, base, specs = sharing_specs){
  purrr::map_dfr(type_order, function(k){
    r <- sharing_fit_outcome(d[d$category == k, ], outcome, base, specs, label = paste(outcome, k))
    if(is.null(r) || !nrow(r)) NULL else mutate(r, category = k, .before = 1)
  })
}

# Bootstrap over users: an n x B matrix of the number of times each user is drawn in each replication.
# strata: one value per user. Stratified by declared users (strata = users_f), the group sizes stay fixed: right for
# a quantity of one level, or a difference between levels, conditional on the groups. A quantity that depends on the
# mix of groups (all users, "several users" = 2 + 3 + more than 3, the excess share, the share of a type owned by
# sharers) needs the plain bootstrap (one stratum: strata = rep("all", n)), where the group sizes vary.
sharing_boot_counts <- function(strata, B, seed){
  set.seed(seed)
  C <- matrix(0L, length(strata), B)
  for(s in unique(strata)){
    i <- which(strata == s); m <- length(i)
    draws <- matrix(sample.int(m, m * B, replace = TRUE), m, B)
    C[i, ] <- apply(draws, 2, tabulate, nbins = m)
  }
  C
}

# Percentile interval and standard error of bootstrap replications, non-finite draws (a group or a denominator
# empty in a draw) left out and counted: B_used.
sharing_boot_q <- function(x){
  x <- x[is.finite(x)]
  if(!length(x)) return(c(lo = NA_real_, hi = NA_real_, se_boot = NA_real_, B_used = 0))
  c(lo = unname(quantile(x, .025)), hi = unname(quantile(x, .975)), se_boot = if(length(x) > 1) sd(x) else NA_real_,
    B_used = length(x))
}

# a / b, NA (not NaN or Inf) where b is 0
sharing_ratio <- function(a, b) ifelse(b > 0, a / b, NA_real_)

# Users (rows) x quantities (n_pl, plays_tot, n_type_<k>, plays_type_<k>): the sums behind every pooled share.
sharing_user_matrix <- function(d){
  w <- d %>% select(hashed_id, category, n_pl, plays_tot, n_type, plays_type) %>%
    pivot_wider(names_from = category, values_from = c(n_type, plays_type)) %>% arrange(hashed_id)
  as.matrix(w[, c("n_pl", "plays_tot", paste0("n_type_", type_order), paste0("plays_type_", type_order))])
}

# Pooled shares (T1a ii): over all playlists and over all plays of a group (a few heavy users weigh more), by
# declared users and single / several, with percentile intervals from the bootstrap over users; differences against
# 1 user and several against single on the same replications. Bootstrap: stratified by declared users for one level
# and the differences between levels (users_<l>, single_user, users_<l> - users_1); plain (group sizes vary) for
# several_users, all, several - single, and the excess and count shares (column `bootstrap`). Draws where a group or a
# denominator is empty are left out (B_used).
# Plays only: the same without the users above the 99th percentile of plays of own playlists ("top1pct"; the
# threshold is computed once on the data, not in each draw). The trim is not applied to the shares of playlists.
# Then the "excess share" (T1f): the share of the respondents' playlists (plays) of the type above what the single
# users' rate would give, (P - r_single * N) / P, and the plain count share P_several / P. A description under one
# counterfactual (sharers keep their number of playlists, or of plays), not a bound, not "what sharing explains"
# (section 3.3 of the design note).
sharing_pooled <- function(d, B, seed){
  U <- d %>% filter(category == type_order[1]) %>% arrange(hashed_id)
  lv <- sharing_levels_ok(U$users_f); lev <- lv$lev
  if(!lv$ok || !any(U$sharing == "several_users")) stop("pooled shares: need users declaring 1 and several users")
  M <- sharing_user_matrix(d)
  C <- list(stratified = sharing_boot_counts(as.character(U$users_f), B, seed),
            plain = sharing_boot_counts(rep("all", nrow(U)), B, seed + 1))
  thr <- if(any(U$plays_tot > 0)) unname(quantile(U$plays_tot[U$plays_tot > 0], .99)) else Inf
  keep_trim <- U$plays_tot <= thr
  lvl <- setNames(lapply(lev, function(l) U$users_f == l), sharing_level_name(lev))
  groups <- c(lvl, list(single_user = U$sharing == "single_user", several_users = U$sharing == "several_users",
                        all = rep(TRUE, nrow(U))))
  boot_of <- c(setNames(rep("stratified", length(lvl)), names(lvl)), single_user = "stratified",
               several_users = "plain", all = "plain")
  sums <- function(sel, Cm) list(point = colSums(M[sel, , drop = FALSE]), boot = crossprod(Cm[sel, , drop = FALSE], M[sel, , drop = FALSE]))
  ratio <- function(s, num, den) list(point = sharing_ratio(s$point[[num]], s$point[[den]]),
                                      boot = sharing_ratio(s$boot[, num], s$boot[, den]))
  row <- function(trim, unit, k, g, est, boot, bt, n_users, n_units)
    tibble(trim = trim, unit = unit, category = k, group = g, estimate = est, !!!as.list(sharing_boot_q(boot)),
           bootstrap = bt, n_users = n_users, n_units = n_units)
  shares <- list(); excess <- list()
  for(unit in c("playlists", "plays")) for(trim in if(unit == "plays") c("none", "top1pct") else "none"){
    keep <- if(trim == "none") rep(TRUE, nrow(U)) else keep_trim
    S <- purrr::map(c(stratified = "stratified", plain = "plain"), function(bt) purrr::map(groups, ~ sums(.x & keep, C[[bt]])))
    den <- if(unit == "playlists") "n_pl" else "plays_tot"
    for(k in type_order){
      num <- paste0(if(unit == "playlists") "n_type_" else "plays_type_", k)
      r <- purrr::map(S, function(Sb) purrr::map(Sb, ~ ratio(.x, num, den)))
      rs <- r$stratified; rp <- r$plain
      shares[[length(shares) + 1]] <- bind_rows(
        purrr::map_dfr(names(groups), function(g){ rr <- r[[boot_of[[g]]]][[g]]
          row(trim, unit, k, g, rr$point, rr$boot, boot_of[[g]], sum(groups[[g]] & keep), S$plain[[g]]$point[[den]]) }),
        purrr::map_dfr(names(lvl)[-1], function(g)
          row(trim, unit, k, paste0(g, " - users_1"), rs[[g]]$point - rs$users_1$point, rs[[g]]$boot - rs$users_1$boot,
              "stratified", NA, NA)),
        row(trim, unit, k, "several_users - single_user", rp$several_users$point - rp$single_user$point,
            rp$several_users$boot - rp$single_user$boot, "plain", NA, NA))
      # excess share and count share, over the respondents with an answer (single + several); plain bootstrap
      Sa <- S$plain$all; P <- Sa$point[[num]]; N <- Sa$point[[den]]; Pb <- Sa$boot[, num]; Nb <- Sa$boot[, den]
      ex <- sharing_ratio(P - rp$single_user$point * N, P); exb <- sharing_ratio(Pb - rp$single_user$boot * Nb, Pb)
      cs <- sharing_ratio(S$plain$several_users$point[[num]], P); csb <- sharing_ratio(S$plain$several_users$boot[, num], Pb)
      excess[[length(excess) + 1]] <- bind_rows(
        tibble(trim = trim, unit = unit, category = k, measure = "excess_share", estimate = ex, !!!as.list(sharing_boot_q(exb))),
        tibble(trim = trim, unit = unit, category = k, measure = "count_share_several_users", estimate = cs, !!!as.list(sharing_boot_q(csb))))
    }
  }
  list(shares = bind_rows(shares), excess = bind_rows(excess), top1pct_plays_threshold = thr,
       n_users_trimmed = sum(!keep_trim), B = B)
}

# Weighted fit of a logit / fractional logit on a bootstrap draw (weights = number of times each user is drawn, the
# same estimating equations as repeating the rows): coefficients, NA when the fit fails, stops on the boundary, or a
# declared-users coefficient is separated. Aliased columns other than declared users are set to 0 (dropped).
sharing_boot_glm <- function(X, y, w){
  m <- tryCatch(suppressWarnings(glm.fit(X, y, weights = w, family = quasibinomial())), error = function(e) NULL)
  if(is.null(m) || !m$converged || isTRUE(m$boundary)) return(NULL)
  b <- m$coefficients
  uc <- grepl("^users_f", names(b))
  if(any(abs(b[uc]) > sharing_sep_max, na.rm = TRUE)) return(NULL)
  b[is.na(b) & !uc] <- 0
  b
}

# `person` against each other type (T1c): difference between `person` and type k of the log odds ratio and of the
# average difference against 1 user, per level (2, 3, more than 3), in m0 and m_demo; percentile intervals from a
# bootstrap over users stratified by declared users (contrasts between levels; the same replications for the two
# types: their estimates are correlated). Three outcomes: "has at least one" on all respondents with an answer, the
# share of playlists on makers, the share of own-playlist plays on users with >= 1 such play.
# m0 is saturated: the log odds ratio is logit(mean of the level) - logit(mean at 1 user) and the average difference
# the difference of means, computed directly (no glm), for the estimate and each draw; a mean of 0 or 1 (separation)
# gives NA for the log odds ratio (the difference of means stays defined). m_demo: a weighted glm per draw
# (sharing_boot_glm()). A draw that fails (no convergence, separation, an aliased declared-users coefficient) is NA
# and counted (n_failed); when more than 5% of the draws fail, the interval is NA. A base without two levels or without users declaring 1 user gives no row (message).
sharing_contrasts <- function(d, B, seed, specs = sharing_specs[c("m0", "m_demo")]){
  one_base <- function(dd, outcome, base){
    U <- dd %>% filter(category == type_order[1]) %>% arrange(hashed_id)
    lv <- sharing_levels_ok(U$users_f)
    if(!nrow(U) || !lv$ok){ message("sharing contrasts: base ", base, " has fewer than two levels or none at 1 user: no contrast"); return(NULL) }
    lev <- lv$lev; nl <- length(lev) - 1
    Y <- dd %>% select(hashed_id, category, y = all_of(outcome)) %>%
      pivot_wider(names_from = category, values_from = y) %>% arrange(hashed_id)
    Y <- as.matrix(Y[, type_order])
    C <- sharing_boot_counts(as.character(U$users_f), B, seed)
    W <- cbind(1, C)   # column 1: the data (weight 1 each), then the B draws
    # rows: logOR of each level, then ame of each level; columns: types; one matrix per column of W
    est_m0 <- function(){
      mean_l <- lapply(lev, function(l){ s <- U$users_f == l
        crossprod(W[s, , drop = FALSE], Y[s, , drop = FALSE]) / colSums(W[s, , drop = FALSE]) })   # (B + 1) x types
      lo <- lapply(mean_l, function(m){ x <- qlogis(m); x[!is.finite(x)] <- NA; x })
      lapply(seq_len(ncol(W)), function(b) rbind(
        do.call(rbind, lapply(2:length(lev), function(j) lo[[j]][b, ] - lo[[1]][b, ])),
        do.call(rbind, lapply(2:length(lev), function(j) mean_l[[j]][b, ] - mean_l[[1]][b, ]))))
    }
    est_glm <- function(ds){
      lapply(seq_len(ncol(W)), function(b){
        w <- W[, b]
        sapply(type_order, function(k){
          cf <- sharing_boot_glm(ds$X, Y[, k], w)
          tm <- paste0("users_f", lev[-1])
          if(is.null(cf) || !all(tm %in% names(cf))) return(rep(NA_real_, 2 * nl))
          lor <- unname(cf[tm])
          p1 <- weighted.mean(plogis(drop(ds$at[[lev[1]]] %*% cf)), w)
          am <- sapply(lev[-1], function(l) weighted.mean(plogis(drop(ds$at[[l]] %*% cf)), w)) - p1
          am[is.na(lor)] <- NA
          c(lor, am)
        })
      })
    }
    purrr::imap_dfr(specs, function(f, s){
      res <- if(identical(all.vars(f), "users_f")) est_m0() else est_glm(sharing_design(U, f, lev))
      pt <- res[[1]]; bt <- res[-1]
      purrr::map_dfr(setdiff(type_order, "person"), function(k) purrr::map_dfr(seq_len(2 * nl), function(r){
        bd <- purrr::map_dbl(bt, ~ .x[r, "person"] - .x[r, k])
        qq <- sharing_boot_q(bd); n_failed <- B - qq[["B_used"]]
        bad <- n_failed > .05 * B
        tibble(outcome = outcome, base = base, spec = s, other = k,
               term = sharing_level_name(lev[-1][(r - 1) %% nl + 1]),
               measure = if(r <= nl) "diff_log_odds_ratio" else "diff_ame",
               person = pt[r, "person"], other_value = pt[r, k], estimate = pt[r, "person"] - pt[r, k],
               se_boot = if(bad) NA_real_ else qq[["se_boot"]], lo = if(bad) NA_real_ else qq[["lo"]],
               hi = if(bad) NA_real_ else qq[["hi"]], n_failed = n_failed, B = B, n = nrow(U))
      }))
    })
  }
  bind_rows(one_base(d, "has1", "all"), one_base(d %>% filter(maker), "share_pl", "makers"),
            one_base(d %>% filter(plays_tot >= 1), "share_plays", "plays_ge1"))
}

# Excess share on a model (T1f, "on m_demo"): the sharers' type count predicted at 1 declared user, given their own
# covariates, against what they have. For playlists (base makers, fractional logit of share_pl) and plays (users with
# >= 1 own-playlist play, fractional logit of share_plays):
#   excess = (sum over sharers of n_type - sum over sharers of size_i * p_i(users = 1)) / sum over all of n_type,
# size_i the user's labelled playlists (plays), p_i(1) the predicted share with declared users set to 1. In m0 p_i(1)
# is the mean share of the single users (the typical single user, unweighted), so m0 is not the raw (pooled) excess
# share of sharing_pooled(): read m_demo against m0, both computed here on the same users. The model is of a user's
# share, not held fixed on their number of playlists; weighting it by that number assumes the share does not change
# with it at given covariates (a description under that counterfactual, as the raw one). Plain bootstrap over users
# (the mix of groups varies), B draws refitted; failed draws counted, interval NA above 5% failed.
sharing_excess_model <- function(dm, B, seed, specs = sharing_specs[c("m0", "m_demo")]){
  units <- list(playlists = list(base = "makers", y = "share_pl", size = "n_pl", count = "n_type", sel = function(x) x$maker),
                plays = list(base = "plays_ge1", y = "share_plays", size = "plays_tot", count = "plays_type", sel = function(x) x$plays_tot >= 1))
  purrr::imap_dfr(units, function(un, unit){
    dk_all <- dm[un$sel(dm), ]
    U <- dk_all %>% filter(category == type_order[1]) %>% arrange(hashed_id)
    lv <- sharing_levels_ok(U$users_f)
    if(!nrow(U) || !lv$ok || !any(U$sharing == "several_users")){ message("excess on models, ", unit, ": no model"); return(NULL) }
    lev <- lv$lev
    C <- cbind(1, sharing_boot_counts(rep("all", nrow(U)), B, seed))
    sh <- U$sharing == "several_users"; one <- U$users_f == lev[1]
    purrr::imap_dfr(specs, function(f, s){
      ds <- if(identical(all.vars(f), "users_f")) NULL else sharing_design(U, f, lev)
      purrr::map_dfr(type_order, function(k){
        dk <- dk_all %>% filter(category == k) %>% arrange(hashed_id)
        y <- dk[[un$y]]; size <- dk[[un$size]]; cnt <- dk[[un$count]]
        ex <- vapply(seq_len(ncol(C)), function(b){
          w <- C[, b]
          p1 <- if(is.null(ds)) rep(sharing_ratio(sum(w[one] * y[one]), sum(w[one])), nrow(dk)) else {
            cf <- sharing_boot_glm(ds$X, y, w)
            if(is.null(cf)) return(NA_real_)
            plogis(drop(ds$at[[lev[1]]] %*% cf)) }
          sharing_ratio(sum(w[sh] * cnt[sh]) - sum(w[sh] * size[sh] * p1[sh]), sum(w * cnt))
        }, numeric(1))
        qq <- sharing_boot_q(ex[-1]); n_failed <- B - qq[["B_used"]]; bad <- n_failed > .05 * B
        tibble(unit = unit, base = un$base, spec = s, category = k, measure = "excess_share_model", estimate = ex[1],
               lo = if(bad) NA_real_ else qq[["lo"]], hi = if(bad) NA_real_ else qq[["hi"]],
               se_boot = if(bad) NA_real_ else qq[["se_boot"]], n_failed = n_failed, B = B, n = nrow(U))
      })
    })
  })
}

# Children in three classes for the cells: none, some, blank (both kinds of blank answer).
sharing_children3 <- function(kids_cat)
  case_when(kids_cat %in% c("blank", "blank_household1") ~ "blank", kids_cat == "0" ~ "none", TRUE ~ "some")

# Cells declared users x household size x children (none / some / blank), `person` only (T1d): users and share of
# them with at least one `person` playlist; makers, share of them with one, pooled `person` share of their
# playlists. Descriptive: the cells cannot tell "made for" from "used by" (a toddler gets a playlist and does not
# use the account). A cell keeps its counts; its shares are not shown (NA) when it has fewer than min_cell users (for
# the shares of users) or makers (for the shares of makers and of playlists): statistical stability, not disclosure
# control (the counts are kept).
sharing_cells <- function(d, min_cell = 20){
  d %>% filter(category == "person") %>%
    mutate(household = coalesce(as.character(household), "no answer"), children = sharing_children3(kids_cat)) %>%
    group_by(users = as.character(users_f), household, children) %>%
    summarize(n_users = n(), share_users_with_person = mean(has1), n_makers = sum(maker),
              share_makers_with_person = if(any(maker)) mean(has1[maker]) else NA_real_,
              person_share_playlists = if(any(maker)) sum(n_type) / sum(n_pl) else NA_real_, .groups = "drop") %>%
    mutate(suppressed_users = n_users < min_cell, suppressed_makers = n_makers < min_cell,
           share_users_with_person = ifelse(suppressed_users, NA_real_, share_users_with_person),
           across(c(share_makers_with_person, person_share_playlists), ~ ifelse(suppressed_makers, NA_real_, .x)))
}

# By paying offer (T1e), every type: a non-paying account should not be the head of a family subscription, so the
# pattern over 1 / 2 / 3 users there is free of that misreading (a cheap check: few users, and a non-paying account
# may be a member of someone else's family offer). Shares not shown in cells under min_cell (statistical stability,
# counts kept): users for the share of users (suppressed_users), makers for the shares of makers and of playlists
# (suppressed_makers), users with an own-playlist play for the share of plays (suppressed_plays).
sharing_pay_offer <- function(d, min_cell = 20){
  dd <- d %>% filter(!is.na(pay_offer)) %>% mutate(pay = ifelse(pay_offer, "paying", "not_paying"))
  summ <- function(x) x %>% summarize(n_users = n(), n_makers = sum(maker), n_users_plays = sum(plays_tot > 0),
                                      share_users_with = mean(has1),
                                      share_makers_with = if(any(maker)) mean(has1[maker]) else NA_real_,
                                      share_playlists = sharing_ratio(sum(n_type), sum(n_pl)),
                                      share_plays = sharing_ratio(sum(plays_type), sum(plays_tot)), .groups = "drop")
  bind_rows(dd %>% group_by(pay, category, group = sharing_level_name(users_f)) %>% summ(),
            dd %>% group_by(pay, category, group = sharing) %>% summ()) %>%
    mutate(suppressed_users = n_users < min_cell, suppressed_makers = n_makers < min_cell,
           suppressed_plays = n_users_plays < min_cell,
           share_users_with = ifelse(suppressed_users, NA_real_, share_users_with),
           across(c(share_makers_with, share_playlists), ~ ifelse(suppressed_makers, NA_real_, .x)),
           share_plays = ifelse(suppressed_plays, NA_real_, share_plays))
}

# Interaction declared users x household size (T1b): likelihood-ratio test of m_demo against m_demo + users_f:household,
# "has at least one" on all respondents with an answer, one row per type. Cells without users give aliased terms:
# the degrees of freedom are the difference of ranks. NA (with a note) when either model fails, does not converge,
# stops on the boundary, or gives a negative statistic (beyond rounding).
sharing_interaction <- function(d){
  purrr::map_dfr(type_order, function(k){
    dk <- d %>% filter(category == k)
    fit <- function(f) tryCatch(suppressWarnings(glm(f, data = dk, family = binomial())), error = function(e) NULL)
    m1 <- fit(has1 ~ users_f + pay_offer + age + household + kids_cat)
    m2 <- fit(has1 ~ users_f * household + pay_offer + age + kids_cat)
    ok <- !is.null(m1) && !is.null(m2) && m1$converged && m2$converged && !m1$boundary && !m2$boundary
    lr <- if(ok) m1$deviance - m2$deviance else NA_real_
    df <- if(ok) m2$rank - m1$rank else NA_real_
    note <- if(!ok) "a model failed or did not converge" else if(lr < -1e-6) "negative statistic" else if(df <= 0) "no interaction term estimable" else ""
    if(nzchar(note)) lr <- NA_real_ else lr <- max(lr, 0)
    tibble(category = k, test = "users x household, likelihood ratio", lr_stat = lr, df = df,
           p_value = if(!nzchar(note)) pchisq(lr, df, lower.tail = FALSE) else NA_real_, n = nrow(dk), note = note)
  })
}

# T2, hand codes. A cluster id per title: build_dsl_gold() gives one (title_id: a title of a sheet can be drawn under
# several sample ids); older gold tables without it fall back on one cluster per drawn playlist.
dsl_title_clusters <- function(gold){
  if("title_id" %in% names(gold)) return(gold$title_id)
  message("DSL: the hand codes have no title_id (older build_dsl_gold()): one cluster per drawn playlist")
  paste0(gold$sheet, ":", gold$sample_id)
}

# Variance of a total estimated by sum_j u_j over a simple random sample of k units out of N, the u_j grouped in
# clusters (titles): (1 - k/N) m / (m - 1) sum_c (U_c - mean U)^2, m clusters. With one unit per cluster it is the
# usual (1 - f) k s^2.
srs_cluster_var <- function(u, cluster, k, N){
  U <- tapply(u, cluster, sum); m <- length(U)
  if(m < 2) return(NA_real_)
  (1 - k / N) * m / (m - 1) * sum((U - mean(U))^2)
}

# Corrected shares of each type among own PLAYLISTS for single users and sharers, from the simple random sample of
# the respondents' own playlists (sheet `sheets$own`, "personal") used as two domains, their difference, and an
# interval from a variance clustered by title (a title drawn twice, possibly in both groups, links the units).
# Domain estimate of group g: mean prediction over g's playlists + mean error (hand code - label) over g's coded
# playlists, ybar_g + ebar_g: the same as dsl_playlist_shares() run on g's playlists (post-stratified by group:
# the groups' shares of the sheet need not match their shares of the population). Contested codes: missing at random,
# left out per outcome. Variance: linearised residuals u_j = 1(j in g) (e_j - ebar_g) / k_g (k_g coded playlists of
# g), summed by title, simple random sample of k out of N (srs_cluster_var()); the difference uses u_several - u_single
# (a title drawn in both groups cancels). se_diff_unclustered: the same with one cluster per drawn playlist.
# Excess share on hand codes: 1 - s_single / s_all, s_all = (N_single s_single + N_several s_several) / N, the
# corrected version of the raw (P - r_single N) / P; delta-method standard error on the same linearised residuals.
# Drawn playlists outside the labelled own playlists of the respondents with an answer are dropped. A check of the
# sheet: the share of its playlists owned by single users against their share of the population (binomial test).
# PLAYS: the round-3 sheets drawn proportional to plays, own_ns (non-sharers) and own_sh (the other respondents),
# each the sample of one group's own playlists, drawn independently: the difference of the two DSL estimates,
# variances added (not clustered by title: dsl_total() does not). Each playlist of own_ns must belong to a single
# user and each of own_sh to a sharer (per user_groups, today); those that do not (mismatch), and those absent from
# the round-3 frame, are dropped from the comparison and counted (plays_check). own_sh is restricted to the owners who
# answered the sharing question (domain). Only when both sheets have hand codes, and for an outcome only when both
# strata are corrected in full (weight_corrected = 1); NA otherwise, with a note and no fallback on `personal` (whose
# interval for plays is far too wide).
dsl_sharing_difference <- function(playlists, dsl_gold, user_groups, played_playlists, production_input_file,
                                   production_labels, round3_frame_file = character(0),
                                   sheets = dsl_sheets_by_sample$respondents, level = 0.95,
                                   filename = out_path("sharing_types_dsl.csv")){
  q <- qnorm(1 - (1 - level) / 2)
  g <- sharing_user_groups(user_groups) %>% select(hashed_id, sharing)
  an_cols <- paste0("an_", type_order)
  pop <- filter_personal_playlists(playlists) |> filter(if_all(all_of(an_cols), ~ !is.na(.x))) |>
    transmute(hashed_id, playlist_id = normid_r(playlist_id), across(all_of(an_cols))) |>
    distinct(playlist_id, .keep_all = TRUE) |> inner_join(g, by = "hashed_id")
  if(!"coded" %in% names(dsl_gold)) dsl_gold$coded <- TRUE
  gold <- dsl_gold |> filter(sheet %in% sheets$own, coded) |>
    mutate(cluster = dsl_title_clusters(pick(everything()))) |>
    select(playlist_id, cluster, starts_with("gold_")) |>
    inner_join(select(pop, playlist_id, sharing, all_of(an_cols)), by = "playlist_id", relationship = "one-to-one")
  N <- nrow(pop); Ng <- table(factor(pop$sharing, levels = c("single_user", "several_users")))
  mat <- function(x, prefix) { m <- as.matrix(x[paste0(prefix, type_order)]); colnames(m) <- type_order; m }
  outs <- dsl_outcomes(type_order)
  sheet_lab <- paste(sheets$own, collapse = " + ")
  pl_rows <- purrr::imap_dfr(outs, function(f, name){
    yhat_pop <- f(mat(pop, "an_")); yh <- f(mat(gold, "an_")); y <- f(mat(gold, "gold_"))
    pred_s <- mean(yhat_pop[pop$sharing == "single_user"]); pred_m <- mean(yhat_pop[pop$sharing == "several_users"])
    pred_all <- mean(yhat_pop)
    base <- tibble(unit = "playlists", outcome = name, pred_single = pred_s, pred_several = pred_m,
                   pred_excess = 1 - sharing_ratio(pred_s, pred_all), n_pop_single = Ng[["single_user"]],
                   n_pop_several = Ng[["several_users"]], sheets = sheet_lab)
    ok <- !is.na(y); k <- sum(ok)
    e <- (y - yh)[ok]; grp <- gold$sharing[ok]; cl <- gold$cluster[ok]
    kg <- c(single_user = sum(grp == "single_user"), several_users = sum(grp == "several_users"))
    if(any(kg == 0)) return(mutate(base, n_gold_single = kg[["single_user"]], n_gold_several = kg[["several_users"]],
                                   note = if(!k) "no hand-coded playlist: not corrected" else "a group has no hand-coded playlist: not corrected"))
    eb <- c(single_user = mean(e[grp == "single_user"]), several_users = mean(e[grp == "several_users"]))
    u <- function(s) (grp == s) * (e - eb[[s]]) / kg[[s]]
    us <- u("single_user"); um <- u("several_users")
    ns <- pred_s + eb[["single_user"]]; sh <- pred_m + eb[["several_users"]]
    vc <- function(x) sqrt(srs_cluster_var(x, cl, k, N)); vu <- function(x) sqrt(srs_cluster_var(x, seq_along(x), k, N))
    # excess share on hand codes, delta method
    s_all <- (Ng[["single_user"]] * ns + Ng[["several_users"]] * sh) / N
    ex <- 1 - sharing_ratio(ns, s_all)
    g_s <- -1 / s_all + ns * (Ng[["single_user"]] / N) / s_all^2; g_m <- ns * (Ng[["several_users"]] / N) / s_all^2
    mutate(base, dsl_single = ns, se_single = vc(us), dsl_several = sh, se_several = vc(um),
           diff = sh - ns, se_diff = vc(um - us), se_diff_unclustered = vu(um - us),
           dsl_excess = ex, se_excess = if(is.finite(ex)) vc(g_s * us + g_m * um) else NA_real_,
           n_gold_single = kg[["single_user"]], n_gold_several = kg[["several_users"]], n_clusters = length(unique(cl)),
           note = "")
  })
  if(!nrow(gold)) warning("DSL sharing: no hand-coded own playlist of the respondents in sheet ", sheet_lab)
  nd <- sum(gold$sharing == "single_user")
  check <- tibble(n_drawn = nrow(gold), n_drawn_single = nd, share_drawn_single = sharing_ratio(nd, nrow(gold)),
                  share_pop_single = Ng[["single_user"]] / N,
                  p_value = if(nrow(gold)) binom.test(nd, nrow(gold), Ng[["single_user"]] / N)$p.value else NA_real_)

  # plays: own_ns against own_sh
  need <- c(single_user = "own_ns", several_users = "own_sh")
  pops <- played_type_populations(played_playlists, production_input_file, production_labels)
  # own_sh holds the own playlists of every respondent who is not a non-sharer, those without an answer to the
  # sharing question included: the estimate is restricted to the owners with an answer (domain estimation, the drawn
  # playlists of the others are kept with weight 0 by dsl_gold_in_pop())
  own <- pops$own |> inner_join(select(pop, playlist_id, sharing), by = "playlist_id", relationship = "one-to-one")
  have_frame <- length(round3_frame_file) > 0 && all(need %in% sheets$own_plays)
  if(have_frame){
    fr <- read_csv(round3_frame_file, col_types = cols(.default = "c")) |> filter(sheet %in% need) |>
      transmute(playlist_id = normid_r(playlist_id), design = sheet)
    if(anyDuplicated(fr$playlist_id)) stop("an own playlist is in two frames of the round-3 draw")
    own <- left_join(own, fr, by = "playlist_id", relationship = "one-to-one")
    no_frame <- is.na(own$design)
    mismatch <- !no_frame & own$design != unname(need[own$sharing])
    plays_check <- tibble(n_playlists = nrow(own), n_no_frame = sum(no_frame), n_mismatch = sum(mismatch),
                          share_plays_dropped = sharing_ratio(sum(own$w[no_frame | mismatch]), sum(own$w)))
    if(any(no_frame | mismatch))
      message(sprintf("DSL sharing, plays: %d own playlists absent from the round-3 frame and %d in the sheet of the other group (sharing declared today) dropped from the comparison",
                      sum(no_frame), sum(mismatch)))
    own <- own[!no_frame & !mismatch, ]
  } else plays_check <- tibble(n_playlists = nrow(own), n_no_frame = NA_real_, n_mismatch = NA_real_, share_plays_dropped = NA_real_)
  st <- if(have_frame) played_own_strata(select(own, -sharing, -design), dsl_gold, sheets, round3_frame_file) else list()
  coded <- have_frame && all(need %in% names(st)) && all(purrr::map_chr(st[need], "pi_source") == "frame")
  plays_rows <- if(!coded){
    msg <- "own_ns and own_sh are not both coded (or the round-3 frame is absent): no corrected test on plays (no fallback on personal)"
    message("DSL sharing, plays: ", msg)
    tibble(unit = "plays", outcome = names(outs), sheets = "own_ns + own_sh", note = msg)
  } else {
    part <- purrr::map_lgl(st[need], ~ any(!.x$gold$coded))
    if(any(part)) warning("DSL sharing, plays: ", paste(need[part], collapse = ", "),
                          " coded in part: the interval is not reliable until the sheets are coded in full")
    sh_ns <- dsl_shares(list(st$own_ns[c("pop", "gold")])); sh_sh <- dsl_shares(list(st$own_sh[c("pop", "gold")]))
    full <- sh_ns$weight_corrected >= 1 - 1e-9 & sh_sh$weight_corrected >= 1 - 1e-9
    na_if_not <- function(x) ifelse(full, x, NA_real_)
    Ws <- sum(st$own_ns$pop$w); Wm <- sum(st$own_sh$pop$w)
    s_all <- (Ws * sh_ns$share_dsl + Wm * sh_sh$share_dsl) / (Ws + Wm)
    g_s <- -1 / s_all + sh_ns$share_dsl * (Ws / (Ws + Wm)) / s_all^2; g_m <- sh_ns$share_dsl * (Wm / (Ws + Wm)) / s_all^2
    tibble(unit = "plays", outcome = sh_ns$outcome,
           pred_single = sh_ns$share_pred, pred_several = sh_sh$share_pred,
           pred_excess = 1 - sharing_ratio(sh_ns$share_pred, (Ws * sh_ns$share_pred + Wm * sh_sh$share_pred) / (Ws + Wm)),
           dsl_single = na_if_not(sh_ns$share_dsl), se_single = na_if_not(sh_ns$se),
           dsl_several = na_if_not(sh_sh$share_dsl), se_several = na_if_not(sh_sh$se),
           diff = na_if_not(sh_sh$share_dsl - sh_ns$share_dsl), se_diff = na_if_not(sqrt(sh_ns$se^2 + sh_sh$se^2)),
           dsl_excess = na_if_not(1 - sharing_ratio(sh_ns$share_dsl, s_all)),
           se_excess = na_if_not(sqrt(g_s^2 * sh_ns$se^2 + g_m^2 * sh_sh$se^2)),
           n_gold_single = sh_ns$n_gold, n_gold_several = sh_sh$n_gold,
           sheets = "own_ns + own_sh",
           note = ifelse(!full, "a stratum is not corrected in full (weight_corrected < 1): no estimate",
                         if(any(part)) "sheet coded in part: interval not reliable" else ""))
  }
  res <- bind_rows(pl_rows, plays_rows)
  for(v in c("pred_single", "pred_several", "pred_excess", "dsl_single", "se_single", "dsl_several", "se_several", "diff",
             "se_diff", "se_diff_unclustered", "dsl_excess", "se_excess", "n_gold_single", "n_gold_several", "n_clusters"))
    if(!v %in% names(res)) res[[v]] <- NA_real_   # no unit was corrected at all
  res <- res |>
    mutate(lo = diff - q * se_diff, hi = diff + q * se_diff,
           excess_lo = dsl_excess - q * se_excess, excess_hi = dsl_excess + q * se_excess,
           n_plays_no_frame = ifelse(unit == "plays", plays_check$n_no_frame, NA_real_),
           n_plays_mismatch = ifelse(unit == "plays", plays_check$n_mismatch, NA_real_),
           family = unname(setNames(as.character(recode_playlists(type_order, .what = "large_cat")), type_order)[outcome])) |>
    relocate(unit, outcome, family)
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  write_csv(check, sub("\\.csv$", "_sheet_check.csv", filename))
  write_csv(plays_check, sub("\\.csv$", "_plays_check.csv", filename))
  list(shares = res, sheet_check = check, plays_check = plays_check)
}

# Confusion counts (tp, fp, fn, tn) of the production labels against the hand codes, per type, per sheet and per
# sharing group (owner's declared users), on the respondents' own playlists that are in one of the sample's own
# validation sheets (`sheets`: dsl_sheets_by_sample[[sample]]$own and $own_plays). Counts only; contested hand codes
# (NA) are counted apart.
count_sharing_confusion <- function(playlists, dsl_gold, user_groups, sheets, filename = out_path("sharing_confusion.csv")){
  g <- sharing_user_groups(user_groups) %>% select(hashed_id, sharing)
  lab <- personal_types_long(playlists) %>% inner_join(g, by = "hashed_id") %>%
    distinct(pid, category, .keep_all = TRUE) %>% select(pid, category, pred = value, sharing)
  if(!"coded" %in% names(dsl_gold)) dsl_gold$coded <- TRUE
  d <- dsl_gold %>% filter(coded, sheet %in% sheets) %>% select(sheet, playlist_id, starts_with("gold_")) %>%
    pivot_longer(starts_with("gold_"), names_to = "category", values_to = "y") %>%
    mutate(category = str_remove(category, "^gold_")) %>%
    filter(category %in% type_order) %>%
    inner_join(lab, by = c(playlist_id = "pid", "category"), relationship = "many-to-one")
  cnt <- function(x) x %>% summarize(n = n(), n_contested = sum(is.na(y)),
                                     tp = sum(pred == 1 & y %in% 1), fp = sum(pred == 1 & y %in% 0),
                                     fn = sum(pred == 0 & y %in% 1), tn = sum(pred == 0 & y %in% 0), .groups = "drop")
  res <- bind_rows(d %>% group_by(sheet, sharing, category) %>% cnt(),
                   d %>% group_by(sheet, category) %>% cnt() %>% mutate(sharing = "all")) %>%
    arrange(sheet, sharing, match(category, type_order))
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res, filename)
  res
}

# "At least one playlist of the type" under classifier error (simulate_type_prevalence()), by sharing group: each
# group's playlists with the error rates (PPV, FOR) measured on the group's own hand-coded playlists. The existing
# target type_prevalence_sim is not changed. A group without hand-coded playlist gives no row (message); with none at
# all, an empty table.
simulate_type_prevalence_by_group <- function(playlists, dsl_gold, user_groups, sheets = "personal", B = 200,
                                              seed = 20261216, filename = out_path("sharing_type_prevalence_sim.csv")){
  g <- sharing_user_groups(user_groups)
  res <- purrr::map(c(single_user = "single_user", several_users = "several_users"), function(s){
    p <- playlists %>% filter(hashed_id %in% g$hashed_id[g$sharing == s])
    if(!nrow(personal_types_long(p))) { message("type prevalence simulation, ", s, ": no labelled playlist"); return(NULL) }
    tp <- summarise_type_prevalence(p, filename = out_path(paste0("sharing_type_prevalence_", s, ".csv")))
    tryCatch(simulate_type_prevalence(p, dsl_gold, tp, B = B, seed = seed, sheets = sheets,
                                      filename = out_path(paste0("sharing_type_prevalence_sim_", s, ".csv"))),
             error = function(e) { message("type prevalence simulation, ", s, ": ", conditionMessage(e)); NULL })
  }) |> purrr::compact()
  by_type <- if(length(res)) purrr::imap_dfr(res, ~ .x$by_type |> mutate(group = .y, n_gold = .x$n_gold)) |> relocate(group) else
    tibble(group = character(), category = character(), level = character(), share_users = numeric(),
           sim_mean = numeric(), sim_lo = numeric(), sim_hi = numeric(), n_gold = integer())
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(by_type, filename)
  list(by_type = by_type, B = B)
}

# Mean, by group of declared users, of a per-user value, with the bootstrap over users: estimate, percentile
# interval; and the differences against 1 user and several against single. Stratified by declared users for one
# level and the differences between levels; plain for several_users and several - single (the mix of groups varies).
sharing_boot_means <- function(u, value, B, seed){
  u <- u %>% filter(!is.na(.data[[value]])) %>% arrange(hashed_id)
  if(!nrow(u)) return(NULL)
  C <- list(stratified = sharing_boot_counts(as.character(u$users_f), B, seed),
            plain = sharing_boot_counts(rep("all", nrow(u)), B, seed + 1))
  x <- u[[value]]
  lev <- levels(droplevels(u$users_f))
  groups <- c(setNames(lapply(lev, function(l) u$users_f == l), sharing_level_name(lev)),
              list(single_user = u$sharing == "single_user", several_users = u$sharing == "several_users"))
  groups <- groups[purrr::map_lgl(groups, any)]
  bt_of <- function(g) if(g == "several_users") "plain" else "stratified"
  m <- function(s, bt) list(point = mean(x[s]), boot = sharing_ratio(colSums(C[[bt]][s, , drop = FALSE] * x[s]), colSums(C[[bt]][s, , drop = FALSE])))
  row <- function(g, est, boot, n, bt) tibble(value = value, group = g, estimate = est, !!!as.list(sharing_boot_q(boot)),
                                              bootstrap = bt, n_users = n)
  out <- purrr::map_dfr(names(groups), function(g){ r <- m(groups[[g]], bt_of(g)); row(g, r$point, r$boot, sum(groups[[g]]), bt_of(g)) })
  if("users_1" %in% names(groups)) for(gname in setdiff(grep("^users_", names(groups), value = TRUE), "users_1")){
    a <- m(groups[[gname]], "stratified"); b <- m(groups$users_1, "stratified")
    out <- bind_rows(out, row(paste0(gname, " - users_1"), a$point - b$point, a$boot - b$boot, NA, "stratified"))
  }
  if(all(c("single_user", "several_users") %in% names(groups))){
    a <- m(groups$several_users, "plain"); b <- m(groups$single_user, "plain")
    out <- bind_rows(out, row("several_users - single_user", a$point - b$point, a$boot - b$boot, NA, "plain"))
  }
  out
}

# Liked share of the songs of the respondents' labelled own playlists, by group of declared users and type (T4-light
# b): one scan of the membership and like files for all respondents with an answer (same definitions as
# summarise_liked_share_by_type(): a song is liked if it is in the owner's favourites; unliked if a like click on it
# is no longer in the favourites, a lower bound), then summarised by group: number of playlists, mean and pooled
# liked share (and unliked share with like_clicks_file), per type and over all labelled own playlists ("(all)").
sharing_liked_by_group <- function(con, playlists, g, ids, playlist_membership_file, favorites, like_clicks_file = NULL){
  ptl <- personal_types_long(playlists) %>% filter(hashed_id %in% g$hashed_id)
  if(!nrow(ptl)) return(tibble(group = character(), category = character(), n_playlists = integer()))
  duckdb::duckdb_register(con, "ann", ptl %>% distinct(hashed_id, pid))
  duckdb::duckdb_register(con, "fav", favorites %>% filter(item_type == "song", hashed_id %in% g$hashed_id) %>%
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
  per_pl <- per_pl %>% filter(n_tracks > 0) %>% mutate(share = n_liked / n_tracks, share_u = n_unliked / n_tracks)
  typed <- ptl %>% filter(value == 1) %>% distinct(hashed_id, pid, category) %>% inner_join(per_pl, by = c("hashed_id", "pid"))
  summ <- function(x) summarize(x, n_playlists = n(), mean_share_liked = mean(share), pooled_share_liked = sum(n_liked) / sum(n_tracks),
                                mean_share_unliked = mean(share_u), pooled_share_unliked = sum(n_unliked) / sum(n_tracks), .groups = "drop")
  purrr::imap_dfr(ids[lengths(ids) > 0], function(x, nm) bind_rows(
    typed %>% filter(hashed_id %in% x) %>% group_by(category) %>% summ(),
    per_pl %>% filter(hashed_id %in% x) %>% summ() %>% mutate(category = "(all)")) %>%
      filter(n_playlists > 0) %>% mutate(group = nm, .before = 1))
}

# T4-light a and b: content of the playlists by sharing group.
# - liked: sharing_liked_by_group() (share of the playlists' songs that the owner has liked, by type and group).
# - within-account overlap: for each account with at least one `person` playlist and at least two other labelled
#   own playlists (each with at least one song), the mean song overlap (Jaccard) between its `person` playlist(s)
#   and its other playlists, minus the mean overlap among its other playlists; below 0, the `person` playlist holds
#   other songs than the rest of the account (a sign of another listener, or of a playlist made for someone). By
#   group, mean and bootstrap interval, differences against single users. Pairs without a common song count as 0.
#   Second overlap, from the genre counts of the playlists (genre_def "main"), when genre_counts_dir is given:
#   sum over genres of the smaller share (1 - total variation distance), on playlists with at least
#   genre_min_tracks songs with a genre (the threshold of the genre diversity code, genre_div_min_tracks: on a few
#   songs the genre shares are noise). Column `overlap`: songs_jaccard / genres_overlap.
# DuckDB with duck_connect()'s settings (the server's from the environment).
summarise_sharing_content <- function(playlists, user_groups, playlist_membership_file, favorites, like_clicks_file = NULL,
                                      genre_counts_dir = NULL, genre_min_tracks = 10L, B = 500, seed = 20261221,
                                      filename = out_path("sharing_content.csv")){
  g <- sharing_user_groups(user_groups)
  lev <- levels(droplevels(g$users_f))
  ids <- c(setNames(lapply(lev, function(l) g$hashed_id[g$users_f == l]), sharing_level_name(lev)),
           list(single_user = g$hashed_id[g$sharing == "single_user"], several_users = g$hashed_id[g$sharing == "several_users"]))
  con <- duck_connect()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  liked <- sharing_liked_by_group(con, playlists, g, ids, playlist_membership_file, favorites, like_clicks_file)

  pl <- personal_types_long(playlists) %>% filter(category == "person", hashed_id %in% g$hashed_id) %>%
    distinct(hashed_id, pid, .keep_all = TRUE) %>% transmute(hashed_id, pid, is_person = value == 1)
  elig <- pl %>% group_by(hashed_id) %>% filter(sum(is_person) >= 1, sum(!is_person) >= 2) %>% ungroup()
  empty <- tibble(overlap = character(), value = character(), group = character(), estimate = numeric(),
                  lo = numeric(), hi = numeric(), se_boot = numeric(), B_used = numeric(), bootstrap = character(), n_users = numeric())
  per_user <- tibble(hashed_id = character(), overlap = character(), sharing = character())
  if(nrow(elig)){
    duckdb::duckdb_register(con, "pl", elig)
    # items: hashed_id, pid, item, w (song: 1; genre: share of the playlist's genred songs). Per account: the playlists
    # with at least one item (n by person / other), and the sum of the pair similarities by kind of pair (0 = two other
    # playlists, 1 = person and other).
    # pair_sql: the raw overlap of two playlists (common songs; sum of the smaller genre shares); sim_sql: the
    # similarity from it and the sizes sa.n, sb.n (number of items of each playlist)
    pair_sums <- function(items_sql, pair_sql, sim_sql){
      DBI::dbExecute(con, sprintf("CREATE OR REPLACE TEMP TABLE it AS %s", items_sql))
      n <- tibble::as_tibble(DBI::dbGetQuery(con, "
        SELECT pl.hashed_id, CAST(count(DISTINCT pl.pid) FILTER (WHERE pl.is_person) AS DOUBLE) AS n_person,
               CAST(count(DISTINCT pl.pid) FILTER (WHERE NOT pl.is_person) AS DOUBLE) AS n_other
        FROM pl SEMI JOIN it ON pl.hashed_id = it.hashed_id AND pl.pid = it.pid GROUP BY pl.hashed_id"))
      s <- tibble::as_tibble(DBI::dbGetQuery(con, sprintf("
        WITH sz AS (SELECT hashed_id, pid, CAST(count(*) AS DOUBLE) AS n FROM it GROUP BY ALL),
        pr AS (SELECT a.hashed_id, a.pid AS pa, b.pid AS pb, CAST(%s AS DOUBLE) AS k
               FROM it a JOIN it b ON a.hashed_id = b.hashed_id AND a.item = b.item AND a.pid < b.pid
               GROUP BY a.hashed_id, a.pid, b.pid)
        SELECT pr.hashed_id, CAST(pa.is_person AS INTEGER) + CAST(pb.is_person AS INTEGER) AS kind,
               CAST(sum(%s) AS DOUBLE) AS sum_sim
        FROM pr JOIN pl pa ON pr.hashed_id = pa.hashed_id AND pr.pa = pa.pid
                JOIN pl pb ON pr.hashed_id = pb.hashed_id AND pr.pb = pb.pid
                JOIN sz sa ON pr.hashed_id = sa.hashed_id AND pr.pa = sa.pid
                JOIN sz sb ON pr.hashed_id = sb.hashed_id AND pr.pb = sb.pid
        GROUP BY ALL", pair_sql, sim_sql)))
      w <- s %>% filter(kind < 2) %>% mutate(kind = c("so", "sp")[kind + 1]) %>%
        pivot_wider(id_cols = hashed_id, names_from = kind, values_from = sum_sim)
      if(!"hashed_id" %in% names(w)) w <- tibble(hashed_id = character())
      for(v in c("so", "sp")) if(!v %in% names(w)) w[[v]] <- NA_real_
      n %>% left_join(w, by = "hashed_id") %>% mutate(so = coalesce(so, 0), sp = coalesce(sp, 0)) %>%
        filter(n_person >= 1, n_other >= 2) %>%
        transmute(hashed_id, n_person, n_other, mean_person_other = sp / (n_person * n_other),
                  mean_other_other = so / (n_other * (n_other - 1) / 2), diff = mean_person_other - mean_other_other)
    }
    songs <- pair_sums(sprintf("SELECT DISTINCT m.hashed_id, m.pid, CAST(m.song_id AS VARCHAR) AS item, 1.0 AS w
                                FROM read_parquet('%s/*.parquet') m SEMI JOIN pl ON m.hashed_id = pl.hashed_id AND m.pid = pl.pid
                                WHERE NOT m.is_fav AND m.song_id IS NOT NULL", playlist_membership_file),
                       "count(*)", "pr.k / (sa.n + sb.n - pr.k)") %>% mutate(overlap = "songs_jaccard")
    genres <- if(!is.null(genre_counts_dir)) pair_sums(sprintf("
        WITH gg AS (SELECT pl.hashed_id, pl.pid, gc.genre AS item, CAST(gc.n AS DOUBLE) AS n
                    FROM read_parquet('%s') gc JOIN pl ON gc.playlist_id = pl.pid
                    WHERE gc.genre_def = 'main' AND gc.genre IS NOT NULL AND gc.n > 0),
        tot AS (SELECT hashed_id, pid, sum(n) AS tot FROM gg GROUP BY ALL HAVING sum(n) >= %d)
        SELECT gg.hashed_id, gg.pid, gg.item, gg.n / tot.tot AS w FROM gg JOIN tot USING (hashed_id, pid)",
        file.path(genre_counts_dir, "playlist_genre_counts.parquet"), as.integer(genre_min_tracks)),
        "sum(least(a.w, b.w))", "pr.k") %>% mutate(overlap = "genres_overlap") else NULL
    per_user <- bind_rows(songs, genres) %>% inner_join(g, by = "hashed_id")
  }
  within <- purrr::map_dfr(unique(per_user$overlap), function(dn){
    u <- per_user %>% filter(overlap == dn)
    bind_rows(purrr::map(c("diff", "mean_person_other", "mean_other_other"), ~ sharing_boot_means(u, .x, B, seed))) %>%
      mutate(overlap = dn)
  })
  within <- if(nrow(within)) relocate(within, overlap) else empty
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(within, filename)
  write_csv(liked, sub("\\.csv$", "_liked.csv", filename))
  list(within = within, liked = liked, n_accounts = per_user %>% count(overlap, sharing),
       params = list(B = B, genre_min_tracks = genre_min_tracks))
}

# T5 a and b, outside the samples' flows (it reads the control group's and the respondents' targets). Side by side,
# no weights: control group, all respondents, single users, sharers (declared), within paying offer and within fixed
# bins of the number of labelled own playlists that are NOT `person` (the size of the collection, which also follows
# the age of the account: decision 5 of the design note; size_bin an ordered factor). Per cell: users, makers, share
# of users (and of makers) with at least one `person` playlist, `person` playlists per maker, pooled `person` share of
# playlists. In the bin "0" every maker has only `person` playlists: its shares of makers and of playlists are 1 by
# construction. Then the respondents who are also in the control sample against the other respondents (the two
# samples come from the same frame?): n, n with an answer to the sharing question, share single users (among those
# with an answer), median number of labelled playlists (zeros included), share with `person`.
# Shares on fewer than min_cell users (makers for the shares of makers and of playlists, and `person` per maker) are
# not shown (NA), in both tables: statistical stability, counts kept.
# numbers: the headline rows in misc_numbers form (name, value, description), written to
# sharing_control_numbers.csv next to the tables: the figures to quote from T5.
summarise_sharing_control_strata <- function(playlists_control, playlists_respondents, users_all, user_groups_respondents,
                                             bins = c(0, 1, 5, 10, 20, 50, Inf), min_cell = 20,
                                             filename = out_path("sharing_control_strata.csv")){
  per_user <- function(playlists, ids){
    personal_types_long(playlists) %>% filter(category == "person", hashed_id %in% ids) %>%
      distinct(hashed_id, pid, .keep_all = TRUE) %>%
      group_by(hashed_id) %>% summarize(n_pl = n(), n_person = sum(value == 1), .groups = "drop") %>%
      right_join(tibble(hashed_id = ids), by = "hashed_id") %>%
      mutate(across(c(n_pl, n_person), ~ coalesce(as.numeric(.x), 0)))
  }
  bin_labels <- ifelse(is.finite(bins[-1]) & bins[-1] - bins[-length(bins)] == 1, bins[-length(bins)],
                       paste0(bins[-length(bins)], ifelse(is.finite(bins[-1]), paste0("-", bins[-1] - 1), "+")))
  ug <- sharing_user_groups(user_groups_respondents)
  ua <- users_all %>% select(hashed_id, pay_offer, in_control, in_respondents)
  resp <- per_user(playlists_respondents, ua$hashed_id[ua$in_respondents %in% TRUE]) %>%
    left_join(ug %>% select(hashed_id, sharing), by = "hashed_id")
  ctl <- per_user(playlists_control, ua$hashed_id[ua$in_control %in% TRUE])
  d <- bind_rows(ctl %>% mutate(group = "control"), resp %>% mutate(group = "respondents"),
                 resp %>% filter(sharing %in% "single_user") %>% mutate(group = "single_user"),
                 resp %>% filter(sharing %in% "several_users") %>% mutate(group = "several_users")) %>%
    left_join(ua %>% select(hashed_id, pay_offer), by = "hashed_id") %>%
    mutate(n_not_person = n_pl - n_person,
           size_bin = as.character(cut(n_not_person, bins, right = FALSE, labels = bin_labels)),
           pay = ifelse(pay_offer %in% TRUE, "paying", ifelse(pay_offer %in% FALSE, "not_paying", "unknown")))
  se_p <- function(p, n) sqrt(p * (1 - p) / n)
  summ <- function(x) x %>% summarize(n_users = n(), n_makers = sum(n_pl > 0), share_users_with_person = mean(n_person > 0),
                                      share_makers_with_person = if(any(n_pl > 0)) mean(n_person[n_pl > 0] > 0) else NA_real_,
                                      person_per_maker = if(any(n_pl > 0)) sum(n_person) / sum(n_pl > 0) else NA_real_,
                                      person_share_playlists = if(sum(n_pl) > 0) sum(n_person) / sum(n_pl) else NA_real_,
                                      .groups = "drop") %>%
    mutate(se_share_users_with_person = se_p(share_users_with_person, n_users),
           suppressed_users = n_users < min_cell, suppressed_makers = n_makers < min_cell,
           across(c(share_users_with_person, se_share_users_with_person), ~ ifelse(suppressed_users, NA_real_, .x)),
           across(c(share_makers_with_person, person_per_maker, person_share_playlists), ~ ifelse(suppressed_makers, NA_real_, .x)))
  strata <- bind_rows(d %>% group_by(group) %>% summ() %>% mutate(pay = "all", size_bin = "all"),
                      d %>% group_by(group, pay) %>% summ() %>% mutate(size_bin = "all"),
                      d %>% group_by(group, size_bin) %>% summ() %>% mutate(pay = "all"),
                      d %>% group_by(group, pay, size_bin) %>% summ()) %>%
    mutate(group = factor(group, levels = c("control", "respondents", "single_user", "several_users")),
           size_bin = factor(size_bin, levels = c("all", bin_labels)),
           pay = factor(pay, levels = c("all", "paying", "not_paying", "unknown"))) %>%
    arrange(pay, size_bin, group) %>% relocate(pay, size_bin, group)
  ov <- resp %>% left_join(ua %>% select(hashed_id, in_control), by = "hashed_id") %>%
    mutate(group = ifelse(in_control %in% TRUE, "respondents_in_control", "respondents_not_in_control")) %>%
    group_by(group) %>%
    summarize(n_users = n(), n_with_answer = sum(!is.na(sharing)),
              share_single_user = if(any(!is.na(sharing))) mean(sharing[!is.na(sharing)] == "single_user") else NA_real_,
              median_labelled_playlists = median(n_pl), share_users_with_person = mean(n_person > 0),
              share_makers_with_person = if(any(n_pl > 0)) mean(n_person[n_pl > 0] > 0) else NA_real_,
              n_makers = sum(n_pl > 0), .groups = "drop") %>%
    mutate(se_share_users_with_person = se_p(share_users_with_person, n_users),
           across(c(share_users_with_person, se_share_users_with_person, median_labelled_playlists), ~ ifelse(n_users < min_cell, NA_real_, .x)),
           share_single_user = ifelse(n_with_answer < min_cell, NA_real_, share_single_user),
           share_makers_with_person = ifelse(n_makers < min_cell, NA_real_, share_makers_with_person))
  numbers <- misc_sharing_control_strata(list(strata = strata, overlap = ov, min_cell = min_cell))
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(strata, filename)
  write_csv(ov, sub("\\.csv$", "_overlap.csv", filename))
  write_csv(numbers, file.path(dirname(filename), "sharing_control_numbers.csv"))
  list(strata = strata, overlap = ov, numbers = numbers, min_cell = min_cell)
}

# Headline rows of summarise_sharing_control_strata() (T5) in misc_numbers form, the figures to quote (the target is
# outside the samples' flows, so these are not in any misc_numbers_<sample>): per group (control, respondents, single
# users, sharers), all users and within paying / not paying: users, makers, share of users and of makers with a
# `person` playlist, pooled `person` share of playlists; the overlap table (respondents in / not in the control sample).
misc_sharing_control_strata <- function(sharing_control_strata){
  s <- sharing_control_strata$strata %>% filter(size_bin == "all", pay %in% c("all", "paying", "not_paying")) %>%
    mutate(across(c(pay, size_bin, group), as.character)) %>%
    pivot_longer(c(n_users, n_makers, share_users_with_person, share_makers_with_person, person_share_playlists), names_to = "q")
  if(!nrow(s)) return(tibble(name = character(), value = numeric(), description = character()))
  desc <- c(n_users = "Users", n_makers = "Playlist makers", share_users_with_person = "Share of users with >= 1 person playlist",
            share_makers_with_person = "Share of playlist makers with >= 1 person playlist",
            person_share_playlists = "Pooled share of labelled own playlists of type person")
  o <- sharing_control_strata$overlap %>% pivot_longer(c(n_users, n_with_answer, share_single_user, share_users_with_person), names_to = "q")
  desc_o <- c(n_users = "Respondents", n_with_answer = "Respondents with an answer to the sharing question",
              share_single_user = "Share of single users among those with an answer",
              share_users_with_person = "Share with >= 1 person playlist")
  bind_rows(
    tibble(name = paste0("sharing_control_", s$group, "_", s$pay, "_", s$q), value = s$value,
           description = paste0(desc[s$q], " (production labels), ", s$group, ", paying offer: ", s$pay,
                                " (no weights; shares on fewer than ", sharing_control_strata$min_cell, " users or makers not shown)")),
    if(nrow(o)) tibble(name = paste0("sharing_control_overlap_", o$group, "_", o$q), value = o$value,
                       description = paste0(desc_o[o$q], ", ", gsub("_", " ", o$group))))
}
