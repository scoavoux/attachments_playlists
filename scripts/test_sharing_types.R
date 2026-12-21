# Test, on MADE-UP data only, of step 1 of notes/person_sharing_test.md (R/analyse_sharing.R,
# analyse_sharing_types()) and of the first names in `person` playlists (R/analyse_first_names.R).
# No project data is read; the INSEE lookup is replaced by tiny made-up files (no network: the download is tested on
# a local zip through file://).
# Run from the repository root: Rscript scripts/test_sharing_types.R
# Prints one PASS / FAIL (or SKIP) line per check and stops with an error if any check fails. Tolerances are absolute
# bounds, never multiples of an estimated standard error (an inflated error must not make a check easier).
# SHARING_TEST_PATCH=<file.R> sources that file after the functions (to test that the checks catch injected faults).
suppressPackageStartupMessages({library(tidyverse); library(arrow); library(DBI); library(duckdb)})
repo <- normalizePath(".")
if(!file.exists(file.path(repo, "_targets.R"))) stop("run from the repository root")
for(f in list.files(file.path(repo, "R"), pattern = "\\.R$", full.names = TRUE)) source(f)
if(nzchar(Sys.getenv("SHARING_TEST_PATCH"))){ source(Sys.getenv("SHARING_TEST_PATCH")); cat("PATCHED with", Sys.getenv("SHARING_TEST_PATCH"), "\n") }
wd <- tempfile("test_sharing_"); dir.create(wd); setwd(wd)
options(playlists_sample = "test", warn = 1)
results <- c(); skipped <- c()
check <- function(label, cond){
  lab <- tryCatch(label, error = function(e) "<label could not be built>")
  ok <- tryCatch(isTRUE(cond), error = function(e){ cat("ERROR", lab, ":", conditionMessage(e), "\n"); FALSE })
  cat(if(ok) "PASS" else "FAIL", lab, "\n")
  results[lab] <<- ok
}
skip <- function(label, why){ cat("SKIP", label, ":", why, "\n"); skipped[label] <<- why }
quiet <- function(expr) suppressMessages(suppressWarnings(expr))
eq <- function(a, b, tol = 1e-8) length(a) == length(b) && length(a) > 0 && all(is.finite(a)) && all(abs(a - b) < tol)

# Made-up world ------
# Users declaring 1 / 2 / 3 / more than 3 users; true `person` playlists with probability p_single for single users
# and 2 x p_single for the others (the planted effect); production labels with a known error on `person`
# (false positives fp_rate among the others, false negatives fn_rate); plays per playlist, `person` ones played
# twice as much (40 against 20 on average); 10% of the users with no own-playlist play; about 8% of the users
# without playlist.
make_world <- function(n = 3000, seed = 1, p_single = .06, fp_rate = .02, fn_rate = .05, drop_level = NULL){
  set.seed(seed)
  lev <- c("1", "2", "3", "more than 3")
  au <- sample(lev, n, TRUE, prob = c(.55, .17, .10, .18))
  if(!is.null(drop_level)) au[au == drop_level] <- "1"
  ids <- sprintf("u%05d", seq_len(n))
  user_groups <- tibble(hashed_id = ids, account_users = factor(au, levels = lev, ordered = TRUE), single_user = au == "1")
  users <- tibble(hashed_id = ids, pay_offer = runif(n) < .9)
  hh <- sample(c("1", "2", "3", "4", "5 et +"), n, TRUE, prob = c(.25, .3, .2, .15, .1))
  kids <- ifelse(hh == "1", "", sample(c("0", "1", "2", "3", "4 et +", ""), n, TRUE, prob = c(.4, .2, .2, .08, .02, .1)))
  survey <- tibble(hashed_id = ids, E_nPeople_household = hh, E_nKids_household = kids,
                   E_marital_situation = sample(c("Célibataire", "En couple, sous le même toit", ""), n, TRUE),
                   E_birth_year = as.character(sample(1950:2005, n, TRUE)))
  n_pl <- ifelse(runif(n) < .08, 0L, 1L + rpois(n, 8))
  pl <- tibble(hashed_id = rep(ids, n_pl)) %>% group_by(hashed_id) %>% mutate(k = row_number()) %>% ungroup() %>%
    mutate(playlist_id = as.character(100000 + row_number()), title = paste("made-up title", row_number()),
           single = hashed_id %in% ids[au == "1"])
  m <- nrow(pl)
  truth <- tibble(genre = rbinom(m, 1, .3), artist = rbinom(m, 1, .15), period = rbinom(m, 1, .05), moment = rbinom(m, 1, .1),
                  mood = rbinom(m, 1, .1), top = rbinom(m, 1, .05), context = rbinom(m, 1, .1),
                  person = rbinom(m, 1, ifelse(pl$single, p_single, 2 * p_single)), event = rbinom(m, 1, .03))
  lab <- truth
  lab$person <- ifelse(truth$person == 1, rbinom(m, 1, 1 - fn_rate), rbinom(m, 1, fp_rate))
  playlists <- bind_cols(pl %>% select(hashed_id, playlist_id, title), lab %>% rename_with(~ paste0("an_", .x)) %>%
                           mutate(across(everything(), as.integer)))
  # one favourites playlist per user, never labelled
  fav <- tibble(hashed_id = ids, playlist_id = as.character(900000 + seq_len(n)), title = "Loved tracks")
  playlists <- bind_rows(playlists, fav)
  noplay <- ids[runif(n) < .1]
  plays <- rpois(m, ifelse(truth$person == 1, 40, 20))
  plays[pl$hashed_id %in% noplay] <- 0
  played_own <- bind_rows(tibble(hashed_id = pl$hashed_id, pid = pl$playlist_id, is_fav = FALSE, n_plays = as.numeric(plays)),
                          tibble(hashed_id = ids, pid = fav$playlist_id, is_fav = TRUE, n_plays = 50)) %>% filter(n_plays > 0)
  list(users = users, user_groups = user_groups, survey = survey, playlists = playlists, played_own = played_own,
       truth = bind_cols(pl %>% select(hashed_id, playlist_id, single), truth), plays = plays,
       p_single = p_single, fp_rate = fp_rate, fn_rate = fn_rate)
}
W <- make_world()
exp_lab <- function(p, W) p * (1 - W$fn_rate) + (1 - p) * W$fp_rate
cat("made-up world:", nrow(W$users), "users,", nrow(W$truth), "own playlists\n")
made_up_titles <- c("made-up")   # every made-up title (most start with "made-up") or name used below is added here, for B28

# Covariates of made-up users for the model checks: users_f, sharing, pay_offer, age, household, kids_cat, n_other.
mk_cov <- function(n, seed, p_several = .45){
  set.seed(seed)
  sev <- runif(n) < p_several
  tibble(hashed_id = sprintf("v%05d", seq_len(n)),
         users_f = factor(ifelse(sev, sample(c("2", "3", "more than 3"), n, TRUE), "1"), levels = c("1", "2", "3", "more than 3")),
         sharing = ifelse(sev, "several_users", "single_user"), pay_offer = runif(n) < .85, age = sample(18:70, n, TRUE),
         household = factor(sample(c("1", "2", "3", "4", "5+"), n, TRUE), levels = c("1", "2", "3", "4", "5+")),
         kids_cat = factor(sample(c("0", "1", "2", "blank"), n, TRUE), levels = sharing_kids_levels), n_other = rpois(n, 5))
}

# Part A: analyse_sharing_types() ------
t0 <- Sys.time()
st <- quiet(analyse_sharing_types(W$playlists, W$users, W$user_groups, W$survey, played_own = W$played_own,
                                  B = 100, B_contrast = 20))
cat(sprintf("analyse_sharing_types: %.0f s\n", as.numeric(Sys.time() - t0, units = "secs")))
d_ut <- quiet(sharing_user_table(W$playlists, W$users, W$user_groups, W$survey, W$played_own))
dm_ut <- d_ut[complete.cases(d_ut[, c("pay_offer", "age", "household")]), ]
check("A1 sharing_types returns every table", all(c("by_users", "models", "fits", "pooled", "excess", "excess_model", "contrasts", "cells",
                                                    "pay_offer", "interaction", "kids_by_household", "per_user", "params") %in% names(st)))
p <- st$pooled %>% filter(category == "person", unit == "playlists", trim == "none")
e1 <- exp_lab(W$p_single, W); e2 <- exp_lab(2 * W$p_single, W)
check(sprintf("A2 pooled person share of playlists, single users %.3f (expected %.3f)", p$estimate[p$group == "single_user"], e1),
      abs(p$estimate[p$group == "single_user"] - e1) < .012)
check(sprintf("A3 pooled person share, sharers %.3f (expected %.3f)", p$estimate[p$group == "several_users"], e2),
      abs(p$estimate[p$group == "several_users"] - e2) < .015)
dd <- p %>% filter(group == "several_users - single_user")
check(sprintf("A4 pooled difference %.3f (planted %.3f), interval [%.3f, %.3f] narrower than 0.04, plain bootstrap", dd$estimate, e2 - e1, dd$lo, dd$hi),
      abs(dd$estimate - (e2 - e1)) < .015 && dd$hi - dd$lo < .04 && dd$lo < dd$estimate && dd$estimate < dd$hi && dd$bootstrap == "plain")
# saturated m0: the average difference is the difference of the group means, exactly
mk_mean <- function(x, v, l) mean(x[[v]][x$category == "person" & x$users_f == l])
f <- st$fits %>% filter(category == "person")
fs <- f %>% filter(outcome == "share_pl", spec == "m0", term == "users_2")
mk <- dm_ut[dm_ut$maker, ]
check(sprintf("A5 fractional logit, share of playlists, m0, 2 users: ame %.4f = difference of the mean shares", fs$ame),
      eq(fs$ame, mk_mean(mk, "share_pl", "2") - mk_mean(mk, "share_pl", "1")))
fh <- f %>% filter(outcome == "has1", base == "all", spec == "m0", term == "users_3")
check(sprintf("A6 logit, has at least one, all respondents, m0, 3 users: ame %.4f = difference of the shares", fh$ame),
      eq(fh$ame, mk_mean(dm_ut, "has1", "3") - mk_mean(dm_ut, "has1", "1")) && setequal(unique(f$spec), c("m0", "m_demo", "m_sens")))
# plays: person playlists played twice as much: expected pooled share of plays of the label person
exp_plays <- function(p) (p * (1 - W$fn_rate) * 40 + (1 - p) * W$fp_rate * 20) / (p * 40 + (1 - p) * 20)
pp_ <- st$pooled %>% filter(category == "person", unit == "plays", trim == "none")
check(sprintf("A7 pooled share of plays, person, single users %.3f / sharers %.3f (planted %.3f / %.3f: played twice as much)",
              pp_$estimate[pp_$group == "single_user"], pp_$estimate[pp_$group == "several_users"], exp_plays(W$p_single), exp_plays(2 * W$p_single)),
      abs(pp_$estimate[pp_$group == "single_user"] - exp_plays(W$p_single)) < .015 &&
        abs(pp_$estimate[pp_$group == "several_users"] - exp_plays(2 * W$p_single)) < .02)
fp_ <- f %>% filter(outcome == "share_plays", base == "plays_ge1", spec == "m0", term == "users_2")
pg1 <- dm_ut[dm_ut$plays_tot >= 1, ]
check(sprintf("A8 share of plays, users with >= 1 play, m0, 2 users: ame %.4f = difference of the mean shares of plays", fp_$ame),
      eq(fp_$ame, mk_mean(pg1, "share_plays", "2") - mk_mean(pg1, "share_plays", "1")) &&
        max(f$n[f$base == "plays_ge20"]) == n_distinct(dm_ut$hashed_id[dm_ut$plays_tot >= 20]))
# at least two: per-user table against a hand count from the labels
hand2 <- W$playlists %>% filter(title != "Loved tracks") %>% group_by(hashed_id) %>% summarize(np = sum(an_person)) %>%
  right_join(W$user_groups %>% select(hashed_id, single_user), by = "hashed_id") %>% mutate(np = coalesce(np, 0L)) %>%
  group_by(single_user) %>% summarize(h1 = mean(np >= 1), h2 = mean(np >= 2))
pu <- st$per_user %>% filter(category == "person")
check(sprintf("A9 at least two person playlists: single %.4f, sharers %.4f, as counted by hand (and not the 'at least one' %.4f)",
              pu$share_users_has2[pu$group == "single_user"], pu$share_users_has2[pu$group == "several_users"], hand2$h1[hand2$single_user]),
      eq(pu$share_users_has2[pu$group == "single_user"], hand2$h2[hand2$single_user]) &&
        eq(pu$share_users_has2[pu$group == "several_users"], hand2$h2[!hand2$single_user]) &&
        eq(pu$share_users_has1[pu$group == "single_user"], hand2$h1[hand2$single_user]))
# contrasts, m0: difference of logits of the group means, exactly
k <- st$contrasts %>% filter(other == "genre", outcome == "has1", base == "all", spec == "m0", term == "users_2")
lo_ <- function(v, cat, l) qlogis(mean(dm_ut[[v]][dm_ut$category == cat & dm_ut$users_f == l]))
hand_dlor <- (lo_("has1", "person", "2") - lo_("has1", "person", "1")) - (lo_("has1", "genre", "2") - lo_("has1", "genre", "1"))
check(sprintf("A10 contrast person against genre, m0, 2 users: dlor %.4f = difference of logits of the shares (%.4f); interval above 0",
              k$estimate[k$measure == "diff_log_odds_ratio"], hand_dlor),
      eq(k$estimate[k$measure == "diff_log_odds_ratio"], hand_dlor) && k$lo[k$measure == "diff_log_odds_ratio"] > 0 &&
        all(c("has1", "share_pl", "share_plays") %in% st$contrasts$outcome) && all(c("m0", "m_demo") %in% st$contrasts$spec))
thr <- quantile(d_ut$plays_tot[d_ut$category == "genre" & d_ut$plays_tot > 0], .99)
check(sprintf("A11 trim of the top 1%% by plays: %d users above %.0f plays left out, plays only", st$params$n_users_trimmed, thr),
      st$params$n_users_trimmed == sum(d_ut$plays_tot[d_ut$category == "genre"] > thr) &&
        !any(st$pooled$trim == "top1pct" & st$pooled$unit == "playlists") && any(st$pooled$trim == "top1pct" & st$pooled$unit == "plays"))
# excess share against the closed form on W
lab_pl <- W$playlists %>% filter(title != "Loved tracks") %>% inner_join(W$user_groups, by = "hashed_id")
P <- sum(lab_pl$an_person); N <- nrow(lab_pl); rs <- mean(lab_pl$an_person[lab_pl$single_user])
ex <- st$excess %>% filter(category == "person", unit == "playlists", trim == "none")
check(sprintf("A12 excess share %.4f = (P - r_single N) / P and count share %.4f = P_several / P", ex$estimate[1], ex$estimate[2]),
      eq(ex$estimate[ex$measure == "excess_share"], (P - rs * N) / P) &&
        eq(ex$estimate[ex$measure == "count_share_several_users"], sum(lab_pl$an_person[!lab_pl$single_user]) / P))
emx <- st$excess_model %>% filter(category == "person", unit == "playlists", spec == "m0")
mk1 <- mk %>% filter(category == "person")
hand_em <- (sum(mk1$n_type[mk1$sharing == "several_users"]) - sum(mk1$n_pl[mk1$sharing == "several_users"]) * mean(mk1$share_pl[mk1$users_f == "1"])) / sum(mk1$n_type)
check(sprintf("A12b excess share on m0 %.4f = closed form %.4f; m_demo present with an interval", emx$estimate, hand_em),
      eq(emx$estimate, hand_em) && any(st$excess_model$spec == "m_demo" & is.finite(st$excess_model$lo)))
check("A13 cells: shares not shown under 20, counts kept",
      all(is.na(st$cells$share_users_with_person[st$cells$n_users < 20])) &&
        all(!is.na(st$cells$share_users_with_person[st$cells$n_users >= 20])) && all(!is.na(st$cells$n_users)))
po <- sharing_pay_offer(d_ut, min_cell = 100)
check("A14 pay_offer: each flag matches what was blanked (users / makers / plays)",
      any(po$suppressed_users) && all(is.na(po$share_users_with) == po$suppressed_users) &&
        all(is.na(po$share_makers_with) == po$suppressed_makers) && all(is.na(po$share_playlists) == po$suppressed_makers) &&
        all(is.na(po$share_plays) == po$suppressed_plays) && !all(po$suppressed_plays))

# interaction: planted (sharers living with others have more person playlists, not those living alone) and none
mk_types <- function(cv, has_person){
  tidyr::expand_grid(cv, category = type_order) %>%
    mutate(has1 = ifelse(category == "person", has_person[match(hashed_id, cv$hashed_id)], rbinom(n(), 1, .3)))
}
cvi <- mk_cov(4000, 11)
set.seed(12); hp <- rbinom(4000, 1, ifelse(cvi$users_f != "1" & cvi$household != "1", .5, .1))
it1 <- quiet(sharing_interaction(mk_types(cvi, hp))) %>% filter(category == "person")
set.seed(13); hp0 <- rbinom(4000, 1, ifelse(cvi$users_f != "1", .3, .1))
it0 <- quiet(sharing_interaction(mk_types(cvi, hp0))) %>% filter(category == "person")
check(sprintf("A15 interaction users x household: planted p %.1e < 1e-6, none planted p %.2f > 0.001", it1$p_value, it0$p_value),
      it1$p_value < 1e-6 && it0$p_value > .001 && it1$df == 12)

# HC1 against a hand formula on a saturated model (two groups: the unequal-variance two-sample form)
set.seed(14)
hc <- tibble(users_f = factor(rep(c("1", "2"), c(300, 200)), levels = c("1", "2", "3", "more than 3"))) %>%
  mutate(y = ifelse(users_f == "1", runif(n())^2, runif(n())))
fhc <- sharing_fit_outcome(hc, "y", "test", list(m0 = ~ users_f))
pg <- tapply(hc$y, as.character(hc$users_f), mean); s2 <- tapply(hc$y, as.character(hc$users_f), function(v) mean((v - mean(v))^2))
ng <- table(as.character(hc$users_f)); cc <- 500 / 498
se_b <- sqrt(cc * sum(s2 / (ng * (pg * (1 - pg))^2))); se_a <- sqrt(cc * sum(s2 / ng))
check(sprintf("A16 HC1 on a saturated fractional logit: se %.5f (hand %.5f), ame se %.5f (hand, unequal variances, %.5f)", fhc$se, se_b, fhc$ame_se, se_a),
      eq(fhc$se, se_b, 1e-7) && eq(fhc$ame_se, se_a, 1e-7) && eq(fhc$ame, pg[["2"]] - pg[["1"]]))
# planted household confounder: person playlists follow household size only, sharers live in bigger households
cvc <- mk_cov(8000, 15)
set.seed(16)
hn <- sample(1:5, 8000, TRUE); cvc$household <- factor(c("1", "2", "3", "4", "5+")[hn], levels = c("1", "2", "3", "4", "5+"))
sev <- runif(8000) < plogis(-2 + .7 * (hn - 1))
cvc$users_f <- factor(ifelse(sev, sample(c("2", "3", "more than 3"), 8000, TRUE), "1"), levels = c("1", "2", "3", "more than 3"))
cvc$sharing <- ifelse(sev, "several_users", "single_user")
cvc$has1 <- rbinom(8000, 1, plogis(-2.5 + .6 * (hn - 1)))
fcf <- quiet(sharing_fit_outcome(cvc, "has1", "all")) %>% filter(term == "users_2")
a0 <- fcf$ame[fcf$spec == "m0"]; ad <- fcf$ame[fcf$spec == "m_demo"]
check(sprintf("A17 planted household confounder: m0 ame %.3f >= 0.05, m_demo ame %.3f within 0.02 of the true 0", a0, ad),
      a0 >= .05 && abs(ad) < .02)

# Edge cases
st2 <- quiet(analyse_sharing_types(W$playlists, W$users, W$user_groups %>% mutate(account_users = replace(account_users, account_users == "3", NA)),
                                   W$survey, W$played_own, B = 20, B_contrast = 5))
check("A18 a level with no user (3): runs, no users_3 term", !is.null(st2) && !any(st2$fits$term == "users_3") &&
        !any(grepl("users_3", st2$pooled$group)))
st3 <- quiet(analyse_sharing_types(W$playlists, W$users, W$user_groups, W$survey, played_own = NULL, B = 20, B_contrast = 5))
check("A19 no own-playlist play at all: runs, no plays model, plays shares NA (not NaN)",
      !is.null(st3) && !any(grepl("plays", st3$fits$base)) && all(is.na(st3$pooled$estimate[st3$pooled$unit == "plays"])) &&
        !any(is.nan(st3$pooled$estimate)))
check("A20 a sample without sharers (non-sharers) gives NULL",
      is.null(quiet(analyse_sharing_types(W$playlists, W$users, W$user_groups %>% filter(single_user), W$survey, W$played_own))))
cv1 <- mk_cov(300, 17); cv1$y <- rbinom(300, 1, .3)
check("A20b guards: one level only, or no level 1, gives no model (no error)",
      is.null(quiet(sharing_fit_outcome(cv1 %>% filter(users_f == "1"), "y", "t"))) &&
        is.null(quiet(sharing_fit_outcome(cv1 %>% filter(users_f != "1"), "y", "t"))) &&
        NROW(quiet(sharing_contrasts(mk_types(cv1 %>% filter(users_f == "1"), rep(1, 300)) %>% mutate(maker = TRUE, plays_tot = 0, share_pl = has1, share_plays = has1), 5, 1))) == 0)
cv1$z <- as.numeric(cv1$users_f == "3")
fal <- quiet(sharing_fit_outcome(cv1, "y", "t", list(m = ~ z + users_f)))
check("A20c an aliased declared-users coefficient gives NA (estimate and average difference), never 0",
      nrow(fal) == 3 && is.na(fal$estimate[fal$term == "users_3"]) && is.na(fal$ame[fal$term == "users_3"]) && !is.na(fal$ame[fal$term == "users_2"]))
cv2 <- cv1; cv2$y[cv2$users_f == "2"] <- 1
check("A20d separation (every user at 2 users has the outcome): the fit fails, no row; n <= columns gives NULL",
      NROW(quiet(sharing_fit_outcome(cv2, "y", "t", list(m0 = ~ users_f)))) == 0 &&
        is.null(fit_logit_robust(model.matrix(~ users_f, cv1[1:3, ]), c(0, 1, 0))))
cv3 <- cv1; cv3$age[5] <- NA
check("A20e a missing covariate stops with a clear message (no row dropped silently)",
      grepl("missing values in age", tryCatch({ sharing_design(cv3, sharing_specs$m_demo, c("1", "2", "3", "more than 3")); "" },
                                              error = function(e) conditionMessage(e))))
# failed draws: 1 user of 40 at 3 users has a person playlist: many draws have none (logit -Inf): counted, interval NA
cv4 <- mk_cov(400, 18) %>% mutate(users_f = factor(c(rep("1", 300), rep("2", 60), rep("3", 40)), levels = c("1", "2", "3", "more than 3")),
                                  sharing = ifelse(users_f == "1", "single_user", "several_users"))
hp4 <- c(rbinom(300, 1, .3), rbinom(60, 1, .3), c(1, rep(0, 39)))
k4 <- quiet(sharing_contrasts(mk_types(cv4, hp4) %>% mutate(maker = TRUE, plays_tot = 0, share_pl = has1, share_plays = has1), 40, 3,
                              specs = sharing_specs["m0"])) %>% filter(term == "users_3", measure == "diff_log_odds_ratio", outcome == "has1")
check(sprintf("A20f contrasts: failed draws counted (%d of 40) and the interval NA above 5%%", k4$n_failed[1]),
      all(k4$n_failed > 2) && all(is.na(k4$lo)) && all(is.finite(k4$estimate)))
# blank_household1: everyone living alone has a blank: the collinear column is dropped, the model runs
cv5 <- mk_cov(600, 19) %>% mutate(kids_cat = factor(ifelse(household == "1", "blank_household1", as.character(kids_cat)), levels = sharing_kids_levels))
ds5 <- quiet(sharing_design(cv5, sharing_specs$m_demo, c("1", "2", "3", "more than 3")))
check("A20g blank_household1 = household 1: its column is dropped (and the empty level 3+), the declared-users columns kept",
      setequal(ds5$dropped, c("kids_catblank_household1", "kids_cat3+")) && all(paste0("users_f", c("2", "3", "more than 3")) %in% colnames(ds5$X)))
sv <- tibble(hashed_id = paste0("s", 1:100), E_nPeople_household = "2", E_nKids_household = "0", E_marital_situation = "Célibataire",
             E_birth_year = c("0", "9999", "abc", "", as.character(sample(1950:2000, 96, TRUE))))
svv <- quiet(sharing_survey_vars(sv))
# children question: routed blanks (living alone; two people living as a couple) are no child, other blanks stay blank
sk <- tibble(hashed_id = paste0("k", 1:6), E_nPeople_household = c("1", "2", "2", "2", "3", "3"), E_nKids_household = c("", "", "", "", "", "2"),
             E_marital_situation = c("Célibataire", "En couple, sous le même toit", "Ne souhaite pas répondre", "", "En couple, sous le même toit", "Célibataire"),
             E_birth_year = "1980")
skv <- quiet(sharing_demo_vars(sk))
check("A20k children: blank is 0 when living alone or two living as a couple, blank otherwise; kids_missing follows",
      identical(as.character(skv$kids_cat), c("0", "0", "blank", "blank", "blank", "2")) &&
        identical(skv$kids_missing, c(FALSE, FALSE, TRUE, TRUE, TRUE, FALSE)))
check("A20h birth year outside 1920-2010 or not a number: age NA; a blank stays NA; over 5% such stops",
      sum(is.na(svv$age)) == 4 && all(!is.na(svv$age[5:100])) &&
        inherits(tryCatch(quiet(sharing_survey_vars(mutate(sv, E_birth_year = c(rep("1800", 10), E_birth_year[11:100])))), error = function(e) e), "error"))

# Excess share, closed form on five made-up users (P = 9, N = 34, r_single = 3 / 20)
tiny <- tibble(hashed_id = paste0("t", 1:5), users_f = factor(c("1", "1", "2", "3", "more than 3"), levels = c("1", "2", "3", "more than 3")),
               n_pl = c(10, 10, 5, 5, 4), np = c(1, 2, 3, 1, 2), plays_tot = c(100, 50, 20, 0, 30), pp = c(10, 0, 10, 0, 15)) %>%
  mutate(sharing = ifelse(users_f == "1", "single_user", "several_users"))
td_ <- tidyr::expand_grid(tiny, category = type_order) %>%
  mutate(n_type = ifelse(category == "person", np, 0), plays_type = ifelse(category == "person", pp, 0))
tp_ <- quiet(sharing_pooled(td_, 30, 1))
exs <- tp_$excess %>% filter(category == "person", unit == "playlists")
exp_pl <- tp_$excess %>% filter(category == "person", unit == "plays", trim == "none")
exe <- tp_$excess %>% filter(category == "event", unit == "playlists")
check(sprintf("A21 excess share on five users %.5f = (9 - 3/20 x 34) / 9; plays %.5f = (35 - 10/150 x 200) / 35; a type without playlist NA, not NaN",
              exs$estimate[exs$measure == "excess_share"], exp_pl$estimate[exp_pl$measure == "excess_share"]),
      eq(exs$estimate[exs$measure == "excess_share"], (9 - 3 / 20 * 34) / 9) && eq(exs$estimate[exs$measure == "count_share_several_users"], 6 / 9) &&
        eq(exp_pl$estimate[exp_pl$measure == "excess_share"], (35 - 10 / 150 * 200) / 35) &&
        all(is.na(exe$estimate)) && !any(is.nan(exe$estimate)) && all(exe$B_used == 0))

# Part A: hand codes (T2) ------
# Simple random sample of 700 labelled own playlists, hand code = the truth; 40 titles each coded once for two
# drawn playlists, one of a single user and one of a sharer (a title drawn in both groups). The pairs are first
# made of playlists that the classifier gets wrong in the same way (false `person`) in the two groups: the errors
# of a title drawn in both groups cancel in the difference, which the clustered variance sees.
set.seed(2)
lab_pl <- W$truth %>% left_join(W$playlists %>% select(playlist_id, an_person), by = "playlist_id")
drawn <- lab_pl[sample(nrow(lab_pl), 700), ]
fp_s <- which(drawn$single & drawn$an_person == 1 & drawn$person == 0)
fp_m <- which(!drawn$single & drawn$an_person == 1 & drawn$person == 0)
k_fp <- min(length(fp_s), length(fp_m))
ok_s <- setdiff(which(drawn$single & drawn$an_person == drawn$person), fp_s)
ok_m <- setdiff(which(!drawn$single & drawn$an_person == drawn$person), fp_m)
pairs_s <- c(fp_s[seq_len(k_fp)], ok_s[seq_len(40 - k_fp)]); pairs_m <- c(fp_m[seq_len(k_fp)], ok_m[seq_len(40 - k_fp)])
title_id <- paste0("personal:", seq_len(nrow(drawn)))
title_id[pairs_m] <- title_id[pairs_s]
mk_gold <- function(dr, tid, sheet = "personal") tibble(sheet = sheet, stratum = "personal", sample_id = paste0(sheet, seq_len(nrow(dr))), title_id = tid,
                                                         playlist_id = dr$playlist_id, pi = NA_real_, coded = TRUE) %>%
  bind_cols(dr %>% select(all_of(annotation_categories)) %>% rename_with(~ paste0("gold_", .x)) %>% mutate(across(everything(), as.integer)))
gold <- mk_gold(drawn, title_id)
true_share <- W$truth %>% group_by(single) %>% summarize(p = mean(person))
prod_input <- file.path(wd, "prod_input.csv")
write_csv(tibble(playlist_id = W$truth$playlist_id, stratum = "personal"), prod_input)
prod_labels <- W$playlists %>% filter(title != "Loved tracks") %>% select(playlist_id, starts_with("an_"))
pp <- list(own = W$played_own, other = tibble(pid = "777777", n_plays = 1))   # one played-from playlist of another user
dsl1 <- quiet(dsl_sharing_difference(W$playlists, gold, W$user_groups, pp, prod_input, prod_labels, character(0)))
r <- dsl1$shares %>% filter(unit == "playlists", outcome == "person")
check(sprintf("A22 DSL person share, single users %.3f (truth %.3f), sharers %.3f (truth %.3f)", r$dsl_single, true_share$p[true_share$single],
              r$dsl_several, true_share$p[!true_share$single]),
      abs(r$dsl_single - true_share$p[true_share$single]) < .02 && abs(r$dsl_several - true_share$p[!true_share$single]) < .025)
check(sprintf("A23 DSL difference %.3f (truth %.3f), interval narrower than 0.05", r$diff, diff(rev(true_share$p))),
      abs(r$diff - diff(rev(true_share$p))) < .025 && r$hi - r$lo < .05 && r$lo < r$diff)
check(sprintf("A24 clustered by title (%d clusters for 700 playlists): se %.5f below the unclustered %.5f (errors shared across groups cancel)",
              r$n_clusters, r$se_diff, r$se_diff_unclustered), r$n_clusters == 660 && k_fp > 0 && r$se_diff < r$se_diff_unclustered)
# the other direction: titles repeated WITHIN the single users, with the same error, raise the error
ds_ <- which(drawn$single)
es_ <- (drawn$person - drawn$an_person)[ds_]
tid2 <- paste0("personal:", seq_len(nrow(drawn)))
for(v in c(-1, 0, 1)){ j <- ds_[es_ == v]; j <- j[seq_len(2 * floor(length(j) / 2))]
  if(length(j)) tid2[j[c(FALSE, TRUE)]] <- tid2[j[c(TRUE, FALSE)]] }
r_w <- quiet(dsl_sharing_difference(W$playlists, mk_gold(drawn, tid2), W$user_groups, pp, prod_input, prod_labels, character(0)))$shares %>%
  filter(unit == "playlists", outcome == "person")
check(sprintf("A25 titles repeated within one group (same error): clustered se %.5f above the unclustered %.5f", r_w$se_diff, r_w$se_diff_unclustered),
      r_w$se_diff > r_w$se_diff_unclustered * 1.1)
u <- rnorm(50)
check("A25b srs_cluster_var with one unit per cluster is the usual (1 - k/N) k s^2",
      isTRUE(all.equal(srs_cluster_var(u, seq_along(u), 50, 1000), (1 - 50 / 1000) * 50 * var(u))))
# post-stratified domains: on a sheet that over-draws single users (500 against 150), with contested codes,
# each group's estimate is dsl_playlist_shares() on that group's playlists
set.seed(7)
ub <- bind_rows(lab_pl %>% filter(single) %>% slice_sample(n = 500), lab_pl %>% filter(!single) %>% slice_sample(n = 150))
gub <- mk_gold(ub, paste0("personal:", seq_len(nrow(ub))))
gub$gold_person[sample(nrow(gub), 30)] <- NA
rub <- quiet(dsl_sharing_difference(W$playlists, gub, W$user_groups, pp, prod_input, prod_labels, character(0)))$shares %>% filter(unit == "playlists")
single_ids <- W$user_groups$hashed_id[W$user_groups$single_user]
ps_s <- quiet(dsl_playlist_shares(W$playlists %>% filter(hashed_id %in% single_ids), gub, sheets = "personal"))
ps_m <- quiet(dsl_playlist_shares(W$playlists %>% filter(!hashed_id %in% single_ids), gub, sheets = "personal"))
cmp <- function(o) c(rub$dsl_single[rub$outcome == o] - ps_s$share_dsl[ps_s$outcome == o],
                     rub$dsl_several[rub$outcome == o] - ps_m$share_dsl[ps_m$outcome == o])
check(sprintf("A26 unbalanced sheet: dsl_single %.5f and dsl_several %.5f equal dsl_playlist_shares() on each group (person, contested codes; genre; a family)",
              rub$dsl_single[rub$outcome == "person"], rub$dsl_several[rub$outcome == "person"]),
      all(abs(c(cmp("person"), cmp("genre"), cmp("(family) User-centered"))) < 1e-10))
# excess share on hand codes: the uncorrected one is the raw pooled excess share
check(sprintf("A26b excess share on hand codes %.3f (truth %.3f; labels %.4f = pooled raw %.4f)", r$dsl_excess,
              1 - true_share$p[true_share$single] / mean(W$truth$person), r$pred_excess, ex$estimate[ex$measure == "excess_share"]),
      eq(r$pred_excess, ex$estimate[ex$measure == "excess_share"]) && abs(r$dsl_excess - (1 - true_share$p[true_share$single] / mean(W$truth$person))) < .08 &&
        is.finite(r$se_excess) && r$se_excess > 0)
check("A27 plays without own_ns / own_sh: NA with a message and a sheets column, no fallback on personal",
      all(is.na(dsl1$shares$diff[dsl1$shares$unit == "plays"])) && all(grepl("no fallback", dsl1$shares$note[dsl1$shares$unit == "plays"])) &&
        all(dsl1$shares$sheets[dsl1$shares$unit == "plays"] == "own_ns + own_sh"))
# own_ns / own_sh: frames of the two groups, draws proportional to plays (250 and 150), pi stored
set.seed(3)
own_pop <- W$played_own %>% filter(!is_fav) %>% group_by(playlist_id = pid) %>% summarize(w = sum(n_plays), .groups = "drop") %>%
  inner_join(W$truth %>% select(playlist_id, single, person), by = "playlist_id")
frame <- own_pop %>% mutate(sheet = ifelse(single, "own_ns", "own_sh"))
frame_file <- file.path(wd, "frame_round3.csv"); write_csv(frame %>% select(sheet, playlist_id), frame_file)
draw3 <- function(sizes, coded_share = c(own_ns = 1, own_sh = 1)) purrr::map_dfr(names(sizes), function(sh){
  fr <- frame %>% filter(sheet == sh)
  pi <- dsl_inclusion(fr$w, sizes[[sh]]); i <- sample.int(nrow(fr), sizes[[sh]], prob = fr$w)
  x <- W$truth[match(fr$playlist_id[i], W$truth$playlist_id), ]
  g <- tibble(sheet = sh, stratum = "personal", sample_id = paste0(sh, seq_along(i)), title_id = paste0(sh, ":", seq_along(i)),
              playlist_id = fr$playlist_id[i], pi = pi[i], coded = seq_along(i) <= round(coded_share[[sh]] * length(i))) %>%
    bind_cols(x %>% select(all_of(annotation_categories)) %>% rename_with(~ paste0("gold_", .x)) %>% mutate(across(everything(), as.integer)))
  g %>% mutate(across(starts_with("gold_"), ~ ifelse(coded, .x, NA_integer_)))
})
g3 <- draw3(c(own_ns = 250, own_sh = 150))
dsl2 <- quiet(dsl_sharing_difference(W$playlists, bind_rows(gold, g3), W$user_groups, pp, prod_input, prod_labels, frame_file))
r2 <- dsl2$shares %>% filter(unit == "plays", outcome == "person")
tp <- own_pop %>% group_by(single) %>% summarize(s = sum(w * person) / sum(w))
td <- tp$s[!tp$single] - tp$s[tp$single]
check(sprintf("A28 plays, own_ns and own_sh coded: difference %.3f, truth %.3f (within 0.04), no playlist dropped", r2$diff, td),
      !is.na(r2$diff) && abs(r2$diff - td) < .04 && dsl2$plays_check$n_mismatch == 0 && dsl2$plays_check$n_no_frame == 0 && r2$note == "")
# 20% of the sharers without an answer: own_sh restricted to the owners with an answer (domain)
set.seed(6)
ug_na <- W$user_groups %>% mutate(account_users = replace(account_users, !single_user & runif(n()) < .2, NA))
dsl3 <- quiet(dsl_sharing_difference(W$playlists, bind_rows(gold, g3), ug_na, pp, prod_input, prod_labels, frame_file))
r3 <- dsl3$shares %>% filter(unit == "plays", outcome == "person")
ans <- W$truth$playlist_id[W$truth$hashed_id %in% ug_na$hashed_id[!is.na(ug_na$account_users)]]
tp3 <- own_pop %>% filter(playlist_id %in% ans) %>% group_by(single) %>% summarize(s = sum(w * person) / sum(w))
td3 <- tp3$s[!tp3$single] - tp3$s[tp3$single]
check(sprintf("A29 plays, sharers without an answer left out of own_sh (domain): difference %.3f, truth %.3f", r3$diff, td3),
      !is.na(r3$diff) && abs(r3$diff - td3) < .04 && r3$n_gold_several < r2$n_gold_several)
# frame present, own_sh not coded at all: no test on plays
dsl4 <- quiet(dsl_sharing_difference(W$playlists, bind_rows(gold, g3 %>% filter(sheet == "own_ns")), W$user_groups, pp, prod_input, prod_labels, frame_file))
check("A30 frame present but own_sh not coded: plays NA with the note, sheets named",
      all(is.na(dsl4$shares$diff[dsl4$shares$unit == "plays"])) && all(grepl("not both coded", dsl4$shares$note[dsl4$shares$unit == "plays"])) &&
        all(dsl4$shares$sheets[dsl4$shares$unit == "plays"] == "own_ns + own_sh"))
# own_sh coded in part (60%): estimate with the note; one coded playlist only: no variance, NA
set.seed(8); g3p <- draw3(c(own_ns = 250, own_sh = 150), c(own_ns = 1, own_sh = .6))
dsl5 <- quiet(dsl_sharing_difference(W$playlists, bind_rows(gold, g3p), W$user_groups, pp, prod_input, prod_labels, frame_file))
r5 <- dsl5$shares %>% filter(unit == "plays", outcome == "person")
set.seed(9); g3o <- draw3(c(own_ns = 250, own_sh = 150), c(own_ns = 1, own_sh = 1 / 150))
dsl6 <- quiet(dsl_sharing_difference(W$playlists, bind_rows(gold, g3o), W$user_groups, pp, prod_input, prod_labels, frame_file))
r6 <- dsl6$shares %>% filter(unit == "plays", outcome == "person")
check(sprintf("A31 own_sh coded in part: difference %.3f with the note; one coded playlist (weight_corrected < 1): NA with the note", r5$diff),
      !is.na(r5$diff) && grepl("coded in part", r5$note) && is.na(r6$diff) && is.na(r6$dsl_several) && grepl("not corrected in full", r6$note))
# playlists in the wrong frame for their owner's group, and playlists absent from the frame: dropped and counted
set.seed(10)
mv <- sample(frame$playlist_id[frame$sheet == "own_ns"], 5); gone <- sample(frame$playlist_id[frame$sheet == "own_sh"], 7)
frame_bad <- file.path(wd, "frame_round3_bad.csv")
write_csv(frame %>% filter(!playlist_id %in% gone) %>% mutate(sheet = ifelse(playlist_id %in% mv, "own_sh", sheet)) %>% select(sheet, playlist_id), frame_bad)
dsl7 <- quiet(dsl_sharing_difference(W$playlists, bind_rows(gold, g3), W$user_groups, pp, prod_input, prod_labels, frame_bad))
check(sprintf("A32 own playlists in the other group's sheet (%d) and absent from the frame (%d): dropped and counted",
              dsl7$plays_check$n_mismatch, dsl7$plays_check$n_no_frame),
      dsl7$plays_check$n_mismatch == 5 && dsl7$plays_check$n_no_frame == 7 &&
        all(dsl7$shares$n_plays_mismatch[dsl7$shares$unit == "plays"] == 5))
# confusion counts: only the sample's own sheets (a sheet of another sample, personal_ctl, holds the same playlists)
gold_multi <- bind_rows(gold, gold %>% mutate(sheet = "personal_ctl", gold_person = 1L))
cf_all <- quiet(count_sharing_confusion(W$playlists, gold_multi, W$user_groups, sheets = c("personal", "own_ns", "own_sh")))
cf <- cf_all %>% filter(category == "person", sharing == "all")
check(sprintf("A33 confusion counts: false-positive rate of person %.3f (planted %.3f); other samples' sheets left out", cf$fp / (cf$fp + cf$tn), W$fp_rate),
      abs(cf$fp / (cf$fp + cf$tn) - W$fp_rate) < .015 && !"personal_ctl" %in% cf_all$sheet && nrow(cf) == 1)
ps <- quiet(simulate_type_prevalence_by_group(W$playlists, gold, W$user_groups, sheets = "personal", B = 30))
hp_ <- W$playlists %>% filter(title != "Loved tracks") %>% group_by(hashed_id) %>% summarize(h = any(an_person == 1)) %>%
  inner_join(W$user_groups, by = "hashed_id") %>% group_by(single_user) %>% summarize(h = mean(h))
pso <- ps$by_type %>% filter(category == "person")
check(sprintf("A34 'at least one' under classifier error, by group: observed share of makers %.4f / %.4f as counted by hand",
              pso$share_users[pso$group == "single_user"], pso$share_users[pso$group == "several_users"]),
      eq(pso$share_users[pso$group == "single_user"], hp_$h[hp_$single_user]) && eq(pso$share_users[pso$group == "several_users"], hp_$h[!hp_$single_user]))
check("A34b 'at least one' by group with no hand-coded playlist: empty table, no error",
      nrow(quiet(simulate_type_prevalence_by_group(W$playlists, gold %>% filter(FALSE), W$user_groups, B = 5))$by_type) == 0)

# build_dsl_gold(): this version (title_id) against the one of the pinned commit ccd8bca, made-up sheets
fin_dir <- file.path(wd, "gold"); dir.create(fin_dir)
mk_codes <- function(n) as_tibble(setNames(replicate(length(annotation_categories), sample(0:1, n, TRUE), simplify = FALSE), annotation_categories))
write_csv(bind_cols(tibble(title = c("made-up a", "made-up b", "made-up c"), sample_ids = c("p1 p2", "p3", "p4")), mk_codes(3)),
          file.path(fin_dir, "validation_personal_coder1_final.csv"))
write_csv(bind_cols(tibble(title = c("made-up d", "made-up e"), sample_ids = c("n1", "n2")), mk_codes(2)),
          file.path(fin_dir, "validation_own_ns_coder1_final.csv"))
write_csv(tibble(sample_id = c("p1", "p2", "p3", "p4"), playlist_id = c("11", "12", "13", "14"),
                 title = c("made-up a", "made-up a", "made-up b", "made-up c")), file.path(fin_dir, "sample1.csv"))
write_csv(tibble(sample_id = c("n1", "n2", "n3"), playlist_id = c("21", "22", "23"), title = c("made-up d", "made-up e", "made-up f"),
                 pi = c(.1, .2, .3), sheet = "own_ns"), file.path(fin_dir, "sample3.csv"))
made_up_titles <- c(made_up_titles, paste("made-up", letters[1:6]))
pinned <- "ccd8bca"
show_old <- function(path, dest){
  st_ <- suppressWarnings(system2("git", c("-C", repo, "show", paste0(pinned, ":", path)), stdout = dest, stderr = FALSE))
  identical(as.integer(st_), 0L) && file.exists(dest) && file.size(dest) > 0
}
old_env <- new.env(parent = globalenv())
old_src <- file.path(wd, "annotation_dsl_pinned.R")
if(show_old("R/annotation_dsl.R", old_src)){
  sys.source(old_src, envir = old_env)
  ff <- list.files(fin_dir, "final", full.names = TRUE); sf <- file.path(fin_dir, c("sample1.csv", "sample3.csv"))
  g_new <- quiet(build_dsl_gold(ff, sf)); g_old <- quiet(old_env$build_dsl_gold(ff, sf))
  check(paste0("A35 build_dsl_gold: same rows and columns as at commit ", pinned, ", plus title_id"),
        identical(as.data.frame(select(g_new, -title_id)), as.data.frame(select(g_old, -any_of("title_id")))) &&
          g_new$title_id[g_new$sample_id == "p1"] == g_new$title_id[g_new$sample_id == "p2"] &&
          n_distinct(g_new$title_id) == nrow(g_new) - 1)
} else skip("A35 build_dsl_gold against the pinned commit", paste("git object", pinned, "not available"))
check("A36 dsl_playlist_shares unchanged by the title_id column",
      isTRUE(all.equal(quiet(dsl_playlist_shares(W$playlists, gold)), quiet(dsl_playlist_shares(W$playlists, select(gold, -title_id))))))

# T4-light and T5 on made-up files with known values ------
# Account S (single user): person P {1,2,3,4}; others O1 {1,2,5,6}, O2 {5,6,7,8}, O3 {5,9}. Song Jaccard: P-O1 1/3, the other
# person-other pairs 0; O1-O2 1/3, O1-O3 1/5, O2-O3 1/5: mean person-other 1/9, other-other 11/45, difference -2/15.
# Genres: P kids 10, O1 kids 5 pop 5, O2 pop 10, O3 pop 3 (under 10 songs with a genre: left out): person-other
# (0.5 + 0) / 2, other-other 0.5, difference -0.25. Account M (sharer): P {101,102}, O1 {101,103}, O2 {104}: 1/6, 0.
# Likes of S: songs 1 and 2 in the favourites, song 3 liked once and unliked.
cpl <- tibble(hashed_id = c(rep("S", 4), rep("M", 3)), playlist_id = as.character(c(501:504, 601:603)),
              title = paste("made-up content", 1:7), an_person = c(1L, 0L, 0L, 0L, 1L, 0L, 0L)) %>%
  mutate(an_genre = 0L, an_artist = 0L, an_period = 0L, an_moment = 0L, an_mood = 0L, an_top = 0L, an_context = 0L, an_event = 0L)
songs_of <- list("501" = 1:4, "502" = c(1, 2, 5, 6), "503" = 5:8, "504" = c(5, 9), "601" = c(101, 102), "602" = c(101, 103), "603" = 104)
mem_dir <- file.path(wd, "membership"); dir.create(mem_dir)
arrow::write_parquet(purrr::imap_dfr(songs_of, ~ tibble(pid = .y, song_id = bit64::as.integer64(.x))) %>%
                       mutate(hashed_id = cpl$hashed_id[match(pid, cpl$playlist_id)], is_fav = FALSE), file.path(mem_dir, "m.parquet"))
gen_dir <- file.path(wd, "genres"); dir.create(gen_dir)
arrow::write_parquet(tibble(playlist_id = c("501", "502", "502", "503", "504"), genre_def = "main", genre = c("kids", "kids", "pop", "pop", "pop"),
                            n = c(10L, 5L, 5L, 10L, 3L)), file.path(gen_dir, "playlist_genre_counts.parquet"))
lk_dir <- file.path(wd, "likes"); dir.create(lk_dir)
arrow::write_parquet(tibble(hashed_id = "S", song_id = bit64::as.integer64(3), in_fav = FALSE), file.path(lk_dir, "l.parquet"))
cug <- tibble(hashed_id = c("S", "M"), account_users = factor(c("1", "2"), levels = c("1", "2", "3", "more than 3"), ordered = TRUE), single_user = c(TRUE, FALSE))
cfav <- tibble(hashed_id = "S", item_type = "song", item_id = c("1", "2"))
sc <- quiet(summarise_sharing_content(cpl, cug, mem_dir, cfav, lk_dir, genre_counts_dir = gen_dir, genre_min_tracks = 10L, B = 10))
gv <- function(o, v, g) sc$within$estimate[sc$within$overlap == o & sc$within$value == v & sc$within$group == g]
lk <- sc$liked %>% filter(group == "single_user")
check(sprintf("A37 song overlap: S person-other %.4f (1/9), other-other %.4f (11/45), difference %.4f (-2/15); M person-other %.4f (1/6)",
              gv("songs_jaccard", "mean_person_other", "single_user"), gv("songs_jaccard", "mean_other_other", "single_user"),
              gv("songs_jaccard", "diff", "single_user"), gv("songs_jaccard", "mean_person_other", "several_users")),
      eq(gv("songs_jaccard", "mean_person_other", "single_user"), 1 / 9) && eq(gv("songs_jaccard", "mean_other_other", "single_user"), 11 / 45) &&
        eq(gv("songs_jaccard", "diff", "single_user"), -2 / 15) && eq(gv("songs_jaccard", "mean_person_other", "several_users"), 1 / 6))
check(sprintf("A38 genre overlap (playlists with >= 10 genred songs): difference %.3f (-0.25)", gv("genres_overlap", "diff", "single_user")),
      eq(gv("genres_overlap", "diff", "single_user"), -.25) && eq(gv("genres_overlap", "mean_other_other", "single_user"), .5))
check(sprintf("A39 liked share with a like file: person %.2f liked, %.2f unliked; all playlists pooled %.4f (4/14)",
              lk$mean_share_liked[lk$category == "person"], lk$mean_share_unliked[lk$category == "person"], lk$pooled_share_liked[lk$category == "(all)"]),
      eq(lk$mean_share_liked[lk$category == "person"], .5) && eq(lk$mean_share_unliked[lk$category == "person"], .25) &&
        eq(lk$pooled_share_liked[lk$category == "(all)"], 4 / 14) && eq(lk$mean_share_liked[lk$category == "(all)"], .25))
sc0 <- quiet(summarise_sharing_content(cpl %>% mutate(an_person = 0L), cug, mem_dir, cfav, NULL, B = 5))
check("A40 content with no eligible account: empty table, no error", nrow(sc0$within) == 0 && "overlap" %in% names(sc0$within))
# T5: control 40 users (20 with one person playlist of 2) and 25 respondents who are also in the control sample
# (r001-r025, 10 with); respondents 40 single (10 with) and 40 sharers (30 with); 5 control users not paying (a cell
# under 20: shares not shown, count kept). Control: 30 of 65 users with person, 30 of 130 playlists.
mk_pl <- function(ids, with_person) purrr::map_dfr(seq_along(ids), function(i)
  tibble(hashed_id = ids[i], playlist_id = paste0(ids[i], c("a", "b")), title = "made-up t5", an_person = c(as.integer(with_person[i]), 0L)))
cids <- sprintf("c%03d", 1:40); rids <- sprintf("r%03d", 1:80)
presp <- mk_pl(rids, c(rep(c(TRUE, FALSE), c(10, 30)), rep(c(TRUE, FALSE), c(30, 10)))) %>% mutate(an_genre = 1L)
pctl <- bind_rows(mk_pl(cids, rep(c(TRUE, FALSE), each = 20)) %>% mutate(an_genre = 1L), presp %>% filter(hashed_id %in% rids[1:25]))
ua5 <- bind_rows(tibble(hashed_id = cids, pay_offer = c(rep(FALSE, 5), rep(TRUE, 35)), in_control = TRUE, in_respondents = FALSE),
                 tibble(hashed_id = rids, pay_offer = TRUE, in_control = c(rep(TRUE, 25), rep(FALSE, 55)), in_respondents = TRUE))
ug5 <- tibble(hashed_id = rids, account_users = factor(rep(c("1", "2"), each = 40), levels = c("1", "2", "3", "more than 3"), ordered = TRUE),
              single_user = rep(c(TRUE, FALSE), each = 40))
cs <- quiet(summarise_sharing_control_strata(pctl, presp, ua5, ug5))
sa <- cs$strata %>% filter(pay == "all", size_bin == "all") %>% mutate(group = as.character(group))
sv5 <- function(g, v) sa[[v]][sa$group == g]
np <- cs$strata %>% filter(pay == "not_paying", size_bin == "all", group == "control")
check(sprintf("A41 control strata: users with person control %.3f, respondents %.2f, single %.2f, sharers %.2f (planted 30/65 .50 .25 .75); playlists %.3f",
              sv5("control", "share_users_with_person"), sv5("respondents", "share_users_with_person"), sv5("single_user", "share_users_with_person"),
              sv5("several_users", "share_users_with_person"), sv5("control", "person_share_playlists")),
      eq(sv5("control", "share_users_with_person"), 30 / 65) && eq(sv5("respondents", "share_users_with_person"), .5) &&
        eq(sv5("single_user", "share_users_with_person"), .25) && eq(sv5("several_users", "share_users_with_person"), .75) &&
        eq(sv5("control", "person_share_playlists"), 30 / 130) && np$n_users == 5 && is.na(np$share_users_with_person) &&
        is.factor(cs$strata$size_bin) && identical(levels(cs$strata$size_bin)[1:3], c("all", "0", "1-4")))
cn <- read_csv(file.path(wd, "output", "test", "sharing_control_numbers.csv"), show_col_types = FALSE)
ov <- cs$overlap
check("A42 control strata: numbers file next to the tables; overlap with n_with_answer",
      eq(cn$value[cn$name == "sharing_control_several_users_all_share_users_with_person"], .75) && !anyDuplicated(cn$name) &&
        ov$n_users[ov$group == "respondents_in_control"] == 25 && ov$n_with_answer[ov$group == "respondents_in_control"] == 25 &&
        eq(ov$share_single_user[ov$group == "respondents_in_control"], 1))

# misc_numbers of the sharing analysis
mn <- quiet(misc_sharing_types(st, dsl5, cf_all, ps, sc))
check("A43 misc_sharing_types: no duplicated name, no empty description, no 'NA' sheet, differences named _minus_",
      !anyDuplicated(mn$name) && all(nzchar(mn$description)) && !anyNA(mn$description) && !any(grepl("DSL-corrected, NA", mn$description)) &&
        any(grepl("_minus_", mn$name)) && !any(grepl(" - ", mn$name)) && all(grepl("^Difference", mn$description[grepl("^sharing_pooled_.*_minus_", mn$name)])))
dslp <- mn %>% filter(grepl("^sharing_dsl_plays_", mn$name), !grepl("_pred$", name))
check("A44 misc: the note of a partly coded sheet is on every DSL row of plays",
      nrow(dslp) > 0 && all(grepl("coded in part", dslp$description)))
check("A45 misc: excess share worded by unit; one _n per model; odds-ratio interval and p-value; contrasts name their base",
      any(grepl("number of plays from own playlists", mn$description[grepl("^sharing_excess_plays_person$", mn$name)])) &&
        !any(grepl("number of playlists", mn$description[grepl("^sharing_excess_plays_person$", mn$name)])) &&
        all(c("sharing_fit_has1_all_m0_person_n", "sharing_fit_has1_all_m0_person_users_2_or_lo", "sharing_fit_has1_all_m0_person_users_2_p",
              "sharing_contrast_share_plays_plays_ge1_m0_person_vs_genre_users_2_dame") %in% mn$name) &&
        !any(grepl("person_users_2_n$", mn$name)) && "sharing_params_B_contrast" %in% mn$name &&
        "sharing_dsl_playlists_several_minus_single_person_se_unclustered" %in% mn$name && "sharing_liked_single_user_person_mean" %in% mn$name)
mn0 <- quiet(misc_sharing_types(within(st, { fits <- fits[0, ]; contrasts <- contrasts[0, ]; per_user <- per_user[0, ]; excess_model <- NULL }),
                                list(shares = dsl1$shares[0, ], sheet_check = dsl1$sheet_check), cf_all[0, ], list(by_type = ps$by_type[0, ]),
                                list(within = sc$within[0, ], liked = sc$liked[0, ])))
mn1 <- quiet(misc_sharing_types(st, dsl1))
check("A46 misc: empty tables give no row and no error; plays not coded give no 'NA' sheet and carry the note",
      !is.null(mn0) && !anyDuplicated(mn0$name) && !any(grepl("^sharing_fit_|^sharing_contrast_", mn0$name)) &&
        all(grepl("not both coded", mn1$description[grepl("^sharing_dsl_plays_(single|several)", mn1$name)])) &&
        !any(grepl(", NA)", mn1$description)))
# names that existed at commit ccd8bca: identical names and values from the same made-up input
old_sc <- file.path(wd, "sample_comparison_pinned.R")
if(show_old("R/analyse_sample_comparison.R", old_sc)){
  old_env2 <- new.env(parent = globalenv()); sys.source(old_sc, envir = old_env2)
  old_st <- quiet(old_env2$analyse_sharing_types(W$playlists, W$users, W$user_groups, W$survey))
  old_mn <- old_env2$misc_sharing_types(old_st)
  jn <- inner_join(old_mn, mn, by = "name")
  # m3 is left out of the comparison of values: its blank-children indicator was always FALSE at that commit (fixed 2026-12-21)
  same <- !grepl("^sharing_m3_", jn$name)
  check(sprintf("A47 the %d misc names of commit %s are all still produced, with the same values (m3 apart: indicator fixed)", nrow(old_mn), pinned),
        nrow(old_mn) > 0 && nrow(jn) == nrow(old_mn) && isTRUE(all.equal(jn$value.x[same], jn$value.y[same])) &&
          !isTRUE(all.equal(jn$value.x[!same], jn$value.y[!same])))
} else skip("A47 misc names against the pinned commit", paste("git object", pinned, "not available"))

# Part B: first names ------
# Tiny made-up INSEE file (same schema as the 2025 edition): accents, a hyphenated name, a stop-listed name, a
# kinship word above the threshold, the rare-names pseudo-entry, a name under the threshold, a two-letter name, a
# name with a space and one with an apostrophe (dropped and counted), place-name parts (denis, marie).
ins <- tribble(~sexe, ~prenom, ~periode, ~valeur,
               "2", "LÉA", "2000", 1500, "2", "LEA", "1990", 700, "2", "ZOÉ", "2010", 3000, "1", "TOM", "2005", 2500,
               "1", "JEAN-PIERRE", "1960", 5000, "1", "JEAN", "1950", 9000, "1", "PIERRE", "1950", 9000,
               "2", "MAËLLE", "2005", 2100, "2", "ROSE", "1920", 8000, "1", "PAPA", "1990", 4000,
               "1", "_PRENOMS_RARES", "1990", 90000, "2", "XAVIERA", "1990", 1500, "1", "EL", "2010", 3000,
               "1", "JEAN LUC", "1960", 5000, "1", "M'HAMED", "1990", 3000, "1", "DENIS", "1960", 9000, "2", "MARIE", "1950", 9000) %>%
  mutate(rang = "1", valeur = as.character(valeur))
made_up_names <- c("lea", "zoe", "tom", "jean-pierre", "maelle", "xaviera", "denis", "marie", "jean luc", "hamed")
mk_zip <- function(d, zipf, csv_names = "prenoms-test-nat.csv", extra = NULL){
  dz <- tempfile("zipdir_"); dir.create(dz)
  for(cn_ in csv_names) write_delim(d, file.path(dz, cn_), delim = ";")
  if(!is.null(extra)) for(x in names(extra)){ dir.create(dirname(file.path(dz, x)), recursive = TRUE, showWarnings = FALSE); writeLines(extra[[x]], file.path(dz, x)) }
  old_wd <- setwd(dz); utils::zip(zipf, list.files(".", recursive = TRUE, all.files = TRUE), flags = "-q"); setwd(old_wd)
  zipf
}
zipf <- mk_zip(ins, file.path(wd, "prenoms-test.zip"))
fn <- quiet(build_first_names_lookup(zipf, min_births = 2000, url = "test-url"))
check("B1 lookup: accents folded, LÉA + LEA summed, hyphenated name kept whole",
      all(c("lea", "zoe", "tom", "jean-pierre", "jean", "pierre", "maelle") %in% fn$names) &&
        fn$births$births[fn$births$name == "lea"] == 2200)
check("B2 lookup: stop-listed (rose), kinship (papa), pseudo-entry (_PRENOMS_RARES), under the threshold (xaviera), two letters (el) left out",
      !any(c("rose", "papa", "prenoms-rares", "prenomsrares", "xaviera", "el") %in% fn$names) && !any(grepl("rares", fn$names)) && fn$info$n_dropped_stop == 1 && fn$info$n_dropped_never == 1)
check("B2b lookup: names with a space or an apostrophe dropped and counted (not glued)",
      !any(c("jeanluc", "jean-luc", "mhamed", "m-hamed", "hamed", "luc") %in% fn$names) && fn$info$n_raw_dropped_space == 1 &&
        fn$info$n_raw_dropped_apostrophe == 1 && fn$info$births_dropped_space_apostrophe == 8000)
check("B3 lookup info: md5 and number of names kept", identical(fn$info$md5, unname(tools::md5sum(zipf))) && fn$info$n_names_kept == length(fn$names))
err_of <- function(expr) tryCatch({ quiet(expr); "" }, error = function(e) conditionMessage(e))
check("B3b lookup: a sex code other than 1 / 2, or a period that is not a single year, stops",
      grepl("sex codes", err_of(build_first_names_lookup(mk_zip(bind_rows(ins, tibble(sexe = "0", prenom = "LEA", periode = "2000", valeur = "9", rang = "1")), file.path(wd, "bad_sex.zip"))))) &&
        grepl("single years", err_of(build_first_names_lookup(mk_zip(bind_rows(ins, tibble(sexe = "1", prenom = "LEA", periode = "1900-1909", valeur = "9", rang = "1")), file.path(wd, "bad_period.zip"))))))
ins_old <- ins %>% filter(!grepl("[ ']", prenom)) %>% transmute(sexe, preusuel = prenom, annais = ifelse(prenom == "_PRENOMS_RARES", "XXXX", periode), nombre = valeur)
fn_old <- quiet(build_first_names_lookup(mk_zip(ins_old, file.path(wd, "prenoms-old.zip"), csv_names = "nat2019.csv"), min_births = 2000))
check("B3c older INSEE schema (preusuel, annais with XXXX, nombre): the same lookup", identical(fn_old$names, fn$names))
fn_st <- quiet(build_first_names_lookup(zipf, stop_words = c("Zoé", "TOM"), never = c("Papa"), filename = file.path(wd, "info_st.csv")))
check("B3d stop and kinship lists normalised as the names (Zoé, TOM, Papa)", !any(c("zoe", "tom", "papa") %in% fn_st$names) && "lea" %in% fn_st$names)
x <- extract_first_names(c("Léa ❤️", "LEA & zoé", "Jean-Pierre", "La vie en rose", "Papa", "Xaviera", "Pour Léa !!",
                           "Léandre", "lea-zoe party", "Maëlle_2", "", NA, "Tom/Léa", "Saint-Denis", "Sainte-Marie live", "St-Jean",
                           "Jean Pierre", "jean pierre tom", "Marie-Denis"), fn)
made_up_titles <- c(made_up_titles, "La vie en rose", "Pour Léa", "lea-zoe party", "Saint-Denis", "Sainte-Marie live", "Jean Pierre", "Marie-Denis")
check("B4 extraction: accents, case, emoji and punctuation", identical(x[[1]], "lea") && identical(x[[7]], "lea") && identical(x[[10]], "maelle"))
check("B5 extraction: a title with two names, in order", identical(x[[2]], c("lea", "zoe")) && identical(x[[13]], c("tom", "lea")))
check("B6 extraction: hyphenated compound matched as one name, not as its parts", identical(x[[3]], "jean-pierre"))
check("B7 extraction: a hyphenated token that is not a name is split (lea-zoe, marie-denis)", identical(x[[9]], c("lea", "zoe")) && identical(x[[19]], c("marie", "denis")))
check("B8 extraction: stop-listed, kinship, under-threshold names and partial words not matched",
      length(x[[4]]) == 0 && length(x[[5]]) == 0 && length(x[[6]]) == 0 && length(x[[8]]) == 0)
check("B8b extraction: place names (Saint-Denis, Sainte-Marie, St-Jean) are not split into first names",
      length(x[[14]]) == 0 && length(x[[15]]) == 0 && length(x[[16]]) == 0)
check("B8c extraction: two words forming a hyphenated name (Jean Pierre) give that name, not its parts",
      identical(x[[17]], "jean-pierre") && identical(x[[18]], c("jean-pierre", "tom")))
check("B9 extraction: kinship words never matched even if the lookup holds them",
      length(extract_first_names("papa maman", c("papa", "maman", "lea"))[[1]]) == 0)
check("B10 extraction: empty and missing titles give no name, one element per title", length(x) == 19 && length(x[[11]]) == 0 && length(x[[12]]) == 0 &&
        identical(extract_first_names(c("", NA), fn), list(character(0), character(0))))

# Planted accounts. A: lea twice, zoe twice, one person playlist without name -> R = 2. B: a single person playlist.
# C: papa twice -> R = 0. D: a first name labelled person AND artist -> not counted. E: jean-pierre twice -> D = 1,
# R = 1. F: "Léa et Tom", "Tom", "Léa" -> two names in a title, R = 2. G: no person playlist. H: "Jean Pierre" and
# "Jean-Pierre" -> the same name, R = 1.
mkp <- function(h, titles, person = 1L, artist = 0L) tibble(hashed_id = h, title = titles, an_person = person, an_artist = artist)
acc_pl <- bind_rows(mkp("A", c("Léa", "LEA 2 ❤️", "Zoé chill", "zoe-party", "Musique pour lui")), mkp("B", "Léa"),
                    mkp("C", c("Papa", "Papa 2")), mkp("D", c("Lea", "Lea live"), artist = 1L), mkp("E", c("Jean-Pierre", "Jean-Pierre rock")),
                    mkp("F", c("Léa et Tom", "Tom", "Léa")), mkp("G", c("Rock", "Chill"), person = 0L), mkp("H", c("Jean Pierre", "Jean-Pierre live"))) %>%
  mutate(playlist_id = as.character(row_number()), an_genre = 0L, an_period = 0L, an_moment = 0L, an_mood = 0L, an_top = 0L,
         an_context = 0L, an_event = 0L)
made_up_titles <- c(made_up_titles, "LEA 2", "Zoé chill", "zoe-party", "Musique pour lui", "Lea live", "Jean-Pierre rock", "Léa et Tom", "Jean-Pierre live")
acc_plays <- tibble(hashed_id = acc_pl$hashed_id, pid = acc_pl$playlist_id, is_fav = FALSE, n_plays = 10)
acc <- first_name_accounts_table(acc_pl, acc_plays, fn)
a <- function(h, v) acc[[v]][acc$hashed_id == h]
check("B11 account A: N = 5, 4 named, D = 2, R = 2, 4 playlists with a recurring name",
      a("A", "n_person") == 5 && a("A", "n_person_named") == 4 && a("A", "n_names") == 2 && a("A", "n_recurring") == 2 && a("A", "n_person_recurring") == 4)
check("B12 account B (one person playlist): N = 1, R = 0", a("B", "n_person") == 1 && a("B", "n_recurring") == 0)
check("B13 account C (papa twice): no first name", a("C", "n_person_named") == 0 && a("C", "n_recurring") == 0)
check("B14 account D (person and artist): not counted", a("D", "n_person") == 0 && a("D", "n_playlists") == 2)
check("B15 account E (jean-pierre twice): one distinct name, recurring", a("E", "n_names") == 1 && a("E", "n_recurring") == 1)
check("B16 account F: two names in one title, both recurring; H: Jean Pierre and Jean-Pierre recur",
      a("F", "n_names") == 2 && a("F", "n_recurring") == 2 && a("F", "n_person_recurring") == 3 && a("H", "n_recurring") == 1 && a("H", "n_names") == 1)
check("B17 plays: share of A's plays to recurring-name playlists 4/5", a("A", "plays_recurring") / a("A", "plays_own") == .8)
check("B18 the per-account table holds counts only (no name, no title)",
      !any(c("title", "name", "names") %in% names(acc)) && all(purrr::map_lgl(select(acc, -hashed_id), is.numeric)))
acc_none <- first_name_accounts_table(mkp("Z", c("Rock", "Chill")) %>% mutate(playlist_id = c("1", "2"), an_genre = 0L, an_period = 0L, an_moment = 0L,
                                                                              an_mood = 0L, an_top = 0L, an_context = 0L, an_event = 0L), NULL, fn)
check("B18b no first name in any title: no error, R = 0", nrow(acc_none) == 1 && acc_none$n_recurring == 0 && acc_none$n_person == 2)
fs1 <- summarise_first_names(acc, fn)
check("B19 summary: share of person playlists with a name 12/15, R distribution among makers and N >= 2",
      abs(fs1$value[fs1$measure == "share_person_playlists_named"] - 12 / 15) < 1e-9 &&
        sum(fs1$value[grepl("share_accounts_R_", fs1$measure) & fs1$base == "makers"]) == 1 &&
        fs1$n[fs1$measure == "n_accounts" & fs1$base == "person_ge2"] == 5)
fs0 <- summarise_first_names(acc %>% filter(n_person >= 99), fn)
check("B19b summary on an empty base: NA, never NaN", !any(is.nan(fs0$value)) && all(is.na(fs0$value[fs0$measure == "mean_R"])))

# Declared sharing: R planted as binomial(2, q) with q = 0.05 / 0.3 / 0.6 for 1 / 2 / 3 declared users (mean R 0.1 /
# 0.6 / 1.2), N rising with it; household x children cells. A second world plants a step: q = 0.05 / 0.3 / 0.3
# (1 < 2 = 3).
plant_R <- function(q_of, seed){
  set.seed(seed)
  W$users %>% select(hashed_id) %>% left_join(W$user_groups, by = "hashed_id") %>%
    mutate(n_recurring = rbinom(n(), 2, q_of[as.character(account_users)]),
           n_person = n_recurring * 2 + rpois(n(), 1), n_person_recurring = pmin(n_person, n_recurring * 2), n_playlists = n_person + 5) %>%
    select(hashed_id, n_playlists, n_person, n_recurring, n_person_recurring)
}
accR <- plant_R(c("1" = .05, "2" = .3, "3" = .6, "more than 3" = .3), 5)
fsh <- quiet(analyse_first_names_sharing(accR, W$users, W$user_groups, W$survey))
bu <- fsh$by_users %>% filter(base == "makers")
mR <- setNames(bu$mean_R, bu$group)
check(sprintf("B20 mean R by declared users 1 / 2 / 3: %.2f / %.2f / %.2f (planted 0.1 / 0.6 / 1.2)", mR["users_1"], mR["users_2"], mR["users_3"]),
      abs(mR["users_1"] - .1) < .05 && abs(mR["users_2"] - .6) < .1 && abs(mR["users_3"] - 1.2) < .15)
adj <- fsh$adjacent %>% filter(base == "makers", outcome == "R1", spec == "m_demo")
fsh_step <- quiet(analyse_first_names_sharing(plant_R(c("1" = .05, "2" = .3, "3" = .3, "more than 3" = .3), 21), W$users, W$user_groups, W$survey))
adj_s <- fsh_step$adjacent %>% filter(base == "makers", outcome == "R1", spec == "m_demo")
check(sprintf("B21 ordered test 1 < 2 < 3: planted 0 / 1 / 2 passes (p_ordered %.1e); planted step 1 < 2 = 3 does not (p_ordered %.2f, 2 vs 1 p %.1e)",
              adj$p_ordered[1], adj_s$p_ordered[1], adj_s$p_one_sided_increase[adj_s$contrast == "2_vs_1"]),
      adj$p_ordered[1] < .001 && adj_s$p_ordered[1] > .05 && adj_s$p_one_sided_increase[adj_s$contrast == "2_vs_1"] < .001 &&
        setequal(adj$contrast, c("2_vs_1", "3_vs_2")) && adj$n[1] == sum(W$user_groups$account_users %in% c("1", "2", "3")))
ff1 <- fsh$fits %>% filter(outcome == "R1", base == "makers", term == "users_2", spec == "m0")
dR <- accR %>% inner_join(W$user_groups, by = "hashed_id") %>% mutate(R1 = n_recurring >= 1)
check(sprintf("B22 logit of R >= 1, makers, m0, 2 users: ame %.4f = difference of the shares; log(N) only on N >= 2; intensity on N >= 2 only", ff1$ame),
      eq(ff1$ame, mean(dR$R1[dR$account_users == "2"]) - mean(dR$R1[dR$account_users == "1"])) &&
        !any(grepl("logN", fsh$fits$spec[fsh$fits$base == "makers"])) && all(c("m0_logN", "m_demo_logN") %in% fsh$fits$spec[fsh$fits$base == "person_ge2"]) &&
        all(fsh$fits$base[fsh$fits$outcome == "share_rec"] == "person_ge2") && any(fsh$fits$outcome == "share_rec") &&
        !"trend" %in% names(fsh) && !exists("fit_lm_robust"))
check("B23 cells household x children: not shown under 20 accounts",
      all(is.na(fsh$cells$share_R1[fsh$cells$n_accounts < 20])) && all(!is.na(fsh$cells$share_R1[fsh$cells$n_accounts >= 20])))
check("B24 'more than 3' shown apart", "users_more_than_3" %in% bu$group)
check("B25 no declared sharing variation gives NULL",
      is.null(quiet(analyse_first_names_sharing(accR, W$users, W$user_groups %>% filter(single_user), W$survey))))

# Measurement check on hand codes, counts only; the gold table holds the sheets of several samples
gold_b <- tibble(sheet = c(rep("personal", 6), "own_ns", "personal_ctl", "personal_ctl"), sample_id = paste0("g", 1:9),
                 title_id = paste0("t", c(1, 1, 2, 3, 4, 5, 6, 7, 8)),
                 playlist_id = c("1", "2", "3", "6", "13", "11", "999", "1", "3"), gold_person = c(1L, 1L, 1L, 1L, 0L, NA, 1L, 1L, 1L), coded = TRUE)
gc <- first_names_gold_counts(acc_pl, gold_b, fn, sheets = c("personal", "own_ns", "own_sh"))
cy <- gc %>% filter(sheet == "personal", hand_person == "yes", label_person == "yes")
tot <- gc %>% filter(sheet == "personal", hand_person == "all")
check("B26 gold check: counts by sheet, hand code and label, sheet totals; playlists outside the sample and other samples' sheets left out",
      cy$n_playlists == 4 && cy$n_titles == 3 && cy$n_playlists_with_name == 4 && !"own_ns" %in% gc$sheet && !"personal_ctl" %in% gc$sheet &&
        any(gc$hand_person == "contested") && !any(c("title", "name") %in% names(gc)) && tot$n_playlists == 6 && tot$n_titles == 5)
mf <- misc_first_names(fs1, fsh, gc)
pd <- mf$description[grepl("person", mf$description, ignore.case = TRUE) & grepl("first name", mf$description) & !grepl("^Hand-coded|^Of them|^Distinct", mf$description)]
check("B27 misc_first_names: no duplicated name, every description filled, 'not artist' on the person measures, gold totals, ordered tests",
      !anyDuplicated(mf$name) && all(nzchar(mf$description)) && !anyNA(mf$description) && all(grepl("not artist", pd)) &&
        all(c("first_names_gold_personal_n_titles_with_name", "first_names_gold_personal_n_with_name_not_artist",
              "first_names_adjacent_R1_makers_m_demo_p_ordered", "first_names_fit_R1_makers_m0_n") %in% mf$name))
mf0 <- misc_first_names(fs1, list(by_users = fsh$by_users[0, ], fits = fsh$fits[0, ], adjacent = fsh$adjacent[0, ]), gc[0, ])
check("B27b misc_first_names with empty tables: no error, summary rows only", !is.null(mf0) && all(grepl("^first_names_", mf0$name)) &&
        !any(grepl("^first_names_(fit|adjacent|gold|sharing)_", mf0$name)))
# sensitivity to the lookup: at min_births 500, xaviera (1,500 births) is a name
fn500 <- quiet(build_first_names_lookup(zipf, min_births = 500, filename = out_path("lookup500.csv")))
acc_k <- mkp("K", c("Xaviera", "Xaviera chill", "Léa")) %>% mutate(playlist_id = c("1", "2", "3"), an_genre = 0L, an_period = 0L, an_moment = 0L,
                                                                    an_mood = 0L, an_top = 0L, an_context = 0L, an_event = 0L)
made_up_titles <- c(made_up_titles, "Xaviera chill")
sens <- quiet(analyse_first_names_sensitivity(acc_k, NULL, gold_b, list(main = fn, min_births_500 = fn500), sheets = "personal"))
sn <- sens$summary %>% filter(measure == "share_person_playlists_named")
check("B27c sensitivity: the share of person playlists with a name moves with the lookup (1/3 at 2,000 births, 3/3 at 500)",
      eq(sn$value[sn$lookup == "main"], 1 / 3) && eq(sn$value[sn$lookup == "min_births_500"], 1) && setequal(unique(sens$gold$lookup), c("main", "min_births_500")))
vars_ <- quiet(build_first_names_variants(zipf, list(min_births = 2000, min_chars = 3, stop_words = first_names_stop_default,
                                                    never = first_names_never_default)))
check("B27d variants of the lookup: min_births 500 and 10,000, no stop list",
      setequal(names(vars_), c("min_births_500", "min_births_10000", "no_stop_list")) && "xaviera" %in% vars_$min_births_500$names &&
        !"tom" %in% vars_$min_births_10000$names && "rose" %in% vars_$no_stop_list$names)

# Download of the INSEE file, from local zips through file://
dl <- file.path(wd, "dl", "prenoms.zip")
good <- zipf; md5_good <- unname(tools::md5sum(good))
check("B29 download: a good zip with the expected md5 is copied; no md5 given also works",
      identical(quiet(download_first_names(paste0("file://", good), dl, md5 = md5_good)), dl) && file.exists(dl) &&
        identical(unname(tools::md5sum(dl)), md5_good) && identical(quiet(download_first_names(paste0("file://", good), dl)), dl))
e_md5 <- err_of(download_first_names(paste0("file://", good), file.path(wd, "dl2", "x.zip"), md5 = "0123456789abcdef0123456789abcdef"))
check("B30 download: another md5 stops, naming both values and how to accept the new edition",
      grepl(md5_good, e_md5) && grepl("0123456789abcdef0123456789abcdef", e_md5) && grepl("first_names_md5", e_md5) && !file.exists(file.path(wd, "dl2", "x.zip")))
two <- mk_zip(ins, file.path(wd, "two.zip"), csv_names = c("a.csv", "b.csv"))
mac <- mk_zip(ins, file.path(wd, "mac.zip"), extra = list("__MACOSX/._prenoms-test-nat.csv" = "x", "meta_prenoms.csv" = "x"))
check("B31 download: a zip with two csv stops; __MACOSX and meta files are ignored; a missing file stops",
      grepl("exactly one csv", err_of(download_first_names(paste0("file://", two), file.path(wd, "dl3", "x.zip")))) &&
        file.exists(quiet(download_first_names(paste0("file://", mac), file.path(wd, "dl4", "x.zip")))) &&
        length(quiet(build_first_names_lookup(mac))$names) == length(fn$names) &&
        grepl("could not download", err_of(download_first_names(paste0("file://", wd, "/nothing.zip"), file.path(wd, "dl5", "x.zip")))))

# Privacy: no output file holds a made-up title or a first name of the made-up accounts
outs <- list.files(file.path(wd, "output"), recursive = TRUE, full.names = TRUE)
txt <- unlist(lapply(outs[grepl("\\.(csv|md)$", outs)], readLines, warn = FALSE))
txt_n <- normalise_name_text(txt)
hit_t <- made_up_titles[purrr::map_lgl(made_up_titles, ~ any(grepl(.x, txt, fixed = TRUE, ignore.case = FALSE)) ||
                                         any(grepl(normalise_name_text(.x), txt_n, fixed = TRUE)))]
hit_n <- made_up_names[purrr::map_lgl(made_up_names, ~ any(grepl(paste0("(^| )", .x, "( |$)"), txt_n)))]
check(sprintf("B28 no output file (%d files) holds any of the %d made-up titles or %d made-up first names%s", length(outs), length(made_up_titles),
              length(made_up_names), if(length(c(hit_t, hit_n))) paste0(": found ", paste(c(hit_t, hit_n), collapse = ", ")) else ""),
      length(outs) > 20 && !length(hit_t) && !length(hit_n))

cat(sprintf("\n%d checks: %d PASS, %d FAIL, %d SKIP\n", length(results), sum(results), sum(!results), length(skipped)))
if(any(!results)) stop("failed: ", paste(names(results)[!results], collapse = "; "))
