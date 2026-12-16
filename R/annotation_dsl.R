# Correction of the shares computed from the production labels with the hand-coded validation samples
# (decision 2026-12-16): design-based supervised learning, DSL (Egami, Hinck, Stewart & Wei, NeurIPS 2023).
#
# Every playlist of the population has a predicted outcome Yhat (from the production labels); a random sample of
# them, drawn with known inclusion probabilities pi, also has the hand-coded outcome Y. A total over the population,
# T = sum_i w_i Y_i (w_i = 1 for a count of playlists, the plays for a count of plays), is estimated by
#   That = sum_i w_i Yhat_i + sum_{j in sample} w_j (Y_j - Yhat_j) / pi_j          (Horvitz-Thompson correction)
# The draws were without replacement, simple (own playlists: pi = n/N) or proportional to plays with sample.int
# (successive sampling: pi_j = 1 - exp(-c d_j), c such that the pi sum to n, Rosen 1997). Plays are very
# concentrated (about 55 played-from playlists hold half the plays), so per-draw probabilities (Hansen-Hurwitz)
# would be wrong there. Variance: Hajek's approximation for high-entropy designs,
#   sum_j (1 - pi_j) (e_j/pi_j - B)^2 / df, e_j = w_j (Y_j - Yhat_j), B = sum (1-pi) e/pi / sum (1-pi),
# with Deville's df factor (certainty units, pi = 1, carry no variance), plus a second-phase term when contested
# codes leave some drawn playlists without hand code (treated as missing at random).
# A share is That / sum_i w_i. The prediction is the production label itself (DSL's g = Yhat, no extra model).
# The probabilities are computed on today's population (the frames of the draws were the inputs of 2026-12-07
# and, for editorial, round 1), with n = the drawn playlists that are in it: an approximation.
# Strata (own, friends', editorial playlists) have their own sample: totals and variances add up.
#
# Gold samples (one per stratum of the control group's production input):
#   personal_ctl  own playlists, simple random sample of the production input (round 2, 2026-12-07)
#   friends_ctl   other users' playlists played from, proportional to plays (round 2). Its frame was the input of
#                 2026-12-07, before the 2026-12-16 fetch of the remaining played-from titles: those (about 8% of
#                 the friends' and editorial plays) had no chance to be drawn. Limitation accepted (2026-12-16).
#   editorial + pilot  editorial playlists played from, proportional to plays, drawn in round 1 from the
#                 respondents' plays, not the control group's: p_j is computed from the control group's plays, and
#                 editorial playlists the control group never played are dropped. Approximation accepted (2026-12-16).
# The respondents' own playlists (sheet personal) are not part of the control group's population: not used.

dsl_sheet_stratum <- c(personal_ctl = "personal", friends_ctl = "friends", editorial = "editorial", pilot = "editorial")

# One row per sampled playlist with the hand codes of its title (rules applied, as in the eval sets):
# sheet, stratum, sample_id, playlist_id, gold_<category> (0/1, NA when contested).
build_dsl_gold <- function(final_files, sample_file, sample_round2_file){
  smp1 <- read_csv(sample_file, col_types = cols(.default = "c"))
  smp2 <- read_csv(sample_round2_file, col_types = cols(.default = "c"))
  no_corr <- tibble(title_norm = character(), category = character(), value = integer(), reason = character())
  out <- purrr::map(final_files, function(f){
    sh <- sub("^validation_(.*)_coder1_final\\.csv$", "\\1", basename(f))
    if(!sh %in% names(dsl_sheet_stratum)) return(NULL)
    smp <- if(sh == "pilot") smp1 else smp2
    read_csv(f, col_types = cols(.default = "c")) |>
      mutate(across(all_of(annotation_categories), as.integer), title = str_trim(title), title_norm = norm_title(title)) |>
      (\(d) if(anyDuplicated(d$title_norm)) stop(sh, ": a normalized title is on two rows of ", basename(f)) else d)() |>
      (\(d) if(anyNA(d$sample_ids) || any(!nzchar(str_trim(d$sample_ids)))) stop(sh, ": rows without sample id") else d)() |>
      apply_decisions(no_corr) |> set_contested() |>
      separate_rows(sample_ids, sep = "\\s+") |> filter(sample_ids != "") |>
      transmute(sheet = sh, stratum = dsl_sheet_stratum[[sh]], sample_id = sample_ids,
                across(all_of(annotation_categories), ~ .x, .names = "gold_{.col}")) |>
      left_join(smp |> select(sample_id, playlist_id), by = "sample_id", relationship = "many-to-one")
  }) |> bind_rows()
  if(!nrow(out)) stop("no validation sheet of the control group's strata among the final files")
  if(anyNA(out$playlist_id)) stop(sum(is.na(out$playlist_id)), " coded sample ids are not in the sample files")
  if(anyDuplicated(out$sample_id)) stop("a sample id is coded twice")
  out |> mutate(playlist_id = normid_r(playlist_id))
}

# The outcomes corrected: each category, each family (>= 1 label of the family) and "(no label)". Functions of a
# 0/1 matrix with one column per category. Three-valued: a family is 1 as soon as one of its categories is 1, NA
# only if none is 1 and one is NA (contested code); "(no label)" likewise.
dsl_outcomes <- function(cats = type_order){
  fam <- as.character(recode_playlists(cats, .what = "large_cat"))
  any_of3 <- function(m) ifelse(rowSums(m == 1, na.rm = TRUE) > 0, 1L, ifelse(rowSums(is.na(m)) > 0, NA_integer_, 0L))
  one <- setNames(lapply(cats, function(k) function(m) m[, k]), cats)
  fams <- setNames(lapply(unique(fam), function(f) function(m) any_of3(m[, cats[fam == f], drop = FALSE])),
                   paste0("(family) ", unique(fam)))
  c(one, fams, list("(no label)" = function(m) 1L - any_of3(m[, cats, drop = FALSE])))
}

# Inclusion probabilities of n draws without replacement: simple (all d equal) or successive sampling proportional
# to d (sample.int(prob = d)), approximated by pi = 1 - exp(-c d) with sum(pi) = n (Rosen 1997).
dsl_inclusion <- function(d, n){
  if(anyNA(d) || any(d <= 0)) stop("draw sizes must be positive")
  N <- length(d); if(n > N) stop("more draws than population units")
  if(n == 0) return(rep(0, N))
  if(n == N) return(rep(1, N))
  if(length(unique(d)) == 1) return(rep(n / N, N))
  f <- function(lc) sum(-expm1(-exp(lc) * d)) - n
  lc <- uniroot(f, c(log(1e-12 / max(d)), log(50 / min(d))), tol = 1e-12)$root
  -expm1(-exp(lc) * d)
}

# DSL total of one outcome in one stratum. pop_w, pop_yhat: analysis weight and predicted outcome of every playlist of
# the population; gold: the drawn playlists (w, inclusion probability pi, yhat, y). A drawn playlist without hand code
# for the outcome (y NA, contested) is left out and the correction scaled up by n / n_ok (missing at random).
dsl_total <- function(pop_w, pop_yhat, gold_w, gold_pi, gold_yhat, gold_y){
  if(anyNA(pop_w) || anyNA(pop_yhat) || anyNA(gold_w) || anyNA(gold_pi)) stop("NA weight, prediction or inclusion probability")
  ok <- !is.na(gold_y) & !is.na(gold_yhat)
  n <- length(gold_y); k <- sum(ok)
  z <- gold_w[ok] * (gold_y[ok] - gold_yhat[ok]) / gold_pi[ok]; a <- 1 - gold_pi[ok]
  corr <- if(k) sum(z) * n / k else NA_real_
  # two phases: the draw (Hajek, df factor counting the non-certainty units, Deville) and the coded subset (MCAR)
  v <- if(k > 1){
    B <- if(sum(a) > 0) sum(a * z) / sum(a) else 0
    df <- if(sum(a) > 0) 1 - sum((a / sum(a))^2) else 1
    v1 <- if(sum(a) == 0) 0 else if(df > 0) (n / k) / df * sum(a * (z - B)^2) else NA_real_
    v2 <- n * (n - k) / (k * (k - 1)) * sum((z - mean(z))^2)
    v1 + v2 } else NA_real_
  tibble(total_pred = sum(pop_w * pop_yhat), correction = corr, var = v, weight = sum(pop_w),
         n_gold = k, n_pop = length(pop_w))
}

# Corrected shares of every outcome over one or several strata. strata: a list of list(pop, gold), where pop has
# playlist_id, w, d (size measure of the draw: 1 for a simple random sample, the plays for a draw proportional to
# plays) and an_<category>, one row per playlist; gold has playlist_id, w, an_<category> (the production label of the
# drawn playlist) and gold_<category>, one row per drawn playlist of the population. Returns one row per outcome:
# share_pred, share_dsl, se, lo, hi (95%), n_gold, n_pop.
dsl_shares <- function(strata, cats = type_order, level = 0.95){
  outs <- dsl_outcomes(cats)
  q <- qnorm(1 - (1 - level) / 2)
  fam_map <- setNames(as.character(recode_playlists(cats, .what = "large_cat")), cats)
  mat <- function(d, prefix) { m <- as.matrix(d[paste0(prefix, cats)]); colnames(m) <- cats; m }
  strata <- purrr::map(strata, function(s){
    if(anyDuplicated(s$pop$playlist_id)) stop("population with duplicated playlist ids")
    if(anyDuplicated(s$gold$playlist_id)) stop("a playlist is drawn twice")
    if(anyNA(as.matrix(s$pop[paste0("an_", cats)]))) stop("population with missing production labels")
    if(!nrow(s$gold)) stop("no drawn playlist in the population")
    pi <- dsl_inclusion(s$pop$d, nrow(s$gold))
    s$gold$pi <- pi[match(s$gold$playlist_id, s$pop$playlist_id)]
    if(anyNA(s$gold$pi)) stop("drawn playlists outside the population")
    s
  })
  purrr::imap(outs, function(f, name){
    t <- purrr::map(strata, function(s) dsl_total(s$pop$w, f(mat(s$pop, "an_")),
                                                   s$gold$w, s$gold$pi, f(mat(s$gold, "an_")), f(mat(s$gold, "gold_")))) |>
      bind_rows()
    W <- sum(t$weight)
    tibble(outcome = name, share_pred = sum(t$total_pred) / W, share_dsl = (sum(t$total_pred) + sum(t$correction)) / W,
           se = sqrt(sum(t$var)) / W, n_gold = sum(t$n_gold), n_pop = sum(t$n_pop))
  }) |> bind_rows() |>
    mutate(lo = share_dsl - q * se, hi = share_dsl + q * se,
           family = unname(fam_map[outcome])) |>
    select(outcome, family, share_pred, share_dsl, se, lo, hi, n_gold, n_pop)
}

# Gold rows of one stratum matched to the population: the production label and w of each drawn playlist. Drawn
# playlists outside the population are dropped (counted in attr "n_dropped"). pop: one row per playlist.
dsl_gold_in_pop <- function(dsl_gold, pop, sheets){
  g <- filter(dsl_gold, sheet %in% sheets)
  m <- inner_join(g, select(pop, -any_of("d")), by = "playlist_id", relationship = "many-to-one")
  attr(m, "n_dropped") <- nrow(g) - nrow(m)
  m
}

# Shares of own playlists by type (table of types, RQ2), corrected with personal_ctl: population = the annotated
# own playlists of `playlists` (as compute_descriptive_stats; production labels are all present or all missing),
# one row per playlist id, unweighted, simple random sample.
dsl_playlist_shares <- function(playlists, dsl_gold){
  an_cols <- paste0("an_", type_order)
  pop <- filter_personal_playlists(playlists) |> filter(if_all(all_of(an_cols), ~ !is.na(.x))) |>
    transmute(playlist_id = normid_r(playlist_id), across(all_of(an_cols)), w = 1, d = 1)
  if(anyDuplicated(pop$playlist_id)){
    message(sprintf("DSL own playlists: %d duplicated playlist ids kept once", sum(duplicated(pop$playlist_id))))
    pop <- distinct(pop, playlist_id, .keep_all = TRUE)
  }
  gold <- dsl_gold_in_pop(dsl_gold, pop, "personal_ctl")
  message(sprintf("DSL own playlists: %d drawn playlists coded, %d outside the annotated own playlists (dropped)",
                  nrow(gold) + attr(gold, "n_dropped"), attr(gold, "n_dropped")))
  dsl_shares(list(list(pop = pop, gold = gold)))
}
