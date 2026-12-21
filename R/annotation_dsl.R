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
# Gold samples, by analysis sample (dsl_sheets_by_sample; 2026-12-18, notes/sample_switch_plan.md section 4):
#   control      own = personal_ctl (simple random sample of the control group's own playlists, round 2);
#                friends = friends_ctl (other users' playlists played from, proportional to plays, round 2; its frame
#                was the input of 2026-12-07, before the 2026-12-16 fetch: about 8% of the friends' and editorial
#                plays had no chance to be drawn, limitation accepted);
#                editorial = editorial + pilot (drawn in round 1 from the RESPONDENTS' plays: pi is computed from
#                the control group's plays, and editorial playlists it never played are dropped; approximation
#                accepted 2026-12-16)
#   respondents  own = personal (batches 1-5 of the respondents' sheet: simple random sample of their own playlists;
#                its frame left out the round-1 playlists and predates the France rule): shares of PLAYLISTS;
#                own_plays = own_ns + own_sh (round 3, 2026-12-20: own playlists of the non-sharers and of the
#                sharers, two strata, each drawn proportional to the owner's plays, pi stored): shares of PLAYS.
#                Until a stratum's sheet is coded, its shares of plays fall back on `personal` (very imprecise);
#                friends = friends_resp (round 3: drawn from the respondents' input, proportional to plays, with pi
#                stored in the sample file; until it is coded the friends' stratum is NOT corrected);
#                editorial = editorial + pilot (their own frame, as approximated by today's plays)
#   nonsharers   the respondents' samples, used as DOMAIN estimates: a simple random sample of own playlists is
#                still one within the non-sharers' playlists; own_plays = own_ns, whose frame is the non-sharers'
#                own playlists; for the other samples proportional to plays, pi must be
#                the one of the frame (all respondents' plays): the target dsl_pi_respondents
#                (compute_dsl_frame_pi()), and the drawn playlists outside the domain stay in the variance with weight 0.
dsl_sheet_stratum <- c(personal = "personal", personal_ctl = "personal", friends_ctl = "friends", friends_resp = "friends",
                       editorial = "editorial", pilot = "editorial", own_ns = "personal", own_sh = "personal")
# own: simple random sample of own playlists (shares of playlists; fallback for the shares of plays);
# own_plays: the samples of own playlists proportional to plays, one per design stratum (shares of plays)
dsl_sheets_by_sample <- list(
  control     = list(own = "personal_ctl", friends = "friends_ctl",  editorial = c("editorial", "pilot")),
  respondents = list(own = "personal",     friends = "friends_resp", editorial = c("editorial", "pilot"),
                     own_plays = c("own_ns", "own_sh")),
  nonsharers  = list(own = "personal",     friends = "friends_resp", editorial = c("editorial", "pilot"),
                     own_plays = "own_ns"))

# One row per sampled playlist with the hand codes of its title (rules applied, as in the eval sets):
# sheet, stratum, sample_id, title_id (one per coded title of a sheet: a title can be drawn under several sample ids,
# a cluster for the variance; added 2026-12-21), playlist_id, pi (inclusion probability stored at the draw, NA for
# the older samples), gold_<category> (0/1, NA when contested), coded (TRUE). All the finalized sheets; each analysis picks its own
# (dsl_sheets_by_sample).
# A sheet whose inclusion probabilities are stored (round 3) and that is only partly coded (batches are random
# parts of a sheet) also gets one row per drawn playlist NOT coded yet, with coded = FALSE and gold NA: the stored
# probabilities are those of the whole draw, so dsl_total() scales the correction by drawn / coded.
# sample_files: the sample files (first draw, round 2, round 3), sample ids unique across them.
build_dsl_gold <- function(final_files, sample_files, coder = "coder1"){
  smp <- purrr::map(sample_files, function(f){
    d <- read_csv(f, col_types = cols(.default = "c"))
    if(!"pi" %in% names(d)) d$pi <- NA_character_
    if(!"sheet" %in% names(d)) d$sheet <- NA_character_
    d |> transmute(sample_id, playlist_id, pi = as.numeric(pi), sheet_drawn = sheet, title_drawn = norm_title(str_trim(title))) }) |>
    bind_rows() |>
    # the round-2 file repeats the editorial rows of the first draw: same id, same playlist
    distinct(sample_id, playlist_id, .keep_all = TRUE)
  if(anyDuplicated(smp$sample_id)) stop("a sample id points to two playlists in the sample files")
  no_corr <- tibble(title_norm = character(), category = character(), value = integer(), reason = character())
  out <- purrr::map(final_files, function(f){
    sh <- sub(paste0("^validation_(.*)_", coder, "_final\\.csv$"), "\\1", basename(f))
    if(!sh %in% names(dsl_sheet_stratum)) return(NULL)
    read_csv(f, col_types = cols(.default = "c")) |>
      mutate(across(all_of(annotation_categories), as.integer), title = str_trim(title), title_norm = norm_title(title)) |>
      (\(d) if(anyDuplicated(d$title_norm)) stop(sh, ": a normalized title is on two rows of ", basename(f)) else d)() |>
      (\(d) if(anyNA(d$sample_ids) || any(!nzchar(str_trim(d$sample_ids)))) stop(sh, ": rows without sample id") else d)() |>
      apply_decisions(no_corr) |> set_contested() |>
      mutate(title_id = paste0(sh, ":", row_number())) |>   # one coded title of the sheet (a cluster of drawn playlists)
      separate_rows(sample_ids, sep = "\\s+") |> filter(sample_ids != "") |>
      transmute(sheet = sh, stratum = dsl_sheet_stratum[[sh]], sample_id = sample_ids, title_coded = title_norm, title_id,
                across(all_of(annotation_categories), ~ .x, .names = "gold_{.col}")) |>
      left_join(smp, by = "sample_id", relationship = "many-to-one")
  }) |> bind_rows()
  if(!nrow(out)) stop("no validation sheet among the final files")
  if(anyNA(out$playlist_id)) stop(sum(is.na(out$playlist_id)), " coded sample ids are not in the sample files")
  if(anyDuplicated(out$sample_id)) stop("a sample id is coded twice")
  # the codes are matched to the playlists by sample id alone: a sheet written for another draw (the sample redrawn
  # while the old sheets were kept) would match too, to the wrong playlists. The title and the sheet must agree.
  bad <- out |> filter(is.na(title_drawn) | title_coded != title_drawn | (!is.na(sheet_drawn) & sheet_drawn != sheet))
  if(nrow(bad)) stop(nrow(bad), " coded sample ids do not have the title or the sheet of the playlist drawn under that id (",
                     paste(names(table(bad$sheet)), table(bad$sheet), collapse = ", "),
                     "): the coded sheet is not the one of the sample file (sample drawn again?)")
  out <- out |> select(-sheet_drawn, -title_drawn, -title_coded) |> mutate(coded = TRUE)
  todo <- smp |> select(-title_drawn) |> filter(!is.na(pi), sheet_drawn %in% out$sheet, !sample_id %in% out$sample_id)
  if(nrow(todo)){
    message("validation sheets partly coded (drawn playlists without code yet): ",
            paste(names(table(todo$sheet_drawn)), table(todo$sheet_drawn), collapse = ", "))
    out <- bind_rows(out, todo |> transmute(sheet = sheet_drawn, stratum = unname(dsl_sheet_stratum[sheet_drawn]),
                                            sample_id, title_id = paste0(sheet_drawn, ":drawn:", sample_id),
                                            playlist_id, pi, coded = FALSE))
  }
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
# the population; gold: the drawn playlists (w, inclusion probability pi, yhat, y).
# A drawn playlist outside the population (domain estimation, w = 0: dsl_gold_in_pop()) contributes exactly 0,
# whether it is coded or not: it stays in the variance of the draw and is not part of the units "to code".
# A drawn playlist of the population without hand code for the outcome (y NA: contested code, or batch not coded
# yet) is left out and the correction scaled up by n / k, the drawn and the coded playlists OF THE POPULATION
# (missing at random). Before 2026-12-20 the ratio was taken over the whole draw, units outside the population
# counted as coded: with contested codes this pulled the correction of a domain towards 0 (Gemini review, F2).
# n_gold: the coded playlists of the population. With none, the stratum is not corrected for this outcome
# (correction 0, no variance), as a stratum without sample; with one, corrected without variance.
dsl_total <- function(pop_w, pop_yhat, gold_w, gold_pi, gold_yhat, gold_y){
  none <- tibble(total_pred = sum(pop_w * pop_yhat), correction = 0, var = NA_real_, weight = sum(pop_w),
                 n_gold = 0L, n_pop = length(pop_w))
  if(!length(gold_y)) return(none)   # stratum without hand-coded sample: prediction only
  if(anyNA(pop_w) || anyNA(pop_yhat) || anyNA(gold_w) || anyNA(gold_pi)) stop("NA weight, prediction or inclusion probability")
  dom <- gold_w != 0
  ok <- dom & !is.na(gold_y) & !is.na(gold_yhat)
  n <- sum(dom); k <- sum(ok)
  if(k == 0) return(none)            # no coded playlist of the population (none drawn in it, or none coded yet)
  r <- n / k
  z <- gold_w[ok] * (gold_y[ok] - gold_yhat[ok]) / gold_pi[ok]; a <- 1 - gold_pi[ok]; a0 <- 1 - gold_pi[!dom]
  # two phases: the draw (Hajek, df factor counting the non-certainty units, Deville), its sums over the whole draw
  # estimated from the coded units (times r) and the units outside the population (z = 0); the coded subset (MCAR)
  v <- if(k > 1){
    A <- sum(a0) + r * sum(a)
    B <- if(A > 0) r * sum(a * z) / A else 0
    df <- if(A > 0) 1 - (sum(a0^2) + r * sum(a^2)) / A^2 else 1
    v1 <- if(A == 0) 0 else if(df > 0) (r * sum(a * (z - B)^2) + sum(a0) * B^2) / df else NA_real_
    v2 <- n * (n - k) / (k * (k - 1)) * sum((z - mean(z))^2)
    v1 + v2 } else NA_real_
  tibble(total_pred = sum(pop_w * pop_yhat), correction = sum(z) * r, var = v, weight = sum(pop_w),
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
    if(!nrow(s$gold)){
      # no hand-coded sample for this stratum (yet): its shares are the production labels, not corrected, no variance
      warning("a stratum has no hand-coded playlist: NOT corrected, no standard error")
      s$gold$pi <- numeric()
      return(s)
    }
    if("pi" %in% names(s$gold) && !anyNA(s$gold$pi)){
      # inclusion probabilities of the frame the sample was drawn from (stored at the draw, or read from the frame's
      # store): right for a subpopulation too. Drawn playlists outside the population have w = 0 (dsl_gold_in_pop()).
      if(any(s$gold$pi <= 0 | s$gold$pi > 1)) stop("stored inclusion probabilities outside (0, 1]")
    } else {
      if("pi" %in% names(s$gold) && any(!is.na(s$gold$pi))) stop("some drawn playlists have a stored inclusion probability and others not")
      pi <- dsl_inclusion(s$pop$d, nrow(s$gold))
      s$gold$pi <- pi[match(s$gold$playlist_id, s$pop$playlist_id)]
      if(anyNA(s$gold$pi)) stop("drawn playlists outside the population")
    }
    s
  })
  purrr::imap(outs, function(f, name){
    t <- purrr::map(strata, function(s) dsl_total(s$pop$w, f(mat(s$pop, "an_")),
                                                   s$gold$w, s$gold$pi, f(mat(s$gold, "an_")), f(mat(s$gold, "gold_")))) |>
      bind_rows()
    W <- sum(t$weight)
    # weight_corrected: share of the weight in strata that have hand codes AND a variance (at least two coded
    # playlists of the population). 1 = fully corrected; under 1 the estimate mixes corrected and uncorrected strata
    # (or strata corrected with a single playlist) and has no standard error; 0 = production labels only
    tibble(outcome = name, share_pred = sum(t$total_pred) / W, share_dsl = (sum(t$total_pred) + sum(t$correction)) / W,
           se = sqrt(sum(t$var)) / W, n_gold = sum(t$n_gold), n_pop = sum(t$n_pop),
           weight_corrected = sum(t$weight[t$n_gold > 0 & !is.na(t$var)]) / W)
  }) |> bind_rows() |>
    mutate(lo = share_dsl - q * se, hi = share_dsl + q * se,
           family = unname(fam_map[outcome])) |>
    select(outcome, family, share_pred, share_dsl, se, lo, hi, n_gold, n_pop, weight_corrected)
}

# Gold rows of one stratum matched to the population: the production label and w of each drawn playlist. pop: one
# row per playlist. pi: optional table (sheet, playlist_id, pi) of inclusion probabilities in the frame of the draw,
# which replaces the pi stored in the gold (NA for the older samples).
# - Without any pi (older samples, used in the population they approximate): drawn playlists outside the population
#   are dropped (counted in attr "n_dropped"), and dsl_shares() computes pi from the population.
# - With pi for every drawn playlist: the drawn playlists outside the population are KEPT with w = 0 and labels 0
#   (domain estimation: they add nothing to the correction and stay in the variance).
dsl_gold_in_pop <- function(dsl_gold, pop, sheets, pi = NULL){
  g <- filter(dsl_gold, sheet %in% sheets)
  if(!"pi" %in% names(g)) g$pi <- NA_real_
  # sheets whose inclusion probabilities were stored at the draw need no file of the frame
  if(!is.null(pi) && nrow(g) && !anyNA(g$pi)) pi <- NULL
  if(!is.null(pi)){
    # drawn playlists that are not in the frame's file were outside the frame's population (no usable title or
    # label there): they are outside this subpopulation too, and are dropped as in the frame's own estimate
    n0 <- nrow(g)
    # the frame's file must know every sheet that has hand codes, with the number of coded playlists it was solved
    # for: else it is older than the codes (cannot happen inside one pipeline run: dsl_pi_<frame> depends on the codes)
    for(sh in unique(g$sheet)){
      fs <- filter(pi, sheet == sh)
      if(!nrow(fs)) stop("the frame's inclusion probabilities have no row for sheet ", sh, ", which has hand codes: rebuild the target dsl_pi_<frame sample>")
      if("n_gold_sheet" %in% names(fs) && fs$n_gold_sheet[1] != n_distinct(g$playlist_id[g$sheet == sh]))
        stop("the frame's inclusion probabilities were computed for ", fs$n_gold_sheet[1], " coded playlists of sheet ", sh,
             " and there are ", n_distinct(g$playlist_id[g$sheet == sh]), " now: rebuild the target dsl_pi_<frame sample>")
    }
    g <- g |> select(-pi) |> inner_join(pi |> filter(sheet %in% sheets) |> distinct(sheet, playlist_id, pi),
                                          by = c("sheet", "playlist_id"), relationship = "many-to-one")
    n_noframe <- n0 - nrow(g)
  } else n_noframe <- 0L
  popj <- select(pop, -any_of("d"))
  if(nrow(g) && !anyNA(g$pi)){
    m <- left_join(g, popj, by = "playlist_id", relationship = "many-to-one")
    out <- is.na(m$w)
    m$w[out] <- 0
    # outside the domain: contribution exactly 0, whatever the hand code, contested (NA) or not made yet. dsl_total()
    # recognises these units by w = 0 and scales the correction by drawn / coded among the units of the domain only.
    for(k in grep("^an_", names(m), value = TRUE)) m[[k]][out] <- 0L
    for(k in grep("^gold_", names(m), value = TRUE)) m[[k]][out] <- 0L
    attr(m, "n_dropped") <- n_noframe; attr(m, "n_outside") <- sum(out); attr(m, "pi_source") <- "frame"
    return(m)
  }
  if(nrow(g) && any(!is.na(g$pi))) stop("some drawn playlists have a stored inclusion probability and others not")
  m <- inner_join(select(g, -pi), popj, by = "playlist_id", relationship = "many-to-one")
  attr(m, "n_dropped") <- n_noframe + nrow(g) - nrow(m); attr(m, "n_outside") <- 0L; attr(m, "pi_source") <- "population"
  m
}

# Shares of own playlists by type (table of types, RQ2), corrected with the sample's own-playlists sheet: population = the annotated
# own playlists of `playlists` (as compute_descriptive_stats; production labels are all present or all missing),
# one row per playlist id, unweighted, simple random sample.
dsl_playlist_shares <- function(playlists, dsl_gold, sheets = "personal_ctl"){
  an_cols <- paste0("an_", type_order)
  pop <- filter_personal_playlists(playlists) |> filter(if_all(all_of(an_cols), ~ !is.na(.x))) |>
    transmute(playlist_id = normid_r(playlist_id), across(all_of(an_cols)), w = 1, d = 1)
  if(anyDuplicated(pop$playlist_id)){
    message(sprintf("DSL own playlists: %d duplicated playlist ids kept once", sum(duplicated(pop$playlist_id))))
    pop <- distinct(pop, playlist_id, .keep_all = TRUE)
  }
  gold <- dsl_gold_in_pop(dsl_gold |> mutate(pi = NA_real_), pop, sheets)   # simple random sample: pi = n / N in the population
  message(sprintf("DSL own playlists: %d drawn playlists coded, %d outside the annotated own playlists (dropped)",
                  nrow(gold) + attr(gold, "n_dropped"), attr(gold, "n_dropped")))
  dsl_shares(list(list(pop = pop, gold = gold)))
}

# Inclusion probabilities of the drawn playlists of the samples proportional to plays, in THIS sample's population
# (the frame of the draw, or its approximation by today's plays): one row per sheet and drawn playlist of the
# population (sheet, playlist_id, pi, frame, pi_source, n_gold_sheet). The samples that are subpopulations of this
# one (non-sharers among respondents) take this table as their frame's probabilities: there, pi must be the
# frame's, not one recomputed from their own plays.
compute_dsl_frame_pi <- function(played_playlists, production_input_file, production_labels, dsl_gold, sheets, sample){
  pops <- played_type_populations(played_playlists, production_input_file, production_labels)
  out <- purrr::map(c("friends", "editorial"), function(src){
    g <- dsl_gold_in_pop(dsl_gold, pops[[src]], sheets[[src]])
    if(!nrow(g)) return(NULL)
    if(identical(attr(g, "pi_source"), "population")){
      pi <- dsl_inclusion(pops[[src]]$d, nrow(g))
      g$pi <- pi[match(g$playlist_id, pops[[src]]$playlist_id)]
    }
    # n_gold_sheet: coded playlists of the sheet in the hand codes when this was computed (checked by the reader)
    ng <- dsl_gold |> filter(sheet %in% sheets[[src]]) |> group_by(sheet) |> summarise(n_gold_sheet = n_distinct(playlist_id))
    g |> transmute(sheet, playlist_id, pi, frame = sample, pi_source = attr(g, "pi_source")) |> left_join(ng, by = "sheet")
  }) |> bind_rows()
  if(is.null(out) || !nrow(out)) out <- tibble(sheet = character(), playlist_id = character(), pi = numeric(),
                                               frame = character(), pi_source = character(), n_gold_sheet = integer())
  out
}
