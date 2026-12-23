# Appendix: quality of the alternative annotation strategies of playlist titles
# (LLM with or without similar hand-coded titles, fine-tuned encoder, embeddings
# or TF-IDF with logistic regression), against the hand-coded titles.
#
# Predictions are kept on S3, outside the targets store, under
#   records_w3/playlists_annotations_gold/predictions/<set>/<strategy>.json   {"<id>": ["genre", ...] or null (unanswered)}
# and every run of tar_make() fetches them (annotation_prediction()). They are
# computed again only when annotation_compute (in _targets.R) says so for that
# kind of strategy: paid LLM calls, GPU fine-tuning, embeddings. A computed
# prediction is uploaded there before being fetched. LLM answers are cached in
# llm_cache.sqlite (same folder), so a recomputation pays only for prompts never
# sent before.
# <set> is "search" (tuning, annotation_strategy_scores) or a validation sample
# (annotation_validation_scores, fetched by fetch_validation_predictions()).
#
# Scores: per-category F1 (titles with a missing code for that category are left
# out), the mean over categories and the lowest category, on the titles that
# every strategy has predicted. 95% intervals: bootstrap over titles.

annotation_s3_folder <- "records_w3/playlists_annotations_gold"

# Run a Python script of playlist_annotation/ from the code folder; stop if it fails.
run_python <- function(script, args){
  cmd <- c(file.path("playlist_annotation", script), args)
  message("python3 ", paste(cmd, collapse = " "))
  status <- system2("python3", shQuote(cmd))
  if(!identical(as.integer(status), 0L)) stop("python3 ", script, " failed (exit status ", status, ")")
  invisible(TRUE)
}

# Compute one strategy's predictions on eval_<eval_set>.csv (written by
# write_annotation_eval_sets() in data/annotation/); returns the local JSON file.
#   llm       args = "<runner script> --model ... --prompt ... [--knn K]"; answers cached in llm_cache.sqlite
#   baseline  args = "tfidf" | "emb <embedding model>" | "both <embedding model>"
#   bert      args = "--models <model>" (needs a GPU)
compute_annotation_prediction <- function(id, kind, args, eval_set, runs = "data/annotation/runs"){
  if(eval_set == "check") stop("The check set is held back: no more scorings on it.")
  a <- strsplit(args, " +")[[1]]
  if(kind == "llm"){
    cache <- file.path(runs, "cache.sqlite"); cache_key <- paste0(annotation_s3_folder, "/llm_cache.sqlite")
    sync_llm_cache(cache, cache_key)
    run_python(a[1], c(id, a[-1], "--set", eval_set, "--force"))
    initialize_s3()$put_object(Bucket = "scoavoux", Key = cache_key, Body = cache)
  } else if(kind == "baseline"){
    run_python("baselines.py", c(a, if(eval_set != "search") c("--predict", eval_set)))
  } else if(kind == "bert"){
    run_python("bert_baseline.py", c("--data", "data/annotation/eval_search.csv", a, "--out", runs,
                                      if(eval_set != "search") c("--predict-data", paste0("data/annotation/eval_", eval_set, ".csv"))))
  } else stop("Strategy ", id, " (", kind, ") cannot be computed here: its predictions are only fetched.")
  out <- file.path(runs, id, paste0("pred_", eval_set, ".json"))
  if(!file.exists(out)) stop("No prediction file ", out, ": does the id match the name the script writes?")
  out
}

# Bring the S3 copy of the LLM cache into the local one before a run (answers missing locally are added; local
# answers are kept), so that the upload after the run never drops answers made on another machine.
sync_llm_cache <- function(cache, cache_key){
  if(!s3_exists(cache_key)) return(invisible(cache))
  if(!file.exists(cache)) return(invisible(fetch_s3_file(cache_key, cache)))
  tmp <- tempfile(fileext = ".sqlite"); on.exit(unlink(tmp))
  fetch_s3_file(cache_key, tmp)
  status <- system2("python3", c("-c", shQuote(paste0(
    "import sqlite3, sys; d = sqlite3.connect(sys.argv[1]); ",
    "d.execute('CREATE TABLE IF NOT EXISTS c (k TEXT PRIMARY KEY, text TEXT, cost REAL, out INTEGER)'); ",
    "d.execute('ATTACH ? AS s', (sys.argv[2],)); d.execute('INSERT OR IGNORE INTO c SELECT * FROM s.c'); d.commit()")),
    shQuote(cache), shQuote(tmp)))
  if(!identical(as.integer(status), 0L)) stop("Could not merge the S3 LLM cache into ", cache)
  invisible(cache)
}

# One GPU run for the fine-tuned model: 10-fold CV on the search titles, then one model trained on all of them predicts
# every validation set; uploads each prediction where annotation_prediction() fetches it. Run on a GPU service after
# tar_make() (which writes the eval files): source the R/ files, then compute_bert_validation().
# The id is the name bert_baseline.py writes (bert_<model name>), as in annotation_strategies (_targets.R).
compute_bert_validation <- function(model = "FacebookAI/xlm-roberta-large", sets = unname(annotation_validation_samples),
                                    runs = "data/annotation/runs", dry_run = FALSE){
  id <- paste0("bert_", basename(model))
  files <- paste0("data/annotation/eval_", c("search", sets), ".csv")
  if(any(!file.exists(files))) stop("Missing eval files (run tar_make() first): ", paste(files[!file.exists(files)], collapse = ", "))
  run_python("bert_baseline.py", c("--data", files[1], "--models", model, "--out", runs, "--predict-data", files[-1], if(dry_run) "--dry-run"))
  if(dry_run) return(invisible(file.path(runs, paste0(id, "_DRYRUN"))))
  s3 <- initialize_s3()
  for(set in c("search", sets)){
    out <- file.path(runs, id, paste0("pred_", set, ".json")); if(!file.exists(out)) stop("No prediction file ", out)
    s3$put_object(Bucket = "scoavoux", Key = paste0(annotation_s3_folder, "/predictions/", set, "/", id, ".json"), Body = out)
    message("uploaded ", set)
  }
  invisible(TRUE)
}

# Fetch (and first compute and upload, when compute is TRUE) one strategy's
# predictions. eval_files, deps and etags are passed only so that targets reruns this
# when the gold codes, the scripts or the prompts change, or when a file changes on S3
# (s3_etags). With compute TRUE, the run after a computation recomputes once (the upload
# changed the ETag); LLM answers then come from the cache.
annotation_prediction <- function(id, kind, args, eval_set, compute, eval_files, deps, etags = NULL){
  key <- paste0(annotation_s3_folder, "/predictions/", eval_set, "/", id, ".json")
  if(isTRUE(compute) && kind != "fixed"){
    out <- compute_annotation_prediction(id, kind, args, eval_set)
    initialize_s3()$put_object(Bucket = "scoavoux", Key = key, Body = out)
  }
  fetch_s3_file(key, file.path("data/annotation_strategies", eval_set, paste0(id, ".json")))
}

read_annotation_gold <- function(file){
  read_csv(file, col_types = cols(.default = col_character())) |>
    select(id, all_of(annotation_categories)) |>
    pivot_longer(-id, names_to = "category", values_to = "code") |>
    filter(!is.na(code), code != "") |>
    mutate(code = as.integer(code))
}

read_annotation_predictions <- function(file){
  p <- jsonlite::fromJSON(file, simplifyVector = FALSE)
  p <- p[!vapply(p, is.null, TRUE)]     # unanswered titles (null): not scored; [] = no category
  tibble(id = names(p), category = purrr::map(p, ~ unlist(.x) %||% character())) |>
    unnest(category, keep_empty = TRUE) |>
    mutate(pred = 1L) |>
    complete(id, category = annotation_categories, fill = list(pred = 0L)) |>
    filter(!is.na(category))
}

# Predictions are joined to the gold on id, which is a rank in the eval file: a changed eval file would silently
# shift them. Stop if a prediction id is not in the gold file, or if a computed strategy misses gold titles other
# than those left out as prompt examples (run_experiment.py drops the titles equal to a « » term of the prompt).
check_prediction_ids <- function(gold_file, pred_files, strategies){
  g <- read_csv(gold_file, col_types = cols(.default = col_character()))
  prompts <- unique(na.omit(stringr::str_extract(strategies$args, "(?<=--prompt )\\S+")))
  terms <- unlist(purrr::map(prompts, ~ stringr::str_match_all(paste(readLines(.x, warn = FALSE), collapse = "\n"), "«\\s*(.+?)\\s*»")[[1]][, 2]))
  terms <- stringr::str_squish(tolower(terms))
  example_ids <- if("title_norm" %in% names(g)) g$id[g$title_norm %in% terms] else character()
  purrr::walk2(pred_files, strategies$kind, function(f, kind){
    p <- names(jsonlite::fromJSON(f, simplifyVector = FALSE))
    extra <- setdiff(p, g$id)
    if(length(extra)) stop(basename(f), ": ", length(extra), " prediction ids are not in ", basename(gold_file),
                           " (eval file changed since the predictions were made?)")
    miss <- setdiff(setdiff(g$id, p), example_ids)
    if(kind != "fixed" && length(miss)) stop(basename(f), ": ", length(miss), " titles of ", basename(gold_file),
                                             " have no prediction (eval file changed since the predictions were made?)")
  })
  invisible(TRUE)
}

# One row per strategy and category (plus "Mean" and "Lowest"): F1, 95% interval, titles; for the 9 categories,
# the balance (predicted / true prevalence, ratio) with its interval; and the paired difference in F1 between the
# main strategy (family "Main strategy") and this one (diff, same bootstrap draws: the go/no-go criterion 3 on "Mean").
score_annotation_strategies <- function(gold_file, files, strategies, n_boot = 1000, seed = 1){
  # a format = "file" target drops names: find the files by their name
  pick <- function(name){ f <- files[basename(files) == name]
                          if(length(f) != 1) stop("Missing file: ", name); f }
  gold <- read_annotation_gold(gold_file)
  check_prediction_ids(gold_file, purrr::map_chr(strategies$id, ~ pick(paste0(.x, ".json"))), strategies)
  preds <- purrr::map(strategies$id, ~ read_annotation_predictions(pick(paste0(.x, ".json")))) |> setNames(strategies$id)
  ids <- Reduce(intersect, c(list(unique(gold$id)), purrr::map(preds, ~ unique(.x$id))))
  if(length(ids) == 0) stop("No title is shared by the gold file and all the strategies.")
  set.seed(seed)
  # bootstrap weights: how many times each title is drawn, same draws for every strategy
  W <- rmultinom(n_boot, length(ids), rep(1, length(ids)))      # titles x draws
  # F1 is undefined (NA) when the gold has no positive (tp + fn = 0), whatever the strategy predicts: otherwise a
  # single false positive gives 0 to one strategy while another, predicting nothing, drops the category from its mean
  f1 <- function(tp, fp, fn) ifelse(tp + fn > 0, 2 * tp / (2 * tp + fp + fn), NA_real_)
  q <- function(b, p) unname(quantile(b, p, na.rm = TRUE))
  res <- purrr::imap(preds, function(p, s){
    d <- gold |> filter(id %in% ids) |>
      left_join(p, by = c("id", "category")) |>
      mutate(pred = coalesce(pred, 0L))
    by_cat <- purrr::map(annotation_categories, function(k){
      x <- d |> filter(category == k)
      x <- tibble(id = ids) |> left_join(x, by = "id")     # titles without a code count zero
      tp <- coalesce(as.numeric(x$code == 1 & x$pred == 1), 0)
      fp <- coalesce(as.numeric(x$code == 0 & x$pred == 1), 0)
      fn <- coalesce(as.numeric(x$code == 1 & x$pred == 0), 0)
      # balance on the titles with a code: predicted positives / true positives
      pp <- coalesce(as.numeric(!is.na(x$code) & x$pred == 1), 0); tt <- coalesce(as.numeric(x$code == 1), 0)
      list(est = f1(sum(tp), sum(fp), sum(fn)),
           boot = f1(colSums(W * tp), colSums(W * fp), colSums(W * fn)),
           ratio = if(sum(tt) > 0) sum(pp) / sum(tt) else NA_real_, ratio_boot = ifelse(colSums(W * tt) > 0, colSums(W * pp) / colSums(W * tt), NA_real_),
           n = sum(!is.na(x$code)))
    }) |> setNames(annotation_categories)
    B <- sapply(by_cat, `[[`, "boot")                          # draws x categories
    est <- sapply(by_cat, `[[`, "est")
    list(by_cat = by_cat, est = est,
         boot = cbind(B, Mean = rowMeans(B, na.rm = TRUE), Lowest = apply(B, 1, min, na.rm = TRUE)))
  })
  main <- strategies$id[strategies$family == "Main strategy"][1]
  purrr::imap_dfr(res, function(r, s){
    lowest <- paste0("Lowest (", names(r$est)[which.min(r$est)], ")")
    out <- bind_rows(
      purrr::imap_dfr(r$by_cat, ~ tibble(category = .y, f1 = .x$est, lo = q(.x$boot, .025), hi = q(.x$boot, .975),
                                         ratio = .x$ratio, ratio_lo = q(.x$ratio_boot, .025), ratio_hi = q(.x$ratio_boot, .975),
                                         n_coded = .x$n)),
      tibble(category = c("Mean", lowest), f1 = c(mean(r$est, na.rm = TRUE), min(r$est, na.rm = TRUE)),
             lo = NA_real_, hi = NA_real_, n_coded = length(ids)))
    out$lo[out$category == "Mean"] <- q(r$boot[, "Mean"], .025); out$hi[out$category == "Mean"] <- q(r$boot[, "Mean"], .975)
    out$lo[out$category == lowest] <- q(r$boot[, "Lowest"], .025); out$hi[out$category == lowest] <- q(r$boot[, "Lowest"], .975)
    # paired difference main - this strategy (0 for the main strategy itself; none for "Lowest")
    col <- c(annotation_categories, "Mean")
    dd <- res[[main]]$boot[, col, drop = FALSE] - r$boot[, col, drop = FALSE]
    de <- c(res[[main]]$est, Mean = mean(res[[main]]$est, na.rm = TRUE)) - c(r$est, Mean = mean(r$est, na.rm = TRUE))
    out |> left_join(tibble(category = col, diff = unname(de[col]), diff_lo = apply(dd, 2, q, .025), diff_hi = apply(dd, 2, q, .975)),
                     by = "category") |>
      mutate(id = s, n_titles = length(ids))
  }) |>
    left_join(strategies, by = "id") |>
    select(id, label, family, category, f1, lo, hi, ratio, ratio_lo, ratio_hi, diff, diff_lo, diff_hi, n_coded, n_titles)
}

plot_annotation_strategies <- function(scores, eval_set,
                                       filename = out_path("meth_annot_strategies_search.png"),
                                       table_file = out_path("meth_annot_strategies_search.csv")){
  write_csv(scores, table_file)
  d <- scores |>
    mutate(panel = case_when(category == "Mean" ~ "Mean F1",
                             str_starts(category, "Lowest") ~ "Lowest category",
                             TRUE ~ category),
           panel = factor(panel, levels = c("Mean F1", "Lowest category", annotation_categories)),
           family = fct_inorder(family),
           label = fct_reorder(label, if_else(category == "Mean", f1, NA_real_), .fun = max, .na_rm = TRUE))
  lowest <- d |> filter(panel == "Lowest category") |>
    mutate(which = str_remove_all(category, "Lowest \\(|\\)"))
  gg <- ggplot(d, aes(f1, label, colour = family)) +
    geom_errorbar(aes(xmin = lo, xmax = hi), width = 0, orientation = "y") +
    geom_point(size = 2) +
    geom_text(data = lowest, aes(x = hi, label = which), hjust = -0.15, size = 3, show.legend = FALSE) +
    facet_wrap(~ panel, ncol = 4) +
    scale_x_continuous(limits = c(NA, 1), breaks = seq(0, 1, .1)) +
    scale_colour_manual(values = strategy_colours) +
    labs(x = "F1 (95% bootstrap interval)", y = "", colour = "",
         caption = paste0("Hand-coded titles (", eval_set, " set): ", unique(scores$n_titles),
                          " titles predicted by every strategy.")) +
    theme_minimal(base_size = 13) +
    theme(legend.position = "bottom", panel.grid.minor = element_blank())
  ggsave(filename, gg, width = 12, height = 8, bg = "white")
  c(filename, table_file)
}

# Validation samples scored one by one and pooled (round 2, 2026-12-12). Each strategy's predictions for each sample are
# fetched from S3 (predictions/<set>/<id>.json); "fixed" strategies have none for the validation sets. A strategy with
# no predictions yet for a sample (e.g. BERT before its GPU run) is left out of that sample and of the pools that
# contain it. editorial_all = the pilot (draws 1-50) + editorial (draws 51-200): one draw of 200 editorial playlists,
# proportional to plays, without replacement.
annotation_validation_samples <- c(personal = "validation_personal", personal_ctl = "validation_personal_ctl",
                                   pilot = "validation_pilot", editorial = "validation_editorial",
                                   friends = "validation_friends_ctl")
annotation_validation_pools <- list(personal_all = c("personal", "personal_ctl"),
                                    editorial_all = c("pilot", "editorial"),
                                    all = c("personal", "personal_ctl", "pilot", "editorial", "friends"))

fetch_validation_predictions <- function(strategies, sets = annotation_validation_samples){
  ids <- strategies$id[strategies$kind != "fixed"]
  have <- list_s3_objects(paste0(annotation_s3_folder, "/predictions/"))[["Key"]]
  grid <- tidyr::expand_grid(set = unname(sets), id = ids) |>
    mutate(key = paste0(annotation_s3_folder, "/predictions/", set, "/", id, ".json")) |>
    filter(key %in% have)
  purrr::map2_chr(grid$key, file.path("data/annotation_strategies", grid$set, paste0(grid$id, ".json")), fetch_s3_file)
}

# Pooled sets: ids prefixed by their set (written to a temporary folder, codes only), then the same paired bootstrap.
score_validation_samples <- function(eval_files, pred_files, strategies,
                                     samples = annotation_validation_samples, pools = annotation_validation_pools){
  strategies <- strategies |> filter(kind != "fixed")
  gold_of <- function(set){ f <- eval_files[basename(eval_files) == paste0("eval_", set, ".csv")]
                            if(length(f) != 1) stop("Missing eval file for ", set); f }
  pred_of <- function(set) pred_files[basename(dirname(pred_files)) == set]
  have <- function(sets) strategies |>      # strategies with predictions for every one of these sets
    filter(purrr::map_lgl(id, function(i) all(purrr::map_lgl(sets, ~ paste0(i, ".json") %in% basename(pred_of(.x))))))
  pool <- function(name, sets){
    d <- file.path(tempdir(), "validation_pools", name); dir.create(d, recursive = TRUE, showWarnings = FALSE)
    g <- purrr::map_dfr(sets, ~ read_csv(gold_of(.x), col_types = cols(.default = col_character())) |>
                          select(id, title_norm, all_of(annotation_categories)) |> mutate(id = paste0(.x, "_", id)))
    write_csv(g, file.path(d, "gold.csv"))
    st <- have(sets)
    files <- purrr::map_chr(st$id, function(i){
      p <- unlist(purrr::map(unname(sets), function(s){
        x <- jsonlite::fromJSON(file.path("data/annotation_strategies", s, paste0(i, ".json")), simplifyVector = FALSE)
        setNames(x, paste0(s, "_", names(x))) }), recursive = FALSE)
      out <- file.path(d, paste0(i, ".json")); jsonlite::write_json(p, out, auto_unbox = TRUE, null = "null"); out })
    list(gold = file.path(d, "gold.csv"), files = files, strategies = st)
  }
  runs <- c(purrr::map(samples, ~ list(gold = gold_of(.x), files = pred_of(.x), strategies = have(.x))),
            purrr::imap(pools, ~ pool(.y, unname(samples[.x]))))
  runs <- runs[purrr::map_lgl(runs, ~ any(.x$strategies$family == "Main strategy"))]   # nothing to compare yet
  purrr::imap_dfr(runs, ~ score_annotation_strategies(.x$gold, .x$files, .x$strategies) |> mutate(sample = .y)) |>
    mutate(sample = factor(sample, names(runs)))
}
