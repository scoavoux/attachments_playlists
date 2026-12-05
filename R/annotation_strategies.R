# Appendix: quality of the alternative annotation strategies of playlist titles
# (LLM with or without similar hand-coded titles, fine-tuned encoder, embeddings
# or TF-IDF with logistic regression), against the hand-coded titles.
#
# Inputs, on S3 under records_w3/playlists_annotations_gold/ (put there by
# playlist_annotation/upload_predictions.py; BERT writes its own):
#   eval_<set>.csv                    gold codes: id, title, ..., one 0/1/empty column per category
#   predictions/<set>/<strategy>.json {"<id>": ["genre", "mood", ...], ...}
# <set> is annotation_eval_set in _targets.R: "search" while tuning, the
# validation set for the final scoring. Nothing here depends on which one.
#
# Scores: per-category F1 (titles with a missing code for that category are left
# out), the mean over categories and the lowest category, on the titles that
# every strategy has predicted. 95% intervals: bootstrap over titles.

annotation_categories <- c("genre", "artist", "period", "context", "moment",
                           "top", "event", "person", "mood")

# Download the gold file and the prediction files of one evaluation set.
fetch_annotation_strategy_files <- function(strategies, eval_set,
                                            folder = "records_w3/playlists_annotations_gold",
                                            dest = "data/annotation_strategies"){
  keys <- c(gold = paste0("eval_", eval_set, ".csv"),
            setNames(paste0("predictions/", eval_set, "/", strategies$id, ".json"), strategies$id))
  purrr::map_chr(keys, function(k) fetch_s3_file(paste0(folder, "/", k), file.path(dest, k)))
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
  tibble(id = names(p), category = purrr::map(p, ~ unlist(.x) %||% character())) |>
    unnest(category, keep_empty = TRUE) |>
    mutate(pred = 1L) |>
    complete(id, category = annotation_categories, fill = list(pred = 0L)) |>
    filter(!is.na(category))
}

# One row per strategy and category (plus "Mean" and "Lowest"): F1, 95% interval, titles.
score_annotation_strategies <- function(files, strategies, n_boot = 1000, seed = 1){
  # a format = "file" target drops names: find the files by their name
  pick <- function(name){ f <- files[basename(files) == name]
                          if(length(f) != 1) stop("Missing file: ", name); f }
  gold <- read_annotation_gold(pick(basename(files[str_detect(basename(files), "^eval_.*\\.csv$")][1])))
  preds <- purrr::map(strategies$id, ~ read_annotation_predictions(pick(paste0(.x, ".json")))) |> setNames(strategies$id)
  ids <- Reduce(intersect, c(list(unique(gold$id)), purrr::map(preds, ~ unique(.x$id))))
  if(length(ids) == 0) stop("No title is shared by the gold file and all the strategies.")
  set.seed(seed)
  # bootstrap weights: how many times each title is drawn, same draws for every strategy
  W <- rmultinom(n_boot, length(ids), rep(1, length(ids)))      # titles x draws
  f1 <- function(tp, fp, fn) ifelse(2 * tp + fp + fn > 0, 2 * tp / (2 * tp + fp + fn), NA_real_)
  purrr::imap_dfr(preds, function(p, s){
    d <- gold |> filter(id %in% ids) |>
      left_join(p, by = c("id", "category")) |>
      mutate(pred = coalesce(pred, 0L))
    by_cat <- purrr::map(annotation_categories, function(k){
      x <- d |> filter(category == k)
      x <- tibble(id = ids) |> left_join(x, by = "id")     # titles without a code count zero
      tp <- coalesce(as.numeric(x$code == 1 & x$pred == 1), 0)
      fp <- coalesce(as.numeric(x$code == 0 & x$pred == 1), 0)
      fn <- coalesce(as.numeric(x$code == 1 & x$pred == 0), 0)
      list(est = f1(sum(tp), sum(fp), sum(fn)),
           boot = f1(colSums(W * tp), colSums(W * fp), colSums(W * fn)),
           n = sum(!is.na(x$code)))
    }) |> setNames(annotation_categories)
    B <- sapply(by_cat, `[[`, "boot")                          # draws x categories
    est <- sapply(by_cat, `[[`, "est")
    summ <- function(e, b) tibble(f1 = e, lo = quantile(b, .025, na.rm = TRUE), hi = quantile(b, .975, na.rm = TRUE))
    bind_rows(
      purrr::imap_dfr(by_cat, ~ summ(.x$est, .x$boot) |> mutate(category = .y, n_coded = .x$n)),
      summ(mean(est, na.rm = TRUE), rowMeans(B, na.rm = TRUE)) |> mutate(category = "Mean", n_coded = length(ids)),
      summ(min(est, na.rm = TRUE), apply(B, 1, min, na.rm = TRUE)) |>
        mutate(category = paste0("Lowest (", names(est)[which.min(est)], ")"), n_coded = length(ids))
    ) |> mutate(id = s, n_titles = length(ids))
  }) |>
    left_join(strategies, by = "id") |>
    select(id, label, family, category, f1, lo, hi, n_coded, n_titles)
}

plot_annotation_strategies <- function(scores, eval_set,
                                       filename = "output/annotation_strategies.png",
                                       table_file = "output/annotation_strategies.csv"){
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
    labs(x = "F1 (95% bootstrap interval)", y = "", colour = "",
         caption = paste0("Hand-coded titles (", eval_set, " set): ", unique(scores$n_titles),
                          " titles predicted by every strategy.")) +
    theme_minimal(base_size = 13) +
    theme(legend.position = "bottom", panel.grid.minor = element_blank())
  ggsave(filename, gg, width = 12, height = 8, bg = "white")
  c(filename, table_file)
}
