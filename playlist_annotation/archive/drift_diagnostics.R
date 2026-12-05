## Drift diagnostics on the DEV set (data/annotation/dev_set.csv, see build_dev_set.R).
## Ad hoc exploration (not pipeline numbers). Outputs: data/annotation/drift_*.csv
##  1. prevalence of each category by wave and by coder (round 1);
##  2. GPT-5.1 production labels vs hand codes, by wave and by coder;
##  3. titles coded more than once by different coders (natural double coding):
##     agreement, kappa, positive specific agreement;
##  4. few-shot example titles found in each source.

suppressMessages({library(tidyverse)})
source("R/common_functions.R")
categories <- c("genre", "artist", "period", "context", "moment", "top", "event", "person", "mood")

dev <- read_csv("data/annotation/dev_set.csv", col_types = cols(.default = "c")) |>
  mutate(across(all_of(c(categories, "none")), as.integer))
long <- dev |> pivot_longer(all_of(c(categories, "none")), names_to = "category", values_to = "code") |>
  filter(!is.na(code))

# 1. Prevalence ------
prev <- function(d, ...) d |> group_by(category, ...) |>
  summarise(n = n(), pos = sum(code), prev = mean(code), .groups = "drop") |>
  mutate(se = sqrt(prev * (1 - prev) / n), lo = prev - 1.96 * se, hi = prev + 1.96 * se)
prev_wave  <- prev(long, wave)
prev_coder <- prev(filter(long, source == "round1"), coder)
write_csv(prev_wave, "data/annotation/drift_prevalence_by_wave.csv")
write_csv(prev_coder, "data/annotation/drift_prevalence_by_coder.csv")

# 2. GPT-5.1 production labels ------
s3 <- initialize_s3()
pred <- map(categories, function(cat){
  tmp <- tempfile(fileext = ".csv")
  s3$download_file(Bucket = "scoavoux", Key = paste0("records_w3/playlists_annotations/full_", cat, ".csv"), Filename = tmp)
  d <- read_csv(tmp, col_types = cols(.default = "c"))
  names(d)[1] <- "title"
  tibble(title = trimws(d$title), category = cat, pred = suppressWarnings(as.integer(d[[2]])))
}) |> bind_rows() |> filter(!is.na(pred)) |> distinct(title, category, .keep_all = TRUE)

m <- long |> filter(category != "none") |> mutate(title = trimws(title)) |>
  inner_join(pred, by = c("title", "category"))
metrics <- function(d, ...) d |> group_by(category, ...) |>
  summarise(n = n(), gold_pos = sum(code), tp = sum(pred & code), fp = sum(pred & !code), fn = sum(!pred & code),
            .groups = "drop") |>
  mutate(precision = tp / (tp + fp), recall = tp / (tp + fn), f1 = 2 * precision * recall / (precision + recall),
         prev_ratio = recall / precision)
cov <- long |> filter(category != "none") |> mutate(title = trimws(title)) |> count(wave, name = "n_coded") |>
  left_join(m |> count(wave, name = "n_matched"), by = "wave")
cat("Coverage of hand codes by GPT-5.1 production labels (rows x categories):\n"); print(cov)
met_wave  <- metrics(m, wave)
met_coder <- metrics(filter(m, source == "round1"), coder)
write_csv(met_wave, "data/annotation/drift_gpt51_by_wave.csv")
write_csv(met_coder, "data/annotation/drift_gpt51_by_coder.csv")

# 3. Natural double coding: same title coded by different coders ------
kappa <- function(a, b){ po <- mean(a == b); pe <- mean(a) * mean(b) + (1 - mean(a)) * (1 - mean(b)); (po - pe) / (1 - pe) }
psa <- function(a, b) 2 * sum(a & b) / (sum(a) + sum(b))   # positive specific agreement
r1 <- long |> filter(source == "round1", coder %in% c("SC", "JSB"), category != "none") |>
  group_by(title_norm, category, coder) |> summarise(code = as.integer(mean(code) >= .5), .groups = "drop") |>
  pivot_wider(names_from = coder, values_from = code) |> filter(!is.na(SC), !is.na(JSB))
agree_sc_jsb <- r1 |> group_by(category) |>
  summarise(n_titles = n(), pos_SC = sum(SC), pos_JSB = sum(JSB), agree = mean(SC == JSB),
            kappa = kappa(SC, JSB), psa = psa(SC, JSB), .groups = "drop")
x <- long |> filter(category != "none", wave %in% c("round1_w1", "round1_w2", "gold_all9", "gold_period_only")) |>
  mutate(src = if_else(source == "round1", "round1", "gold")) |>
  group_by(title_norm, category, src) |> summarise(code = as.integer(mean(code) >= .5), .groups = "drop") |>
  pivot_wider(names_from = src, values_from = code) |> filter(!is.na(round1), !is.na(gold))
agree_r1_gold <- x |> group_by(category) |>
  summarise(n_titles = n(), pos_round1 = sum(round1), pos_gold = sum(gold), agree = mean(round1 == gold),
            kappa = kappa(round1, gold), psa = psa(round1, gold), .groups = "drop")
write_csv(bind_rows(mutate(agree_sc_jsb, pair = "SC vs JSB (round 1, same title)"),
                    mutate(agree_r1_gold, pair = "round 1 vs gold (same title)")),
          "data/annotation/drift_repeated_titles_agreement.csv")

# 4. Few-shot examples in each source ------
ex <- map(list.files("playlist_annotation/prompts", full.names = TRUE), function(f){
  t <- read_file(f)
  e <- str_match_all(t, "titre:\\s*(.+?)\\s*(?:\\n|\\*\\*|$)")[[1]][, 2]
  tibble(prompt = basename(f), title_norm = str_squish(str_to_lower(str_remove_all(e, "\\*"))))
}) |> bind_rows() |> filter(!str_detect(title_norm, "\\{title\\}"))
leak <- ex |> left_join(dev |> distinct(title_norm, wave), by = "title_norm", relationship = "many-to-many") |>
  count(prompt, wave)
write_csv(leak, "data/annotation/drift_fewshot_leakage.csv")

options(width = 160, pillar.width = 160)
cat("\n== Prevalence by wave ==\n")
print(prev_wave |> select(category, wave, prev) |> pivot_wider(names_from = wave, values_from = prev) |> mutate(across(where(is.numeric), ~ round(.x, 3))))
cat("\n== Prevalence by coder (round 1) ==\n")
print(prev_coder |> select(category, coder, n, prev) |> pivot_wider(names_from = coder, values_from = c(n, prev)) |> mutate(across(starts_with("prev"), ~ round(.x, 3))))
cat("\n== GPT-5.1 F1 by wave ==\n")
print(met_wave |> select(category, wave, f1) |> pivot_wider(names_from = wave, values_from = f1) |> mutate(across(where(is.numeric), ~ round(.x, 3))))
cat("\n== GPT-5.1 recall/precision (prevalence ratio) by wave ==\n")
print(met_wave |> select(category, wave, prev_ratio) |> pivot_wider(names_from = wave, values_from = prev_ratio) |> mutate(across(where(is.numeric), ~ round(.x, 2))))
cat("\n== GPT-5.1 precision / recall by wave ==\n")
print(met_wave |> transmute(category, wave, pr = sprintf("%.2f/%.2f", precision, recall)) |> pivot_wider(names_from = wave, values_from = pr))
cat("\n== GPT-5.1 F1 by coder (round 1) ==\n")
print(met_coder |> select(category, coder, f1) |> pivot_wider(names_from = coder, values_from = f1) |> mutate(across(where(is.numeric), ~ round(.x, 3))))
cat("\n== Same title, different coders ==\n")
print(agree_sc_jsb |> mutate(across(where(is.double), ~ round(.x, 2))))
print(agree_r1_gold |> mutate(across(where(is.double), ~ round(.x, 2))))
cat("\n== Few-shot example titles by source ==\n")
print(leak |> pivot_wider(names_from = wave, values_from = n, values_fill = 0))
