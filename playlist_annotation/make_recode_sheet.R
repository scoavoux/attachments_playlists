## Recoding sheet: round-1 titles on TOP and MOOD under the current definitions.
## Why: the definitions of top and mood drifted between round 1 and the gold;
## the most recent definition wins, so round-1 codes for these two categories are
## dropped from the DEV set (build_dev_set.R). Recoding a targeted set restores
## them. See notes/annotation_plan.md §4d.
##
## Unit: distinct round-1 titles (normalised), excluding titles already in the
## gold (coded under the current definitions). Strata (first match wins):
##   A "disagree": GPT-5.1 production label != round-1 code, on top or mood;
##   B "keyword":  title matches a top/mood keyword or heart, or is emoji-only;
##   C "audit":    random sample of the remaining titles (agreement or no
##                 model label), with known sampling fraction, to estimate the
##                 error left in the titles that are not recoded.
## Blind coding: the sheet shows neither the old codes nor the model's labels;
## rows are shuffled. The key (stratum, sampling weight, old codes, model
## labels) is written to a separate file.
## Outputs (gitignored, uploaded to S3 records_w3/playlists_annotations_gold/):
##   data/annotation/recode_top_mood.xlsx      (to code)
##   data/annotation/recode_top_mood_key.csv   (not to open while coding)

suppressMessages({library(tidyverse); library(readxl); library(openxlsx)})
source("R/common_functions.R")
if (file.exists("data/annotation/recode_top_mood.xlsx")) stop("recode_top_mood.xlsx exists (it may hold codes): delete it by hand to rebuild the sheet")
set.seed(20261203)
n_audit <- 200

norm_title <- function(x) str_squish(str_to_lower(x))
wb <- read_excel("data/Playlists annotation.xlsx", sheet = "Annotation", col_types = "text") |>
  filter(code == "TRUE", !is.na(title)) |>
  mutate(title_norm = norm_title(title), top = as.integer(!is.na(top)), mood = as.integer(!is.na(mood)))
gold <- read_csv("data/groundtruth_reconciliation.csv", col_types = cols(.default = "c")) |>
  filter(cat %in% c("top", "mood")) |> distinct(title_norm = norm_title(title))

# one row per distinct title; round-1 code = max over its codings
r1 <- wb |> group_by(title_norm) |>
  summarise(title = first(title), top_r1 = max(top), mood_r1 = max(mood), n_codings = n(), .groups = "drop") |>
  anti_join(gold, by = "title_norm")

# GPT-5.1 production labels (exact trimmed title)
s3 <- initialize_s3()
pred <- map(c("top", "mood"), function(cat){
  tmp <- tempfile(fileext = ".csv")
  s3$download_file(Bucket = "scoavoux", Key = paste0("records_w3/playlists_annotations/full_", cat, ".csv"), Filename = tmp)
  d <- read_csv(tmp, col_types = cols(.default = "c"))
  tibble(title = trimws(d[[1]]), cat = cat, pred = suppressWarnings(as.integer(d[[2]])))
}) |> bind_rows() |> filter(!is.na(pred)) |> distinct(title, cat, .keep_all = TRUE) |>
  pivot_wider(names_from = cat, values_from = pred, names_prefix = "gpt_")
r1 <- r1 |> mutate(title_trim = trimws(title)) |> left_join(pred, by = c("title_trim" = "title")) |> select(-title_trim)

# keyword / heart / emoji-only flags
kw_top  <- regex(paste0("\\btop\\b|\\bbest\\b|meilleur|favori|\\bfav|coups? de c(oe|œ)urs?|\\bcdc\\b|pr[ée]f[ée]r|",
                        "essentiel|s[ée]lection|en boucle|\\bloved?\\b|\\bbangers?\\b|p[ée]pites?|\\bfrappes?\\b|",
                        "l[ée]gende|cr[èe]me|merveille|\\bpure?\\b|\\bhits?\\b|classiques?|classics?|perles?"), ignore_case = TRUE)
kw_mood <- regex(paste0("chill|d[ée]tente|relax|calme|\\bzen\\b|motiv|\\bmood|ambiance|vibes?\\b|feel|happy|\\bsad\\b|",
                        "triste|\\bjoie|[ée]nergi|peace|nostalg|m[ée]lancol|[ée]motion|douceur|\\bdoux\\b|\\bcool\\b|",
                        "[àa] ?fond|humeur|good ?vibes|\\blove\\b|amour|spleen|rage|col[èe]re|tranquil|s[ée]r[ée]nit|",
                        "apais|bonne humeur|feel ?good|sunshine|soleil|reveries?|r[êe]v"), ignore_case = TRUE)
hearts  <- "[❤♥♡\U0001F493-\U0001F49F\U0001F5A4\U0001F90D\U0001F90E\U0001F9E1❣]"
r1 <- r1 |> mutate(
  emoji_only = !str_detect(title, "[\\p{L}\\p{N}]"),
  has_heart  = str_detect(title, hearts),
  kw = str_detect(title, kw_top) | str_detect(title, kw_mood) | has_heart | emoji_only,
  disagree = (!is.na(gpt_top) & gpt_top != top_r1) | (!is.na(gpt_mood) & gpt_mood != mood_r1),
  stratum = case_when(disagree ~ "A_disagree", kw ~ "B_keyword", TRUE ~ "C_rest"))

rest <- filter(r1, stratum == "C_rest")
audit_ids <- sample(rest$title_norm, min(n_audit, nrow(rest)))
r1 <- r1 |> mutate(
  selected = stratum != "C_rest" | title_norm %in% audit_ids,
  stratum = if_else(stratum == "C_rest" & selected, "C_audit", stratum),
  weight = case_when(stratum == "C_audit" ~ nrow(rest) / length(audit_ids), selected ~ 1, TRUE ~ NA_real_))

cat("Distinct round-1 titles (not in gold):", nrow(r1), "\n")
print(count(r1, stratum, selected))
cat("with a GPT-5.1 label:", sum(!is.na(r1$gpt_top)), "\n"); print(count(r1, stratum, has_gpt = !is.na(gpt_top), selected))

# Sheet ------
sel <- r1 |> filter(selected) |> slice_sample(prop = 1) |> mutate(row_id = row_number())
sheet <- sel |> transmute(row_id, title, top = NA_character_, mood = NA_character_, comment = NA_character_)
key <- sel |> select(row_id, title, title_norm, stratum, weight, n_codings, top_r1, mood_r1, gpt_top, gpt_mood, kw, emoji_only, has_heart)

instructions <- tibble(Instructions = c(
  "Recode TOP and MOOD only, under the CURRENT definitions (the gold standard's, i.e. the most recent).",
  "Values: 1 = belongs, 0 = does not, ? = boundary case where either answer is defensible (hesitation).",
  "Code from the title alone, as in the earlier rounds. Use the comment column for a boundary case you want to discuss.",
  "Do not look at recode_top_mood_key.csv while coding (old codes and model labels).",
  "",
  "TOP (current prompt): the title says the playlist holds the author's favourite tracks (coups de coeur, top, en boucle,",
  "sélection, essentiels, bangers, frappes, etc.), incl. favourites of one artist or one genre ('Mon top d'Orelsan').",
  "Not top: only an artist or genre name. Gold-standard practice: 'top + date' (Top 2013) is top (and moment).",
  "Open question: a lone heart or emoji ('D ❤️', '💗').",
  "",
  "MOOD (current prompt): the title explicitly says the music is gathered to produce a state of mind, mood, emotion or",
  "ambiance. Not mood: activity or moment (soirée, sport, Noël, dodo), favourites, a lone heart (unless broken heart).",
  "Open questions: emoji-only titles ('😇', '✌', '☀️'); titles that are both an activity and an affect ('Detente bain').",
  "Possible song/album titles ('Make it easy'): decide whether the title reads as a mood or as a reference."))

wbk <- createWorkbook()
addWorksheet(wbk, "Recode"); writeData(wbk, "Recode", sheet)
setColWidths(wbk, "Recode", cols = 1:5, widths = c(8, 50, 8, 8, 40)); freezePane(wbk, "Recode", firstRow = TRUE)
dataValidation(wbk, "Recode", cols = 3:4, rows = 2:(nrow(sheet) + 1), type = "list", value = '"1,0,?"')
addWorksheet(wbk, "Instructions"); writeData(wbk, "Instructions", instructions); setColWidths(wbk, "Instructions", 1, 120)
dir.create("data/annotation", showWarnings = FALSE)
saveWorkbook(wbk, "data/annotation/recode_top_mood.xlsx", overwrite = TRUE)
write_csv(key, "data/annotation/recode_top_mood_key.csv")

if (identical(Sys.getenv("UPLOAD_S3"), "1")) {
  for (f in c("data/annotation/recode_top_mood.xlsx", "data/annotation/recode_top_mood_key.csv")) {
    s3$put_object(Bucket = "scoavoux", Key = paste0("records_w3/playlists_annotations_gold/", basename(f)), Body = f)
    message("uploaded ", basename(f))
  }
}
cat("Sheet rows:", nrow(sheet), "\n")
