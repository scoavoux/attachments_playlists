## Build the DEV (training) set of hand-coded playlist titles.
## Merges the first annotation round (Google Sheet "Playlists annotation", tab
## "Annotation", exported to data/Playlists annotation.xlsx) with the later gold
## standard (groundtruth_reconciliation.csv: 1,000 titles on all 9 categories +
## 1,000 on period only). Both are random draws of respondents' playlists.
##
## Output: one row per coding (not deduplicated), wide, with
##   title, title_norm, source, wave, coder, playlist_id, the 9 categories
##   (0/1, NA when the category was not coded in that source), none (1 when all
##   coded categories are 0 = unclassifiable).
## Written to data/annotation/dev_set.csv (gitignored) and uploaded to
## s3://scoavoux/records_w3/playlists_annotations_gold/ (the repo is public:
## never commit it).
##
## Workbook conventions (Samuel, 2026-12-03): one coder at a time, binary coding
## of each category, blank = 0; buffer and album dropped; inclassable dropped
## (all-zero = unclassifiable); rows with code = FALSE were not coded.
## Round-1 codes for top and mood are dropped (drift, most recent definition
## wins); owner_group gives the sample group of round-1 playlists.

suppressMessages({library(tidyverse); library(readxl)})
source("R/common_functions.R")

categories <- c("genre", "artist", "period", "context", "moment", "top", "event", "person", "mood")
fr_to_en <- c(contexte = "context", evenement = "event", personne = "person", artiste = "artist")
norm_title <- function(x) str_squish(str_to_lower(x))

# Round 1: workbook ------
wb <- read_excel("data/Playlists annotation.xlsx", sheet = "Annotation", col_types = "text") |>
  rename(any_of(setNames(names(fr_to_en), fr_to_en))) |>
  filter(code == "TRUE", !is.na(title)) |>
  mutate(across(all_of(categories), ~ as.integer(!is.na(.x))),
         source = "round1",
         wave = paste0("round1_w", as.integer(as.numeric(vague))),
         coder = coder) |>
  select(title, source, wave, coder, playlist_id, all_of(categories))

# Round 2: reconciled gold ------
gt <- read_csv("data/groundtruth_reconciliation.csv", col_types = cols(.default = "c")) |>
  mutate(valeur = as.integer(valeur)) |>
  pivot_wider(names_from = cat, values_from = valeur, values_fn = first)
gt <- gt |>
  mutate(all9 = !is.na(person),
         source = "gold",
         wave = if_else(all9, "gold_all9", "gold_period_only"),
         coder = "reconciled", playlist_id = NA_character_) |>
  select(title, source, wave, coder, playlist_id, all_of(categories))

dev <- bind_rows(wb, gt) |>
  mutate(title_norm = norm_title(title),
         n_coded = rowSums(!is.na(pick(all_of(categories)))),
         # unclassifiable as judged at coding time (computed before dropping drifted codes)
         none = if_else(n_coded == 9, as.integer(rowSums(pick(all_of(categories)), na.rm = TRUE) == 0), NA_integer_))

# Drift: the most recent definition wins (Samuel, 2026-12-03). Where the
# definition moved a lot between round 1 and the gold, round-1 codes are set to
# NA (not coded) rather than kept: top (top + date, lone hearts) and mood
# (emoji-only titles). See notes/annotation_plan.md §4c.
drop_round1 <- c("top", "mood")
dev <- dev |> mutate(across(all_of(drop_round1), ~ if_else(source == "round1", NA_integer_, .x)))

# Owner's sample group for round-1 playlists (the gold has titles only). Round 1
# was drawn from all personal playlists, not only respondents' ones.
# Read from a cached lookup: building it needs a scan of the full playlists file,
# which must only be done on the server, never on the laptop.
grp <- read_csv("data/annotation/round1_owner_group.csv", col_types = "cc")
dev <- dev |>
  mutate(playlist_id = as.character(as.numeric(playlist_id))) |>
  left_join(grp, by = "playlist_id") |>
  mutate(owner_group = if_else(source == "gold", NA_character_, owner_group)) |>
  select(title, title_norm, source, wave, coder, playlist_id, owner_group, all_of(categories), none)

dir.create("data/annotation", showWarnings = FALSE)
write_csv(dev, "data/annotation/dev_set.csv")

if (!interactive() && identical(Sys.getenv("UPLOAD_S3"), "1")) {
  s3 <- initialize_s3()
  for (f in c("data/annotation/dev_set.csv", "data/groundtruth_reconciliation.csv", "data/Playlists annotation.xlsx")) {
    key <- paste0("records_w3/playlists_annotations_gold/", basename(f))
    s3$put_object(Bucket = "scoavoux", Key = key, Body = f)
    message("uploaded ", key)
  }
}

cat("rows by wave:\n"); print(count(dev, wave))
cat("distinct normalised titles:", n_distinct(dev$title_norm), "\n")
cat("distinct titles coded on all 9:", n_distinct(dev$title_norm[!is.na(dev$person)]), "\n")
cat("round-1 codings by owner group:\n"); print(count(filter(dev, source == "round1"), wave, owner_group))
cat("positives per category (all sources, non-missing):\n")
print(dev |> summarise(across(all_of(c(categories, "none")), ~ sum(.x, na.rm = TRUE))))
