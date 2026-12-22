# User-level data ------
make_survey_data <- function(){
  require(tidyverse)
  s3 <- initialize_s3()
  f <- s3$get_object(Bucket = "scoavoux", 
                     Key = "records_w3/survey/RECORDS_Wave3_apr_june_23_responses_corrected.csv")
  survey <- f$Body %>% rawToChar() %>% data.table::fread() %>% tibble()
  
  # filter only 
  survey <- survey %>% 
    filter(Progress == 100,
           country == "FR")
  return(survey)
}


# Analysis samples ------
# Three samples, built the same way, computed in ONE pipeline run (decision 2026-12-19: one extract and one set of
# passes over the plays for all users; each sample is a filter on the results):
#   "nonsharers"   MAIN sample since 2026-12-18 (notes/sample_switch_plan.md): the respondents who declare a single
#                  user of their account (params$single_user_values of the survey variable params$sharing_var)
#   "respondents"  the survey respondents (complete answers, survey country FR)
#   "control"      the control group (flag is_in_control_group of the group file): users drawn among the users
#                  solicited for the survey, not surveyed. Main sample from 2026-11-30 to 2026-12-18; now the
#                  appendix on selection. Members who are also respondents are kept.
# For the three, "located in France" = share of plays with country = 'FR' >= params$min_share_fr in the
# streams_short part- files (calibration 2026-11-30, scripts/control_group_audit.R: 99.6% of respondents with survey
# country FR have >= 90% of FR plays).
# CELLS: every user of at least one sample is in exactly one cell, named by the samples it belongs to: "c" (control
# only), "r" (respondent with several declared users or no answer), "rn" (respondent, single user), "cr", "crn".
# (And excluded_cell, "x", for the excluded users: in no sample.)
# A sample is a union of cells (sample_cells()). The passes over the plays whose results are sums over users give
# their results by cell (R/analyze_favorites.R, fr_bucket_loop()); a sample's result is the sum over its cells.
# EXCLUDED: users who own a playlist of the editorial file under a Deezer editor or brand account (a work account
# of the platform's curators, decided 2026-12-20; find_editor_accounts()), and the former curators of a hand-made
# list (decided 2026-12-22; add_former_curators()). They stay in the stream extract, in the cell excluded_cell,
# which belongs to no sample.
group_key <- "records_w3/survey/RECORDS_hashed_user_group.parquet"
excluded_cell <- "x"
sample_names <- c("nonsharers", "respondents", "control")
sample_letters <- c(control = "c", respondents = "r", nonsharers = "n")
sample_uses_survey <- function(sample) sample %in% c("respondents", "nonsharers")
# cells of a sample, among the cells given
sample_cells <- function(sample, cells = c("c", "r", "rn", "cr", "crn")){
  stopifnot(sample %in% sample_names)
  unique(cells[grepl(sample_letters[[sample]], cells, fixed = TRUE)])
}

# Declared number of users of the account, from the survey (one row per respondent of `survey`):
# account_users (ordered: 1 < 2 < 3 < more than 3; NA when the answer is empty) and single_user.
make_survey_sharing <- function(survey, params){
  v <- as.character(survey[[params$sharing_var]])
  lev <- c("1", "2", "3", "plus de 3")
  if(length(setdiff(unique(v[!is.na(v) & v != ""]), lev)))
    stop("unexpected values of ", params$sharing_var, ": ", paste(setdiff(unique(v), lev), collapse = ", "))
  tibble(hashed_id = survey$hashed_id,
         account_users = factor(if_else(v == "", NA_character_, v), levels = lev,
                                labels = c("1", "2", "3", "more than 3"), ordered = TRUE),
         single_user = !is.na(v) & v %in% params$single_user_values)
}

# One row per member of the group file who is in the control group or a respondent: is_respondent,
# is_in_control_group, pay_offer, number of listened plays and share of them from France in `country_files` (NA if
# the user has no play there), located (the France rule), in_survey (complete answer, survey country FR),
# account_users and single_user (NA outside the survey), membership of each sample (in_control, in_respondents,
# in_nonsharers) and cell (NA for a member of no sample).
make_candidates <- function(country_files, params, survey){
  con <- duck_connect()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  sql <- sprintf("
    WITH ctl AS (
      SELECT hashed_id, is_respondent, is_in_control_group, pay_offer
      FROM read_parquet('%s') WHERE is_in_control_group OR is_respondent),
    fr AS (
      SELECT hashed_id, count(*) AS n_plays_country,
             avg(CASE WHEN country = 'FR' THEN 1.0 ELSE 0.0 END) AS share_fr
      FROM read_parquet(%s)
      WHERE is_listened = 1 AND hashed_id IN (SELECT hashed_id FROM ctl)
      GROUP BY hashed_id)
    SELECT ctl.*, CAST(fr.n_plays_country AS INTEGER) AS n_plays_country, fr.share_fr
    FROM ctl LEFT JOIN fr USING (hashed_id)", s3_uri(group_key), sql_file_list(country_files))
  d <- tibble::as_tibble(DBI::dbGetQuery(con, sql))
  add_sample_membership(d, make_survey_sharing(survey, params), params)
}

# (separate from the query so that it can be tested on made-up rows)
add_sample_membership <- function(d, sharing, params){
  if(anyDuplicated(d$hashed_id)) stop("a user is on two rows of the group file")
  if(anyDuplicated(sharing$hashed_id)) stop("a respondent is on two rows of the survey")
  miss <- setdiff(sharing$hashed_id, d$hashed_id[d$is_respondent %in% TRUE])
  if(length(miss)) warning(length(miss), " survey respondents are not flagged is_respondent in the group file: left out")
  d %>% left_join(sharing, by = "hashed_id") %>%
    mutate(located = !is.na(share_fr) & share_fr >= params$min_share_fr,
           in_survey = is_respondent %in% TRUE & hashed_id %in% sharing$hashed_id,
           # the survey variables of a control member who did not answer (or is not flagged respondent) are NA
           account_users = replace(account_users, !in_survey, NA), single_user = ifelse(in_survey, single_user, NA),
           in_control = is_in_control_group %in% TRUE & located,
           in_respondents = in_survey & located,
           in_nonsharers = in_respondents & single_user %in% TRUE,
           cell = paste0(ifelse(in_control, "c", ""), ifelse(in_respondents, "r", ""), ifelse(in_nonsharers, "n", "")),
           cell = ifelse(cell == "", NA_character_, cell))
}

# All the users of at least one sample (target `users_all`): IDS ONLY (hashed_id, the flags of the group file,
# pay_offer, plays, the samples and the cell). The only survey information is membership of "nonsharers" (and so
# the cell); the stream extract and the per-user tables depend on the ids alone (target `user_ids`). Other survey
# variables come from `survey` or `user_groups`.
make_all_users <- function(candidates){
  candidates %>% filter(!is.na(cell)) %>%
    select(hashed_id, is_respondent, is_in_control_group, pay_offer, n_plays_country, share_fr,
           in_control, in_respondents, in_nonsharers, cell) %>%
    arrange(hashed_id)
}

# Users who own at least one playlist listed in the editorial file (scraped from the public API, R/analyse_editorial.R)
# under one of `account_types`: the work accounts of the platform's curators. Their plays are not those of an
# ordinary user, and their playlists are editorial ones. A rule, not a list of ids: the repository is public.
# Returns hashed_id and the number of such playlists (no title, no playlist id).
find_editor_accounts <- function(playlists_raw, editorial_raw_file, account_types){
  ed <- readr::read_csv(editorial_raw_file, show_col_types = FALSE, col_types = readr::cols(.default = "c")) %>%
    filter(account_type %in% account_types) %>% transmute(pid = normid_r(id)) %>% filter(!is.na(pid)) %>% distinct()
  out <- playlists_raw %>% transmute(hashed_id, pid = normid_r(playlist_id)) %>% distinct() %>%
    semi_join(ed, by = "pid") %>% count(hashed_id, name = "n_playlists_editorial") %>% arrange(hashed_id)
  message(sprintf("users owning playlists of Deezer editor or brand accounts (left out of the samples): %d (%d playlists)",
                  nrow(out), sum(out$n_playlists_editorial)))
  out
}

# Former curators: panel members whose personal account was a Deezer editor's (found by hand, notes/
# editorial_coverage_audit.md: followed by several listed editor accounts, decided 2026-12-22). No rule finds them
# without sending panel ids to the API, so they are a hand-made list, on S3 only (one column, hashed_id): the
# repository is public. Adds them to the output of find_editor_accounts() (n_playlists_editorial = 0), with `reason`.
add_former_curators <- function(excluded, former_curators_file){
  fc <- readr::read_csv(former_curators_file, col_types = readr::cols(.default = "c"))$hashed_id
  fc <- unique(fc[!is.na(fc)])
  add <- setdiff(fc, excluded$hashed_id)
  message(sprintf("former curators (hand-made list): %d, %d of them not already excluded by the rule", length(fc), length(add)))
  bind_rows(mutate(excluded, reason = "owns playlists of Deezer editor or brand accounts"),
            tibble(hashed_id = add, n_playlists_editorial = 0L, reason = rep("former curator (hand-made list)", length(add)))) %>%
    arrange(hashed_id)
}

# users_base (make_all_users()) without the excluded users: they keep their row (they are in the stream extract),
# belong to no sample and are in the cell excluded_cell (target `users_all`)
exclude_users <- function(users_base, excluded){
  out <- users_base$hashed_id %in% excluded$hashed_id
  users_base %>% mutate(across(c(in_control, in_respondents, in_nonsharers), ~ .x & !out),
                        cell = ifelse(out, excluded_cell, cell))
}

# The users of one sample (target `users_<sample>`), same columns as before the one-pass design
make_sample_users <- function(users_all, sample){
  stopifnot(sample %in% sample_names)
  users_all[users_all[[paste0("in_", sample)]], ] %>%
    select(hashed_id, is_respondent, is_in_control_group, pay_offer, n_plays_country, share_fr) %>% arrange(hashed_id)
}

# The rows of any table with a hashed_id that belong to the users given (per-user tables computed once for all users)
of_users <- function(d, users) d[d$hashed_id %in% users$hashed_id, , drop = FALSE]

# The base of one sample (control group members, or respondents of the group file) with `kept`: the sample flow
# excluded: find_editor_accounts(); excluded_editor = would be in the sample but for that rule
make_sample_candidates <- function(candidates, sample, excluded = NULL){
  stopifnot(sample %in% sample_names)
  base <- if(sample == "control") candidates$is_in_control_group %in% TRUE else candidates$is_respondent %in% TRUE
  d <- candidates[base, ]
  # editor_account: under the exclusion rule, whatever the sample (the sample flow counts respondents, so the
  # non-sharers' flow needs it for a respondent who is not a non-sharer)
  d$editor_account <- d$hashed_id %in% excluded$hashed_id
  d$excluded_editor <- d[[paste0("in_", sample)]] & d$editor_account
  d$kept <- d[[paste0("in_", sample)]] & !d$excluded_editor
  if(sample == "control") d <- mutate(d, in_survey = NA, account_users = replace(account_users, TRUE, NA), single_user = NA)
  d
}

# Declared sharing of the users of the sample (target `user_groups`): hashed_id, account_users, single_user.
# All NA in the control group. Not an input of the stream extract.
make_user_groups <- function(sample_candidates){
  sample_candidates %>% filter(kept) %>% select(hashed_id, account_users, single_user) %>% arrange(hashed_id)
}

# Sample flow, for misc_numbers.
# n_survey: number of rows of the survey table (complete answers, survey country FR), for the samples with a survey.
# One of them is not flagged is_respondent in the group file, so it is not in the respondents' base
# (add_sample_membership() warns); it could still be a member of the control group.
summarise_sample <- function(sample_candidates, users, params, n_survey = NULL){
  sc <- sample_candidates
  base <- if(params$sample == "control") "Control group members" else "Respondents (group file)"
  out <- tibble(
    name = c("sample_n_base", "sample_n_base_respondents", "sample_n_base_control", "sample_n_base_no_plays",
             "sample_n_base_below_fr_threshold", "sample_n_excluded_editor_accounts", "sample_n_users", "sample_share_kept",
             "sample_min_share_fr", "sample_n_users_pay_offer", "sample_n_users_respondents", "sample_n_users_control"),
    value = c(nrow(sc), sum(sc$is_respondent %in% TRUE), sum(sc$is_in_control_group %in% TRUE), sum(is.na(sc$share_fr)),
              sum(!is.na(sc$share_fr) & sc$share_fr < params$min_share_fr), sum(sc$excluded_editor), nrow(users), nrow(users) / nrow(sc),
              params$min_share_fr, sum(users$pay_offer %in% TRUE), sum(users$is_respondent %in% TRUE), sum(users$is_in_control_group %in% TRUE)),
    description = c(str_glue("{base}"),
                    str_glue("{base} who are survey respondents (group file flag)"),
                    str_glue("{base} who are in the control group"),
                    str_glue("{base} with no listened play in the country files"),
                    str_glue("{base} with < {params$min_share_fr} of plays from France"),
                    "Left out of the sample: owners of playlists of Deezer editor or brand accounts (curators' work accounts)",
                    str_glue("Users in the analysis sample ({params$sample})"),
                    str_glue("Share of the base kept in the analysis sample"),
                    "Threshold: minimum share of plays from France",
                    "Users in the sample with pay_offer = TRUE",
                    "Users in the sample who are survey respondents (group file flag)",
                    "Users in the sample who are in the control group"))
  if(sample_uses_survey(params$sample)){
    loc <- !is.na(sc$share_fr) & sc$share_fr >= params$min_share_fr
    # The flow of the survey counts RESPONDENTS, the same in the respondents' and the non-sharers' files: editor
    # accounts are left out whatever they declare (editor_account, not excluded_editor, which is about the sample:
    # an editor account that declares several users is not "excluded from the non-sharers").
    ok <- !sc$editor_account
    au <- table(sc$account_users[sc$in_survey & loc & ok], useNA = "no")
    # top of the flow: the survey table, before the match with the group file
    if(!is.null(n_survey)) out <- bind_rows(out, tibble(
      name = c("sample_n_survey_complete_fr", "sample_n_survey_not_flagged_respondent"),
      value = c(n_survey, n_survey - sum(sc$in_survey)),
      description = c("Survey table: respondents with a complete answer and survey country FR (before the match with the group file)",
                      paste("Survey table: respondents not flagged as respondents in the group file, or absent from it",
                            "(not in the respondents' and non-sharers' samples)"))))
    out <- bind_rows(out, tibble(
      name = c("sample_n_base_in_survey", "sample_n_in_survey_located", "sample_n_in_survey_located_editor_accounts",
               "sample_n_in_survey_located_single_user",
               paste0("sample_n_in_survey_located_account_users_", c("1", "2", "3", "more_than_3"))),
      value = c(sum(sc$in_survey), sum(sc$in_survey & loc & ok), sum(sc$in_survey & loc & !ok),
                sum(sc$in_survey & loc & ok & sc$single_user %in% TRUE),
                as.numeric(au[c("1", "2", "3", "more than 3")])),
      description = c("Respondents with a complete answer and survey country FR, flagged as respondents in the group file",
                      "Complete respondents located in France (share of plays), editor accounts left out",
                      "Complete respondents located in France but left out: owners of playlists of Deezer editor or brand accounts",
                      "Complete, located respondents declaring a single user of the account (editor accounts left out)",
                      paste0("Complete, located respondents declaring ", c("1 user", "2 users", "3 users", "more than 3 users"),
                             " of the account (editor accounts left out)"))))
  }
  out
}

# Number of song plays per user in the "short" (2023) stream files.
# DuckDB reads only the 3 needed columns straight from S3 and aggregates there.
# Note: the previous arrow::open_dataset() version read the whole
# streams_short/ folder, i.e. the 10 part- files AND the 10
# stream_with_context_hashed_part- files. `files` lets us choose explicitly.
make_volume_play_data <- function(files){
  con <- duck_connect(memory_limit = "1500MB", threads = 2)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  sql <- sprintf("
    SELECT hashed_id, CAST(count(*) AS INTEGER) AS n_play_2023
    FROM read_parquet(%s)
    WHERE media_type = 'song' AND is_listened = 1
    GROUP BY hashed_id", sql_file_list(files))
  tibble::as_tibble(DBI::dbGetQuery(con, sql))
}

list_volume_play_files <- function(){
  f <- list_s3_objects("records_w3/streams/streams_short/")
  # Only the 10 part- files (2022 - May 2023). The original arrow version read
  # the whole folder, so n_play_2023 also counted the stream_with_context files
  # (2023-2024 data, excluded everywhere else). See notes/code_audit.md.
  dplyr::filter(f, 
                stringr::str_detect(Key, "part-"),
                !stringr::str_detect(Key, "stream_with_context"),
                stringr::str_detect(Key, "\\.parquet$"))
}

# ISEI ------
# make_isei_data() (below) needs an interactive Google Sheets login
# (googlesheets4::gs4_auth) and cannot run in a non-interactive tar_make().
# The pipeline therefore reads a frozen snapshot of the `isei` target, written
# once to S3 with snapshot_isei_to_s3(). To update ISEI coding: run
# make_isei_data(tar_read(users)) interactively, then snapshot_isei_to_s3(<result>).
isei_snapshot_key <- "attachments_playlists/snapshots/isei.parquet"

read_isei_snapshot <- function(){
  con <- duck_connect()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  tibble::as_tibble(DBI::dbGetQuery(con, sprintf("SELECT hashed_id, isei FROM read_parquet('%s')", s3_uri(isei_snapshot_key))))
}

snapshot_isei_to_s3 <- function(isei = targets::tar_read(isei)){
  tmp <- tempfile(fileext = ".parquet")
  arrow::write_parquet(isei, tmp)
  s3 <- initialize_s3()
  s3$put_object(Bucket = "scoavoux", Key = isei_snapshot_key, Body = readBin(tmp, "raw", file.size(tmp)))
  invisible(isei_snapshot_key)
}

# Legacy (not called by the pipeline) ------
# this is from onmivore project.
make_isei_data <- function(survey_raw){
  # Packages and data ------
  require(tidyverse)
  require(tidytable)
  require(janitor)
  require(readxl)
  
  s3 <- initialize_s3()
  s3$download_file(Bucket = "scoavoux", 
                   Key = "PCS2020/L66_Matrice_codification_PCS2020_collecte_2023.xlsx", 
                   Filename = "data/temp/L66_Matrice_codification_PCS2020_collecte_2023.xlsx")
  pcs <- read_excel("data/temp/L66_Matrice_codification_PCS2020_collecte_2023.xlsx", sheet = 2, skip=8)
  
  pcs <- clean_names(pcs) %>% 
    filter(libm != "2023") %>% 
    select(libm:libf) %>% 
    pivot_longer(names_to = "sexe", values_to = "orig_pcs_prof") %>% 
    distinct(orig_pcs_prof)
  
  # Cleaning up data ------
  clean_up <- function(string){
    string %>% 
      stringi::stri_trans_general("Latin-ASCII") %>% 
      tolower() %>% 
      str_replace_all(c("[-,\\.']" = " ")) %>% 
      str_replace_all(c("\\s+" = " "))
  }
  
  pcs <- pcs %>% 
    distinct(orig_pcs_prof) %>% 
    mutate(pcs_prof = clean_up(orig_pcs_prof))
  
  survey_raw <- select(survey_raw, hashed_id, E_FR_prof_femme:E_FR_prof_retr_homme) %>% 
    pivot_longer(-hashed_id, values_to = "orig_survey_prof") %>% 
    filter(orig_survey_prof != "") %>% 
    mutate(orig_survey_prof = str_trim(orig_survey_prof)) %>% 
    select(-name) %>% 
    right_join(survey_raw)
  
  all_profs <- survey_raw %>%  
    count(orig_survey_prof) %>% 
    mutate(survey_prof = clean_up(orig_survey_prof)) %>% 
    filter(!is.na(orig_survey_prof))
  
  # there are 4735 different labels for 10412 individuals
  nrow(all_profs)
  objective <- sum(all_profs$n)
  objective
  
  # Finding matches ------
  ## Very much incomplete
  matches <- inner_join(all_profs, rename(pcs, survey_prof = "pcs_prof")) %>% 
    select(-survey_prof) %>% 
    mutate(niveau = 4, 
           type="exact match")
  
  # exact match finds 2509 for 7330 individuals
  nrow(matches)
  sum(matches$n)
  
  # we export and go through openrefine
  f <- s3$get_object(Bucket = "scoavoux", Key = "records_w3/survey/pcs_openrefine1.csv")
  or1 <- f$Body %>% rawToChar() %>% read_csv()
  
  or1 <- or1 %>% select(-survey_prof)
  or1 <- or1 %>% 
    filter(!(orig_survey_prof %in% matches$orig_survey_prof))
  
  matches <- or1 %>% 
    mutate(niveau=4,
           type = "openrefine_handcoded") %>% 
    bind_rows(matches)
  
  # with first openrefine wave we are at 2787 labels for 7813 individuals
  nrow(matches)
  sum(matches$n)
  sum(matches$n)/objective
  
  # Handcoding by research assistants
  
  
  #TODO: encore 25% de statuts à récupérer
  ## Ongoing
  # all_profs <- filter(all_profs, !(orig_survey_prof %in% matches$orig_survey_prof))
  # 
  # survey_raw %>%
  #   filter(orig_survey_prof %in% all_profs$orig_survey_prof) %>%
  #   select(orig_survey_prof, E_statut_pub_priv:E_encadre) %>%
  #   left_join(all_profs) %>%
  #   select(-orig_survey_prof, -n) %>%
  #   count(survey_prof, E_statut_pub_priv, E_taille_entreprise, E_position_pub, E_position_priv, E_encadre) %>%
  #   arrange(desc(n)) %>%
  #   write_csv("profs.csv")
  # Récupérer les codes
  library(googlesheets4)
  gs4_auth(email = "samuel.coavoux@gmail.com")
  recoprof <- read_sheet("1DcVZkiNRS9XbLFJxl_qRtbF1Um9xKkothWOLuUb28vw", col_types = "c") %>% 
    filter(!is.na(PCS4))
  recoprof <- recoprof %>% 
    mutate(
      E_statut_pub_priv = ifelse(is.na(E_statut_pub_priv), "", E_statut_pub_priv),
      E_taille_entreprise = ifelse(is.na(E_taille_entreprise), "", E_taille_entreprise),
      E_position_pub = ifelse(is.na(E_position_pub), "", E_position_pub),
      E_position_priv = ifelse(is.na(E_position_priv), "", E_position_priv),
      E_encadre = ifelse(is.na(E_encadre), "", E_encadre)
    )
  recoprof <- recoprof %>% 
    select(-n, -PCS3, -PCS2, -Inclassable)
  
  pppcs <- read_excel("data/temp/L66_Matrice_codification_PCS2020_collecte_2023.xlsx", sheet = 2, skip=8)
  pppcs <- pppcs %>% 
    slice(-1) %>% 
    select(-libf, -liste, -natlib) %>% 
    pivot_longer(-libm) %>% 
    filter(!is.na(value)) %>% 
    group_by(value) %>% 
    slice(1) %>% 
    select(clean_pcs_prof = "libm", PCS4 = "value")
  handcoded <- survey_raw %>% 
    select(hashed_id, orig_survey_prof, E_statut_pub_priv, E_taille_entreprise,
           E_position_pub, E_position_priv, E_encadre) %>% 
    left_join(select(all_profs, -n)) %>% 
    inner_join(recoprof) %>% 
    select(hashed_id, PCS4) %>% 
    left_join(pppcs) %>% 
    select(-PCS4)
  
  (sum(matches$n) + nrow(handcoded))/objective
  
  # Match databases ------
  survey_raw <-  matches %>% 
    select(orig_survey_prof, clean_pcs_prof = orig_pcs_prof, pcs_niveau = niveau) %>% 
    right_join(survey_raw) %>% 
    left_join(rename(handcoded, clean_pcs_prof2 = "clean_pcs_prof")) %>% 
    mutate(clean_pcs_prof = ifelse(is.na(clean_pcs_prof), clean_pcs_prof2, clean_pcs_prof)) %>% 
    select(-clean_pcs_prof2)
  
  ## Prepare PCS encoding table
  pcs_cod <- read_xlsx("data/temp/L66_Matrice_codification_PCS2020_collecte_2023.xlsx", sheet = 2, skip = 8) %>% filter(libm != "2023") %>% 
    select(-liste, -natlib, -codeu) %>% 
    pivot_longer(libm:libf, values_to = "clean_pcs_prof") %>% 
    select(-name) %>% 
    pivot_longer(-clean_pcs_prof, names_to = "condition_pcs", values_to = "pcs4") %>% 
    distinct()
  
  ## Prepare ISCO encoding table
  s3$download_file(Bucket = "scoavoux", 
                   Key = "PCS2020/L72_Matrice_codification_ISCO_collecte_2023.xlsx", 
                   Filename = "data/temp/L72_Matrice_codification_ISCO_collecte_2023.xlsx")
  
  isco_cod <- read_xlsx("data/temp/L72_Matrice_codification_ISCO_collecte_2023.xlsx", sheet = 2, skip = 7) %>% 
    filter(libm != "2023") %>% 
    select(-id, -liste, -codeu) %>% 
    pivot_longer(libm:libf, values_to = "clean_pcs_prof") %>% 
    select(-name) %>% 
    pivot_longer(-clean_pcs_prof, names_to = "condition_isco", values_to = "isco4") %>% 
    distinct()
  
  profs <- select(survey_raw, hashed_id, clean_pcs_prof, E_statut_pub_priv:E_position_priv, E_encadre) %>% 
    filter(!is.na(clean_pcs_prof)) %>% 
    mutate(across(everything(), ~ifelse(.x == "", NA, .x))) %>% 
    mutate(condition_pcs = case_when(E_statut_pub_priv == "Vous travaill(i)ez, sans être rémunéré(e), avec un membre de votre famille" ~ "aid_fam", 
                                     E_statut_pub_priv == "À votre compte (y compris gérant de société ou chef d’entreprise salarié)" &
                                       E_taille_entreprise %in% c("Une seule personne : vous travaillez seul(e) / vous travailliez seul(e)",
                                                                  "Entre 2 et 10 personnes") ~ "inde_0_9", 
                                     E_statut_pub_priv == "À votre compte (y compris gérant de société ou chef d’entreprise salarié)" &
                                       E_taille_entreprise == "Entre 11 et 49 personnes" ~ "inde_10_49", 
                                     E_statut_pub_priv == "À votre compte (y compris gérant de société ou chef d’entreprise salarié)" &
                                       E_taille_entreprise == "50 personnes ou plus" ~ "inde_sup49", 
                                     E_statut_pub_priv == "À votre compte (y compris gérant de société ou chef d’entreprise salarié)" ~ "inde_nr", 
                                     E_statut_pub_priv %in% c("Salarié(e) d’une entreprise (y compris d’une association ou de la Sécurité sociale)", "Salarié(e) d’un particulier") &
                                       E_position_priv == "Ingénieur(e), cadre d’entreprise" ~ "priv_cad", 
                                     E_statut_pub_priv %in% c("Salarié(e) d’une entreprise (y compris d’une association ou de la Sécurité sociale)", "Salarié(e) d’un particulier") &
                                       E_position_priv == "Technicien(ne)" ~ "priv_tec", 
                                     E_statut_pub_priv %in% c("Salarié(e) d’une entreprise (y compris d’une association ou de la Sécurité sociale)", "Salarié(e) d’un particulier") &
                                       E_position_priv == "Agent de maîtrise (y compris administrative ou commerciale)" ~ "priv_am", 
                                     E_statut_pub_priv %in% c("Salarié(e) d’une entreprise (y compris d’une association ou de la Sécurité sociale)", "Salarié(e) d’un particulier") &
                                       E_position_priv == "Employé(e) de bureau, de commerce, de services" ~ "priv_emp", 
                                     E_statut_pub_priv %in% c("Salarié(e) d’une entreprise (y compris d’une association ou de la Sécurité sociale)", "Salarié(e) d’un particulier") & 
                                       E_position_priv == "Ouvrier (ouvrière) qualifié(e), technicien(ne) d'atelier"~ "priv_oq", 
                                     E_statut_pub_priv %in% c("Salarié(e) d’une entreprise (y compris d’une association ou de la Sécurité sociale)", "Salarié(e) d’un particulier") & 
                                       E_position_priv == "Manœuvre, ouvrier (ouvrière) spécialisé(e)"~ "priv_opq", 
                                     E_statut_pub_priv %in% c("Salarié(e) d’une entreprise (y compris d’une association ou de la Sécurité sociale)", "Salarié(e) d’un particulier") ~ "priv_nr", 
                                     E_statut_pub_priv == "Salarié(e) de la fonction publique (État, territoriale ou hospitalière)" &
                                       E_position_pub == "Agent de catégorie A de la fonction publique" ~ "pub_catA", 
                                     E_statut_pub_priv == "Salarié(e) de la fonction publique (État, territoriale ou hospitalière)" &
                                       E_position_pub %in% c("Agent de catégorie B de la fonction publique", "Technicien(ne)") ~ "pub_catB", 
                                     E_statut_pub_priv == "Salarié(e) de la fonction publique (État, territoriale ou hospitalière)" &
                                       E_position_pub %in% c("Agent de catégorie C de la fonction publique",
                                                             "Ouvrier (ouvrière) qualifié(e)",
                                                             "Manœuvre, ouvrier (ouvrière) spécialisé(e)") ~ "pub_catC", 
                                     E_statut_pub_priv == "Salarié(e) de la fonction publique (État, territoriale ou hospitalière)" ~ "pub_nr", 
                                     TRUE ~ "ssvaran"),
           condition_isco = case_when(E_position_priv == "Ingénieur(e), cadre d’entreprise" | E_position_pub == "Agent de catégorie A de la fonction publique" & E_encadre %in% c("Oui, mais ce n’est pas (ce n’était pas) ma tâche principale", "Oui, et c’est (c’était) ma tâche principale") ~ "ingcad_supv", 
                                      E_position_priv == "Ingénieur(e), cadre d’entreprise" | E_position_pub == "Agent de catégorie A de la fonction publique" & E_encadre == "Non" ~ "ingcad_nsupv", 
                                      E_position_priv %in% c("Technicien(ne)", "Agent de maîtrise (y compris administrative ou commerciale)") | E_position_pub %in% c("Agent de catégorie B de la fonction publique", "Technicien(ne)") & E_encadre %in% c("Oui, mais ce n’est pas (ce n’était pas) ma tâche principale", "Oui, et c’est (c’était) ma tâche principale") ~ "tecam_supv", 
                                      E_position_priv %in% c("Technicien(ne)", "Agent de maîtrise (y compris administrative ou commerciale)") | E_position_pub %in% c("Agent de catégorie B de la fonction publique", "Technicien(ne)") & E_encadre == "Non" ~ "tecam_nsupv", 
                                      E_position_priv %in% c("Employé(e) de bureau, de commerce, de services", "Ouvrier (ouvrière) qualifié(e), technicien(ne) d'atelier", "Manœuvre, ouvrier (ouvrière) spécialisé(e)") | E_position_pub %in% c("Agent de catégorie C de la fonction publique", "Ouvrier (ouvrière) qualifié(e)", "Manœuvre, ouvrier (ouvrière) spécialisé(e)") & E_encadre %in% c("Oui, mais ce n’est pas (ce n’était pas) ma tâche principale", "Oui, et c’est (c’était) ma tâche principale") ~ "ouvemp_supv", 
                                      E_position_priv %in% c("Employé(e) de bureau, de commerce, de services", "Ouvrier (ouvrière) qualifié(e), technicien(ne) d'atelier", "Manœuvre, ouvrier (ouvrière) spécialisé(e)") | E_position_pub %in% c("Agent de catégorie C de la fonction publique", "Ouvrier (ouvrière) qualifié(e)", "Manœuvre, ouvrier (ouvrière) spécialisé(e)") & E_encadre == "Non" ~ "ouvemp_nsupv", 
                                      E_encadre %in% c("Oui, mais ce n’est pas (ce n’était pas) ma tâche principale", "Oui, et c’est (c’était) ma tâche principale") ~ "nr_supv", 
                                      E_encadre == "Non" ~ "nr_nsupv", 
                                      E_statut_pub_priv == "À votre compte (y compris gérant de société ou chef d’entreprise salarié)" &
                                        E_taille_entreprise %in% c("Une seule personne : vous travaillez seul(e) / vous travailliez seul(e)",
                                                                   "Entre 2 et 10 personnes") ~ "inde_0_9", 
                                      E_statut_pub_priv == "À votre compte (y compris gérant de société ou chef d’entreprise salarié)" &
                                        E_taille_entreprise %in% c("Entre 11 et 49 personnes", "50 personnes ou plus") ~ "inde_sup10", 
                                      E_statut_pub_priv == "À votre compte (y compris gérant de société ou chef d’entreprise salarié)" ~ "inde_nr", 
                                      TRUE ~ "ssvaran")
    ) %>% 
    select(hashed_id, clean_pcs_prof, starts_with("condition_"))
  
  f <- s3$get_object(Bucket = "scoavoux", Key = "PCS2020/isco_isei.csv")
  isco_isei <- f$Body %>% rawToChar() %>% read_csv() %>% 
    rename(isco4 = "isco")
  
  result <- profs %>% 
    left_join(pcs_cod, by = c("clean_pcs_prof", "condition_pcs")) %>% 
    left_join(isco_cod, by = c("clean_pcs_prof", "condition_isco")) %>% 
    left_join(isco_isei, by = "isco4") %>% 
    mutate(pcs1 = str_extract(pcs4, "^\\w"),
           pcs2 = str_extract(pcs4, "^\\w{2}"),
           pcs3 = str_extract(pcs4, "^\\w{3}"),
           isco1 = str_extract(isco4, "^\\w"),
           isco2 = str_extract(isco4, "^\\w{2}"),
           isco3 = str_extract(isco4, "^\\w{3}")) %>% 
    select(hashed_id, isei)
  
  return(result)
}


# Playlist data ------
# DuckDB reads the parquet straight from S3 (only the needed columns) and keeps
# sample users (`users`). The old version used exists(filename), which tests for an
# R object, not a file, so it re-downloaded the 285 MB file on every run.
playlists_key <- "records_w3/playlists_data/RECORDS_hashed_user_playlists.parquet"

# Deezer's automatic favourites lists are recognised by title downstream
# (favorites_playlists_titles), but some have no title in the raw file or were
# renamed. Those ids are listed in automatic_favourites_file (found with
# scripts/find_automatic_favourites.R, checked with the API's is_loved_track
# flag) and get the automatic title here, so that every title filter catches them.
make_playlist_data <- function(users, automatic_favourites_file){
  con <- duck_connect()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  duckdb::duckdb_register(con, "users_ids", dplyr::distinct(dplyr::select(users, hashed_id)))
  sql <- sprintf("
    SELECT DISTINCT p.playlist_id,
      CASE WHEN a.playlist_id IS NOT NULL THEN 'Favourite tracks' ELSE p.title END AS title, p.hashed_id
    FROM read_parquet('%s') p
    SEMI JOIN users_ids u ON p.hashed_id = u.hashed_id
    LEFT JOIN (SELECT DISTINCT CAST(playlist_id AS BIGINT) AS playlist_id
               FROM read_csv('%s', header = true, all_varchar = true)) a ON p.playlist_id = a.playlist_id",
    s3_uri(playlists_key), automatic_favourites_file)
  # DISTINCT: 191 playlists appear twice (same id, user and title) in the raw file
  tibble::as_tibble(DBI::dbGetQuery(con, sql))
}

# The users' favourites (target favorites: liked share by playlist type, liked listening).
make_favorites_data <- function(users){
  con <- duck_connect()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  duckdb::duckdb_register(con, "users_ids", dplyr::distinct(dplyr::select(users, hashed_id)))
  sql <- sprintf("
    SELECT f.* FROM read_parquet('%s') f
    SEMI JOIN users_ids u ON f.hashed_id = u.hashed_id",
    s3_uri("records_w3/favorites/RECORDS_hashed_user_favorites.parquet"))
  tibble::as_tibble(DBI::dbGetQuery(con, sql))
}

# Stream data ------
list_streaming_data_files <- function(){
  f <- list_s3_objects("records_w3/streams/")
  # the analysis has been done before we got the 2024 data and there has been so
  # much idiosyncratic work done to clean up artists list, etc. that I really 
  # don't want to add the newer data now.
  # So... we exclude it, plain and simple.
  # (records_w3/new_streams/ is not used either.)
  dplyr::filter(f, 
                stringr::str_detect(Key, "part-"),
                !stringr::str_detect(Key, "stream_with_context"),
                stringr::str_detect(Key, "\\.parquet$"))
}

# The sample users' plays are extracted from these files by make_streams_file() (R/s3_tables.R).

# Playlist annotations ------
list_playlists_annotation_data_files <- function(){
  f <- list_s3_objects("records_w3/playlists_annotations/")
  dplyr::filter(f, stringr::str_detect(Key, "\\.csv$"))
}

# Own playlists with their production labels (R/annotation_production.R), joined by playlist id: an_<category>
# columns, NA for a playlist outside the production input. Own playlists with an empty or favourites title were left
# out of it as own playlists, but one played by another member can be in it as a played-from playlist (labelled from
# the title the API returned): those labels are blanked here, as for the production input's own stratum.
add_production_labels <- function(production_labels, playlists, min_match = 0.95){
  an_cols <- setdiff(names(production_labels), "playlist_id")
  out <- playlists %>%
    mutate(.pid = normid_r(playlist_id)) %>%
    left_join(rename(production_labels, .pid = playlist_id), by = ".pid", relationship = "many-to-one") %>%
    select(-.pid) %>%
    mutate(.own_ok = ok_playlist_title(title) & !title %in% favorites_playlists_titles,
           across(all_of(an_cols), ~ if_else(.own_ok, .x, NA_integer_))) %>%
    select(-.own_ok)
  ok <- ok_playlist_title(playlists$title) & !playlists$title %in% favorites_playlists_titles
  m <- mean(!is.na(out[[an_cols[1]]][ok]))
  message(sprintf("production labels: %.1f%% of the %d own playlists with a usable title are labelled", 100 * m, sum(ok)))
  if(m < min_match) warning(sprintf("only %.1f%% of own playlists with a usable title have a production label", 100 * m))
  out
}

# Legacy (GPT-5.1 labels, joined by title; replaced by add_production_labels on 2026-12-16).
# Each annotation CSV has two columns: title and one 0/1 label (NA when the
# annotation failed). Titles in the CSVs are whitespace-trimmed (and a title can
# appear several times, from playlist titles that differ only by whitespace),
# so we keep the first row per trimmed title and join on trimws(title).
# The old version (fread + chained left_join without `by`) joined on the raw
# title and so left every playlist whose title has leading/trailing spaces
# unannotated (13,075 playlists).
make_playlists_annotation_data <- function(playlists_annotation_data_files, playlists){
  con <- duck_connect()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  read_one <- function(key){
    d <- DBI::dbGetQuery(con, sprintf(
      "SELECT * FROM read_csv('%s', header = true, all_varchar = true, nullstr = 'NA')", s3_uri(key)))
    names(d)[1] <- "title"
    d[[2]] <- as.integer(d[[2]])
    d %>% 
      tibble::as_tibble() %>% 
      mutate(title = trimws(title)) %>% 
      filter(!is.na(title)) %>% 
      distinct(title, .keep_all = TRUE)
  }
  o <- purrr::map(playlists_annotation_data_files$Key, read_one) %>% 
    purrr::reduce(dplyr::full_join, by = "title") %>% 
    rename_with(~paste0("an_", .x), -title) %>% 
    select(title, sort(setdiff(names(.), "title")))
  playlists %>% 
    mutate(.key = trimws(title)) %>% 
    left_join(rename(o, .key = "title"), by = ".key") %>% 
    select(-.key)
}
