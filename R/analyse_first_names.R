# First names in `person` playlists (decided by the PI on 2026-12-21; notes/person_sharing_test.md, Part B of the
# brief of that day).
#
# Idea: on a shared account, a second user keeps playlists under their own first name ("Léa", "Léa chill", "Léa
# 2"). A first name that RECURS across several playlists of one account is then a weak sign of another listener.
# First names only: kinship words (papa, maman...) and self words (moi) are never matched; those are playlists made
# for others or for oneself, not what is looked for. The expected pattern under the hypothesis: about one recurring
# first name at 2 declared users, two at 3 (the owner does not name their own playlists); it counts as a sign of
# sharing only if it holds within household x children cells (households with children name playlists after them
# without sharing the account).
#
# Lookup: the INSEE national first-names file ("Fichier des prénoms", births in France 1900-2025, public open
# data), downloaded by a target into data/first_names/ (git-ignored), never committed.
# Privacy: titles and names stay inside extract_first_names() and first_name_accounts_table(); what leaves them is
# counts per account (no name, no title).

# First names of the INSEE file that are also words a playlist title is likely to carry for a reason other than
# naming a person, left out of the lookup (normalised as the names: lower case, no accent). The rule: a common
# French or English word, a month or holiday, a place, or a film character, that is also a first name above the
# threshold. Built from general knowledge of French and English, not from the titles of the data; the first names of
# singers are NOT listed (the `artist` label handles them, and the gold check measures what is left). Music words
# (melodie, melody, harmonie, samba, gloria, angel); holidays and months (noel, toussaint, june, april, avril, mai,
# may, august, summer); French words (aime and aimee as in "je t'aime", desire, rose, fleur, reine, blanche as in
# "nuit blanche", ange, loup, eden, jesus, france, aurore, marine, claire, violette, iris, ambre, jade, perle,
# celeste, victoire); English, Spanish and Italian words (joy, grace, candy, guy, said, eve, max as in "son max",
# luna, bella, mia, ella, hope, faith, will, don); places (paris, milan, florence, nancy, rio, sydney, jordan,
# victoria); film characters (elsa, anna: "la reine des neiges"). Some are under the default threshold (avril, mai,
# april...): kept in case the threshold is lowered.
first_names_stop_default <- c("melodie", "melody", "harmonie", "samba", "gloria", "angel",
                              "noel", "toussaint", "june", "april", "avril", "mai", "may", "august", "summer",
                              "aime", "aimee", "desire", "rose", "fleur", "reine", "blanche", "ange", "loup", "eden",
                              "jesus", "france", "aurore", "marine", "claire", "violette", "iris", "ambre", "jade",
                              "perle", "celeste", "victoire",
                              "joy", "grace", "candy", "guy", "said", "eve", "max", "luna", "bella", "mia", "ella",
                              "hope", "faith", "will", "don",
                              "paris", "milan", "florence", "nancy", "rio", "sydney", "jordan", "victoria",
                              "elsa", "anna")
# Kinship and self words: never a first name here, even if the INSEE file has them above the threshold (it does
# not at 2,000 births: papa 290, maman 25, mamy 35).
first_names_never_default <- c("papa", "maman", "mama", "mamma", "mamie", "mamy", "mami", "papi", "papy", "pepe", "meme",
                               "pepere", "memere", "tonton", "tata", "tati", "tatie", "tantine", "parrain", "marraine",
                               "frere", "frerot", "soeur", "soeurette", "fils", "fille", "bebe", "baby", "mom", "mum",
                               "mommy", "dad", "daddy", "grandma", "grandpa", "nana", "moi", "me", "mine", "perso",
                               "myself")
# A hyphenated token that is not a name is split into its parts, except after these first parts (place names:
# Saint-Denis, Sainte-Marie, St-Jean are not the first names denis, marie, jean).
first_names_place_prefixes <- c("saint", "sainte", "st", "ste")

# Lower case, accents stripped (Latin-ASCII: é -> e, œ -> oe), everything that is not a letter or a hyphen
# (digits, punctuation, apostrophes, emojis, underscores) turned into a space, spaces squeezed. Used for the titles,
# the INSEE names and the stop and kinship lists alike.
normalise_name_text <- function(x){
  x <- stringi::stri_trans_general(coalesce(as.character(x), ""), "Latin-ASCII")
  x <- tolower(x)
  x <- gsub("[^a-z-]+", " ", x)
  x <- gsub("-{2,}", "-", x)
  trimws(gsub(" +", " ", x))
}

# The csv entries of an INSEE first-names zip: entries ending in .csv, without the __MACOSX/ folder and the
# metadata files (meta*). The national file is the one csv left.
first_names_csv_entries <- function(entries)
  entries[grepl("\\.csv$", entries, ignore.case = TRUE) & !grepl("(^|/)__MACOSX/", entries) &
            !grepl("^meta", basename(entries), ignore.case = TRUE)]

# Download the INSEE national first-names file (zip of one csv) to `dest` (target first_names_file, format
# "file"). Timeout of `timeout` seconds; a warning of download.file() is not a failure by itself (the return status
# and the file are checked). The zip is extracted to a temporary folder (which tests it) and must hold exactly one
# csv (first_names_csv_entries()). With md5 (first_names_md5 in _targets.R), a file whose md5 differs stops the run:
# INSEE replaced the file, and a new edition changes the lookup; to accept it, check the new file and set
# first_names_md5 to its md5 (or to NULL). Stops with a clear message on every failure.
download_first_names <- function(url, dest, md5 = NULL, timeout = 300){
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(dest, ".part"); ex <- tempfile("first_names_zip_")
  on.exit({ unlink(tmp); unlink(ex, recursive = TRUE) })
  old <- options(timeout = max(timeout, getOption("timeout"))); on.exit(options(old), add = TRUE)
  warn <- character()
  st <- tryCatch(withCallingHandlers(utils::download.file(url, tmp, mode = "wb", quiet = TRUE),
                                     warning = function(w){ warn <<- c(warn, conditionMessage(w)); invokeRestart("muffleWarning") }),
                 error = function(e) conditionMessage(e))
  if(!identical(as.integer(st), 0L) || !file.exists(tmp) || file.size(tmp) == 0)
    stop("could not download the INSEE first-names file from ", url, " (", paste(c(st, warn), collapse = "; "),
         "). Check first_names_url in _targets.R against the page https://www.insee.fr/fr/statistiques/8595130 (or the newer edition of the file)")
  got <- unname(tools::md5sum(tmp))
  if(!is.null(md5) && !identical(got, md5))
    stop("the INSEE first-names file downloaded from ", url, " has md5 ", got, ", not the expected ", md5,
         ": INSEE has replaced the file. Check the new edition, then set first_names_md5 in _targets.R to ", got,
         " (or to NULL) to accept it")
  files <- tryCatch(utils::unzip(tmp, exdir = ex), error = function(e) character(0), warning = function(w) character(0))
  csv <- first_names_csv_entries(substring(files, nchar(ex) + 2))
  if(!length(files) || length(csv) != 1)
    stop("the file downloaded from ", url, " is not a zip holding exactly one csv (", length(csv), " found): the INSEE page may have changed")
  if(!isTRUE(file.copy(tmp, dest, overwrite = TRUE))) stop("could not copy the INSEE first-names file to ", dest)
  dest
}

# Lookup of first names from the INSEE national file: normalised names (normalise_name_text(), hyphens kept, so
# "jean-pierre" is one name) with their total number of births 1900-2025 (both sexes, all spellings that normalise
# to the same string). Checked before summing, so that no total is counted twice: the sex codes are 1 and 2 only, and
# the periods are single years (current schema: periode, four digits; older schema: annais, four digits or XXXX for
# the rare names); stops otherwise. Dropped: the "rare first names" pseudo-entry of the older editions
# (_PRENOMS_RARES, and any name starting with "_"; the 2025 edition has none: its RARES is a real name, 125 births);
# the names with a space or an apostrophe (4 and 92 raw spellings in the 2025 file, e.g. two names written with a
# space: a title split on spaces could not match them whole, and gluing the parts would make names nobody writes),
# counted in the info table; names under min_births births in total (default 2,000: about 16 a year over 126 years;
# under it the INSEE file is mostly rare spellings and words such as amour, lune, soleil); names of fewer than
# min_chars letters (default 3: "el" is a name above the threshold and the Spanish article); the stop list and the
# kinship / self words (both normalised as the names).
# Returns list(names = sorted character vector, births = tibble(name, births), info = one-row tibble with the
# file's md5, size and counts), and writes the info to output/all/chk_sample_first_names_lookup.csv.
build_first_names_lookup <- function(file, min_births = 2000, min_chars = 3, stop_words = first_names_stop_default,
                                     never = first_names_never_default, url = NA_character_,
                                     filename = out_path("chk_sample_first_names_lookup.csv")){
  dir <- tempfile("first_names_"); on.exit(unlink(dir, recursive = TRUE))
  csv <- first_names_csv_entries(utils::unzip(file, exdir = dir))
  if(length(csv) != 1) stop("the INSEE first-names zip should hold one csv, it holds ", length(csv))
  d <- readr::read_delim(csv, delim = ";", col_types = readr::cols(.default = "c"), locale = readr::locale(encoding = "UTF-8"),
                         na = character(), progress = FALSE)
  name_col <- intersect(c("prenom", "preusuel"), names(d))[1]; n_col <- intersect(c("valeur", "nombre"), names(d))[1]
  year_col <- intersect(c("periode", "annais"), names(d))[1]
  if(is.na(name_col) || is.na(n_col) || is.na(year_col) || !"sexe" %in% names(d))
    stop("unexpected columns in the INSEE first-names file: ", paste(names(d), collapse = ", "))
  if(length(b <- setdiff(unique(d$sexe), c("1", "2")))) stop("the INSEE first-names file has sex codes other than 1 and 2: ", paste(b, collapse = ", "))
  ok_year <- if(year_col == "periode") "^[0-9]{4}$" else "^([0-9]{4}|XXXX)$"
  if(length(b <- setdiff(unique(d[[year_col]]), grep(ok_year, unique(d[[year_col]]), value = TRUE))))
    stop("the INSEE first-names file has periods that are not single years (", year_col, "): ", paste(head(b, 5), collapse = ", "))
  d <- tibble(raw = d[[name_col]], n = suppressWarnings(as.numeric(d[[n_col]])))
  if(anyNA(d$n)) stop("the INSEE first-names file has non-numeric counts")
  pseudo <- grepl("^_", d$raw)   # _PRENOMS_RARES (editions before 2025)
  apos <- grepl("['\u2019]", d$raw); space <- !apos & grepl(" ", trimws(d$raw))
  stop_n <- unique(normalise_name_text(stop_words)); never_n <- unique(normalise_name_text(never))
  b <- d[!pseudo & !apos & !space, ] %>% mutate(name = gsub("^-+|-+$", "", normalise_name_text(raw))) %>%
    filter(name != "", grepl("^[a-z]+(-[a-z]+)*$", name)) %>%
    group_by(name) %>% summarize(births = sum(n), .groups = "drop")
  above <- b %>% filter(births >= min_births, nchar(gsub("-", "", name)) >= min_chars)
  kept <- above %>% filter(!name %in% stop_n, !name %in% never_n) %>% arrange(name)
  md5 <- unname(tools::md5sum(file)); size <- file.size(file)
  info <- tibble(file = basename(file), url = url, md5 = md5, size_bytes = size,
                 n_rows = nrow(d), births_pseudo_rare = sum(d$n[pseudo]),
                 n_raw_dropped_space = n_distinct(d$raw[space]), n_raw_dropped_apostrophe = n_distinct(d$raw[apos]),
                 births_dropped_space_apostrophe = sum(d$n[space | apos]), n_names = nrow(b),
                 min_births = min_births, min_chars = min_chars, n_names_above = nrow(above),
                 n_dropped_stop = sum(above$name %in% stop_n), n_dropped_never = sum(above$name %in% never_n & !above$name %in% stop_n),
                 n_names_kept = nrow(kept), n_hyphenated_kept = sum(grepl("-", kept$name)),
                 stop_words = paste(stop_n, collapse = " "))
  message(sprintf("first names: %d names in the INSEE file, %d with >= %d births and >= %d letters, %d kept (%d stop-listed, %d kinship or self words; %d spellings with a space or an apostrophe dropped)",
                  info$n_names, info$n_names_above, min_births, min_chars, info$n_names_kept, info$n_dropped_stop, info$n_dropped_never,
                  info$n_raw_dropped_space + info$n_raw_dropped_apostrophe))
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(info, filename)
  list(names = kept$name, births = kept, info = info)
}

# Lookups for the sensitivity of the first-name measures (target first_names_variants): the main parameters with
# min_births 500 and 10,000, and with the stop list empty. Named list of build_first_names_lookup() results.
build_first_names_variants <- function(file, params, url = NA_character_){
  v <- list(min_births_500 = list(min_births = 500, stop_words = params$stop_words),
            min_births_10000 = list(min_births = 10000, stop_words = params$stop_words),
            no_stop_list = list(min_births = params$min_births, stop_words = character(0)))
  purrr::imap(v, ~ build_first_names_lookup(file, .x$min_births, params$min_chars, .x$stop_words, params$never, url = url,
                                            filename = out_path(paste0("chk_sample_first_names_lookup_", .y, ".csv"))))
}

# Title -> the set of first names it holds (pure function; a list with one character vector per title, unique
# names in order of appearance). Normalised as the lookup. Order of the matches:
#   1. two adjacent words that form a hyphenated name of the lookup ("jean pierre" -> jean-pierre), the two words
#      then used up (of overlapping pairs, the first is taken, and a pair starting on a used-up word is skipped);
#   2. a word, hyphenated or not, that is a name ("jean-pierre", "lea");
#   3. a hyphenated word that is not a name, split into its parts ("lea-zoe" -> lea, zoe), except when its first part
#      is a place prefix (first_names_place_prefixes: "saint-denis" gives nothing).
# Whole words only ("leandre" does not give "lea"). The kinship and self words are never returned (normalised as the
# names). Known misses: a compound name written in a way the lookup does not hold ("jeanpierre"), nicknames.
extract_first_names <- function(titles, lookup, never = first_names_never_default, place_prefixes = first_names_place_prefixes){
  lookup <- setdiff(if(is.list(lookup)) lookup$names else lookup, normalise_name_text(never))
  tok <- strsplit(normalise_name_text(titles), " ", fixed = TRUE)
  t <- tibble(i = rep(seq_along(tok), lengths(tok)), token = gsub("^-+|-+$", "", unlist(tok, use.names = FALSE))) %>%
    filter(token != "") %>% mutate(pos = row_number())
  if(!nrow(t)) return(rep(list(character(0)), length(titles)))
  nx <- c(t$token[-1], NA); same <- c(t$i[-1] == t$i[-nrow(t)], FALSE)
  pair <- same & !is.na(nx) & paste0(t$token, "-", nx) %in% lookup
  pair <- pair & !c(FALSE, pair[-length(pair)])          # a pair starting on the second word of a pair is skipped
  used <- pair | c(FALSE, pair[-length(pair)])
  pairs <- tibble(i = t$i[pair], token = paste0(t$token[pair], "-", nx[pair]), pos = t$pos[pair])
  rest <- t[!used, ]
  whole <- rest$token %in% lookup
  split_ok <- !whole & grepl("-", rest$token) & !sub("-.*", "", rest$token) %in% place_prefixes
  parts <- rest[split_ok, ] %>% mutate(token = strsplit(token, "-", fixed = TRUE)) %>% tidyr::unnest(token)
  hits <- bind_rows(pairs, rest[whole, ], parts[parts$token %in% lookup, ]) %>%
    arrange(i, pos) %>% distinct(i, token)
  out <- split(hits$token, factor(hits$i, levels = seq_along(titles)))
  unname(lapply(out, function(x) as.character(unique(x))))
}

# Per account (one row per maker: user with at least one labelled own playlist, favourites excluded), counts only:
#   n_playlists        labelled own playlists;
#   n_person (N)       of them labelled `person` and NOT `artist` (production labels);
#   n_person_named     `person` playlists whose title holds >= 1 first name;
#   n_names (D)        distinct first names over the account's `person` playlists;
#   n_recurring (R)    first names found in >= 2 of its `person` playlists;
#   n_person_recurring `person` playlists that carry a recurring first name;
#   plays_own, plays_person, plays_recurring  the owner's plays (favourites excluded, played_playlists$own) of the
#                      labelled own playlists, of the `person` ones, of those carrying a recurring first name.
# No name and no title leave this function.
first_name_accounts_table <- function(playlists, played_own, first_names){
  an_cols <- paste0("an_", type_order)
  pl <- filter_personal_playlists(playlists) %>% filter(if_all(all_of(an_cols), ~ !is.na(.x))) %>%
    transmute(hashed_id, pid = normid_r(playlist_id), title, person = an_person %in% 1 & !an_artist %in% 1) %>%
    distinct(hashed_id, pid, .keep_all = TRUE)
  pp <- pl %>% filter(person)
  nm <- extract_first_names(pp$title, first_names)
  long <- tibble(hashed_id = rep(pp$hashed_id, lengths(nm)), pid = rep(pp$pid, lengths(nm)),
                 name = as.character(unlist(nm, use.names = FALSE)))
  rec <- long %>% group_by(hashed_id, name) %>% filter(n_distinct(pid) >= 2) %>% ungroup()
  per_acc <- long %>% group_by(hashed_id) %>%
    summarize(n_person_named = n_distinct(pid), n_names = n_distinct(name), .groups = "drop") %>%
    left_join(rec %>% group_by(hashed_id) %>% summarize(n_recurring = n_distinct(name), n_person_recurring = n_distinct(pid), .groups = "drop"),
              by = "hashed_id")
  rec_pid <- distinct(rec, hashed_id, pid) %>% mutate(recurring = TRUE)
  rm(nm, long, rec)
  if(is.null(played_own)) played_own <- tibble(hashed_id = character(), pid = character(), is_fav = logical(), n_plays = numeric())
  plays <- played_own %>% filter(!is_fav) %>% mutate(pid = as.character(normid_r(pid))) %>%
    group_by(hashed_id, pid) %>% summarize(n_plays = sum(n_plays), .groups = "drop") %>%
    inner_join(pl %>% select(hashed_id, pid, person), by = c("hashed_id", "pid")) %>%
    left_join(rec_pid, by = c("hashed_id", "pid")) %>%
    group_by(hashed_id) %>%
    summarize(plays_own = sum(n_plays), plays_person = sum(n_plays[person]), plays_recurring = sum(n_plays[recurring %in% TRUE]),
              .groups = "drop")
  pl %>% group_by(hashed_id) %>% summarize(n_playlists = n(), n_person = sum(person), .groups = "drop") %>%
    left_join(per_acc, by = "hashed_id") %>% left_join(plays, by = "hashed_id") %>%
    mutate(across(c(n_person_named, n_names, n_recurring, n_person_recurring, plays_own, plays_person, plays_recurring),
                  ~ coalesce(as.numeric(.x), 0))) %>%
    arrange(hashed_id)
}

# R in classes 0, 1, 2, 3+
first_names_r_class <- function(r) factor(ifelse(r >= 3, "3+", as.character(r)), levels = c("0", "1", "2", "3+"))

# Outputs of one sample (no declared users needed), from first_name_accounts_table():
#   share of `person` (not `artist`) playlists with a first name (pooled over playlists);
#   distribution of R (0, 1, 2, 3+) among makers and among accounts with N >= 2;
#   share of `person` playlists carrying a recurring first name; share of the own-playlist plays (labelled own
#   playlists, favourites excluded) and of the plays of `person` playlists going to playlists that carry one,
#   pooled over plays and as the mean of the per-account shares (accounts with >= 1 such play);
# with the lookup's md5 and number of names. An empty base gives NA (not NaN). Writes meth_sample_first_names.csv
# (filename NULL: no file). Long table: measure, base, value, n.
summarise_first_names <- function(acc, first_names, filename = out_path("meth_sample_first_names.csv")){
  bases <- list(makers = acc, person_ge1 = filter(acc, n_person >= 1), person_ge2 = filter(acc, n_person >= 2))
  row <- function(measure, base, value, n) tibble(measure = measure, base = base, value = value, n = n)
  ratio <- function(a, b) if(sum(b) > 0) sum(a) / sum(b) else NA_real_
  mean0 <- function(x) if(length(x)) mean(x) else NA_real_
  r_dist <- purrr::imap_dfr(bases[c("makers", "person_ge2")], function(x, nm){
    tab <- table(first_names_r_class(x$n_recurring))
    row(paste0("share_accounts_R_", names(tab)), nm, if(nrow(x)) as.numeric(tab) / nrow(x) else NA_real_, as.numeric(tab))
  })
  a <- bases$makers
  res <- bind_rows(
    row("n_accounts", names(bases), purrr::map_dbl(bases, nrow), purrr::map_dbl(bases, nrow)),
    row("share_person_playlists_named", "person_playlists", ratio(a$n_person_named, a$n_person), sum(a$n_person)),
    row("share_person_playlists_recurring", "person_playlists", ratio(a$n_person_recurring, a$n_person), sum(a$n_person)),
    row("mean_R", c("makers", "person_ge2"), c(mean0(a$n_recurring), mean0(bases$person_ge2$n_recurring)),
        c(nrow(a), nrow(bases$person_ge2))),
    r_dist,
    row("share_plays_own_recurring_pooled", "own_playlist_plays", ratio(a$plays_recurring, a$plays_own), sum(a$plays_own)),
    row("share_plays_person_recurring_pooled", "person_playlist_plays", ratio(a$plays_recurring, a$plays_person), sum(a$plays_person)),
    row("share_plays_own_recurring_user_mean", "makers_with_plays",
        if(any(a$plays_own > 0)) mean((a$plays_recurring / a$plays_own)[a$plays_own > 0]) else NA_real_, sum(a$plays_own > 0)),
    row("lookup_n_names", "lookup", first_names$info$n_names_kept, NA_real_),
    row("lookup_min_births", "lookup", first_names$info$min_births, NA_real_)) %>%
    mutate(lookup_md5 = first_names$info$md5)
  if(!is.null(filename)){
    dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
    write_csv(res, filename)
  }
  res
}

# Specifications of the first-name models: m0, m_demo (as in Part A: paying offer, age, household size, children as
# a category; no number of playlists) on every base; on the accounts with N >= 2 only, both with log(N) as a
# sensitivity (R can only rise with N, but N is itself raised by sharing if each user keeps a `person` playlist: the
# models with it understate the link). Never log(N) on all makers: R >= 1 is impossible at N <= 1, a cliff that one
# slope in log(N) cannot follow.
first_names_specs <- list(m0 = ~ users_f, m_demo = ~ users_f + pay_offer + age + household + kids_cat,
                          m0_logN = ~ users_f + log(n_person),
                          m_demo_logN = ~ users_f + pay_offer + age + household + kids_cat + log(n_person))
first_names_specs_by_base <- list(makers = first_names_specs[c("m0", "m_demo")], person_ge2 = first_names_specs)

# Ordered test of 1 < 2 < 3 declared users (levels 1 to 3 only: "more than 3" mixes family subscriptions), on the
# coefficients of one fit: the two adjacent contrasts, 2 against 1 and 3 against 2 (log odds, robust standard error,
# one-sided p-value for an increase), and p_ordered = max of the two p-values (intersection-union test: 1 < 2 < 3 is
# accepted only if both steps rise; a step 1 < 2 = 3 does not pass). NULL when level 2 or 3 is missing or the fit fails.
first_names_adjacent <- function(x, outcome, base, specs){
  x <- x %>% filter(users_f %in% c("1", "2", "3"))
  lv <- sharing_levels_ok(x$users_f)
  if(!lv$ok || !all(c("2", "3") %in% lv$lev)) return(NULL)
  purrr::imap_dfr(specs, function(f, s){
    ds <- sharing_design(x, f, lv$lev)
    fit <- fit_logit_robust(ds$X, x[[outcome]])
    if(is.null(fit) || !all(c("users_f2", "users_f3") %in% fit$cols)) return(NULL)
    b <- fit$b; V <- fit$V
    est <- c(b[["users_f2"]], b[["users_f3"]] - b[["users_f2"]])
    se <- sqrt(c(V["users_f2", "users_f2"], V["users_f3", "users_f3"] + V["users_f2", "users_f2"] - 2 * V["users_f2", "users_f3"]))
    p <- pnorm(-est / se)
    tibble(base = base, outcome = outcome, spec = s, contrast = c("2_vs_1", "3_vs_2"), estimate = est, se = se,
           p_one_sided_increase = p, p_ordered = max(p), n = nrow(x))
  })
}

# Recurring first names against declared users (respondents with an answer; makers only, since R needs a playlist):
#   by_users     among makers and among accounts with N >= 2: n, P(R >= 1), P(R >= 2), mean R (a description by
#                level, with its standard error), mean share of the account's `person` playlists carrying a recurring
#                name (R / N in the brief: n_person_recurring / n_person), mean N, by declared users 1 / 2 / 3 / more
#                than 3 ("more than 3" shown apart: it mixes family subscriptions) and single / several;
#   cells        the same within declared users x household size x children (none / some / blank), shares not shown in
#                cells under min_cell accounts (statistical stability; counts kept);
#   fits         logits of R >= 1 and R >= 2 on declared users (reference 1), bases makers and N >= 2, in m0 and
#                m_demo, and on N >= 2 both + log(N); the intensity, share of `person` playlists with a recurring
#                name, as a fractional logit on N >= 2; robust errors, odds ratios and average differences (proportion);
#   adjacent     ordered test of 1 < 2 < 3 (first_names_adjacent()) for the same outcomes, bases and specifications.
# R itself (a count over the whole period, which grows with the age of the account) is not modelled.
# Expected under the hypothesis: mean R about +1 at 2 users and +2 at 3 against 1 (the owner does not name their
# own playlists), within the household x children cells too; otherwise not a sign of sharing.
analyse_first_names_sharing <- function(acc, users, user_groups, survey, min_cell = 20,
                                        filename = out_path("meth_sample_first_names_by_sharing.csv")){
  cov <- sharing_user_covariates(users, user_groups, survey)
  if(!nrow(cov) || n_distinct(cov$sharing) < 2){ message("first names: no variation in the declared number of users"); return(NULL) }
  d <- cov %>% inner_join(acc %>% select(hashed_id, n_person, n_recurring, n_person_recurring), by = "hashed_id") %>%
    mutate(R1 = as.numeric(n_recurring >= 1), R2 = as.numeric(n_recurring >= 2),
           share_rec = ifelse(n_person > 0, n_person_recurring / n_person, NA_real_))
  bases <- list(makers = d, person_ge2 = filter(d, n_person >= 2))
  summ <- function(x) x %>% summarize(n_accounts = n(), share_R1 = mean(R1), share_R2 = mean(R2), mean_R = mean(n_recurring),
                                      se_R1 = sqrt(share_R1 * (1 - share_R1) / n_accounts),
                                      se_R2 = sqrt(share_R2 * (1 - share_R2) / n_accounts),
                                      se_mean_R = if(n_accounts > 1) sd(n_recurring) / sqrt(n_accounts) else NA_real_,
                                      mean_share_rec = if(any(!is.na(share_rec))) mean(share_rec, na.rm = TRUE) else NA_real_,
                                      mean_N = mean(n_person), .groups = "drop")
  by_users <- purrr::imap_dfr(bases, function(x, nm) bind_rows(
    x %>% group_by(group = sharing_level_name(users_f)) %>% summ(),
    x %>% group_by(group = sharing) %>% summ()) %>% mutate(base = nm, .before = 1))
  cells <- purrr::imap_dfr(bases, function(x, nm) x %>%
    mutate(household = coalesce(as.character(household), "no answer"), children = sharing_children3(kids_cat)) %>%
    group_by(users = as.character(users_f), household, children) %>% summ() %>% mutate(base = nm, .before = 1)) %>%
    mutate(suppressed = n_accounts < min_cell,
           across(c(share_R1, share_R2, mean_R, se_R1, se_R2, se_mean_R, mean_share_rec, mean_N), ~ ifelse(suppressed, NA_real_, .x)))
  dm <- purrr::map(bases, ~ .x[complete.cases(.x[, c("pay_offer", "age", "household")]), ])
  outs <- list(makers = c(R1 = "recurring first name >= 1", R2 = "recurring first names >= 2"),
               person_ge2 = c(R1 = "recurring first name >= 1", R2 = "recurring first names >= 2",
                              share_rec = "share of person playlists with a recurring first name"))
  fits <- purrr::imap_dfr(dm, function(x, nm) purrr::imap_dfr(outs[[nm]], function(lab, y)
    sharing_fit_outcome(x, y, nm, first_names_specs_by_base[[nm]], label = lab)))
  adjacent <- purrr::imap_dfr(dm, function(x, nm) purrr::map_dfr(names(outs[[nm]]), function(y)
    first_names_adjacent(x, y, nm, first_names_specs_by_base[[nm]])))
  res <- list(by_users = by_users, cells = cells, fits = fits, adjacent = adjacent, min_cell = min_cell)
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(by_users, filename)
  for(nm in c("cells", "fits", "adjacent")) write_csv(res[[nm]], sub("\\.csv$", paste0("_", nm, ".csv"), filename))
  res
}

# Measurement check, counts only: the hand-coded own playlists of the sample's own validation sheets (`sheets`:
# dsl_sheets_by_sample[[sample]]$own and $own_plays; dsl_gold, coded rows) joined by playlist id to this sample's
# playlists (title and production labels taken there, inside the function); per sheet, hand code `person` (yes / no /
# contested) and production label `person` (yes / no), and the sheet's totals (hand and label "all"): drawn playlists,
# distinct coded titles, and how many of them hold >= 1 first name, and >= 1 first name without the `artist` label.
# Drawn playlists that are not own playlists of this sample are left out. No title leaves the function.
# filename NULL: no file.
first_names_gold_counts <- function(playlists, dsl_gold, first_names, sheets, filename = out_path("chk_sample_first_names_gold.csv")){
  if(!"coded" %in% names(dsl_gold)) dsl_gold$coded <- TRUE
  if(!"title_id" %in% names(dsl_gold)) dsl_gold$title_id <- paste0(dsl_gold$sheet, ":", dsl_gold$sample_id)
  pl <- filter_personal_playlists(playlists) %>% filter(!is.na(an_person)) %>%
    transmute(playlist_id = normid_r(playlist_id), title, label_person = an_person %in% 1, label_artist = an_artist %in% 1) %>%
    distinct(playlist_id, .keep_all = TRUE)
  g <- dsl_gold %>% filter(coded, sheet %in% sheets) %>% transmute(sheet, title_id, playlist_id = normid_r(playlist_id), gold_person) %>%
    inner_join(pl, by = "playlist_id")
  g$has_name <- lengths(extract_first_names(g$title, first_names)) > 0
  g$title <- NULL
  g <- g %>% mutate(hand_person = case_when(is.na(gold_person) ~ "contested", gold_person == 1 ~ "yes", TRUE ~ "no"),
                    label_person = ifelse(label_person, "yes", "no"))
  cnt <- function(x) x %>% summarize(n_playlists = n(), n_titles = n_distinct(title_id), n_playlists_with_name = sum(has_name),
                                     n_titles_with_name = n_distinct(title_id[has_name]), n_label_artist = sum(label_artist),
                                     n_with_name_not_artist = sum(has_name & !label_artist), .groups = "drop")
  res <- bind_rows(g %>% group_by(sheet, hand_person, label_person) %>% cnt(),
                   g %>% group_by(sheet) %>% cnt() %>% mutate(hand_person = "all", label_person = "all")) %>%
    mutate(share_playlists_with_name = ifelse(n_playlists > 0, n_playlists_with_name / n_playlists, NA_real_)) %>%
    arrange(sheet, hand_person, label_person)
  if(!is.null(filename)){
    dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
    write_csv(res, filename)
  }
  res
}

# Sensitivity of the first-name measures to the lookup (target first_names_sensitivity): the sample's summary
# (summarise_first_names()) and gold check (first_names_gold_counts()) with each lookup of `lookups` (named list: the
# main one and build_first_names_variants()), stacked with a column `lookup`. Counts and shares only. Writes
# sens_meth_sample_first_names_lookup.csv and sens_meth_sample_first_names_lookup_gold.csv.
analyse_first_names_sensitivity <- function(playlists, played_own, dsl_gold, lookups, sheets, filename = out_path("sens_meth_sample_first_names_lookup.csv")){
  r <- purrr::imap(lookups, function(lk, nm){
    acc <- first_name_accounts_table(playlists, played_own, lk)
    list(summary = summarise_first_names(acc, lk, filename = NULL) %>% mutate(lookup = nm, .before = 1),
         gold = first_names_gold_counts(playlists, dsl_gold, lk, sheets, filename = NULL) %>% mutate(lookup = nm, .before = 1))
  })
  res <- list(summary = purrr::map_dfr(r, "summary"), gold = purrr::map_dfr(r, "gold"))
  dir.create(dirname(filename), recursive = TRUE, showWarnings = FALSE)
  write_csv(res$summary, filename)
  write_csv(res$gold, sub("\\.csv$", "_gold.csv", filename))
  res
}

# For misc_numbers: first_names_<measure>_<base> for the sample; first_names_gold_<sheet>_<hand>_<label>_<n|with_name>
# and the sheet totals first_names_gold_<sheet>_<n_titles|n_titles_with_name|n_with_name_not_artist|n>; with
# declared sharing (respondents): first_names_sharing_<base>_<group>_<share_R1|share_R2|mean_R|mean_share_rec|n_accounts>,
# first_names_fit_<outcome>_<base>_<spec>_<term>_<ame|or|p> (+ _lo, _hi; one _n per model),
# first_names_adjacent_<outcome>_<base>_<spec>_<2_vs_1|3_vs_2>_<est|p> and _p_ordered. Every block is skipped when
# its table is absent or empty. `person` playlists are those labelled person and not artist.
misc_first_names <- function(first_names_summary, first_names_sharing = NULL, first_names_gold_check = NULL){
  if(is.null(first_names_summary) || !nrow(first_names_summary)) return(NULL)
  rows <- function(name, value, description) tibble(name = name, value = as.numeric(value), description = description)
  s <- first_names_summary
  desc_m <- c(n_accounts = "Accounts", share_person_playlists_named = "Share of person playlists (production labels, person and not artist) whose title holds a first name (INSEE lookup)",
              share_person_playlists_recurring = "Share of person playlists (not artist) carrying a first name found in >= 2 person playlists of the account (recurring)",
              mean_R = "Mean number of recurring first names per account (person playlists, not artist)",
              share_plays_own_recurring_pooled = "Share of own-playlist plays (labelled own playlists, favourites excluded) going to person playlists (not artist) with a recurring first name, pooled",
              share_plays_person_recurring_pooled = "Share of the plays of person playlists (not artist) going to playlists with a recurring first name, pooled",
              share_plays_own_recurring_user_mean = "Mean per account of the share of own-playlist plays going to person playlists (not artist) with a recurring first name",
              lookup_n_names = paste0("First names in the lookup (INSEE national file, md5 ", s$lookup_md5[1], ")"),
              lookup_min_births = "Lookup: minimum number of births 1900-2025 for a first name")
  d <- ifelse(grepl("^share_accounts_R_", s$measure),
              paste0("Share of accounts with ", sub("share_accounts_R_", "", s$measure), " recurring first names (person playlists, not artist)"),
              unname(desc_m[s$measure]))
  out <- list(rows(paste0("first_names_", gsub("\\+", "plus", s$measure), "_", s$base), s$value, paste0(d, " (base: ", s$base, ")")))
  if(!is.null(first_names_sharing)){
    b <- first_names_sharing$by_users
    if(!is.null(b) && nrow(b)){
      b <- b %>% pivot_longer(c(share_R1, share_R2, mean_R, mean_share_rec, n_accounts), names_to = "q")
      out$by_users <- rows(paste0("first_names_sharing_", b$base, "_", b$group, "_", b$q), b$value,
                           paste0(c(share_R1 = "Share of accounts with >= 1 recurring first name",
                                    share_R2 = "Share of accounts with >= 2 recurring first names",
                                    mean_R = "Mean number of recurring first names",
                                    mean_share_rec = "Mean share of the account's person playlists carrying a recurring first name",
                                    n_accounts = "Accounts")[b$q], " (person playlists, not artist), base ", b$base, ", declared users: ", b$group))
    }
    f <- first_names_sharing$fits
    if(!is.null(f) && nrow(f)){
      lab <- c(R1 = ">= 1 recurring first name", R2 = ">= 2 recurring first names",
               share_rec = "share of person playlists with a recurring first name (fractional logit)")
      stem <- paste0("first_names_fit_", f$outcome, "_", f$base, "_", f$spec)
      what <- paste0(lab[f$outcome], " (person playlists, not artist), base ", f$base, ", ", f$spec)
      nm <- paste0(stem, "_", f$term)
      un <- !duplicated(stem)
      out$fits <- bind_rows(
        rows(paste0(nm, "_ame"), f$ame, paste0("Average difference (proportion), ", what, ", ", f$term, " against 1 user")),
        rows(paste0(nm, "_ame_lo"), f$ame_lo, paste0("Average difference (proportion), ", what, ", ", f$term, " against 1 user: 95% interval, low")),
        rows(paste0(nm, "_ame_hi"), f$ame_hi, paste0("Average difference (proportion), ", what, ", ", f$term, " against 1 user: 95% interval, high")),
        rows(paste0(nm, "_or"), f$odds_ratio, paste0("Odds ratio, ", what, ", ", f$term, " against 1 user")),
        rows(paste0(nm, "_or_lo"), f$or_lo, paste0("Odds ratio, ", what, ", ", f$term, " against 1 user: 95% interval, low")),
        rows(paste0(nm, "_or_hi"), f$or_hi, paste0("Odds ratio, ", what, ", ", f$term, " against 1 user: 95% interval, high")),
        rows(paste0(nm, "_p"), f$p_value, paste0("p-value (robust), ", what, ", ", f$term, " against 1 user")),
        rows(paste0(stem[un], "_n"), f$n[un], paste0("Accounts in the model, ", what[un])))
    }
    a <- first_names_sharing$adjacent
    if(!is.null(a) && nrow(a)){
      stem <- paste0("first_names_adjacent_", a$outcome, "_", a$base, "_", a$spec)
      what <- paste0(a$outcome, " (person playlists, not artist), base ", a$base, ", ", a$spec)
      un <- !duplicated(stem)
      out$adjacent <- bind_rows(
        rows(paste0(stem, "_", a$contrast, "_est"), a$estimate, paste0("Ordered test 1 < 2 < 3 declared users: log odds ", sub("_vs_", " against ", a$contrast), ", ", what)),
        rows(paste0(stem, "_", a$contrast, "_p"), a$p_one_sided_increase, paste0("Ordered test: one-sided p-value (increase), ", sub("_vs_", " against ", a$contrast), ", ", what)),
        rows(paste0(stem[un], "_p_ordered"), a$p_ordered[un], paste0("Ordered test 1 < 2 < 3: max of the two one-sided p-values (both steps must rise), ", what[un])))
    }
  }
  g <- first_names_gold_check
  if(!is.null(g) && nrow(g)){
    gc <- g %>% filter(hand_person != "all")
    gt <- g %>% filter(hand_person == "all") %>% pivot_longer(c(n_playlists, n_titles, n_titles_with_name, n_with_name_not_artist), names_to = "q")
    out$gold <- bind_rows(
      if(nrow(gc)) rows(paste0("first_names_gold_", gc$sheet, "_hand_", gc$hand_person, "_label_", gc$label_person, "_n"), gc$n_playlists,
                        paste0("Hand-coded own playlists, sheet ", gc$sheet, ", hand code person: ", gc$hand_person, ", production label person: ", gc$label_person)),
      if(nrow(gc)) rows(paste0("first_names_gold_", gc$sheet, "_hand_", gc$hand_person, "_label_", gc$label_person, "_with_name"), gc$n_playlists_with_name,
                        paste0("Of them, with >= 1 first name in the title, sheet ", gc$sheet, ", hand ", gc$hand_person, ", label ", gc$label_person)),
      if(nrow(gt)) rows(paste0("first_names_gold_", gt$sheet, "_", gt$q), gt$value,
                        paste0(c(n_playlists = "Hand-coded own playlists of the sample", n_titles = "Distinct hand-coded titles",
                                 n_titles_with_name = "Distinct hand-coded titles with >= 1 first name",
                                 n_with_name_not_artist = "Hand-coded own playlists with >= 1 first name and not labelled artist")[gt$q],
                               ", sheet ", gt$sheet)))
  }
  bind_rows(out)
}
