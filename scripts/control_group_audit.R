# Control-group audit: AGGREGATES ONLY (no individual rows are printed).
# Kept outside R/ on purpose: tar_source("R") would run it. Not part of the pipeline. Run on the SERVER from code/:  Rscript scripts/control_group_audit.R
# Writes output/control_group_audit.txt
source("R/common_functions.R")
suppressMessages({library(DBI); library(dplyr)})
con <- duck_connect(memory_limit = "12GB", threads = 8)
options(width = 200)
sink("output/control_group_audit.txt", split = TRUE)

keys <- list_s3_objects("records_w3/")$Key
pq <- function(pattern) sql_file_list(keys[grepl(pattern, keys) & grepl("parquet$", keys)])
f_short <- pq("streams_short/part-")
f_ctx   <- pq("streams_short/stream_with_context")
f_long  <- pq("streams_long/part-")
f_fav   <- sprintf("'%s'", s3_uri("records_w3/favorites/RECORDS_hashed_user_favorites.parquet"))
f_pl    <- sprintf("'%s'", s3_uri("records_w3/playlists_data/RECORDS_hashed_user_playlists.parquet"))
f_grp   <- sprintf("'%s'", s3_uri("records_w3/survey/RECORDS_hashed_user_group.parquet"))

q <- function(title, sql){ cat("\n====", title, "\n"); print(dbGetQuery(con, sql)) }

dbExecute(con, sprintf("CREATE TEMP TABLE grp AS
  SELECT hashed_id,
         CASE WHEN is_in_control_group AND is_respondent THEN 'control+resp'
              WHEN is_in_control_group THEN 'control'
              WHEN is_respondent THEN 'respondent'
              WHEN is_family THEN 'family' ELSE 'other' END AS grp,
         pay_offer
  FROM read_parquet(%s)", f_grp))
q("Group sizes", "SELECT grp, pay_offer, count(*) n FROM grp GROUP BY ALL ORDER BY ALL")

# 1. Coverage: how many users of each group appear in each file -------------
cover <- function(name, files){
  dbExecute(con, sprintf("CREATE OR REPLACE TEMP TABLE ids_%s AS
    SELECT DISTINCT hashed_id FROM read_parquet(%s)", name, files))
  q(paste("Coverage:", name), sprintf("
    SELECT g.grp, count(*) n_users, count(i.hashed_id) n_in_file
    FROM grp g LEFT JOIN ids_%s i USING (hashed_id) GROUP BY ALL ORDER BY ALL", name))
  q(paste("Ids in", name, "not in group file"), sprintf("
    SELECT count(*) n FROM ids_%s i ANTI JOIN grp g USING (hashed_id)", name))
}
cover("short", f_short); cover("ctx", f_ctx); cover("long", f_long)
cover("fav", f_fav); cover("pl", f_pl)

# 2. Stream period and volume by group -------------------------------------
for(nm in c("short", "long")){
  files <- get(paste0("f_", nm))
  q(paste("Period and volume:", nm), sprintf("
    WITH u AS (SELECT hashed_id, count(*) n, min(ts_listen) t0, max(ts_listen) t1
               FROM read_parquet(%s) WHERE is_listened = 1 GROUP BY hashed_id)
    SELECT g.grp, count(*) n_users, median(n) med_plays,
           to_timestamp(min(t0)) first_play, to_timestamp(max(t1)) last_play
    FROM u JOIN grp g USING (hashed_id) GROUP BY ALL ORDER BY ALL", files))
}

# 3. Where do users listen from? (country of plays) -----------------------
for(nm in c("short", "long")){
  files <- get(paste0("f_", nm))
  dbExecute(con, sprintf("CREATE OR REPLACE TEMP TABLE ctry_%s AS
    SELECT hashed_id, count(*) n,
           avg(CASE WHEN country = 'FR' THEN 1.0 ELSE 0 END) share_fr,
           avg(CASE WHEN country IS NULL OR country = '' THEN 1.0 ELSE 0 END) share_na,
           mode(country) modal_country
    FROM read_parquet(%s) WHERE is_listened = 1 GROUP BY hashed_id", nm, files))
  q(paste("Modal country of plays, by group:", nm), sprintf("
    WITH t AS (SELECT g.grp, coalesce(c.modal_country, 'NA') modal_country, count(*) n
               FROM ctry_%s c JOIN grp g USING (hashed_id)
               GROUP BY g.grp, coalesce(c.modal_country, 'NA'))
    SELECT * FROM t
    QUALIFY row_number() OVER (PARTITION BY grp ORDER BY n DESC) <= 8
    ORDER BY grp, n DESC", nm))
  q(paste("Share of plays in FR, by group:", nm), sprintf("
    SELECT g.grp,
      CASE WHEN share_fr = 0 THEN '0' WHEN share_fr < .5 THEN '<.5'
           WHEN share_fr < .9 THEN '.5-.9' WHEN share_fr < 1 THEN '.9-<1' ELSE '1' END fr_bucket,
      count(*) n, round(avg(share_na), 3) mean_share_na
    FROM ctry_%s c JOIN grp g USING (hashed_id) GROUP BY ALL ORDER BY ALL", nm))
}

# 4. Calibration on respondents: survey country vs play country -----------
s3 <- initialize_s3()
f <- s3$get_object(Bucket = "scoavoux",
                   Key = "records_w3/survey/RECORDS_Wave3_apr_june_23_responses_corrected.csv")
survey <- f$Body |> rawToChar() |> data.table::fread() |> tibble::as_tibble() |>
  filter(Progress == 100) |> transmute(hashed_id, survey_country = country)
duckdb::duckdb_register(con, "survey", survey)
q("Survey country (complete responses)", "SELECT survey_country, count(*) n FROM survey GROUP BY ALL ORDER BY n DESC LIMIT 10")
q("Calibration (short): survey country x share of plays in FR", "
  SELECT survey_country = 'FR' AS survey_fr,
    CASE WHEN share_fr = 0 THEN '0' WHEN share_fr < .5 THEN '<.5'
         WHEN share_fr < .9 THEN '.5-.9' WHEN share_fr < 1 THEN '.9-<1' ELSE '1' END fr_bucket,
    count(*) n
  FROM survey s JOIN ctry_short c USING (hashed_id) GROUP BY ALL ORDER BY ALL")

# 5. Playlists and favourites of the control group -------------------------
q("Playlists (distinct playlist_id) and titles, by group", sprintf("
  WITH p AS (SELECT hashed_id, count(DISTINCT playlist_id) n_pl FROM read_parquet(%s) GROUP BY hashed_id)
  SELECT g.grp, count(*) users_with_pl, sum(n_pl) n_playlists, median(n_pl) med_pl
  FROM p JOIN grp g USING (hashed_id) GROUP BY ALL ORDER BY ALL", f_pl))
q("Favourites, by group and item type", sprintf("
  SELECT g.grp, item_type, count(DISTINCT f.hashed_id) users, count(*) n_items
  FROM read_parquet(%s) f JOIN grp g USING (hashed_id) GROUP BY ALL ORDER BY ALL", f_fav))
sink()
DBI::dbDisconnect(con, shutdown = TRUE)
