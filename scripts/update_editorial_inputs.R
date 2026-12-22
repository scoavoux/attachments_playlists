# Server, once (decided 2026-12-22, notes/editorial_coverage_audit.md): 
# 1. keeps a copy of the editorial file as it was (deezer_editorial_playlists_2026-11.csv), adds the official accounts
#    of option A to it (scripts/add_editorial_accounts.py, about 12 Deezer API calls) and uploads it;
# 2. writes the hand-made list of former curators (records_w3/playlists_editorial/former_curators.csv, column
#    hashed_id) from the hashed ids given on the command line: they never go into the repository.
# Usage (from code/): Rscript scripts/update_editorial_inputs.R <hashed_id> [<hashed_id> ...]
source("R/common_functions.R")
ids <- commandArgs(trailingOnly = TRUE)
stopifnot(length(ids) > 0, all(grepl("^[0-9a-f]{64}$", ids)))
s3 <- initialize_s3(); dir.create("data/temp", recursive = TRUE, showWarnings = FALSE)
k <- "records_w3/playlists_editorial/deezer_editorial_playlists.csv"
k_old <- "records_w3/playlists_editorial/deezer_editorial_playlists_2026-11.csv"
f <- fetch_s3_file(k, "data/temp/deezer_editorial_playlists.csv")
if(!s3_exists(k_old)) { invisible(s3$put_object(Bucket = "scoavoux", Key = k_old, Body = f)); message("Copy kept: ", k_old) }
if(system2("python3", c("scripts/add_editorial_accounts.py", f)) != 0) stop("add_editorial_accounts.py failed: nothing uploaded")
invisible(s3$put_object(Bucket = "scoavoux", Key = k, Body = f)); message("Uploaded ", k)
fc <- "data/temp/former_curators.csv"
readr::write_csv(data.frame(hashed_id = ids), fc)
invisible(s3$put_object(Bucket = "scoavoux", Key = "records_w3/playlists_editorial/former_curators.csv", Body = fc))
message("Uploaded records_w3/playlists_editorial/former_curators.csv (", length(ids), " ids)")
