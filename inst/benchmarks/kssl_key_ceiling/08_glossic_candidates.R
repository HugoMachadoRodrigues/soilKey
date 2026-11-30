# Pedons whose great group the glossic-horizon fix (soilKey 0.9.465) can
# change, per scenario: keyed as Alfisols or Ultisols, and either keyed in a
# great group whose test reads glossic_subgroup_usda() (the glossic ones,
# Ferrudalfs, the Pale- ones with a deep argillic, through their glossic route) or with an E/B or
# B/E layer (lab or NASIS designation), where the new test can pass.
# Output: <res>/glossic_candidates.csv (scenario, pedon_key).
#
# Usage: Rscript 08_glossic_candidates.R <results_dir>
args <- commandArgs(trailingOnly = TRUE); res <- args[1]
suppressMessages(library(data.table))
SK   <- "/Users/rodrigues.h/Library/CloudStorage/OneDrive-Personal/Packages/soilKey"
con <- DBI::dbConnect(RSQLite::SQLite(), file.path(SK, "soil_data/KSSL/ncss_labdata.gpkg"))
l <- as.data.table(DBI::dbGetQuery(con, "SELECT pedon_key, hzn_desgn d, hzn_top top FROM lab_layer"))
m <- as.data.table(DBI::dbGetQuery(con, "SELECT pedon_key, peiid FROM lab_combine_nasis_ncss"))
DBI::dbDisconnect(con)
con <- DBI::dbConnect(RSQLite::SQLite(), file.path(SK, "soil_data/KSSL/NASIS_Morphological_09142021.sqlite"))
nh <- as.data.table(DBI::dbGetQuery(con, "SELECT peiidref peiid, hzname d, hzdept top FROM phorizon"))
DBI::dbDisconnect(con)
nh <- merge(nh, m[!is.na(peiid)], by = "peiid")[, .(pedon_key, d, top)]
dd <- rbind(l, nh)[, pedon_key := as.character(pedon_key)]
core <- sub("^\\^?[0-9]*", "", trimws(dd$d))
eb <- unique(dd$pedon_key[grepl("^(E|A2)[a-z0-9']*/B|^B[a-z0-9']*/(E|A2)", core) | grepl("glossic", tolower(dd$d))])
fs <- list.files(res, "^kssl_scenarios_part_.*\\.csv$", full.names = TRUE)
d <- rbindlist(lapply(fs, fread, colClasses = list(character = "pedon_key"),
                      select = c("scenario", "pedon_key", "pred_order", "pred_gg")))
d[, `:=`(o = tolower(trimws(pred_order)), g = tolower(trimws(pred_gg)))]
# the Pale- glossic route needs the argillic or kandic horizon to start 60 cm
# or more deep: Pale- pedons whose first Bt (lab or NASIS) starts above 50 cm
# cannot change
bt <- dd[grepl("^B[a-z]*t", core) & !is.na(top), .(bt_top = min(top)), by = pedon_key]
deep <- c(bt[bt_top >= 50, pedon_key], setdiff(unique(dd$pedon_key), bt$pedon_key))
reads <- grepl("^gloss|^fragloss|^ferrud", d$g) | (grepl("^pale", d$g) & d$pedon_key %in% deep)
cand <- d[o %in% c("alfisols", "ultisols") & (reads | pedon_key %in% eb), .(scenario, pedon_key)]
fwrite(cand, file.path(res, "glossic_candidates.csv"))
print(cand[, .N, by = scenario][order(-N)]); cat("total", nrow(cand), " pedons with E/B or B/E:", length(eb), "\n")
