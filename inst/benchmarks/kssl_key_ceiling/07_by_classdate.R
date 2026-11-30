# Accuracy of every scenario on the pedons whose reference classification
# (samp_taxorder, dated samp_classdate) was made after a change of Soil
# Taxonomy, so that the key is not scored against classes that no longer
# exist: 1990 (Andisols order, Keys 4th ed.), 1999 (Soil Taxonomy 2nd ed.:
# Gelisols, the Inceptisol suborders Udepts / Ustepts / Xerepts / Cryepts,
# Cryolls for Borolls) and 2014 (Keys 12th ed.). The key is not rerun: the
# results are filtered. Pedons with no date, or a date after today, are left
# out of the filtered sets.
#
# Usage: Rscript 07_by_classdate.R <results_dir>

args <- commandArgs(trailingOnly = TRUE); res <- args[1]
suppressMessages(library(data.table))
SK   <- "/Users/rodrigues.h/Library/CloudStorage/OneDrive-Personal/Packages/soilKey"
GPKG <- file.path(SK, "soil_data/KSSL/ncss_labdata.gpkg")

fs <- list.files(res, "^kssl_scenarios_part_.*\\.csv$", full.names = TRUE)
d  <- unique(rbindlist(lapply(fs, fread, colClasses = list(character = "pedon_key"))),
             by = c("scenario", "pedon_key"))
norm <- function(x) tolower(trimws(x))
d[, `:=`(ref_order = norm(ref_order), pred_order = norm(pred_order),
         ref_suborder = norm(ref_suborder), pred_suborder = norm(pred_suborder),
         ref_gg = norm(ref_gg), pred_gg = norm(pred_gg))]

con <- DBI::dbConnect(RSQLite::SQLite(), GPKG)
m <- as.data.table(DBI::dbGetQuery(con,
  "SELECT pedon_key, samp_classdate FROM lab_combine_nasis_ncss"))
DBI::dbDisconnect(con)
m[, pedon_key := as.character(pedon_key)]
m[, year := as.integer(substr(samp_classdate, 1, 4))]
m[year > as.integer(format(Sys.Date(), "%Y")), year := NA]
d <- merge(d, unique(m[, .(pedon_key, year)], by = "pedon_key"), by = "pedon_key", all.x = TRUE)

kappa <- function(r, p) {
  lv <- union(r, p); t <- table(factor(r, lv), factor(p, lv)); n <- sum(t)
  po <- sum(diag(t)) / n; pe <- sum(rowSums(t) * colSums(t)) / n^2
  (po - pe) / (1 - pe)
}
balacc <- function(r, p) mean(tapply(r == p, r, mean))

cuts <- list(all = function(y) rep(TRUE, length(y)),
             since_1990 = function(y) !is.na(y) & y >= 1990,
             since_1999 = function(y) !is.na(y) & y >= 1999,
             since_2014 = function(y) !is.na(y) & y >= 2014)

acc <- rbindlist(lapply(names(cuts), function(k) {
  x <- d[cuts[[k]](year)]
  x[, .(subset = k, n = .N,
        order_acc = round(100 * mean(ref_order == pred_order, na.rm = TRUE), 1),
        order_balacc = round(100 * balacc(ref_order, pred_order), 1),
        order_kappa = round(kappa(ref_order, pred_order), 3),
        suborder_acc = round(100 * mean(ref_suborder == pred_suborder, na.rm = TRUE), 1),
        gg_acc = round(100 * mean(ref_gg == pred_gg, na.rm = TRUE), 1)),
    by = scenario]
}))
cat("\nPedons per classification period (scenario A):\n")
print(d[scenario == "A", .N, by = .(period = cut(year, c(0, 1975, 1990, 1999, 2014, 2100),
                                                 right = FALSE, dig.lab = 4))][order(period)])
cat("\nOrder accuracy (%) by subset:\n")
print(dcast(acc, scenario ~ subset, value.var = "order_acc")[, .(scenario, all, since_1990, since_1999, since_2014)])
cat("\nGreat-group accuracy (%) by subset:\n")
print(dcast(acc, scenario ~ subset, value.var = "gg_acc")[, .(scenario, all, since_1990, since_1999, since_2014)])
fwrite(acc[order(scenario, match(subset, names(cuts)))], file.path(res, "summary_by_classdate.csv"))

rec <- rbindlist(lapply(c("all", "since_1999"), function(k) {
  x <- d[cuts[[k]](year) & scenario %in% c("H", "Y", "Z", "Z2", "Z3", "Z4", "Z5", "Z6", "Z7", "Z8", "Z9", "Z10", "Z11", "Z12")]
  x[, .(subset = k, n = .N, recall = round(100 * mean(pred_order == ref_order, na.rm = TRUE), 0)),
    by = .(scenario, ref_order)]
}))
rw <- dcast(rec, ref_order ~ subset + scenario, value.var = "recall")
nn <- dcast(rec[scenario == "H"], ref_order ~ subset, value.var = "n")
setnames(nn, c("ref_order", "n_all", "n_since_1999"))
rw <- merge(nn, rw, by = "ref_order")[order(-n_all)]
cat("\nRecall per reference order (%), all pedons and classified since 1999:\n"); print(rw)
fwrite(rw, file.path(res, "summary_recall_by_classdate.csv"))

if ("Z2" %in% d$scenario) {
  a <- d[scenario == "Z2" & pred_order == "andisols" & ref_order != "andisols"]
  cat("\nZ2: pedons keyed as Andisols against another reference order, by period:\n")
  print(a[, .N, by = .(period = cut(year, c(0, 1990, 1999, 2100), right = FALSE, dig.lab = 4), ref_order)][order(period, -N)])
}
