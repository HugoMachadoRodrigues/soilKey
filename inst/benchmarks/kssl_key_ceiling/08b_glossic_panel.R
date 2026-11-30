# Panel (cache/glossic_full) of the pedons listed by 08_glossic_candidates.R and
# one key file per scenario, for run_glossic_full.sh. Run from the study root.
suppressMessages({library(data.table); library(R6)})
c <- fread("results_full/glossic_candidates.csv", colClasses = list(character = "pedon_key"))
dir.create("cache/glossic_full/keys", recursive = TRUE, showWarnings = FALSE)
for (s in unique(c$scenario)) writeLines(c[scenario == s, pedon_key], sprintf("cache/glossic_full/keys/%s.txt", s))
keep <- unique(c$pedon_key)
L <- list(lab = list(), nasis = list(), meta = list())
for (ch in Sys.glob("cache/full_chunks/c*")) {
  p <- readRDS(file.path(ch, "kssl_panel.rds"))
  ids <- vapply(p$nasis, function(x) x$site$id, "")
  k <- which(ids %in% keep)
  L$lab <- c(L$lab, p$lab[k]); L$nasis <- c(L$nasis, p$nasis[k])
  L$meta[[ch]] <- p$meta[as.character(pedon_key) %in% ids[k]]
  rm(p); gc(FALSE)
}
L$meta <- rbindlist(L$meta)
cat("union", length(keep), "found", length(L$nasis), "\n")
saveRDS(L, "cache/glossic_full/kssl_panel.rds", compress = FALSE)
