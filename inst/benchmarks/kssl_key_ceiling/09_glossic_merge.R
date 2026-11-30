# Replace, in every scenario of <results_dir>, the rows of the pedons rerun
# with the glossic-horizon fix (<rerun_dir>/<scenario>/), and write the
# merged parts to <out_dir>; print what changed per scenario.
#
# Usage: Rscript 09_glossic_merge.R <results_dir> <rerun_dir> <out_dir>
args <- commandArgs(trailingOnly = TRUE)
res <- args[1]; rr <- args[2]; out <- args[3]
suppressMessages(library(data.table))
dir.create(out, showWarnings = FALSE)
file.copy(file.path(res, "kssl_climate_regimes.csv"), out, overwrite = TRUE)
n <- function(x) tolower(trimws(x))
ch <- list()
for (f in list.files(res, "^kssl_scenarios_part_.*\\.csv$", full.names = TRUE)) {
  s <- sub("^kssl_scenarios_part_(.*)\\.csv$", "\\1", basename(f))
  d <- fread(f, colClasses = list(character = "pedon_key"))
  g <- file.path(rr, s, sprintf("kssl_scenarios_part_%s.csv", s))
  if (file.exists(g)) {
    r <- fread(g, colClasses = list(character = "pedon_key"))
    old <- d[pedon_key %in% r$pedon_key, .(pedon_key, ref_order, ref_gg, o0 = pred_order, g0 = pred_gg)]
    x <- merge(old, r[, .(pedon_key, o1 = pred_order, g1 = pred_gg)], by = "pedon_key")
    ch[[s]] <- x[, .(scenario = s, rerun = .N, order_changed = sum(n(o0) != n(o1)),
                     gg_changed = sum(n(g0) != n(g1)),
                     to_right = sum(n(g0) != n(g1) & n(g1) == n(ref_gg)),
                     to_wrong = sum(n(g0) != n(g1) & n(g0) == n(ref_gg)))]
    d <- rbind(d[!pedon_key %in% r$pedon_key], r[, names(d), with = FALSE])
  }
  fwrite(d, file.path(out, basename(f)))
}
print(rbindlist(ch))
