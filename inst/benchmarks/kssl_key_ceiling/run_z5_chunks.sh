#!/bin/zsh
cd "${0:A:h}"
# Scenario Z5 (Z4 + NASIS rupture resistance) on every chunk, resumable;
# then merge and summarise.
export SOILKEY_PKG=${SOILKEY_PKG:-../pkg/soilKey-main}
CH=../cache/full_chunks; RF=../results_full
for c in $CH/c*; do
  n=${c:t}; out=$RF/chunks/$n
  [ -f $out/kssl_scenarios_part_Z5.csv ] && continue
  Rscript 02_classify_scenarios.R $c $out 4 Z5 > z5_classify_$n.log 2>&1 || echo "chunk $n failed" >> z5_errors.log
  echo "chunk $n done $(date)" >> z5_progress.log
done
Rscript -e 'library(data.table); for (s in c("Z5")) { f <- Sys.glob(sprintf("../results_full/chunks/c*/kssl_scenarios_part_%s.csv", s)); if (length(f)) fwrite(rbindlist(lapply(f, fread, colClasses=list(character="pedon_key"))), sprintf("../results_full/kssl_scenarios_part_%s.csv", s)) }' > z5_merge.log 2>&1
Rscript 04_summarise.R $RF > $RF/summary_full_z5.txt 2>&1
Rscript 05_diagnose.R $RF Z5 > $RF/diagnosis_Z5.txt 2>&1
echo "exit $? $(date)" > z5_done.flag
