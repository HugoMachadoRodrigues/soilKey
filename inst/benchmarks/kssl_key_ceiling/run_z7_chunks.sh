#!/bin/zsh
cd "${0:A:h}"
# Scenario Z7 (Z6 + BS by sum of cations as a lower bound) on every chunk, resumable;
# then merge and summarise.
export SOILKEY_PKG=${SOILKEY_PKG:-../pkg/soilKey-main}
CH=../cache/full_chunks; RF=../results_full
for c in $CH/c*; do
  n=${c:t}; out=$RF/chunks/$n
  [ -f $out/kssl_scenarios_part_Z7.csv ] && continue
  Rscript 02_classify_scenarios.R $c $out 4 Z7 > z7_classify_$n.log 2>&1 || echo "chunk $n failed" >> z7_errors.log
  echo "chunk $n done $(date)" >> z7_progress.log
done
Rscript -e 'library(data.table); for (s in c("Z7")) { f <- Sys.glob(sprintf("../results_full/chunks/c*/kssl_scenarios_part_%s.csv", s)); if (length(f)) fwrite(rbindlist(lapply(f, fread, colClasses=list(character="pedon_key"))), sprintf("../results_full/kssl_scenarios_part_%s.csv", s)) }' > z7_merge.log 2>&1
Rscript 04_summarise.R $RF > $RF/summary_full_z7.txt 2>&1
Rscript 05_diagnose.R $RF Z7 > $RF/diagnosis_Z7.txt 2>&1
echo "exit $? $(date)" > z7_done.flag
