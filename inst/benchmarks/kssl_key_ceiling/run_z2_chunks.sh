#!/bin/zsh
# Scenario Z2 (Z + phosphate retention and volcanic glass) on every chunk, resumable;
# then merge and summarise.
cd "${0:A:h}"
export SOILKEY_PKG=${SOILKEY_PKG:-../pkg/soilKey-main}
CH=../cache/full_chunks; RF=../results_full
for c in $CH/c*; do
  n=${c:t}; out=$RF/chunks/$n
  [ -f $out/kssl_scenarios_part_Z2.csv ] && continue
  Rscript 02_classify_scenarios.R $c $out 4 Z2 > z2_classify_$n.log 2>&1 || echo "chunk $n failed" >> z2_errors.log
  echo "chunk $n done $(date)" >> z2_progress.log
done
Rscript -e 'library(data.table); for (s in c("Z2")) { f <- Sys.glob(sprintf("../results_full/chunks/c*/kssl_scenarios_part_%s.csv", s)); if (length(f)) fwrite(rbindlist(lapply(f, fread, colClasses=list(character="pedon_key"))), sprintf("../results_full/kssl_scenarios_part_%s.csv", s)) }' > z2_merge.log 2>&1
Rscript 04_summarise.R $RF > $RF/summary_full_z2.txt 2>&1
Rscript 05_diagnose.R $RF Z2 > $RF/diagnosis_Z2.txt 2>&1
echo "exit $? $(date)" > z2_done.flag
