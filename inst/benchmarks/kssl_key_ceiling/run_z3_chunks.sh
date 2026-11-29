#!/bin/zsh
# Scenario Z3 (Z2 + pH NaF and field-moist bulk density) on every chunk, resumable;
# then merge and summarise.
cd "${0:A:h}"
export SOILKEY_PKG=${SOILKEY_PKG:-../pkg/soilKey-main}
CH=../cache/full_chunks; RF=../results_full
for c in $CH/c*; do
  n=${c:t}; out=$RF/chunks/$n
  [ -f $out/kssl_scenarios_part_Z3.csv ] && continue
  Rscript 02_classify_scenarios.R $c $out 4 Z3 > z3_classify_$n.log 2>&1 || echo "chunk $n failed" >> z3_errors.log
  echo "chunk $n done $(date)" >> z3_progress.log
done
Rscript -e 'library(data.table); for (s in c("Z3")) { f <- Sys.glob(sprintf("../results_full/chunks/c*/kssl_scenarios_part_%s.csv", s)); if (length(f)) fwrite(rbindlist(lapply(f, fread, colClasses=list(character="pedon_key"))), sprintf("../results_full/kssl_scenarios_part_%s.csv", s)) }' > z3_merge.log 2>&1
Rscript 04_summarise.R $RF > $RF/summary_full_z3.txt 2>&1
Rscript 05_diagnose.R $RF Z3 > $RF/diagnosis_Z3.txt 2>&1
echo "exit $? $(date)" > z3_done.flag
