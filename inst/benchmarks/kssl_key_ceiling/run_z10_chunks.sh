#!/bin/zsh
cd "${0:A:h}"
# Scenario Z10 (Z9 + dry Munsell hue taken as moist) on every chunk, resumable;
# then merge and summarise.
export SOILKEY_PKG=${SOILKEY_PKG:-../pkg/soilKey-main}
CH=../cache/full_chunks; RF=../results_full
for c in $CH/c*; do
  n=${c:t}; out=$RF/chunks/$n
  [ -f $out/kssl_scenarios_part_Z10.csv ] && continue
  Rscript 02_classify_scenarios.R $c $out 4 Z10 > z10_classify_$n.log 2>&1 || echo "chunk $n failed" >> z10_errors.log
  echo "chunk $n done $(date)" >> z10_progress.log
done
Rscript -e 'library(data.table); for (s in c("Z10")) { f <- Sys.glob(sprintf("../results_full/chunks/c*/kssl_scenarios_part_%s.csv", s)); if (length(f)) fwrite(rbindlist(lapply(f, fread, colClasses=list(character="pedon_key"))), sprintf("../results_full/kssl_scenarios_part_%s.csv", s)) }' > z10_merge.log 2>&1
Rscript 04_summarise.R $RF > $RF/summary_full_z10.txt 2>&1
Rscript 05_diagnose.R $RF Z10 > $RF/diagnosis_Z10.txt 2>&1
echo "exit $? $(date)" > z10_done.flag
