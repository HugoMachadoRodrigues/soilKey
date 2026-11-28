#!/bin/zsh
# Scenario V (S + base saturation + Munsell colour) on every chunk, resumable;
# then merge and summarise.
cd "${0:A:h}"
CH=../cache/full_chunks; RF=../results_full
for c in $CH/c*; do
  n=${c:t}; out=$RF/chunks/$n
  [ -f $out/kssl_scenarios_part_V.csv ] && continue
  Rscript 02_classify_scenarios.R $c $out 4 V > bscol_classify_$n.log 2>&1 || echo "chunk $n failed" >> bscol_errors.log
  echo "chunk $n done $(date)" >> bscol_progress.log
done
Rscript -e 'library(data.table); for (s in c("V")) { f <- Sys.glob(sprintf("../results_full/chunks/c*/kssl_scenarios_part_%s.csv", s)); if (length(f)) fwrite(rbindlist(lapply(f, fread, colClasses=list(character="pedon_key"))), sprintf("../results_full/kssl_scenarios_part_%s.csv", s)) }' > bscol_merge.log 2>&1
Rscript 04_summarise.R $RF > $RF/summary_full_bscol.txt 2>&1
Rscript 05_diagnose.R $RF V > $RF/diagnosis_V.txt 2>&1
echo "exit $? $(date)" > bscol_done.flag
