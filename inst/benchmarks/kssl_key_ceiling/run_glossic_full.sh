#!/bin/zsh
# Rerun, with the glossic-horizon fix (pinned copy 0.9.450 + the patch of
# soilKey 0.9.465), the pedons of each scenario whose great group it can
# change (08_glossic_candidates.R); resumable, one scenario at a time.
cd "${0:A:h}"
export SOILKEY_PKG=../pkg/soilKey-0.9.450-glossic
C=../cache/glossic_full; R=../results_glossic_full
for s in Z12 H Z11 Z10 Z9 Z8 Z7 Z6 Z5 Z4 Z3 Z2 Z Y X U S T V W A B C D E F G; do
  out=$R/$s; mkdir -p $out
  [ -f $out/kssl_scenarios_part_$s.csv ] && continue
  cp ../results_full/kssl_climate_regimes.csv $out/
  PEDON_KEYS=$C/keys/$s.txt Rscript 02_classify_scenarios.R $C $out 6 $s > glossic_full_$s.log 2>&1 || echo "$s failed" >> glossic_full_errors.log
  echo "$s done $(date)" >> glossic_full_progress.log
done
echo "exit $? $(date)" > glossic_full_done.flag
