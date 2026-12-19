#!/bin/bash
# Sequential, one core: aktuar4, aktuar3, legacy at 1000, then at 10000 (legacy last, ~27 min).
R=${AKTUAR4_RUNS:-/srv/cl1/aktuar4-runs}
for n in 1000 10000; do for p in ak4 ak3 legacy; do
  Rscript "$(dirname "$0")/run.R" $p $R/lib-$p $n 2>&1 | tail -1 | tee -a $R/out/times.txt
done; done
