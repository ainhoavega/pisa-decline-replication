#!/usr/bin/env bash
# Runs the whole analysis, in order, from the repository root. See README.md for the data and the run times.
# With 16 GB of RAM, run one step at a time (the DFL and imputation steps use most of the memory).
set -euo pipefail
export FUNCAS_ROOT="$(pwd)"
export FORCE=1   # recompute every output; without it, the imputation, DFL and overperformance steps skip outputs that exist
mkdir -p output/tables output/rapid figures

# 1. Read and harmonize the student files (data_raw/<cycle>/*.zip -> data/raw_parquet, data/arm)
for y in 2015 2018 2022 2025; do CICLO=$y Rscript scripts/run_ciclo.R; done

# 2. Impute background characteristics (data/arm_imp)
Rscript scripts/imp_all.R

# 3. Rapid guessing from item response times (cognitive files) and reading fluency check
for y in 2015 2018 2022 2025; do CICLO=$y Rscript scripts/rapid_guessing.R; done
Rscript scripts/rapid_fluency.R

# 4. Comparison with TIMSS and PIRLS (Table 1, Figure 1)
Rscript scripts/pisa_medias.R
Rscript scripts/timss_pirls_comparison.R

# 5. Reweighting decomposition (Table 2), with and without imputation
DOMS=math,read Rscript scripts/dfl_imp.R
DOMS=scie Rscript scripts/dfl_imp.R
Rscript scripts/dfl_noimp.R
Rscript scripts/covariate_coverage.R   # coverage of each characteristic and covariates used by country (Online Appendix)

# 6. Test-taking effort: mean change without rapid guessers
Rscript scripts/effort_means.R
Rscript scripts/effort_summary.R

# 7. Overperformance and concentration (Figure 2, Figure 3, Tables 3 and 4)
Rscript scripts/sobre3.R
Rscript scripts/sobre_rapidas.R
Rscript scripts/sobre3_noimp.R
IMP=1 Rscript scripts/linking_error_share.R
IMP=0 Rscript scripts/linking_error_share.R
Rscript scripts/mean_shift.R   # mean-shift benchmark for the overperformance share

# 8. Numbers in the paper and figures
Rscript scripts/descriptives.R > output/descriptives.txt
Rscript scripts/paper_numbers.R > output/paper_numbers.txt
Rscript scripts/figures.R
Rscript -e "sessionInfo()" > output/sessionInfo.txt
