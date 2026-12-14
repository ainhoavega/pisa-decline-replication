# Replication package: "Beyond composition: the PISA decline and the erosion of student overperformance"

Ainhoa Osés and Ainhoa Vega-Bayo, Euskal Herriko Unibertsitatea (EHU).

This repository contains the R code that produces every table, figure and number in the paper from the public PISA microdata and the published TIMSS and PIRLS results. All the analysis is written in R.

## Software

- R 4.3.3 (any recent version should work).
- R packages: `data.table` (1.14.10), `haven` (2.5.4), `arrow` (for parquet files), `nnet` (7.3-19), `tidyselect` (1.2.0), `ggplot2` (3.4.4), `ggrepel` (0.9.5).
- The command-line `unzip` utility.
- Figures use the Liberation Serif font (package `fonts-liberation` on Debian/Ubuntu); `figures.R` falls back to the default serif font if it is missing.
- `run_all.sh` writes `output/sessionInfo.txt` (R version, platform and package versions of the run). There is no `renv` lockfile; the versions above are those of the run that produced the outputs in `output/`.

If `arrow` cannot be installed, the folder `arrow_shim/` holds a minimal substitute package (install it with `R CMD INSTALL arrow_shim`). It stores the intermediate files as uncompressed `.rds` files under the same `.parquet` names and is only meant for machines without CRAN access. The outputs in `output/` were produced with this substitute; the results do not depend on the file format.

The scripts expect the data folders (`data/arm`, `data/raw_parquet`, `data/arm_imp`) under the repository root, or under the folder given in the environment variable `FUNCAS_ROOT` (the name comes from the project in which the code was first written; it is simply the root folder).

Memory: 16 GB of RAM is enough if the steps run one at a time. Disk: about 40 GB, most of it for the extracted 2025 cognitive file (12 GB).

## Data

The PISA microdata are public and are not included here. Download the SPSS files from the OECD and place each zip file, unchanged, in `data_raw/<cycle>/`:

| Cycle | Student questionnaire | Cognitive file (item response times) |
| --- | --- | --- |
| 2015 | https://webfs.oecd.org/pisa/PUF_SPSS_COMBINED_CMB_STU_QQQ.zip | https://webfs.oecd.org/pisa/PUF_SPSS_COMBINED_CMB_STU_COG.zip |
| 2018 | https://webfs.oecd.org/pisa2018/SPSS_STU_QQQ.zip | https://webfs.oecd.org/pisa2018/SPSS_STU_COG.zip |
| 2022 | https://webfs.oecd.org/pisa2022/STU_QQQ_SPSS.zip | https://webfs.oecd.org/pisa2022/STU_COG_SPSS.zip |
| 2025 | https://webfs.oecd.org/pisa2022/2025/CY09_MS_STU_PUF.zip | https://webfs.oecd.org/pisa2022/2025/CY09_MS_COG_PROCESS_PUF.zip |

For example, `data_raw/2018/SPSS_STU_QQQ.zip` and `data_raw/2018/SPSS_STU_COG.zip`. The cognitive files are extracted to `data_raw/<cycle>/cog/` the first time they are used (an already extracted `.sav` placed there is used directly).

`data/external/iea_cambios.csv` holds the published country changes and standard errors used in the comparison with the IEA studies (columns: country, test, change, s.e., note):

- TIMSS grade 8, mathematics and science, 2019 to 2023: von Davier et al. (2024), *TIMSS 2023 International Results in Mathematics and Science*, Exhibits 1.2.10 and 2.2.10 (published s.e. of the difference).
- PIRLS, 2016 to 2021: Mullis et al. (2023), *PIRLS 2021 International Results in Reading*, Exhibits 2.1.2 and 2.2.2; the s.e. of the change is the root of the sum of the squared s.e. of both years.

`config/` holds the harmonization map of variable names across cycles (`varmap.csv`), the 2015–2025 linking errors (`linkerrors.csv`), the list of OECD countries (`oecd_flag.csv`) and the country names used in Table 4 and Figure 3.

## How to run

From the repository root:

```
bash run_all.sh
```

`run_all.sh` lists the steps in order. Each step can also be run on its own (the usage line is at the top of each script).

| Step | Script | Output |
| --- | --- | --- |
| 1. Read and harmonize | `scripts/run_ciclo.R` | `data/raw_parquet/`, `data/arm/` |
| 2. Imputation | `scripts/imp_all.R` | `data/arm_imp/` |
| 3. Rapid guessing | `scripts/rapid_guessing.R`, `scripts/rapid_fluency.R` | `output/rapid/` |
| 4. PISA vs TIMSS and PIRLS | `scripts/pisa_medias.R`, `scripts/timss_pirls_comparison.R` | `output/tables/timss_pirls_*.csv` |
| 5. Reweighting decomposition | `scripts/dfl_imp.R`, `scripts/dfl_noimp.R`, `scripts/covariate_coverage.R` | `output/tables/dfl_*.csv`, `covariate_coverage.csv`, `dfl_covariates_used.csv` |
| 6. Effort | `scripts/effort_means.R`, `scripts/effort_summary.R` | `output/tables/effort_*.csv`, `rapid_shares_*.csv` |
| 7. Overperformance and D* | `scripts/sobre3.R`, `scripts/sobre_rapidas.R`, `scripts/sobre3_noimp.R` | `output/tables/sobre3_*.csv`, `conc3_imp.csv` |
| 7b. Linking error of the share (Appendix D) | `scripts/linking_error_share.R` | `output/tables/linking_error_share_*.csv` |
| 7c. Mean-shift benchmark | `scripts/mean_shift.R` | `output/tables/mean_shift.csv` |
| 8. Paper numbers and figures | `scripts/descriptives.R`, `scripts/paper_numbers.R`, `scripts/figures.R` | `output/descriptives.txt`, `output/paper_numbers.txt`, `figures/` |

The output tables of steps 3 to 7 are included in `output/`, so `paper_numbers.R` and `figures.R` run without the microdata (`descriptives.R` needs it).

## Where each result comes from

| Paper | Output file | Script |
| --- | --- | --- |
| Table 1, Figure 1 | `output/tables/timss_pirls_summary.csv`, `timss_pirls_countries.csv`, `timss_pirls_robustness.csv` | `timss_pirls_comparison.R` |
| Table 2, composition results in the text | `output/tables/dfl_sinpared_imp_*.csv` (demographic), `dfl_main_imp_*.csv` (with parental education) | `dfl_imp.R` |
| Effort paragraph (rapid guessing) | `output/tables/effort_oecd.csv`, `effort_gap.csv`, `effort_means.csv`, `rapid_shares_oecd.csv`, `rapid_shares_change.csv`; `output/rapid/` | `rapid_guessing.R`, `effort_means.R`, `effort_summary.R` |
| Covariate coverage (Online Appendix) | `output/tables/covariate_coverage.csv`, `dfl_covariates_used.csv` | `covariate_coverage.R` |
| Mean-shift benchmark | `output/tables/mean_shift.csv` | `mean_shift.R` |
| Figure 2, overperformance results | `output/tables/sobre3_imp.csv`, `conc3_imp.csv` | `sobre3.R` |
| Figure 3, Table 4 | `output/tables/sobre3_imp.csv`, `conc3_imp.csv`, `table4_countries.csv` | `sobre3.R`, `paper_numbers.R` |
| Table 3 | `sobre3_imp.csv` (rows `excluidas = paredu3`: without parental education), `sobre3_imp_sin_rapidos.csv`, `sobre3_noimp.csv`, `dfl_*_noimp_*.csv` | `sobre3.R`, `sobre_rapidas.R`, `sobre3_noimp.R`, `dfl_noimp.R` |

`output/paper_numbers.txt` prints the numbers cited in the text, grouped by table and section; `output/descriptives.txt` adds the 2015 reference mean and 90th percentile, the mathematics thresholds (Overperformance and its concentration in schools) and the complete-case gap of Appendix C.

## Methods in the code

- Sampling variance: 80 BRR replicate weights with Fay's factor k = 0.5; plausible values combined with Rubin's rules; with imputed covariates, plausible value m is combined with imputation m (M = 5 imputations, so the first five plausible values are used); without imputation, all 10 plausible values are used.
- OECD averages are simple averages of countries; the s.e. of an average is the root of the sum of the squared country s.e. divided by the number of countries. Linking errors (`config/linkerrors.csv`, read with `link_error()` in `R/00_utils.R`) are added to the s.e. of every change between cycles, including the within-type component of the decomposition (the composition component compares two distributions of the same cycle and needs none). The OECD publishes pairwise link errors for mathematics and reading only; for science, the 2015–2025 and 2018–2025 values (3.034 and 4.741) are the link errors of the decennial trend in OECD (2026), Table I.A3.1, used as an approximation, and science changes over shorter periods carry no linking error. In the overperformance share, the linking error is translated into percentage points with the derivative of the share with respect to the threshold (`linking_error_share.R`).
- Imputation: chained equations by country and cycle (`R/03b_imputacion.R`), with the plausible values of the three domains, the school and the log of the final student weight as predictors, 10 iterations and M = 5 imputations. Covariates with less than 80% observed values in a country and cycle are left out of that country's decomposition (`covariate_coverage.R` lists them).
- Rapid guessing: normative threshold NT10 (10% of the item median time, at most 10 seconds); a rapid guesser has at least 10% rapid responses in the domain; reading fluency items (unit R590) are excluded.
- Random seeds: imputation `cycle * 1000` plus a number derived from the country code (`semilla_pais()`), so results do not depend on the order in which countries are processed; permutations for D* `20261025`; country bootstrap in the TIMSS/PIRLS comparison `20261210` (the bootstrap interval is reported in the output only).

## Naming

Some internal names and log messages are in Spanish: `sobre` / `sobrerrendimiento` = overperformance, `conc` = concentration, `ciclo` = cycle, `dominio` = domain (`math`, `read`, `scie`), `cnt` = country, `muestra` = sample (`todos` = all students, `sin_rapidos` = without rapid guessers, `rapidos` = rapid guessers), `excluidas = paredu3` = background groups without parental education, `composicion` / `estructura` = composition / within-type component, `sinpared` = demographic specification (without parental education), `main` = with parental education, `imp` / `noimp` = with / without imputation, `cambio` = change, `ee` / `se` = standard error.

## License

The code is released under the MIT License (see `LICENSE`). The PISA data are subject to the OECD terms of use.
