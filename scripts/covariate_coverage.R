# Coverage of the background characteristics by country and cycle, and the covariates each decomposition used.
# The reweighting drops a characteristic in a country when less than 80% of students report it in either cycle
# (R/07_dfl.R, cobertura_min); the overperformance thresholds use every characteristic, imputed where missing.
# Also summarizes the reweighting diagnostics (largest weight ratio and relative effective sample size).
# Usage: Rscript scripts/covariate_coverage.R   Output: output/tables/covariate_coverage.csv, output/tables/dfl_covariates_used.csv
if (!nzchar(Sys.getenv("FUNCAS_ROOT"))) Sys.setenv(FUNCAS_ROOT = getwd()); setwd(Sys.getenv("FUNCAS_ROOT"))
source("R/14_sobrerrendimiento.R")
O <- fread("config/oecd_flag.csv")[oecd == 1, cnt]
cv <- rbindlist(lapply(c(2015, 2018, 2022, 2025), function(y) {
  d <- cargar_ciclo(y, cols = c("w", COV))[!is.na(w) & cnt %in% O]
  d[, c(list(ciclo = y), lapply(.SD, function(v) round(mean(!is.na(v)), 3))), by = cnt, .SDcols = COV]
}))
fwrite(cv[order(cnt, ciclo)], "output/tables/covariate_coverage.csv")
cat("Country-cycles with coverage below 80% in any characteristic:\n")
print(melt(cv, id.vars = c("cnt", "ciclo"))[value < 0.8][order(cnt, ciclo)])
u <- rbindlist(lapply(c("sinpared", "main"), function(sp) {
  f <- sprintf("output/tables/dfl_%s_imp_2015_2025_mathread.csv", sp); if (!file.exists(f)) return(NULL)
  x <- fread(f)[cnt %in% O & estadistico == "media" & componente == "total" & dominio == "read", .(cnt, covariables, psi_max, ess_rel)]
  x[, spec := sp]
}))
full <- c(sinpared = "female+immig3+lang_otra", main = "female+paredu3+immig3+lang_otra")
u[, completa := covariables == full[spec]]
fwrite(u, "output/tables/dfl_covariates_used.csv")
cat("\nDecompositions 2015-2025 that do not use every characteristic of their specification:\n"); print(u[completa == FALSE])
cat("\nReweighting diagnostics (reading, 2015-2025): largest weight ratio and relative effective sample size\n")
print(u[, .(psi_max_mediana = median(psi_max), psi_max_max = max(psi_max), ess_rel_min = min(ess_rel), ess_rel_mediana = median(ess_rel)), by = spec])
