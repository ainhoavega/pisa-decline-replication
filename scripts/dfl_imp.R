# Reweighting decomposition with imputed covariates, pairs of cycles 2015-2025. SPECS: sinpared (demographic: sex,
# migrant background, home language) and main (adds parental education). DOMS: domains; SUF: file suffix.
# Usage: DOMS=math,read Rscript scripts/dfl_imp.R ; DOMS=scie Rscript scripts/dfl_imp.R
if (!nzchar(Sys.getenv("FUNCAS_ROOT"))) Sys.setenv(FUNCAS_ROOT = getwd()); setwd(Sys.getenv("FUNCAS_ROOT")); source("R/07_dfl.R")
pares <- lapply(strsplit(strsplit(Sys.getenv("PARES", "2015-2025,2015-2022,2015-2018,2018-2022,2022-2025"), ",")[[1]], "-"), as.integer)
specs <- strsplit(Sys.getenv("SPECS", "sinpared,main"), ",")[[1]]
doms <- strsplit(Sys.getenv("DOMS", "scie"), ",")[[1]]; tag <- paste(doms, collapse = "")
for (sp in specs) for (p in pares) {
  f <- sprintf("output/tables/dfl_%s_imp_%d_%d_%s%s.csv", sp, p[1], p[2], tag, Sys.getenv("SUF", "")); if (file.exists(f) && Sys.getenv("FORCE") != "1") next
  t0 <- Sys.time(); r <- dfl_par(p[1], p[2], dominios = doms, spec = sp, imputar = TRUE)
  if (nrow(r)) fwrite(r, f)
  message(sprintf("DONE %s %d->%d %d filas %d s", sp, p[1], p[2], nrow(r), round(as.numeric(difftime(Sys.time(), t0, units = "secs"))))); gc()
}
message("FIN dfl_imp")
