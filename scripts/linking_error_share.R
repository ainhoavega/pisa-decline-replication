# Linking error of the share of overperforming students (Appendix D): derivative of the OECD share with respect to the
# threshold (central difference, +-1 point) times the 2015-2025 linking error. IMP=1 uses the imputed covariates
# (needs data/arm_imp); IMP=0 treats missing values as a category. Usage: IMP=1 Rscript scripts/linking_error_share.R
if (!nzchar(Sys.getenv("FUNCAS_ROOT"))) Sys.setenv(FUNCAS_ROOT = getwd()); setwd(Sys.getenv("FUNCAS_ROOT"))
source("R/14_sobrerrendimiento.R")
imp <- Sys.getenv("IMP", "1") == "1"; h <- 1
O <- fread("config/oecd_flag.csv")[oecd == 1, cnt]; LE <- c(math = 2.999, read = 3.791)
out <- list()
for (dom in c("math", "read")) {
  ref <- umbrales_ref(2015, dom, imp = imp)
  d <- cargar_ciclo(2025, cols = c("w", COV, grep_pv(2025, dom)), imp = imp)[!is.na(w) & cnt %in% O]
  s <- sapply(c(-h, 0, h), function(z) { I <- indicador_sobre(d, ref, dom, desplaza = z); d[, x := rowMeans(I)]
    mean(d[!is.na(x), .(s = weighted.mean(x, w)), by = cnt]$s) })
  der <- (s[1] - s[3]) / (2 * h)
  out[[dom]] <- data.table(dominio = dom, imputado = imp, share_2025 = 100 * s[2], derivada_pp_por_punto = 100 * der, error_enlace_pp = 100 * der * LE[[dom]])
}
r <- rbindlist(out); print(r); fwrite(r, sprintf("output/tables/linking_error_share_%s.csv", if (imp) "imp" else "noimp"))
