# Linking error of the share of overperforming students (Appendix D): derivative of the OECD share with respect to the
# threshold (central difference, +-1 point) times the 2015-2025 linking error (config/linkerrors.csv). IMP=1 uses the
# imputed covariates (needs data/arm_imp); IMP=0 compares students with a missing characteristic with the threshold of the coarser cell of their observed characteristics.
# The derivative is also computed in 2015: since both cycles use the same thresholds, sampling error in the 2015
# thresholds moves the two shares in the same direction and enters the change only through the difference between
# the two derivatives (derivada_2015 - derivada_2025, in percentage points per score point of threshold error).
# Usage: IMP=1 Rscript scripts/linking_error_share.R ; IMP=0 Rscript scripts/linking_error_share.R
if (!nzchar(Sys.getenv("FUNCAS_ROOT"))) Sys.setenv(FUNCAS_ROOT = getwd()); setwd(Sys.getenv("FUNCAS_ROOT"))
source("R/14_sobrerrendimiento.R")
imp <- Sys.getenv("IMP", "1") == "1"; h <- 1
O <- fread("config/oecd_flag.csv")[oecd == 1, cnt]
O <- setdiff(O, "LUX")                                 # the 37 countries of the overperformance results
deriv <- function(y, ref, dom) {
  d <- cargar_ciclo(y, cols = c("w", COV, grep_pv(y, dom)), imp = imp)[!is.na(w) & cnt %in% O]
  s <- sapply(c(-h, 0, h), function(z) { I <- indicador_sobre(d, ref, dom, desplaza = z); d[, x := rowMeans(I)]
    mean(d[!is.na(x), .(s = weighted.mean(x, w)), by = cnt]$s) })
  c(share = s[2], der = (s[1] - s[3]) / (2 * h))
}
out <- list()
for (dom in c("math", "read", "scie")) {
  ref <- umbrales_ref(2015, dom, imp = imp); a <- deriv(2015, ref, dom); b <- deriv(2025, ref, dom); LE <- link_error(dom, 2015, 2025)
  out[[dom]] <- data.table(dominio = dom, imputado = imp, share_2025 = 100 * b[["share"]], derivada_pp_por_punto = 100 * b[["der"]],
                           error_enlace = LE, error_enlace_pp = 100 * b[["der"]] * LE, derivada_2015 = 100 * a[["der"]],
                           dif_derivadas = 100 * (a[["der"]] - b[["der"]]))
}
r <- rbindlist(out); print(r); fwrite(r, sprintf("output/tables/linking_error_share_%s.csv", if (imp) "imp" else "noimp"))
