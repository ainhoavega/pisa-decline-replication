# Country means by cycle and domain with s.e. (BRR Fay + Rubin, 10 PV), 2018 and 2025, for the TIMSS/PIRLS comparison.
if (!nzchar(Sys.getenv("FUNCAS_ROOT"))) Sys.setenv(FUNCAS_ROOT = getwd()); setwd(Sys.getenv("FUNCAS_ROOT")); source("R/14_sobrerrendimiento.R")
out <- list()
for (y in c(2018, 2025)) for (dom in c("math", "read", "scie")) {
  Wr <- paste0("w_r", 1:80); pv <- paste0("pv", 1:10, "_", dom)
  d <- cargar_ciclo(y, cols = c("w", Wr, pv))[!is.na(w)]
  for (cc in unique(d$cnt)) { x <- d[cnt == cc]; Y <- as.matrix(x[, ..pv]); if (all(is.na(Y))) next
    e <- media_pv_rapida(Y, x$w, as.matrix(x[, ..Wr])); out[[length(out) + 1]] <- data.table(cnt = cc, ciclo = y, dominio = dom, media = e["est"], se = e["se"]) }
}
fwrite(rbindlist(out), "output/tables/pisa_medias_2018_2025.csv"); message("FIN medias")
