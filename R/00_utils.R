# 00_utils.R: paths, BRR variance with Fay factor and Rubin combination rules.
suppressPackageStartupMessages({
  library(data.table)
})
raiz <- function() {
  r <- Sys.getenv("FUNCAS_ROOT", unset = "")
  if (nzchar(r)) return(normalizePath(r))
  normalizePath(getwd())
}
ruta <- function(...) file.path(raiz(), ...)
CICLOS_LEGACY <- c(2003L, 2006L, 2009L, 2012L)
CICLOS_MODERN <- c(2015L, 2018L, 2022L, 2025L)
CICLOS        <- c(CICLOS_LEGACY, CICLOS_MODERN)
brr_var <- function(theta_full, theta_rep, k = 0.5) {
  sum((theta_rep - theta_full)^2) / (length(theta_rep) * (1 - k)^2)
}
rubin <- function(theta_m, u_m) {
  M <- length(theta_m); B <- if (M > 1) var(theta_m) else 0
  c(est = mean(theta_m), U = mean(u_m), B = B, V = mean(u_m) + (1 + 1 / M) * B)
}
wmean <- function(x, w) { ok <- !is.na(x) & !is.na(w); sum(x[ok] * w[ok]) / sum(w[ok]) }
leer_varmap <- function() fread(ruta("config", "varmap.csv"), na.strings = c("", "NA"))
