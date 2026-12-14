# Country means by cycle and domain for all students, without rapid guessers, for rapid guessers only and for
# the other students who were given items of the domain. A rapid guesser has at least 10% rapid responses in the
# domain (reading fluency items excluded), as flagged by scripts/rapid_guessing.R. BRR with Fay's factor
# (k = 0.5) and Rubin's rules over the 10 plausible values.
# The share of rapid guessers is computed among the students who were given items of the domain (pct_rapidos,
# with BRR standard error se_pct); pct_rapidos_todos keeps the share over all students, for reference.
# Usage: Rscript scripts/effort_means.R   Output: output/tables/effort_means.csv
if (!nzchar(Sys.getenv("FUNCAS_ROOT"))) Sys.setenv(FUNCAS_ROOT = getwd()); setwd(Sys.getenv("FUNCAS_ROOT"))
source("R/14_sobrerrendimiento.R")
UMBRAL_RAP <- 0.10
Wr <- paste0("w_r", 1:80); out <- list()
for (y in c(2015, 2018, 2022, 2025)) {
  d <- cargar_ciclo(y, cols = c("w", Wr, unlist(lapply(c("math", "read", "scie"), function(dm) grep_pv(y, dm)))))[!is.na(w)]
  f <- fread(sprintf("output/rapid/rapid_%d_students.csv.gz", y))
  f[, clave := paste(CNT, as.integer(CNTSTUID))][, rap := n_rapid / n_items]
  for (dl in list(c("math", "M"), c("read", "R"), c("scie", "S"))) {
    g <- f[dominio == dl[2]]
    rap <- g$rap[match(paste(d$cnt, as.integer(d$id_alu)), g$clave)]
    d[, tomo := !is.na(rap)]                                  # student was given items of the domain
    d[, rapido := tomo & rap >= UMBRAL_RAP]
    pv <- grep_pv(y, dl[1])
    for (cc in unique(d$cnt)) {
      x <- d[cnt == cc]; if (all(is.na(x[[pv[1]]]))) next
      pct_todos <- 100 * weighted.mean(x$rapido, x$w)
      xt <- x[tomo == TRUE]
      ep <- media_pv_rapida(matrix(100 * as.numeric(xt$rapido)), xt$w, as.matrix(xt[, ..Wr]))
      pct <- ep[["est"]]; se_pct <- ep[["se"]]
      for (m in c("todos", "sin_rapidos", "rapidos", "otros_tomaron")) {
        z <- switch(m, todos = x, sin_rapidos = x[rapido == FALSE], rapidos = x[rapido == TRUE], otros_tomaron = x[tomo == TRUE & rapido == FALSE])
        z <- z[!is.na(z[[pv[1]]])]
        if (nrow(z) < (if (m == "rapidos") 30 else 1)) next
        e <- media_pv_rapida(as.matrix(z[, ..pv]), z$w, as.matrix(z[, ..Wr]))
        out[[length(out) + 1]] <- data.table(cnt = cc, ciclo = y, dominio = dl[1], muestra = m, media = e[["est"]], se = e[["se"]], n = nrow(z), pct_rapidos = pct, se_pct = se_pct, pct_rapidos_todos = pct_todos, cobertura = weighted.mean(x$tomo, x$w))
      }
    }
  }
  message("effort means ", y); rm(d); gc(FALSE)
}
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)
fwrite(rbindlist(out), "output/tables/effort_means.csv"); message("FIN effort_means")
