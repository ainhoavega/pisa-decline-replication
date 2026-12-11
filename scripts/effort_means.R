# Country means by cycle and domain for all students, without rapid guessers and for rapid guessers only.
# A rapid guesser has at least 10% rapid responses in the domain (reading fluency items excluded), as flagged
# by scripts/rapid_guessing.R. BRR with Fay's factor (k = 0.5) and Rubin's rules over the 10 plausible values.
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
    d[, rapido := !is.na(rap) & rap >= UMBRAL_RAP]          # students without timing data count as non-rapid
    pv <- grep_pv(y, dl[1])
    for (cc in unique(d$cnt)) {
      x <- d[cnt == cc]; if (all(is.na(x[[pv[1]]]))) next
      pct <- 100 * weighted.mean(x$rapido, x$w)
      for (m in c("todos", "sin_rapidos", "rapidos")) {
        z <- switch(m, todos = x, sin_rapidos = x[rapido == FALSE], rapidos = x[rapido == TRUE])
        z <- z[!is.na(z[[pv[1]]])]
        if (nrow(z) < (if (m == "rapidos") 30 else 1)) next
        e <- media_pv_rapida(as.matrix(z[, ..pv]), z$w, as.matrix(z[, ..Wr]))
        out[[length(out) + 1]] <- data.table(cnt = cc, ciclo = y, dominio = dl[1], muestra = m, media = e[["est"]], se = e[["se"]], n = nrow(z), pct_rapidos = pct)
      }
    }
  }
  message("effort means ", y); rm(d); gc(FALSE)
}
dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)
fwrite(rbindlist(out), "output/tables/effort_means.csv"); message("FIN effort_means")
