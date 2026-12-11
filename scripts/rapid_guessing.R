# Rapid guessing by country, cycle and domain (NT10 rule of Wise and Ma, 2012).
# A response is rapid when the total time on the item is below 10% of the item median (medians over all
# students in the cycle, unweighted), with a maximum of 10 seconds. Reading fluency items (unit R590,
# 2018-2025) are counted as a separate domain "F", because they are designed to be answered in a few seconds.
# Usage: CICLO=2015 Rscript scripts/rapid_guessing.R
# Output (output/rapid/): rapid_<cycle>.csv (by country and domain), rapid_<cycle>_items.csv (medians and
# thresholds), rapid_<cycle>_students.csv.gz (items answered and rapid responses per student and domain).
if (!nzchar(Sys.getenv("FUNCAS_ROOT"))) Sys.setenv(FUNCAS_ROOT = getwd()); setwd(Sys.getenv("FUNCAS_ROOT"))
source("R/04_tiempos.R")
ciclo <- as.integer(Sys.getenv("CICLO")); t0 <- Sys.time()
od <- "output/rapid"; dir.create(od, recursive = TRUE, showWarnings = FALSE)
p <- sav_cog(ciclo)
cols <- names(haven::read_sav(p, n_max = 0))
pat <- "^([CDP])([A-Z]+)([0-9]{3,4})Q[0-9]{2}[A-Z]?(TT|T)$"
clasifica <- function(c) {
  m <- regmatches(c, regexec(pat, c))[[1]]
  if (!length(m)) return(c(NA_character_, NA_character_))
  letras <- m[3]
  if (letras == "R" && m[4] == "590") return(c("F", "FALSE"))                 # reading fluency
  if (substr(letras, 1, 1) %in% c("M", "R", "S") && nchar(letras) <= 2)
    return(c(substr(letras, 1, 1), as.character(nchar(letras) == 1 && m[2] == "C")))
  if (endsWith(letras, "S") && nchar(letras) >= 4) return(c("S", "FALSE"))   # new 2025 science units
  c(NA_character_, NA_character_)
}
cl <- t(vapply(cols, clasifica, c("", "")))
tt <- cols[!is.na(cl[, 1])]; dom <- setNames(cl[tt, 1], tt); trend <- setNames(cl[tt, 2] == "TRUE", tt)
message(ciclo, ": ", length(tt), " timing variables; ", paste(names(table(dom)), table(dom), collapse = " "))
x <- haven::read_sav(p, col_select = tidyselect::all_of(c("CNT", "CNTSTUID", tt)))
x <- data.table::as.data.table(lapply(x, function(v) { attributes(v) <- NULL; v }))
message("read ", nrow(x), " rows, ", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min")
med <- vapply(tt, function(c) { v <- x[[c]]; v <- v[!is.na(v) & v > 0]; if (length(v)) median(v) else NA_real_ }, 0)
tt <- tt[!is.na(med)]; med <- med[tt]
thr <- pmin(0.10 * med, ifelse(med > 1000, 10000, 10))   # times are in milliseconds (seconds in early files)
fwrite(data.table(item = tt, dominio = dom[tt], mediana = med, umbral = thr), sprintf("%s/rapid_%d_items.csv", od, ciclo))
filas <- list()
for (D in c("M", "R", "S", "F", "Mt", "Rt", "St")) {
  cs <- tt[dom[tt] == substr(D, 1, 1) & (nchar(D) == 1 | trend[tt])]
  if (!length(cs)) next
  n_items <- n_rapid <- integer(nrow(x))
  for (c in cs) { v <- x[[c]]; g <- !is.na(v); n_items <- n_items + g; n_rapid <- n_rapid + (g & v < thr[[c]]) }
  ok <- n_items > 0
  filas[[D]] <- data.table(CNT = x$CNT[ok], CNTSTUID = x$CNTSTUID[ok], dominio = D, n_items = n_items[ok], n_rapid = n_rapid[ok])
}
s <- rbindlist(filas); rm(x); gc(FALSE)
s[, share := n_rapid / n_items]
res <- s[, .(alumnos = .N, pct_resp_rapidas = 100 * mean(share), pct_alumnos_10 = 100 * mean(share >= 0.10),
             items_medios = mean(n_items)), by = .(CNT, dominio)][, ciclo := ciclo]
fwrite(res, sprintf("%s/rapid_%d.csv", od, ciclo))
fwrite(s[dominio %in% c("M", "R", "S", "F"), .(CNT, CNTSTUID, dominio, n_items, n_rapid)], sprintf("%s/rapid_%d_students.csv.gz", od, ciclo))
message("done ", ciclo, ", ", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min")
