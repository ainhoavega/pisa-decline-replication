# Reading: rapid guessing with and without the reading fluency items (unit R590), OECD countries, unweighted.
# Usage: Rscript scripts/rapid_fluency.R   Output: output/rapid/rapid_reading_fluency.csv
if (!nzchar(Sys.getenv("FUNCAS_ROOT"))) Sys.setenv(FUNCAS_ROOT = getwd()); setwd(Sys.getenv("FUNCAS_ROOT"))
suppressPackageStartupMessages(library(data.table))
o <- fread("config/oecd_flag.csv")[oecd == 1, cnt]; rows <- list()
for (y in c(2015, 2018, 2022, 2025)) {
  s <- fread(sprintf("output/rapid/rapid_%d_students.csv.gz", y))[dominio %in% c("R", "F") & CNT %in% o]
  w <- dcast(s, CNT + CNTSTUID ~ dominio, value.var = c("n_items", "n_rapid"), fill = 0)
  for (v in c("n_items_F", "n_rapid_F")) if (!v %in% names(w)) w[, (v) := 0L]
  con <- w[(n_items_R + n_items_F) > 0, .(a = 100 * mean((n_rapid_R + n_rapid_F) / (n_items_R + n_items_F) >= .1),
                                          pa = 100 * mean((n_rapid_R + n_rapid_F) / (n_items_R + n_items_F))), by = CNT]
  sin <- w[n_items_R > 0, .(b = 100 * mean(n_rapid_R / n_items_R >= .1), pb = 100 * mean(n_rapid_R / n_items_R)), by = CNT]
  fl <- w[n_items_F > 0, .(f = 100 * mean(n_rapid_F / n_items_F >= .1)), by = CNT]
  x <- merge(merge(con, sin, by = "CNT", all = TRUE), fl, by = "CNT", all = TRUE)
  rows[[length(rows) + 1]] <- x[, .(CNT, ciclo = y, alumnos10_con_fluidez = a, alumnos10_sin_fluidez = b, alumnos10_solo_fluidez = f,
                                    resp_rapidas_con_fluidez = pa, resp_rapidas_sin_fluidez = pb)]
}
D <- rbindlist(rows); fwrite(D[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 2) else v)], "output/rapid/rapid_reading_fluency.csv")
print(D[, lapply(.SD, function(v) round(mean(v, na.rm = TRUE), 1)), by = ciclo, .SDcols = -"CNT"])
