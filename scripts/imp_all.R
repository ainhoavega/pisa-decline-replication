# Imputation of background characteristics, 2015-2025. IMP_DOMS = "math,read,scie" (default, used in the paper).
# IMP_DIR: output folder (data/arm_imp by default).
if (!nzchar(Sys.getenv("FUNCAS_ROOT"))) Sys.setenv(FUNCAS_ROOT = getwd()); setwd(Sys.getenv("FUNCAS_ROOT")); source("R/03b_imputacion.R"); suppressPackageStartupMessages(library(arrow))
odir <- Sys.getenv("IMP_DIR", "data/arm_imp"); dir.create(odir, showWarnings = FALSE, recursive = TRUE)
anios <- as.integer(strsplit(Sys.getenv("ANIOS", "2025,2022,2018,2015"), ",")[[1]])
message("IMP_DOMS = ", paste(IMP_DOMS, collapse = ","), " -> ", odir)
for (y in anios) {
  f <- sprintf("%s/imp_%d.parquet", odir, y); if (file.exists(f) && Sys.getenv("FORCE") != "1") next
  t0 <- Sys.time(); IMP_STATS$fits <- 0L; IMP_STATS$fallback <- 0L
  pvs <- unlist(lapply(IMP_DOMS, function(dm) paste0("pv", 1:5, "_", dm)))
  d <- as.data.table(read_parquet(sprintf("data/arm/stu_%d.parquet", y), col_select = c("cnt", "id_esc", "id_alu", "w", pvs, IMP_VARS)))
  cs <- unique(d$cnt); res <- vector("list", length(cs)); fb <- integer(length(cs))
  for (i in seq_along(cs)) {
    di <- d[cnt == cs[i]]; f0 <- IMP_STATS$fallback
    ok <- tryCatch({ imp <- imputa_pais_ciclo(di, semilla = semilla_pais(y, cs[i])); cbind(di[, .(cnt, id_alu)], imp) }, error = function(e) { message("ERROR ", y, " ", cs[i], ": ", conditionMessage(e)); NULL })
    res[[i]] <- ok; fb[i] <- IMP_STATS$fallback - f0
  }
  r <- rbindlist(res, fill = TRUE); write_parquet(r, f)
  if (any(fb > 0)) message("  recaídas a la marginal: ", paste0(cs[fb > 0], "=", fb[fb > 0], collapse = " "))
  message(sprintf("IMP %d: %d filas, %d países, %d ajustes, %d recaídas, %d s", y, nrow(r), length(cs), IMP_STATS$fits, IMP_STATS$fallback, round(as.numeric(difftime(Sys.time(), t0, units = "secs")))))
}
message("FIN imp_all ", paste(anios, collapse = ","))
