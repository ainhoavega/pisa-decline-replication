# Overperformance and concentration (D*), three domains, 2015-2025, 2015 OECD reference, imputed covariates.
# Runs the baseline and the version without parental education (excluidas = "paredu3").
# IMP_SUBDIR: folder of imputations (arm_imp by default). SUF: file suffix.
if (!nzchar(Sys.getenv("FUNCAS_ROOT"))) Sys.setenv(FUNCAS_ROOT = getwd()); setwd(Sys.getenv("FUNCAS_ROOT")); source("R/15_concentracion.R")
suf <- Sys.getenv("SUF", ""); f_s <- sprintf("output/tables/sobre3_imp%s.csv", suf); f_c <- sprintf("output/tables/conc3_imp%s.csv", suf)
leer <- function(f) if (file.exists(f)) fread(f, colClasses = list(character = "excluidas")) else data.table()
fresh <- Sys.getenv("FORCE") == "1"   # FORCE=1 starts from scratch; otherwise resumes the missing domain-cycle pairs
S <- if (fresh) data.table() else leer(f_s); C <- if (fresh) data.table() else leer(f_c)
hecho <- function(X, dom, y, ex) nrow(X) > 0 && nrow(X[dominio == dom & ciclo == y & excluidas == ex]) > 0
doms <- strsplit(Sys.getenv("DOMS", "scie,math,read"), ",")[[1]]
hacer_conc <- Sys.getenv("CONC", "1") == "1"
exs_l <- if (Sys.getenv("SOLO_MAIN", "0") == "1") list(NULL) else list(NULL, "paredu3")
for (dom in doms) {
  t0 <- Sys.time(); ref <- umbrales_ref(2015, dom, imp = TRUE)
  message("umbrales ", dom, " ", round(as.numeric(difftime(Sys.time(), t0, units = "secs"))), " s")
  for (ex in exs_l) {
    exs <- if (is.null(ex)) "" else ex
    for (y in c(2015, 2018, 2022, 2025)) {
      if (!hecho(S, dom, y, exs)) { t0 <- Sys.time(); S <- rbind(S, sobre_pais(y, ref, dom, excluir = ex), fill = TRUE); fwrite(S, f_s)
        message("sobre ", dom, " ", y, " [", exs, "] ", round(as.numeric(difftime(Sys.time(), t0, units = "secs"))), " s") }
      if (hacer_conc && !hecho(C, dom, y, exs)) { t0 <- Sys.time(); C <- rbind(C, conc_ciclo(y, ref, dom, nperm = 30, excluir = ex), fill = TRUE); fwrite(C, f_c)
        message("conc ", dom, " ", y, " [", exs, "] ", round(as.numeric(difftime(Sys.time(), t0, units = "secs"))), " s") }
      gc()
    }
  }
}
message("FIN sobre3")
