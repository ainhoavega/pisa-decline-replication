# Reads and harmonizes one cycle. Usage: CICLO=2015 Rscript scripts/run_ciclo.R
if (!nzchar(Sys.getenv("FUNCAS_ROOT"))) Sys.setenv(FUNCAS_ROOT = getwd()); setwd(Sys.getenv("FUNCAS_ROOT")); options(warn = 1)
y <- as.integer(Sys.getenv("CICLO"))
source("R/02_lectura.R"); t0 <- Sys.time()
r <- leer_ciclo(y); rm(r); gc(FALSE)
source("R/03_armonizacion.R"); d <- armoniza_ciclo(y); message("arm ", y, ": ", nrow(d), " x ", ncol(d)); rm(d); gc(FALSE)
message("FIN ciclo ", y, " ", round(difftime(Sys.time(), t0, units = "mins"), 1), " min")
