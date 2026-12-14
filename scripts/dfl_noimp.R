# Reweighting decomposition without imputation (complete cases), 2015-2025.
if (!nzchar(Sys.getenv("FUNCAS_ROOT"))) Sys.setenv(FUNCAS_ROOT = getwd()); setwd(Sys.getenv("FUNCAS_ROOT")); source("R/07_dfl.R")
for (doms in list(c("math","read"), "scie")) for (sp in c("sinpared","main")) {
  f <- sprintf("output/tables/dfl_%s_noimp_2015_2025_%s.csv", sp, paste(doms, collapse=""))
  if (file.exists(f) && Sys.getenv("FORCE") != "1") next
  r <- dfl_par(2015, 2025, dominios = doms, spec = sp, imputar = FALSE); fwrite(r, f); message("DONE ", f); gc() }
message("FIN dfl_noimp")
