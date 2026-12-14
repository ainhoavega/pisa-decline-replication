# Overperformance without imputation, three domains, 2015 OECD reference. A student with a missing characteristic is
# compared with the 2015 threshold of the cell defined by the characteristics that are observed (coarser cell).
if (!nzchar(Sys.getenv("FUNCAS_ROOT"))) Sys.setenv(FUNCAS_ROOT = getwd()); setwd(Sys.getenv("FUNCAS_ROOT")); source("R/14_sobrerrendimiento.R")
out <- list()
for (dom in c("read","scie","math")) { ref <- umbrales_ref(2015, dom, imp = FALSE)
  for (y in c(2015, 2018, 2022, 2025)) { out[[length(out)+1]] <- sobre_pais(y, ref, dom); message("sobre noimp ", dom, " ", y)
    fwrite(rbindlist(out, fill=TRUE), "output/tables/sobre3_noimp.csv"); gc() } }
message("FIN sobre3_noimp")
