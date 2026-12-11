# 04_tiempos.R: locate the PISA cognitive (item-timing) files and the student questionnaire files.
# Item response times are in the cognitive files, not in the questionnaire timing (TIM) files.
source(file.path(Sys.getenv("FUNCAS_ROOT", getwd()), "R", "00_utils.R"))
FICH_COG <- list(`2015` = "PUF_SPSS_COMBINED_CMB_STU_COG.zip", `2018` = "SPSS_STU_COG.zip",
                 `2022` = "STU_COG_SPSS.zip", `2025` = "CY09_MS_COG_PROCESS_PUF.zip")
# Returns the path of the .sav file. Uses an already extracted .sav in data_raw/<cycle>/cog/ if present;
# otherwise extracts it from the zip into that folder (the 2025 file is about 12 GB once extracted).
sav_cog <- function(ciclo) {
  d <- ruta("data_raw", ciclo, "cog"); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  s <- list.files(d, pattern = "\\.sav$", ignore.case = TRUE, full.names = TRUE, recursive = TRUE)
  if (length(s)) return(s[which.max(file.size(s))])
  z <- ruta("data_raw", ciclo, FICH_COG[[as.character(ciclo)]])
  lst <- utils::unzip(z, list = TRUE); lst <- lst[grepl("\\.sav$", lst$Name, ignore.case = TRUE), ]
  sav <- lst$Name[which.max(lst$Length)]
  system2(Sys.which("unzip"), c("-o", "-q", shQuote(z), shQuote(sav), "-d", shQuote(d)))
  file.path(d, sav)
}
