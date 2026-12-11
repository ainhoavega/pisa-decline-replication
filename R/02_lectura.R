# 02_lectura.R: reads the PISA student questionnaire files (SPSS, inside the OECD zip files in data_raw/<cycle>/).
source(file.path(Sys.getenv("FUNCAS_ROOT", getwd()), "R", "00_utils.R"))
FICH_MODERN <- list(
  `2015` = list(stu = "PUF_SPSS_COMBINED_CMB_STU_QQQ.zip"),
  `2018` = list(stu = "SPSS_STU_QQQ.zip"),
  `2022` = list(stu = "STU_QQQ_SPSS.zip"),
  `2025` = list(stu = "CY09_MS_STU_PUF.zip"))
dir_raw <- function(ciclo) ruta("data_raw", ciclo)
leer_sav <- function(ciclo, tipo = "stu", patron = NULL) {
  z <- file.path(dir_raw(ciclo), FICH_MODERN[[as.character(ciclo)]][[tipo]])
  td <- tempfile(pattern = paste0("pisa", ciclo, tipo, "_")); dir.create(td)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)
  lst <- utils::unzip(z, list = TRUE)
  lst <- lst[grepl("\\.sav$", lst$Name, ignore.case = TRUE), ]
  sav <- lst$Name[which.max(lst$Length)]       # 2015: the main file (the largest)
  p <- file.path(td, sav)
  system2(Sys.which("unzip"), c("-o", "-q", shQuote(z), shQuote(sav), "-d", shQuote(td)))
  stopifnot(file.exists(p))
  x <- haven::read_sav(p, col_select = tidyselect::matches(patron, ignore.case = TRUE))
  x <- as.data.table(x)
  for (v in names(x)) {
    col <- x[[v]]
    if (inherits(col, "haven_labelled") || inherits(col, "haven_labelled_spss")) col <- unclass(col)
    attr(col, "label") <- NULL; attr(col, "format.spss") <- NULL; attr(col, "labels") <- NULL
    attr(col, "display_width") <- NULL; attr(col, "na_values") <- NULL; attr(col, "na_range") <- NULL
    set(x, j = v, value = col)
  }
  x[]
}
vars_ciclo <- function(cic) {
  vm <- leer_varmap()[ciclo == as.integer(cic) & !is.na(original)]
  ex <- function(x) {
    if (grepl("\\{m\\}", x)) return(vapply(1:10, function(i) gsub("\\{m\\}", i, x), ""))
    if (grepl("\\{g\\}", x)) return(vapply(1:80, function(i) gsub("\\{g\\}", i, x), ""))
    x
  }
  unique(toupper(unlist(lapply(unlist(strsplit(vm$original, "\\|")), ex))))
}
leer_ciclo <- function(ciclo) {
  ciclo <- as.integer(ciclo); t0 <- Sys.time()
  vars <- vars_ciclo(ciclo)
  x <- leer_sav(ciclo, patron = paste0("^(", paste(vars, collapse = "|"), ")$"))
  setnames(x, toupper(names(x))); x[, CICLO := ciclo]
  message(sprintf("%s: %s filas x %s cols, %s s", ciclo, nrow(x), ncol(x), round(as.numeric(difftime(Sys.time(), t0, units = "secs")))))
  d <- ruta("data", "raw_parquet"); dir.create(d, recursive = TRUE, showWarnings = FALSE)
  arrow::write_parquet(x, file.path(d, paste0("stu_", ciclo, ".parquet")))
  invisible(x)
}
