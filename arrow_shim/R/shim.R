write_parquet <- function(x, sink, compression = NULL, ...) { saveRDS(x, sink, compress = FALSE); invisible(sink) }
read_parquet <- function(file, col_select = NULL, as_data_frame = TRUE, ...) {
  con <- file(file, "rb"); mg <- readBin(con, "raw", 4); close(con)
  if (identical(rawToChar(mg), "PAR1")) {
    tmp <- tempfile(fileext = ".csv")
    system2("python3", c("-I", "-c", shQuote(sprintf("import pandas as pd; pd.read_parquet('%s').to_csv('%s', index=False)", file, tmp))))
    x <- data.table::fread(tmp); unlink(tmp)
  } else x <- data.table::as.data.table(readRDS(file))
  if (!is.null(col_select)) { cs <- intersect(col_select, names(x)); x <- x[, cs, with = FALSE] }
  x
}
