# 03_armonizacion.R: harmonizes the student files of 2015-2025 into common variables (config/varmap.csv).
suppressPackageStartupMessages({ library(data.table); library(arrow) })
source(file.path(Sys.getenv("FUNCAS_ROOT", getwd()), "R", "00_utils.R"))
val_en <- function(x, validos) { x[!(x %in% validos)] <- NA; x }
val_rango <- function(x, lo, hi) { x[!is.na(x) & (x < lo | x > hi)] <- NA; x }
paredu3 <- function(h, ciclo) {
  h <- as.numeric(h)
  if (ciclo <= 2018L) {
    out <- fcase(h %in% 0:2, 1L, h %in% 3:4, 2L, h %in% 5:6, 3L)
  } else if (ciclo == 2022L) {
    out <- fcase(h %in% 1:3, 1L, h %in% 4:6, 2L, h %in% 7:10, 3L)
  } else if (ciclo == 2025L) {
    out <- fcase(h %in% 1:2, 1L, h %in% 3:5, 2L, h %in% 6:9, 3L)
  }
  out
}
lang_otra <- function(x, ciclo) {
  x <- as.numeric(x)
  if (ciclo <= 2009L) fcase(x == 1, 0L, x %in% 2:4, 1L) else fcase(x == 1, 0L, x == 2, 1L)
}
armoniza_ciclo <- function(cic, escribir = TRUE) {
  ciclo <- as.integer(cic); cyc <- ciclo
  vm <- leer_varmap()[ciclo == cic & !is.na(original)]
  p <- ruta("data", "raw_parquet", paste0("stu_", ciclo, ".parquet"))
  x <- as.data.table(read_parquet(p)); setnames(x, toupper(names(x)))
  o <- function(arm) { v <- vm[armonizada == arm, original]; if (!length(v)) NA_character_ else toupper(v) }
  g <- function(arm) { v <- o(arm); if (is.na(v) || !v %in% names(x)) rep(NA_real_, nrow(x)) else x[[v]] }
  nm <- if (ciclo <= 2012L) 5L else 10L
  d <- data.table(
    ciclo = ciclo, cnt = x$CNT,
    subnatio = if ("SUBNATIO" %in% names(x)) as.character(x$SUBNATIO) else NA_character_,
    stratum  = if ("STRATUM" %in% names(x)) as.character(x$STRATUM) else NA_character_,
    region   = if ("REGION" %in% names(x)) as.character(x$REGION) else NA_character_,
    oecd     = x$OECD,
    id_esc   = as.character(g("id_esc")), id_alu = as.character(g("id_alu")),
    w        = x$W_FSTUWT
  )
  rn <- sub("\\{[gG]\\}", "", o("w_r{g}")); for (i in 1:80) set(d, j = paste0("w_r", i), value = x[[paste0(rn, i)]])
  for (dom in c("math", "read", "scie")) for (m in seq_len(nm)) {
    v <- x[[sprintf("PV%d%s", m, toupper(dom))]]
    if (is.null(v)) next
    v[!is.na(v) & v >= 2000] <- NA
    set(d, j = sprintf("pv%d_%s", m, dom), value = v)
  }
  sw <- g("senwt")
  d[, senwt := sw]
  d[, senwt_calc := w / sum(w, na.rm = TRUE) * 5000, by = cnt]
  d[, female   := fcase(val_en(g("female"), 1:2) == 1, 1L, val_en(g("female"), 1:2) == 2, 0L)]
  alt <- g("male_alt"); idx <- which(is.na(d$female) & !is.na(alt))
  if (length(idx)) set(d, i = idx, j = "female", value = as.integer(1L - alt[idx]))
  d[, grade_abs := val_rango(as.numeric(g("grade_abs")), 7, 13)]
  d[, grade_rel := val_rango(as.numeric(g("grade_rel")), -5, 5)]
  d[, age       := val_rango(as.numeric(g("age")), 15, 17)]
  d[, immig3    := val_en(as.numeric(g("immig")), 1:3)]
  d[, hisced_raw := as.numeric(g("hisced"))]
  d[, paredu3   := paredu3(hisced_raw, cyc)]
  d[, lang_otra := {
       li <- g("lang_item"); if (all(is.na(li))) rep(NA_integer_, .N) else lang_otra(li, cyc) }]
  d[, langn     := as.character(g("langn"))]
  d[, testlang  := as.character(g("testlang"))]
  d[, escs    := { v <- as.numeric(g("escs")); v[!is.na(v) & abs(v) > 50] <- NA; v }]
  d[, hisei   := { v <- as.numeric(g("hisei")); v[!is.na(v) & (v < 10 | v > 90)] <- NA; v }]
  d[, homepos := { v <- as.numeric(g("homepos")); v[!is.na(v) & abs(v) > 50] <- NA; v }]
  d[, books   := val_en(as.numeric(g("books")), 1:6)]
  d[, progn  := as.character(g("progn"))]
  d[, iscedl := val_en(as.numeric(g("iscedl")), 1:5)]
  d[, iscedo := val_en(as.numeric(g("iscedo")), 1:4)]
  rep_v <- o("repeat")
  d[, repeated := { if (is.na(rep_v)) rep(NA_integer_, .N) else as.integer(val_en(as.numeric(x[[rep_v]]), 0:1)) }]
  setcolorder(d, c("ciclo", "cnt", "subnatio", "stratum", "region", "oecd", "id_esc", "id_alu"))
  if (escribir) {
    dd <- ruta("data", "arm"); dir.create(dd, recursive = TRUE, showWarnings = FALSE)
    write_parquet(d, file.path(dd, paste0("stu_", ciclo, ".parquet")))
  }
  invisible(d)
}
