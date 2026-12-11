# 14_sobrerrendimiento.R: overperformance thresholds (2015 OECD reference) and country shares (Appendix D).
suppressPackageStartupMessages({ library(data.table); library(arrow) })
source(file.path(Sys.getenv("FUNCAS_ROOT", getwd()), "R", "05_inferencia.R"))
N_MIN_CELDA <- 300L
celda_id <- function(female, paredu3, immig3, lang_otra) {
  ifelse(is.na(female) | is.na(paredu3) | is.na(immig3) | is.na(lang_otra), NA_integer_,
         as.integer(1L + female + 2L * (paredu3 - 1L) + 6L * (immig3 - 1L) + 18L * lang_otra))
}
cargar_ciclo <- function(ciclo, dominios = c("math", "read"), cols = NULL, imp = FALSE) {
  d <- as.data.table(read_parquet(ruta("data", "arm", paste0("stu_", ciclo, ".parquet")),
                                  col_select = if (is.null(cols)) NULL else unique(c("cnt", "id_alu", cols))))
  if (imp) {
    i <- as.data.table(read_parquet(ruta("data", Sys.getenv("IMP_SUBDIR", "arm_imp"), paste0("imp_", ciclo, ".parquet"))))
    ix <- match(paste(d$cnt, d$id_alu), paste(i$cnt, i$id_alu))
    cols_i <- setdiff(names(i), c("cnt", "id_alu"))
    d[, (cols_i) := i[ix, cols_i, with = FALSE]]
  }
  d
}
cov_imp <- function(d, m, imp = FALSE) {
  x <- if (imp) d[, paste0(COV, "_i", m), with = FALSE] else d[, ..COV]
  setnames(x, COV); x
}
pv_cols <- function(d, dominio) {
  v <- grep(sprintf("^pv[0-9]+_%s$", dominio), names(d), value = TRUE)
  v[order(as.integer(sub("^pv([0-9]+)_.*$", "\\1", v)))]
}
COV <- c("female", "paredu3", "immig3", "lang_otra")
ORDEN_QUITAR <- c("lang_otra", "immig3", "paredu3", "female")
umbrales_core <- function(dd, pv, p, nmin) {
  M <- length(pv)
  subconj <- unlist(lapply(0:length(COV), function(k) if (k == 0) list(character()) else combn(COV, k, simplify = FALSE)), recursive = FALSE)
  clave <- function(v) if (length(v)) paste(sort(v), collapse = "|") else "TODOS"
  qt <- list()
  for (S in subconj) {
    x <- if (length(S)) dd[complete.cases(dd[, ..S])] else dd
    f <- function(.SD) { r <- c(list(n = nrow(.SD)), lapply(pv, function(v) wquantile(.SD[[v]], .SD$senwt_calc, p))); names(r) <- c("n", paste0("T", 1:M)); r }
    qt[[clave(S)]] <- if (length(S)) x[, f(.SD), by = S, .SDcols = c("senwt_calc", pv)] else as.data.table(f(x))
  }
  cmb <- as.data.table(expand.grid(female = c(0L, 1L, NA), paredu3 = c(1L, 2L, 3L, NA), immig3 = c(1L, 2L, 3L, NA),
                                   lang_otra = c(0L, 1L, NA), KEEP.OUT.ATTRS = FALSE))
  fila <- function(r) {
    obs <- COV[!is.na(unlist(r[, ..COV]))]
    for (lv in 0:length(ORDEN_QUITAR)) {
      S <- setdiff(obs, if (lv > 0) ORDEN_QUITAR[seq_len(lv)] else character())
      tab <- qt[[clave(S)]]
      row <- if (length(S)) tab[Reduce(`&`, lapply(S, function(v) tab[[v]] == r[[v]]))] else tab
      if (nrow(row) == 1L && (row$n >= nmin || length(S) == 0L)) return(c(nivel = lv, n = row$n, unlist(row[, paste0("T", 1:M), with = FALSE])))
    }
    c(nivel = NA, n = NA, rep(NA_real_, M))
  }
  res <- t(vapply(seq_len(nrow(cmb)), function(i) fila(cmb[i]), numeric(2 + M)))
  tab <- cbind(cmb, as.data.table(res)); setnames(tab, c(COV, "nivel", "n", paste0("T", 1:M)))
  tab
}
umbrales_ref <- function(ref_ciclo, dominio, p = 0.9, solo_oecd = TRUE, nmin = N_MIN_CELDA, imp = FALSE) {
  d <- cargar_ciclo(ref_ciclo, cols = c("oecd", "senwt_calc", COV, grep_pv(ref_ciclo, dominio)), imp = imp)
  if (solo_oecd) d <- d[oecd == 1]
  d <- d[!is.na(senwt_calc)]
  pv <- pv_cols(d, dominio)
  if (imp) pv <- pv[seq_len(min(length(pv), IMP_M_REF))]
  M <- length(pv)
  if (!imp) {
    tab <- umbrales_core(d[, c("senwt_calc", pv, COV), with = FALSE], pv, p, nmin)
  } else {
    tabs <- lapply(seq_len(M), function(m) {
      dd <- cbind(d[, .(senwt_calc)], d[, pv[m], with = FALSE], cov_imp(d, m, TRUE))
      t_m <- umbrales_core(dd, pv[m], p, nmin); setnames(t_m, "T1", paste0("T", m)); t_m
    })
    tab <- tabs[[1]]
    for (m in seq_len(M)[-1]) tab[[paste0("T", m)]] <- tabs[[m]][[paste0("T", m)]]
    setcolorder(tab, c(COV, "nivel", "n", paste0("T", 1:M)))
  }
  tab[, cid := .I]
  list(tab = tab, p = p, ref = ref_ciclo, dominio = dominio, M = M, imp = imp)
}
IMP_M_REF <- 5L
grep_pv <- function(ciclo, dominio) paste0("pv", 1:10, "_", dominio)
indicador_sobre <- function(d, ref, dominio, excluir = NULL, desplaza = 0) {
  pv <- pv_cols(d, dominio); M <- min(length(pv), ref$M)
  I <- matrix(NA_real_, nrow(d), M)
  for (m in seq_len(M)) {
    cm <- cov_imp(d, m, ref$imp)
    for (v in excluir) set(cm, j = v, value = NA_integer_)
    k <- ref$tab[cm, on = COV, cid]
    I[, m] <- as.numeric(d[[pv[m]]] > ref$tab[[paste0("T", m)]][k] + desplaza)
  }
  I
}
sobre_pais <- function(ciclo, ref, dominio, k = 0.5, excluir = NULL) {
  Wr <- paste0("w_r", 1:80)
  d <- cargar_ciclo(ciclo, cols = c("w", Wr, COV, grep_pv(ciclo, dominio)), imp = ref$imp)
  d <- d[!is.na(w)]
  d[, completo := !is.na(female) & !is.na(paredu3) & !is.na(immig3) & !is.na(lang_otra)]
  cob <- d[, .(cobertura_cov = mean(completo)), by = cnt]
  I <- indicador_sobre(d, ref, dominio, excluir)
  Wmat <- as.matrix(d[, ..Wr]); w <- d$w
  res <- lapply(split(seq_len(nrow(d)), d$cnt), function(ix) {
    ok <- complete.cases(I[ix, , drop = FALSE]); ix <- ix[ok]
    if (length(ix) < 50) return(NULL)
    e <- media_pv_rapida(I[ix, , drop = FALSE], w[ix], Wmat[ix, , drop = FALSE], k)
    data.table(n = length(ix), share = e["est"], se = e["se"])
  })
  r <- merge(rbindlist(res, idcol = "cnt"), cob, by = "cnt", all.x = TRUE)
  r[, `:=`(ciclo = ciclo, dominio = dominio, ref = ref$ref, p = ref$p, imputado = ref$imp,
           excluidas = if (length(excluir)) paste(excluir, collapse = "+") else "")]
  r[]
}
