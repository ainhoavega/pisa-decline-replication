# Overperformance excluding rapid guessers (>= 10% rapid responses in the domain).
# Reads the flags written by scripts/rapid_guessing.R (reading fluency items, unit R590, excluded).
if (!nzchar(Sys.getenv("FUNCAS_ROOT"))) Sys.setenv(FUNCAS_ROOT = getwd()); setwd(Sys.getenv("FUNCAS_ROOT")); source("R/14_sobrerrendimiento.R")
UMBRAL_RAP <- as.numeric(Sys.getenv("UMBRAL_RAP", "0.10"))
sobre_pais_rap <- function(ciclo, ref, dominio, letra, k = 0.5, excluir = NULL) {
  Wr <- paste0("w_r", 1:80)
  d <- cargar_ciclo(ciclo, cols = c("w", Wr, COV, grep_pv(ciclo, dominio)), imp = ref$imp)[!is.na(w)]
  f <- fread(sprintf("output/rapid/rapid_%d_students.csv.gz", ciclo))[dominio == letra]
  f[, clave := paste(CNT, as.integer(CNTSTUID))][, rap := n_rapid / n_items]
  d[, rap := f$rap[match(paste(cnt, as.integer(id_alu)), f$clave)]]
  d[, rapido := !is.na(rap) & rap >= UMBRAL_RAP]
  excl <- d[, .(pct_excluidos = weighted.mean(rapido, w), pct_excluidos_tomaron = weighted.mean(rapido[!is.na(rap)], w[!is.na(rap)])), by = cnt]   # all students; students given items in the domain
  d <- d[rapido == FALSE]
  I <- indicador_sobre(d, ref, dominio, excluir)
  Wmat <- as.matrix(d[, ..Wr]); w <- d$w
  res <- lapply(split(seq_len(nrow(d)), d$cnt), function(ix) {
    ok <- complete.cases(I[ix, , drop = FALSE]); ix <- ix[ok]
    if (length(ix) < 50) return(NULL)
    e <- media_pv_rapida(I[ix, , drop = FALSE], w[ix], Wmat[ix, , drop = FALSE], k)
    data.table(n = length(ix), share = e["est"], se = e["se"])
  })
  r <- merge(rbindlist(res, idcol = "cnt"), excl, by = "cnt", all.x = TRUE)
  r[, `:=`(ciclo = ciclo, dominio = dominio, ref = ref$ref, excluidas = if (length(excluir)) paste(excluir, collapse = "+") else "", umbral_rap = UMBRAL_RAP)][]
}
out <- list()
for (dl in list(c("math","M"), c("read","R"), c("scie","S"))) {
  ref <- umbrales_ref(2015, dl[1], imp = TRUE)
  for (y in c(2015, 2018, 2022, 2025)) {
    for (ex in list(NULL, "paredu3")) out[[length(out) + 1]] <- sobre_pais_rap(y, ref, dl[1], dl[2], excluir = ex)
    message("rap ", dl[1], " ", y)
  }
}
fwrite(rbindlist(out), sprintf("output/tables/sobre3_imp_sin_rapidos%s.csv", Sys.getenv("SUF", ""))); message("FIN sobre_rapidas")
