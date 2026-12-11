# 15_concentracion.R: dissimilarity index D and corrected index D* of overperforming students across schools (Appendix E).
suppressPackageStartupMessages({ library(data.table); library(arrow) })
source(file.path(Sys.getenv("FUNCAS_ROOT", getwd()), "R", "14_sobrerrendimiento.R"))
disimilitud <- function(I, W, sch) {
  O <- rowsum(W * I, sch, reorder = FALSE)
  N <- rowsum(W * (1 - I), sch, reorder = FALSE)
  0.5 * colSums(abs(sweep(O, 2, colSums(O), "/") - sweep(N, 2, colSums(N), "/")))
}
disimilitud_azar <- function(I, w, sch, nperm = 50L) {
  n <- length(I)
  mean(vapply(seq_len(nperm), function(r) disimilitud(I[sample.int(n)], matrix(w, ncol = 1), sch), 0))
}
conc_pais <- function(I, w, Wr, sch, k = 0.5, nperm = 50L) {
  M <- ncol(I); W <- cbind(w, Wr)
  th <- numeric(M); u <- numeric(M); Dm <- numeric(M); Dam <- numeric(M)
  for (m in seq_len(M)) {
    Dv <- disimilitud(I[, m], W, sch)
    Da <- disimilitud_azar(I[, m], w, sch, nperm)
    Ds <- (Dv - Da) / (1 - Da)
    th[m] <- Ds[1]; u[m] <- brr_var(Ds[1], Ds[-1], k); Dm[m] <- Dv[1]; Dam[m] <- Da
  }
  r <- rubin(th, u)
  data.table(Dstar = r["est"], se = sqrt(r["V"]), D = mean(Dm), Da = mean(Dam))
}
conc_ciclo <- function(ciclo, ref, dominio, nperm = 50L, paises = NULL, k = 0.5, semilla = 20261025L, excluir = NULL) {
  set.seed(semilla)
  Wr <- paste0("w_r", 1:80)
  d <- cargar_ciclo(ciclo, cols = c("id_esc", "w", Wr, COV, grep_pv(ciclo, dominio)), imp = ref$imp)
  d <- d[!is.na(w) & !is.na(id_esc)]
  if (!is.null(paises)) d <- d[cnt %in% paises]
  I <- indicador_sobre(d, ref, dominio, excluir)
  Wmat <- as.matrix(d[, ..Wr])
  out <- lapply(split(seq_len(nrow(d)), d$cnt), function(ix) {
    ok <- complete.cases(I[ix, , drop = FALSE]); ix <- ix[ok]
    sch <- factor(d$id_esc[ix])
    if (length(ix) < 200L || nlevels(sch) < 20L) return(NULL)
    r <- conc_pais(I[ix, , drop = FALSE], d$w[ix], Wmat[ix, , drop = FALSE], sch, k, nperm)
    r[, `:=`(n = length(ix), n_centros = nlevels(sch), alumnos_por_centro = length(ix) / nlevels(sch))]
  })
  r <- rbindlist(out, idcol = "cnt")
  r[, `:=`(ciclo = ciclo, dominio = dominio, ref = ref$ref, p = ref$p, imputado = ref$imp,
           excluidas = if (length(excluir)) paste(excluir, collapse = "+") else "")]
  r[]
}
