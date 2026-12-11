# 05_inferencia.R: BRR (Fay) and Rubin estimators used by 07, 14 and 15.
source(file.path(Sys.getenv("FUNCAS_ROOT", getwd()), "R", "00_utils.R"))
estad_pv <- function(Y, w, Wr, f, k = 0.5) {
  Y <- as.matrix(Y); M <- ncol(Y)
  th <- numeric(M); u <- numeric(M)
  for (m in seq_len(M)) {
    th[m] <- f(Y[, m], w)
    thr <- vapply(seq_len(ncol(Wr)), function(g) f(Y[, m], Wr[, g]), 0)
    u[m] <- brr_var(th[m], thr, k)
  }
  r <- rubin(th, u)
  c(r, se = unname(sqrt(r["V"])))
}
media_pv_rapida <- function(Y, w, Wr, k = 0.5) {
  Y <- as.matrix(Y); M <- ncol(Y)
  W <- cbind(w, Wr)
  den <- colSums(W)
  num <- crossprod(W, Y)
  th <- sweep(num, 1, den, "/")
  G <- ncol(Wr)
  th0 <- th[1, ]; thr <- th[-1, , drop = FALSE]
  u <- colSums((sweep(thr, 2, th0, "-"))^2) / (G * (1 - k)^2)
  r <- rubin(th0, u)
  c(r, se = unname(sqrt(r["V"])))
}
wquantile <- function(x, w, p) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  x <- x[ok]; w <- w[ok]
  o <- order(x); x <- x[o]; w <- w[o]
  cw <- (cumsum(w) - 0.5 * w) / sum(w)
  approx(cw, x, xout = p, rule = 2, ties = "ordered")$y
}
wprop_below <- function(x, w, corte) { ok <- !is.na(x) & !is.na(w); sum(w[ok & x < corte]) / sum(w[ok]) }
