# 07_dfl.R: DiNardo-Fortin-Lemieux reweighting decomposition by country (Appendix B).
suppressPackageStartupMessages({ library(data.table); library(arrow) })
source(file.path(Sys.getenv("FUNCAS_ROOT", getwd()), "R", "14_sobrerrendimiento.R"))
CORTE_N2 <- c(math = 420.07, read = 407.47, scie = 409.54)
ESTADISTICOS <- c("media", "p10", "p50", "p90", "bajo_n2")
estad_cols <- function(y, W, corte) {
  den <- colSums(W)
  mu <- as.numeric(crossprod(W, y)) / den
  bl <- as.numeric(crossprod(W, as.numeric(y < corte))) / den
  o <- order(y); ys <- y[o]; Ws <- W[o, , drop = FALSE]
  cw <- (apply(Ws, 2, cumsum) - 0.5 * Ws) / rep(den, each = length(y))
  q <- function(p) {
    j <- pmin(pmax(colSums(cw < p), 1L), length(y) - 1L)
    c0 <- cw[cbind(j, seq_len(ncol(cw)))]; c1 <- cw[cbind(j + 1L, seq_len(ncol(cw)))]
    z <- pmin(pmax((p - c0) / (c1 - c0), 0), 1)
    ys[j] + z * (ys[j + 1L] - ys[j])
  }
  rbind(media = mu, p10 = q(0.10), p50 = q(0.50), p90 = q(0.90), bajo_n2 = bl)
}
psi_celdas_agg <- function(XU, sb, st) {
  nc <- nrow(XU)
  Xs <- rbind(XU, XU); y <- rep(c(0, 1), each = nc)
  wn <- c(sb / sum(sb), st / sum(st))
  f <- suppressWarnings(glm.fit(Xs, y, weights = wn, family = quasibinomial()))
  p <- pmin(pmax(f$fitted.values[nc + seq_len(nc)], 1e-6), 1 - 1e-6)
  (1 - p) / p
}
psi_celdas <- function(XU, cid_b, cid_t, wb, wt) {
  nc <- nrow(XU)
  agrega <- function(w, id) { s <- numeric(nc); a <- rowsum(w, id); s[as.integer(rownames(a))] <- a[, 1]; s }
  psi_celdas_agg(XU, agrega(wb, cid_b), agrega(wt, cid_t))
}
VARS_SPEC <- list(main = c("female", "paredu3", "immig3", "lang_otra"),
                  sinpared = c("female", "immig3", "lang_otra"),
                  sinlengua = c("female", "paredu3", "immig3"),
                  ext = c("female", "paredu3", "immig3", "lang_otra", "below_modal"))
mm_formula <- function(vars) {
  f <- vapply(vars, function(v) if (v %in% c("paredu3", "immig3")) sprintf("factor(%s)", v) else v, "")
  as.formula(paste0("~ (", paste(f, collapse = " + "), ")^2"))
}
dfl_pais <- function(db, dt, dominios = c("math", "read"), spec = "main", imp_b = NULL, imp_t = NULL,
                     cobertura_min = 0.8, k = 0.5, pv_max = NULL) {
  vars <- VARS_SPEC[[spec]]
  d <- rbind(copy(db)[, D := 0L], copy(dt)[, D := 1L], fill = TRUE)
  d[, below_modal := fifelse(is.na(grade_rel), NA_integer_, as.integer(grade_rel < 0))]
  usa_imp <- !is.null(imp_b) && !is.null(imp_t)
  cob <- vapply(vars, function(v) min(mean(!is.na(d[[v]][d$D == 0])), mean(!is.na(d[[v]][d$D == 1]))), 0)
  usadas <- vars[cob >= cobertura_min]
  usadas <- usadas[vapply(usadas, function(v) uniqueN(d[[v]], na.rm = TRUE) > 1L, TRUE)]
  if (!length(usadas)) return(NULL)
  ib <- which(d$D == 0); it <- which(d$D == 1)
  if (usa_imp) {
    imp <- rbind(imp_b, imp_t, fill = TRUE)
    stopifnot(nrow(imp) == nrow(d), identical(imp$id_alu, d$id_alu))
    M <- 5L
  } else {
    d <- d[complete.cases(d[, ..usadas])]
    ib <- which(d$D == 0); it <- which(d$D == 1)
    M <- NA_integer_
  }
  if (length(ib) < 500L || length(it) < 500L) return(NULL)
  Wr <- paste0("w_r", 1:80)
  wb0 <- d$w[ib]; wt0 <- d$w[it]
  Wb <- cbind(wb0, as.matrix(d[ib, ..Wr]), matrix(wb0, length(ib), 80))
  Wt <- cbind(wt0, matrix(wt0, length(it), 80), as.matrix(d[it, ..Wr]))
  G <- ncol(Wb)
  psi_configs <- function(cov) {
    key <- do.call(paste, c(cov[, ..usadas], sep = "|"))
    ukey <- unique(key); cid <- match(key, ukey)
    U <- cov[match(ukey, key), ..usadas]
    XU <- model.matrix(mm_formula(usadas), data = U)
    Wcf <- matrix(NA_real_, length(it), G); psi_max <- numeric(G); ess <- numeric(G)
    for (g in seq_len(G)) {
      psi <- psi_celdas(XU, cid[ib], cid[it], Wb[, g], Wt[, g])[cid[it]]
      Wcf[, g] <- Wt[, g] * psi
      psi_max[g] <- max(psi); ess[g] <- (sum(Wcf[, g])^2 / sum(Wcf[, g]^2)) / (sum(Wt[, g])^2 / sum(Wt[, g]^2))
    }
    list(Wcf = Wcf, psi_max = psi_max[1], ess = ess[1])
  }
  th <- list()
  for (dominio in dominios) {
    pvn <- pv_cols(d, dominio)
    pvn <- pvn[colSums(!is.na(as.matrix(d[, ..pvn]))) > 0]
    Mi <- if (usa_imp) min(M, length(pvn)) else length(pvn); if (!is.null(pv_max)) Mi <- min(Mi, pv_max)
    th[[dominio]] <- array(NA_real_, c(Mi, length(ESTADISTICOS), 3, G), dimnames = list(NULL, ESTADISTICOS, c("b", "t", "cf"), NULL))
  }
  diag <- NULL
  Mmax <- max(vapply(th, function(a) dim(a)[1], 1L))
  if (!usa_imp) { pc <- psi_configs(d[, ..usadas]); diag <- pc }
  for (m in seq_len(Mmax)) {
    if (usa_imp) {
      cov_m <- as.data.table(setNames(lapply(usadas, function(v) {
        col <- imp[[paste0(v, "_i", m)]]
        if (is.null(col)) {
          col <- d[[v]]
          if (anyNA(col)) { if (mean(is.na(col)) > 0.02) stop("demasiados NA en ", v); col[is.na(col)] <- 0L }
        }
        col }), usadas))
      if (anyNA(cov_m)) stop("covariables con NA tras imputar (", paste(usadas[vapply(cov_m, anyNA, TRUE)], collapse = ","), ")")
      pc <- psi_configs(cov_m); if (m == 1L) diag <- pc
    }
    for (dominio in dominios) {
      if (m > dim(th[[dominio]])[1]) next
      pvn <- pv_cols(d, dominio); corte <- CORTE_N2[[dominio]]
      yb <- d[[pvn[m]]][ib]; yt <- d[[pvn[m]]][it]
      okb <- !is.na(yb); okt <- !is.na(yt)
      Wbm <- Wb; Wtm <- Wt; Wcm <- pc$Wcf
      if (!all(okb) || !all(okt)) { Wbm <- Wb * okb; Wtm <- Wt * okt; Wcm <- pc$Wcf * okt; yb[!okb] <- 0; yt[!okt] <- 0 }
      th[[dominio]][m, , "b", ]  <- estad_cols(yb, Wbm, corte)
      th[[dominio]][m, , "t", ]  <- estad_cols(yt, Wtm, corte)
      th[[dominio]][m, , "cf", ] <- estad_cols(yt, Wcm, corte)
    }
  }
  out <- list()
  for (dominio in dominios) {
    a <- th[[dominio]]; Mi <- dim(a)[1]
    for (s in ESTADISTICOS) {
      tb <- matrix(a[, s, "b", ], Mi, G); tt <- matrix(a[, s, "t", ], Mi, G); tc <- matrix(a[, s, "cf", ], Mi, G)
      objetos <- list(nivel_b = tb, nivel_t = tt, nivel_cf = tc, total = tt - tb, composicion = tt - tc, estructura = tc - tb)
      for (nm in names(objetos)) {
        A <- objetos[[nm]]
        u_m <- rowSums((A[, -1, drop = FALSE] - A[, 1])^2) / (80 * (1 - k)^2)
        r <- rubin(A[, 1], u_m)
        out[[paste(dominio, s, nm)]] <- data.table(dominio = dominio, estadistico = s, componente = nm,
                                                   est = r["est"], U = r["U"], B = r["B"], se = sqrt(r["V"]))
      }
    }
  }
  o <- rbindlist(out)
  o[, `:=`(n_b = length(ib), n_t = length(it), covariables = paste(usadas, collapse = "+"), psi_max = diag$psi_max,
           ess_rel = diag$ess, spec = spec, imputado = usa_imp)]
  o[]
}
cols_dfl <- function() c("ciclo", "cnt", "id_alu", "w", paste0("w_r", 1:80), COV, "grade_rel")
dfl_par <- function(b, t, dominios = c("math", "read"), spec = "main", paises = NULL, pv_max = NULL, imputar = FALSE, verbose = TRUE) {
  rd <- function(y) {
    x <- as.data.table(read_parquet(ruta("data", "arm", paste0("stu_", y, ".parquet"))))
    keep <- c(intersect(cols_dfl(), names(x)), grep(paste0("^pv[0-9]+_(", paste(dominios, collapse = "|"), ")$"), names(x), value = TRUE))
    x <- x[, ..keep]
    x[!is.na(w)]
  }
  ri <- function(y) as.data.table(read_parquet(ruta("data", Sys.getenv("IMP_SUBDIR", "arm_imp"), paste0("imp_", y, ".parquet"))))
  Db <- rd(b); Dt <- rd(t)
  if (imputar) { Ib <- ri(b); It <- ri(t); setkey(Ib, cnt); setkey(It, cnt) }
  cs <- intersect(unique(Db$cnt), unique(Dt$cnt)); if (!is.null(paises)) cs <- intersect(cs, paises)
  out <- list()
  for (cc in cs) {
    db <- Db[cnt == cc]; dt <- Dt[cnt == cc]
    ib_ <- NULL; it_ <- NULL
    if (imputar) {
      ib_ <- Ib[cnt == cc][match(db$id_alu, id_alu)][, cnt := NULL]; it_ <- It[cnt == cc][match(dt$id_alu, id_alu)][, cnt := NULL]
      ib_[, id_alu := db$id_alu]; it_[, id_alu := dt$id_alu]
    }
    r <- tryCatch(dfl_pais(db, dt, dominios, spec, imp_b = ib_, imp_t = it_, pv_max = pv_max),
                  error = function(e) { message("  ERROR ", cc, ": ", conditionMessage(e)); NULL })
    if (!is.null(r) && nrow(r) > 0L && "est" %in% names(r)) { r[, `:=`(cnt = cc, b = b, t = t)]; out[[cc]] <- r } else message("  sin resultado: ", cc)
  }
  if (verbose) message("dfl ", b, "->", t, " ", spec, if (imputar) " (imputado)" else " (casos completos)", ": ", length(out), " países")
  rbindlist(out, fill = TRUE)
}
