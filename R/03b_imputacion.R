# 03b_imputacion.R ---------------------------------------------------------
# Multiple imputation of the background characteristics (sex, parental education, migrant background,
# home language) within each country and cycle, one imputation per plausible value (Appendix C).
# Imputation m uses as predictors plausible value m of mathematics, reading and science (standardized),
# the school mean of mathematics plausible value m and the other characteristics (Grund, Ludtke and
# Robitzsch, 2021). IMP_DOMS = "math,read" reproduces the earlier Spanish-language version.
# Chained equations with logistic (2 categories) or multinomial (3) regression, with bootstrap of the
# observed rows in each fit. The log of the final student weight enters as a predictor, so the imputation
# model reflects the sampling design. IMP_ITER chained-equation iterations (10 by default).
suppressPackageStartupMessages({ library(data.table); library(nnet) })

IMP_VARS <- c("female", "paredu3", "immig3", "lang_otra")
IMP_M <- 5L
IMP_DOMS <- strsplit(Sys.getenv("IMP_DOMS", "math,read,scie"), ",")[[1]]
IMP_ITER <- as.integer(Sys.getenv("IMP_ITER", "10"))
IMP_STATS <- new.env(); IMP_STATS$fits <- 0L; IMP_STATS$fallback <- 0L

imputa_una <- function(d, m, vars, n_iter = IMP_ITER, max_fit = 8000L) {
  n <- nrow(d)
  zpv <- function(dom) { v <- d[[paste0("pv", m, "_", dom)]]; if (is.null(v) || all(is.na(v))) return(NULL)
                         z <- as.numeric(scale(v)); z[is.na(z)] <- 0; z }
  Z <- Filter(Negate(is.null), setNames(lapply(IMP_DOMS, zpv), paste0("z_", IMP_DOMS)))
  if (is.null(Z[["z_math"]])) Z[["z_math"]] <- numeric(n)      # countries without scores (VNM 2018, UZB 2025)
  sch <- ave(Z[["z_math"]], d$id_esc, FUN = mean)
  lw <- if (is.null(d$w)) numeric(n) else log(pmax(d$w, 1e-6)); lw[!is.finite(lw)] <- mean(lw[is.finite(lw)])
  X <- lapply(vars, function(v) d[[v]]); names(X) <- vars
  falta <- lapply(X, is.na)
  usa <- vars[vapply(vars, function(v) any(falta[[v]]) && sum(!falta[[v]]) >= 100L && uniqueN(X[[v]], na.rm = TRUE) > 1L, TRUE)]
  for (v in usa) { o <- X[[v]][!falta[[v]]]; X[[v]][falta[[v]]] <- sample(o, sum(falta[[v]]), replace = TRUE) }
  for (it in seq_len(n_iter)) for (v in usa) {
    obs <- which(!falta[[v]]); mis <- which(falta[[v]])
    ajuste <- if (length(obs) > max_fit) sample(obs, max_fit) else obs
    ajuste <- sample(ajuste, replace = TRUE)
    if (length(unique(X[[v]][ajuste])) < 2L) ajuste <- obs
    if (length(unique(X[[v]][ajuste])) < 2L) next
    otros <- setdiff(names(X), v)
    dd <- data.frame(y = factor(X[[v]]), Z, sch = sch, lw = lw)
    for (o in otros) {
      z <- as.character(X[[o]]); tb <- table(z[ajuste])
      if (length(tb)) z[!(z %in% names(tb))] <- names(tb)[which.max(tb)]
      dd[[o]] <- factor(z)
    }
    dd <- dd[, vapply(dd, function(z) !is.factor(z) || nlevels(droplevels(z[ajuste])) > 1L, TRUE), drop = FALSE]
    nl <- nlevels(droplevels(dd$y[ajuste]))
    if (nl < 2L) next
    p <- tryCatch(withCallingHandlers({
      if (nl == 2L) {
        f <- glm(y ~ ., data = dd[ajuste, ], family = binomial()); pr1 <- predict(f, dd[mis, ], type = "response")
        cbind(1 - pr1, pr1)
      } else {
        f <- multinom(y ~ ., data = dd[ajuste, ], trace = FALSE, maxit = 100); predict(f, dd[mis, ], type = "probs")
      }
    }, warning = function(w) invokeRestart("muffleWarning")), error = function(e) NULL)
    IMP_STATS$fits <- IMP_STATS$fits + 1L; if (is.null(p)) IMP_STATS$fallback <- IMP_STATS$fallback + 1L
    niv <- levels(droplevels(dd$y[ajuste]))
    if (is.null(p)) { X[[v]][mis] <- sample(X[[v]][obs], length(mis), replace = TRUE); next }
    p <- matrix(p, nrow = length(mis)); p[is.na(p)] <- 0
    u <- runif(length(mis)); cp <- t(apply(p, 1, cumsum)); cp <- matrix(cp, nrow = length(mis))
    k <- pmin(rowSums(cp < u * cp[, ncol(cp)]) + 1L, length(niv))
    X[[v]][mis] <- as.numeric(niv[k])
  }
  as.data.table(X)
}
# Seed that depends on the cycle and the country code only, so results do not depend on the order of countries.
semilla_pais <- function(ciclo, cnt) ciclo * 1000L + sum(utf8ToInt(cnt) * c(1L, 7L, 49L)[seq_len(nchar(cnt))]) %% 1000L
imputa_pais_ciclo <- function(d, M = IMP_M, vars = IMP_VARS, semilla = 1L) {
  set.seed(semilla)
  out <- lapply(seq_len(M), function(m) { x <- imputa_una(d, m, vars); setnames(x, paste0(names(x), "_i", m)); x })
  do.call(cbind, out)
}
