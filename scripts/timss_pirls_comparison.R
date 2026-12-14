# Comparison of country changes in PISA (2018-2025) with TIMSS grade 8 (2019-2023) and PIRLS (2016-2021).
# PISA s.e. of a change: sampling s.e. of both cycles plus the 2018-2025 linking error (config/linkerrors.csv:
# mathematics 2.551, reading 1.832; science 4.741, the OECD link error of the 2018-2025 science trend, as no
# pairwise value is published). IEA s.e.: published s.e. of the TIMSS difference
# (Exhibits 1.2.10 and 2.2.10); for PIRLS, root of the sum of the squared s.e. of 2016 and 2021.
# Correlations: Fisher CI, country bootstrap CI (5,000 draws) and reliability of the country changes
# (true variance / observed variance; for PISA with the sampling s.e. only), with the correlation corrected for attenuation.
# Usage: Rscript scripts/timss_pirls_comparison.R
# Inputs: output/tables/pisa_medias_2018_2025.csv (scripts/pisa_medias.R), data/external/iea_cambios.csv
# Output: output/tables/timss_pirls_countries.csv, output/tables/timss_pirls_summary.csv
if (!nzchar(Sys.getenv("FUNCAS_ROOT"))) Sys.setenv(FUNCAS_ROOT = getwd()); setwd(Sys.getenv("FUNCAS_ROOT"))
suppressPackageStartupMessages(library(data.table)); source("R/00_utils.R")
set.seed(20261210)
P <- fread("output/tables/pisa_medias_2018_2025.csv"); I <- fread("data/external/iea_cambios.csv")
LE <- sapply(c(math = "math", read = "read", scie = "scie"), link_error, a = 2018, b = 2025)
OECD <- fread("config/oecd_flag.csv")[oecd == 1, cnt]
w <- dcast(P, cnt + dominio ~ ciclo, value.var = c("media", "se"))[complete.cases(media_2018, media_2025)]
w[, `:=`(cambio = media_2025 - media_2018, se_muestra = sqrt(se_2018^2 + se_2025^2))]
w[, se_cambio := sqrt(se_muestra^2 + LE[dominio]^2)]
pares <- list(c("TIMSS8_mat", "math", "Mathematics: TIMSS grade 8, 2019-2023"), c("TIMSS8_cie", "scie", "Science: TIMSS grade 8, 2019-2023"),
              c("PIRLS", "read", "Reading: PIRLS 2016-2021"))
rel <- function(v, se) max(0, (var(v) - mean(se^2)) / var(v))
filas <- list(); res <- list()
for (pp in pares) {
  a <- I[prueba == pp[1]]; b <- w[dominio == pp[2]]; u <- sort(intersect(a$cnt, b$cnt))
  a <- a[match(u, cnt)]; b <- b[match(u, cnt)]
  T <- data.table(par = pp[3], cnt = u, OCDE = u %in% OECD, cambio_IEA = a$cambio, se_IEA = a$se,
                  cambio_PISA = b$cambio, se_PISA = b$se_cambio, se_PISA_muestra = b$se_muestra)
  T[, `:=`(z_IEA = cambio_IEA / se_IEA, z_PISA = cambio_PISA / se_PISA)]; filas[[pp[1]]] <- T
  for (grp in c("OCDE", "todos")) {
    s <- if (grp == "todos") T else T[OCDE == TRUE]
    k <- nrow(s); x <- s$cambio_IEA; y <- s$cambio_PISA
    ct <- cor.test(x, y); r <- unname(ct$estimate); z <- atanh(r); h <- 1.96 / sqrt(k - 3)
    bs <- replicate(5000, { ix <- sample.int(k, k, replace = TRUE); if (sd(x[ix]) > 0 && sd(y[ix]) > 0) cor(x[ix], y[ix]) else NA_real_ })
    ra <- rel(x, s$se_IEA); rb <- rel(y, s$se_PISA_muestra)   # the linking error is common to all countries, so it adds no variance across countries
    res[[length(res) + 1]] <- data.table(par = pp[3], grupo = grp, k = k, media_IEA = mean(x), ee_media_IEA = sqrt(sum(s$se_IEA^2)) / k,
      media_PISA = mean(y), ee_media_PISA = sqrt(sum(s$se_PISA_muestra^2) / k^2 + LE[[pp[2]]]^2),   # linking error is common to all countries
      corr = r, p = ct$p.value, ic95_fisher_inf = tanh(z - h), ic95_fisher_sup = tanh(z + h),
      ic95_boot_inf = quantile(bs, .025, na.rm = TRUE, names = FALSE), ic95_boot_sup = quantile(bs, .975, na.rm = TRUE, names = FALSE),
      fiab_IEA = ra, fiab_PISA = rb, corr_desatenuada = if (ra * rb > 0) r / sqrt(ra * rb) else NA_real_,
      signif_IEA = sum(abs(s$z_IEA) > 1.96), signif_PISA = sum(abs(s$z_PISA) > 1.96))
  }
}
rd <- function(X, n) X[, lapply(.SD, function(v) if (is.numeric(v)) round(v, n) else v)]
fwrite(rd(rbindlist(filas), 2), "output/tables/timss_pirls_countries.csv")
R <- rd(rbindlist(res), 3); fwrite(R, "output/tables/timss_pirls_summary.csv"); print(R)
# Robustness, OECD countries: (1) PIRLS without the countries with a delayed 2021 assessment (data/external note),
# and also without England (a different population from the United Kingdom in PISA); (2) difference between the
# reading and the mathematics correlations, Fisher z test treating the two country sets as independent samples,
# and a country bootstrap of the difference (5,000 draws, each domain resampled within its own country set).
F <- rbindlist(filas)[OCDE == TRUE]
dl <- I[prueba == "PIRLS" & grepl("delayed", nota), cnt]
rob <- list()
for (cs in list(list("PIRLS, all OECD", character(0)), list("PIRLS, without delayed assessment", dl), list("PIRLS, without delayed assessment and England", c(dl, "GBR")))) {
  s <- F[grepl("PIRLS", par) & !cnt %in% cs[[2]]]; ct <- cor.test(s$cambio_IEA, s$cambio_PISA)
  rob[[length(rob) + 1]] <- data.table(muestra = cs[[1]], k = nrow(s), corr = unname(ct$estimate), ic95_inf = ct$conf.int[1], ic95_sup = ct$conf.int[2], p = ct$p.value)
}
xr <- F[grepl("PIRLS", par)]; xm <- F[grepl("Mathematics", par)]
r1 <- cor(xr$cambio_IEA, xr$cambio_PISA); r2 <- cor(xm$cambio_IEA, xm$cambio_PISA)
zd <- (atanh(r1) - atanh(r2)) / sqrt(1 / (nrow(xr) - 3) + 1 / (nrow(xm) - 3))
bd <- replicate(5000, { a <- xr[sample.int(.N, .N, TRUE)]; b <- xm[sample.int(.N, .N, TRUE)]; cor(a$cambio_IEA, a$cambio_PISA) - cor(b$cambio_IEA, b$cambio_PISA) })
rob[[length(rob) + 1]] <- data.table(muestra = "Difference reading - mathematics", k = NA_integer_, corr = r1 - r2,
  ic95_inf = quantile(bd, .025, na.rm = TRUE, names = FALSE), ic95_sup = quantile(bd, .975, na.rm = TRUE, names = FALSE), p = 2 * pnorm(-abs(zd)))
RB <- rd(rbindlist(rob), 3); fwrite(RB, "output/tables/timss_pirls_robustness.csv"); print(RB)
