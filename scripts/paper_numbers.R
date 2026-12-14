# Reproduces the numbers reported in the paper (tables, figures and text) from the output tables.
# Usage: Rscript scripts/paper_numbers.R > output/paper_numbers.txt
# OECD averages are simple averages of countries; the s.e. of an average is sqrt(sum of squared country s.e.) / N.
if (!nzchar(Sys.getenv("FUNCAS_ROOT"))) Sys.setenv(FUNCAS_ROOT = getwd()); setwd(Sys.getenv("FUNCAS_ROOT"))
suppressPackageStartupMessages(library(data.table)); options(width = 200); source("R/00_utils.R")
T <- function(f) fread(file.path("output/tables", f), na.strings = c("NA"), colClasses = list(character = intersect(c("excluidas", "cnt"), names(fread(file.path("output/tables", f), nrows = 1)))))
O <- fread("config/oecd_flag.csv")[oecd == 1, cnt]
sea <- function(s) sqrt(sum(s^2)) / length(s)
h <- function(x) cat("\n==========", x, "==========\n")

h("Table 1 and Figure 1: PISA against TIMSS and PIRLS (OECD countries)")
print(T("timss_pirls_summary.csv")[grupo == "OCDE", .(par, k, media_IEA, ee_media_IEA, media_PISA, ee_media_PISA, signif_IEA, signif_PISA,
      corr, ic95_fisher_inf, ic95_fisher_sup, fiab_IEA, fiab_PISA, corr_desatenuada)])
cat("All participating countries:\n"); print(T("timss_pirls_summary.csv")[grupo == "todos", .(par, k, corr)])
V <- T("timss_pirls_countries.csv")[OCDE == TRUE & grepl("Math", par)]
cat("Mathematics, selected countries:\n"); print(V[cnt %in% c("JPN", "KOR", "FIN", "FRA", "NOR", "SWE"), .(cnt, cambio_IEA, cambio_PISA)])

h("Table 2: reweighting decomposition 2015-2025, OECD average")
dfl <- function(spec, b, t, imp = "imp") rbindlist(lapply(c("mathread", "scie"), function(f) {
  p <- sprintf("dfl_%s_%s_%d_%d_%s.csv", spec, imp, b, t, f); if (file.exists(file.path("output/tables", p))) T(p) }))[cnt %in% O]
# Within-cycle components (composition) need no linking error; total and within-type (structure) compare two cycles
# and add the linking error of the pair (config/linkerrors.csv; science values are approximations, see README).
agg <- function(d, b = NA, t = NA, excl = character(0)) {
  a <- d[!cnt %in% excl & componente %in% c("total", "composicion", "estructura"), .(est = mean(est), se_m = sea(se), N = uniqueN(cnt)), by = .(dominio, estadistico, componente)]
  a[, le := if (is.na(b)) 0 else mapply(link_error, dominio, b, t)]
  a[, se := ifelse(componente == "composicion", se_m, sqrt(se_m^2 + le^2))][]
}
r2 <- function(x) x[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 2) else v)]
for (sp in c("sinpared", "main")) { cat("spec:", sp, "(sinpared = demographic; main = with parental education)\n")
  print(r2(dcast(agg(dfl(sp, 2015, 2025), 2015, 2025)[estadistico %in% c("media", "p10", "p90", "bajo_n2")], dominio + estadistico ~ componente, value.var = c("est", "se")))) }
cat("Linking errors 2015-2025 added to the s.e. of the total and within-type changes:", sprintf("%s %.3f", c("math", "read", "scie"), sapply(c("math", "read", "scie"), link_error, 2015, 2025)), "\n")
cat("Robustness: demographic specification without CRI and USA (covariates below 80% coverage in 2025):\n")
print(r2(dcast(agg(dfl("sinpared", 2015, 2025), 2015, 2025, excl = c("CRI", "USA"))[estadistico == "media"], dominio ~ componente, value.var = c("est", "se", "N"))))
cat("Robustness: with parental education, only countries with all covariates at 80% coverage (without CRI, DEU, ISR, LUX, LVA, NZL, USA):\n")
print(r2(dcast(agg(dfl("main", 2015, 2025), 2015, 2025, excl = c("CRI", "DEU", "ISR", "LUX", "LVA", "NZL", "USA"))[estadistico == "media"], dominio ~ componente, value.var = c("est", "se", "N"))))
cat("Subperiods, mean (s.e. include the pair's linking error; science has none for 2015-2018, 2018-2022, 2022-2025, 2015-2022):\n")
for (sp in c("sinpared", "main")) for (p in list(c(2015, 2018), c(2018, 2022), c(2022, 2025), c(2015, 2022)))
  print(cbind(spec = sp, par = paste(p, collapse = "-"), r2(dcast(agg(dfl(sp, p[1], p[2]), p[1], p[2])[estadistico == "media"], dominio ~ componente, value.var = c("est", "se")))))
cat("Countries, mean, demographic, 2015-2025:\n")
cc <- dcast(dfl("sinpared", 2015, 2025)[estadistico == "media" & componente %in% c("total", "composicion")], cnt + dominio ~ componente, value.var = "est")
cc[, share := composicion / total]
print(cc[cnt %in% c("DEU", "AUT", "CHE", "NLD", "PRT", "LVA")][order(dominio, cnt)][, lapply(.SD, function(v) if (is.numeric(v)) round(v, 2) else v)])
cat("Median share of the composition component, countries with a fall of more than 5 points:\n")
print(cc[total < -5, .(N = .N, mediana = round(median(share), 3)), by = dominio])

if (file.exists("output/tables/effort_oecd.csv")) {
h("Effort: rapid guessing (OECD countries)")
print(T("effort_oecd.csv")[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 2) else v)])
cat("Gap between rapid guessers and the other students of their country:\n"); print(T("effort_gap.csv")[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 1) else v)])
cat("Share of rapid guessers among the students given items in the domain (%), OECD average, and coverage:\n")
print(r2(dcast(T("rapid_shares_oecd.csv"), dominio ~ ciclo, value.var = c("pct", "se", "cobertura"))))
cat("Change 2015-2025 in that share (percentage points):\n"); print(r2(T("rapid_shares_change.csv")))

}

h("Figure 2 and text: share of overperforming students and D*")
load_s <- function(f) { d <- T(f); for (v in setdiff(names(d), c("cnt", "dominio", "excluidas", "imputado"))) set(d, j = v, value = suppressWarnings(as.numeric(d[[v]]))); d[cnt %in% O] }
cuatro <- function(x) { n <- x[, .(k = uniqueN(ciclo)), by = .(cnt, dominio)][, .(k = min(k)), by = cnt]; keep <- n[k == 4, cnt]; x[cnt %in% keep] }
S <- load_s("sobre3_imp.csv")
for (ex in c("", "paredu3")) { x <- cuatro(S[excluidas == ex])
  cat("Overperformance,", if (ex == "") "baseline" else "without parental education", "- countries:", uniqueN(x$cnt), "\n")
  print(dcast(x[, .(share = round(100 * mean(share), 3), se = round(100 * sea(se), 2)), by = .(dominio, ciclo)], dominio ~ ciclo, value.var = c("share", "se"))) }
x <- cuatro(S[excluidas == ""]); w <- dcast(x, cnt ~ dominio + ciclo, value.var = "share")
# Change 2015-2025 in the OECD share: sampling s.e. of the two cycles (independent samples) plus the linking error of the
# scale translated into the share (derivative of the 2025 share with respect to the threshold, linking_error_share.R).
lef <- if (file.exists("output/tables/linking_error_share_imp.csv")) "linking_error_share_imp.csv" else "linking_error_share_noimp.csv"
LS <- T(lef)
ch <- dcast(x[ciclo %in% c(2015, 2025), .(s = 100 * mean(share), se = 100 * sea(se)), by = .(dominio, ciclo)], dominio ~ ciclo, value.var = c("s", "se"))
ch <- merge(ch, LS[, .(dominio, le_pp = error_enlace_pp)], by = "dominio")
ch[, `:=`(cambio = s_2025 - s_2015, se_muestral = sqrt(se_2015^2 + se_2025^2))][, se_total := sqrt(se_muestral^2 + le_pp^2)]
cat("Change in the overperformance share 2015-2025 (pp), linking error from", lef, ":\n"); print(r2(ch))
for (dm in c("read", "math", "scie")) { ch <- w[[paste0(dm, "_2025")]] - w[[paste0(dm, "_2015")]]
  cat(dm, ": countries with a fall", sum(ch < 0, na.rm = TRUE), "of", sum(!is.na(ch)), "; above 10% in 2025:",
      paste(w$cnt[w[[paste0(dm, "_2025")]] > 0.10], round(100 * w[[paste0(dm, "_2025")]][w[[paste0(dm, "_2025")]] > 0.10], 1), collapse = ", "), "\n") }
x2 <- cuatro(S[excluidas == "paredu3"]); w2 <- dcast(x2, cnt ~ dominio + ciclo, value.var = "share")
cat("Correlation of country changes, baseline vs without parental education:\n")
for (dm in c("read", "math", "scie")) { m <- merge(w, w2, by = "cnt"); cat(dm, round(cor(m[[paste0(dm, "_2025.x")]] - m[[paste0(dm, "_2015.x")]], m[[paste0(dm, "_2025.y")]] - m[[paste0(dm, "_2015.y")]], use = "complete"), 3), "\n") }
C <- load_s("conc3_imp.csv")[excluidas == ""]; n <- C[, .(k = uniqueN(ciclo)), by = cnt]; keep4 <- n[k == 4, cnt]; C4 <- C[cnt %in% keep4]
cat("D*, countries:", uniqueN(C4$cnt), "\n")
print(dcast(C4[, .(Dstar = round(mean(Dstar), 3), se = round(sea(se), 3), semax = round(max(se), 3)), by = .(dominio, ciclo)], dominio ~ ciclo, value.var = c("Dstar", "se")))
cat("Median students per school:", median(C$alumnos_por_centro), "\n")
r25 <- C[dominio == "read" & ciclo == 2025][order(Dstar)]
cat("Reading D* 2025, lowest and highest:\n"); print(rbind(head(r25[, .(cnt, Dstar = round(Dstar, 2))], 5), tail(r25[, .(cnt, Dstar = round(Dstar, 2))], 6)))
trk <- c("AUT", "BEL", "CRI", "CZE", "DEU", "NLD", "SVK", "CHE")
a1 <- r25[cnt %in% trk]; a0 <- r25[!cnt %in% trk]
dd <- mean(a1$Dstar) - mean(a0$Dstar); sd_ <- sqrt(sea(a1$se)^2 + sea(a0$se)^2)
cat("Reading D* 2025, early-selection systems (age 12 or earlier, OECD 2023b):", round(mean(a1$Dstar), 3), "(", nrow(a1), ") others:",
    round(mean(a0$Dstar), 3), "(", nrow(a0), "); difference", round(dd, 3), "s.e.", round(sd_, 3), "p", signif(2 * pnorm(-abs(dd / sd_)), 2), "\n")
cat("  same difference, s.e. from the spread across countries (Welch):", round(t.test(a1$Dstar, a0$Dstar)$stderr, 3), "p", signif(t.test(a1$Dstar, a0$Dstar)$p.value, 2), "\n")
cat("Change in D* 2015-2025, OECD average (countries in all four cycles), s.e. from independent samples:\n")
dc <- dcast(C4[ciclo %in% c(2015, 2025), .(D = mean(Dstar), se = sea(se)), by = .(dominio, ciclo)], dominio ~ ciclo, value.var = c("D", "se"))
print(dc[, .(dominio, D_2015 = round(D_2015, 3), D_2025 = round(D_2025, 3), cambio = round(D_2025 - D_2015, 3), se = round(sqrt(se_2015^2 + se_2025^2), 3))])
cat("Poland, reading D*:\n"); pl <- C[cnt == "POL" & dominio == "read"][order(ciclo)]; print(pl[, .(ciclo, Dstar = round(Dstar, 3), se = round(se, 3))])
cat("  change 2015-2025:", round(pl[ciclo == 2025, Dstar] - pl[ciclo == 2015, Dstar], 3), "s.e.", round(sqrt(pl[ciclo == 2025, se]^2 + pl[ciclo == 2015, se]^2), 3), "\n")
if (file.exists("output/tables/mean_shift.csv")) { ms <- fread("output/tables/mean_shift.csv")
  cat("Mean-shift benchmark: 2025 share if the 2015 distribution moved by the country's change in the mean (%):\n")
  print(ms[, .(N = .N, obs_2015 = round(100 * mean(obs_2015), 2), benchmark_2025 = round(100 * mean(share_benchmark), 2), obs_2025 = round(100 * mean(obs_2025), 2),
               paises_obs_mayor = sum(obs_2025 > share_benchmark)), by = dominio]) }

h("Table 3: robustness")
tab3 <- function(x, lab) { x <- cuatro(x); a <- x[, .(s = 100 * mean(share)), by = .(dominio, ciclo)]
  a <- dcast(a, dominio ~ ciclo, value.var = "s"); a[, .(spec = lab, dominio, s2015 = round(`2015`, 3), s2025 = round(`2025`, 3), cambio = round(`2025` - `2015`, 3), N = uniqueN(x$cnt))] }
R <- load_s("sobre3_imp_sin_rapidos.csv"); NI <- load_s("sobre3_noimp.csv")
print(rbind(tab3(S[excluidas == ""], "baseline"), tab3(S[excluidas == "paredu3"], "without parental education"),
            tab3(R[excluidas == ""], "excluding rapid guessers"), tab3(NI[excluidas == ""], "without imputation")))
cat("Share excluded as rapid guessers in 2025 (%), countries in the overperformance sample:\n")
print(cuatro(R[excluidas == ""])[ciclo == 2025, .(pct_todos = round(100 * mean(pct_excluidos), 1), pct_tomaron = round(100 * mean(pct_excluidos_tomaron), 1), N = .N), by = dominio])
wn <- dcast(cuatro(NI[excluidas == ""]), cnt ~ dominio + ciclo, value.var = "share")
cat("Correlation of country changes, baseline vs without imputation; countries with a fall without imputation:\n")
for (dm in c("read", "math", "scie")) { m <- merge(w, wn, by = "cnt"); a <- m[[paste0(dm, "_2025.x")]] - m[[paste0(dm, "_2015.x")]]; b <- m[[paste0(dm, "_2025.y")]] - m[[paste0(dm, "_2015.y")]]
  cat(dm, round(cor(a, b, use = "complete"), 3), sum(b < 0, na.rm = TRUE), "\n") }
cat("Decomposition without imputation (complete cases), demographic, 2015-2025:\n")
print(dcast(agg(dfl("sinpared", 2015, 2025, "noimp"))[estadistico == "media"], dominio ~ componente, value.var = "est")[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 2) else v)])

h("Table 4: countries")
nm <- fread("config/country_names.csv")
t4 <- dcast(S[excluidas == "" & ciclo %in% c(2015, 2025)], cnt ~ dominio + ciclo, value.var = "share")
d4 <- dcast(C[dominio == "read" & ciclo %in% c(2015, 2025)], cnt ~ ciclo, value.var = c("Dstar", "se")); setnames(d4, c("cnt", "D_2015", "D_2025", "Dse_2015", "Dse_2025"))
t4 <- merge(merge(t4, d4, by = "cnt", all.x = TRUE), nm, by = "cnt")[order(name)]
print(t4[, .(name, read_2015 = round(100 * read_2015, 1), read_2025 = round(100 * read_2025, 1), math_2015 = round(100 * math_2015, 1), math_2025 = round(100 * math_2025, 1),
             scie_2015 = round(100 * scie_2015, 1), scie_2025 = round(100 * scie_2025, 1), D_2015 = round(D_2015, 2), Dse_2015 = round(Dse_2015, 2), D_2025 = round(D_2025, 2), Dse_2025 = round(Dse_2025, 2))])
fwrite(t4, "output/tables/table4_countries.csv")
