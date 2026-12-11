# Reproduces the numbers reported in the paper (tables, figures and text) from the output tables.
# Usage: Rscript scripts/paper_numbers.R > output/paper_numbers.txt
# OECD averages are simple averages of countries; the s.e. of an average is sqrt(sum of squared country s.e.) / N.
if (!nzchar(Sys.getenv("FUNCAS_ROOT"))) Sys.setenv(FUNCAS_ROOT = getwd()); setwd(Sys.getenv("FUNCAS_ROOT"))
suppressPackageStartupMessages(library(data.table)); options(width = 200)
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
agg <- function(d) d[componente %in% c("total", "composicion", "estructura"), .(est = mean(est), se = sea(se), N = uniqueN(cnt)), by = .(dominio, estadistico, componente)]
for (sp in c("sinpared", "main")) { cat("spec:", sp, "(sinpared = demographic; main = with parental education)\n")
  print(dcast(agg(dfl(sp, 2015, 2025))[estadistico %in% c("media", "p10", "p90", "bajo_n2")], dominio + estadistico ~ componente, value.var = c("est", "se"))[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 2) else v)]) }
cat("Linking errors 2015-2025 (added to the s.e. of the total change in the table): math 2.999, read 3.791, science none\n")
cat("Subperiods, mean, demographic and with parental education:\n")
for (sp in c("sinpared", "main")) for (p in list(c(2015, 2018), c(2018, 2022), c(2022, 2025), c(2015, 2022)))
  print(cbind(spec = sp, par = paste(p, collapse = "-"), dcast(agg(dfl(sp, p[1], p[2]))[estadistico == "media"], dominio ~ componente, value.var = "est")[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 2) else v)]))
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
rf <- T("effort_means.csv")[cnt %in% O & muestra == "todos", .(pct = mean(pct_rapidos)), by = .(dominio, ciclo)]
cat("Share of rapid guessers (%), OECD average:\n"); print(dcast(rf, dominio ~ ciclo, value.var = "pct")[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 1) else v)])

}

h("Figure 2 and text: share of overperforming students and D*")
load_s <- function(f) { d <- T(f); for (v in setdiff(names(d), c("cnt", "dominio", "excluidas", "imputado"))) set(d, j = v, value = suppressWarnings(as.numeric(d[[v]]))); d[cnt %in% O] }
cuatro <- function(x) { n <- x[, .(k = uniqueN(ciclo)), by = .(cnt, dominio)][, .(k = min(k)), by = cnt]; keep <- n[k == 4, cnt]; x[cnt %in% keep] }
S <- load_s("sobre3_imp.csv")
for (ex in c("", "paredu3")) { x <- cuatro(S[excluidas == ex])
  cat("Overperformance,", if (ex == "") "baseline" else "without parental education", "- countries:", uniqueN(x$cnt), "\n")
  print(dcast(x[, .(share = round(100 * mean(share), 3), se = round(100 * sea(se), 2)), by = .(dominio, ciclo)], dominio ~ ciclo, value.var = c("share", "se"))) }
x <- cuatro(S[excluidas == ""]); w <- dcast(x, cnt ~ dominio + ciclo, value.var = "share")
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
cat("Reading D* 2025, early-selection systems (age 12 or earlier, OECD 2023b):", round(mean(r25[cnt %in% trk, Dstar]), 3), "(", sum(r25$cnt %in% trk), ") others:",
    round(mean(r25[!cnt %in% trk, Dstar]), 3), "(", sum(!r25$cnt %in% trk), ")\n")
cat("Poland, reading D*:\n"); print(C[cnt == "POL" & dominio == "read", .(ciclo, Dstar = round(Dstar, 2))])

h("Table 3: robustness")
tab3 <- function(x, lab) { x <- cuatro(x); a <- x[, .(s = 100 * mean(share)), by = .(dominio, ciclo)]
  a <- dcast(a, dominio ~ ciclo, value.var = "s"); a[, .(spec = lab, dominio, s2015 = round(`2015`, 3), s2025 = round(`2025`, 3), cambio = round(`2025` - `2015`, 3), N = uniqueN(x$cnt))] }
R <- load_s("sobre3_imp_sin_rapidos.csv"); NI <- load_s("sobre3_noimp.csv")
print(rbind(tab3(S[excluidas == ""], "baseline"), tab3(S[excluidas == "paredu3"], "without parental education"),
            tab3(R[excluidas == ""], "excluding rapid guessers"), tab3(NI[excluidas == ""], "without imputation")))
cat("Share excluded as rapid guessers in 2025 (%), countries in the overperformance sample:\n")
print(cuatro(R[excluidas == ""])[ciclo == 2025, .(pct = round(100 * mean(pct_excluidos), 1), N = .N), by = dominio])
wn <- dcast(cuatro(NI[excluidas == ""]), cnt ~ dominio + ciclo, value.var = "share")
cat("Correlation of country changes, baseline vs without imputation; countries with a fall without imputation:\n")
for (dm in c("read", "math", "scie")) { m <- merge(w, wn, by = "cnt"); a <- m[[paste0(dm, "_2025.x")]] - m[[paste0(dm, "_2015.x")]]; b <- m[[paste0(dm, "_2025.y")]] - m[[paste0(dm, "_2015.y")]]
  cat(dm, round(cor(a, b, use = "complete"), 3), sum(b < 0, na.rm = TRUE), "\n") }
cat("Decomposition without imputation (complete cases), demographic, 2015-2025:\n")
print(dcast(agg(dfl("sinpared", 2015, 2025, "noimp"))[estadistico == "media"], dominio ~ componente, value.var = "est")[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 2) else v)])

h("Table 4: countries")
nm <- fread("config/country_names.csv")
t4 <- dcast(S[excluidas == "" & ciclo %in% c(2015, 2025)], cnt ~ dominio + ciclo, value.var = "share")
d4 <- dcast(C[dominio == "read" & ciclo %in% c(2015, 2025)], cnt ~ ciclo, value.var = "Dstar"); setnames(d4, c("cnt", "D_2015", "D_2025"))
t4 <- merge(merge(t4, d4, by = "cnt", all.x = TRUE), nm, by = "cnt")[order(name)]
print(t4[, .(name, read_2015 = round(100 * read_2015, 1), read_2025 = round(100 * read_2025, 1), math_2015 = round(100 * math_2015, 1), math_2025 = round(100 * math_2025, 1),
             scie_2015 = round(100 * scie_2015, 1), scie_2025 = round(100 * scie_2025, 1), D_2015 = round(D_2015, 2), D_2025 = round(D_2025, 2))])
fwrite(t4, "output/tables/table4_countries.csv")
