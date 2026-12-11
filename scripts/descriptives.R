# Numbers in the text that are computed directly from the microdata (needs data/arm and data/arm_imp):
# 2015 OECD mean and 90th percentile in mathematics, range of the mathematics thresholds and two examples
# (Overperformance section), and the gap between complete cases and all students in 2025 (Appendix C).
# Usage: Rscript scripts/descriptives.R > output/descriptives.txt
if (!nzchar(Sys.getenv("FUNCAS_ROOT"))) Sys.setenv(FUNCAS_ROOT = getwd()); setwd(Sys.getenv("FUNCAS_ROOT"))
source("R/14_sobrerrendimiento.R")
pv <- grep_pv(2015, "math")
o <- cargar_ciclo(2015, cols = c("oecd", "senwt_calc", "w", pv))[oecd == 1 & !is.na(senwt_calc)]
cat("2015 reference (", uniqueN(o$cnt), "OECD countries, senate weights), mathematics: mean",
    round(mean(sapply(pv, function(p) weighted.mean(o[[p]], o$senwt_calc))), 1), "; 90th percentile",
    round(mean(sapply(pv, function(p) wquantile(o[[p]], o$senwt_calc, 0.9))), 1), "\n")
ref <- umbrales_ref(2015, "math", imp = TRUE)
tab <- copy(ref$tab); tab[, Tm := rowMeans(.SD), .SDcols = paste0("T", seq_len(ref$M))]
full <- tab[complete.cases(tab[, ..COV])]
cat("Mathematics thresholds, 36 background groups: from", round(min(full$Tm), 1), "to", round(max(full$Tm), 1), "\n")
cat("Native girl, language of the test at home, by parental education (1 = at most lower secondary, 3 = tertiary):\n")
print(full[female == 1 & immig3 == 1 & lang_otra == 0, .(paredu3, threshold = round(Tm, 1))])
O <- fread("config/oecd_flag.csv")[oecd == 1, cnt]; p5 <- grep_pv(2025, "math")
e <- cargar_ciclo(2025, cols = c("w", COV, p5))[cnt %in% O & !is.na(w) & !is.na(pv1_math)]
e[, ok := complete.cases(female, paredu3, immig3, lang_otra)][, y := rowMeans(.SD), .SDcols = p5]
r <- e[, .(all = weighted.mean(y, w), cc = weighted.mean(y[ok], w[ok])), by = cnt][, dif := cc - all]
cat("Appendix C: 2025 mathematics, mean of students with all characteristics observed minus mean of all students, median country:",
    round(median(r$dif, na.rm = TRUE), 1), "\n")
