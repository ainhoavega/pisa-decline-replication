# Mean-shift benchmark for the share of overperforming students: the share each country would have in 2025 if every
# 2015 student's score moved by the country's 2015-2025 change in the mean (the whole distribution shifting, with
# no change in its shape). Compared with the observed 2025 share, it shows whether the top of the distribution fell
# more or less than the mean. Point estimates (plausible values and imputations averaged), OECD simple average over
# the 37 countries of the overperformance results.
# Inputs: output/tables/effort_means.csv (country means), output/tables/sobre3_imp.csv (observed shares), data/arm_imp
# Usage: Rscript scripts/mean_shift.R   Output: output/tables/mean_shift.csv
if (!nzchar(Sys.getenv("FUNCAS_ROOT"))) Sys.setenv(FUNCAS_ROOT = getwd()); setwd(Sys.getenv("FUNCAS_ROOT"))
source("R/14_sobrerrendimiento.R")
O <- setdiff(fread("config/oecd_flag.csv")[oecd == 1, cnt], "LUX")
M <- fread("output/tables/effort_means.csv")[muestra == "todos" & ciclo %in% c(2015, 2025) & cnt %in% O]
D <- dcast(M, cnt + dominio ~ ciclo, value.var = "media")[, delta := `2025` - `2015`]
S <- fread("output/tables/sobre3_imp.csv", colClasses = list(character = "excluidas"))[excluidas == "" & cnt %in% O]
out <- list()
for (dom in c("read", "math", "scie")) {
  ref <- umbrales_ref(2015, dom, imp = TRUE)
  d <- cargar_ciclo(2015, cols = c("w", COV, grep_pv(2015, dom)), imp = TRUE)[!is.na(w) & cnt %in% O]
  r <- rbindlist(lapply(split(seq_len(nrow(d)), d$cnt), function(ix) {
    cc <- d$cnt[ix[1]]; dl <- D[cnt == cc & dominio == dom, delta]; if (!length(dl)) return(NULL)
    I <- indicador_sobre(d[ix], ref, dom, desplaza = -dl)          # score + delta > threshold
    ok <- complete.cases(I)
    data.table(cnt = cc, delta = dl, share_benchmark = weighted.mean(rowMeans(I[ok, , drop = FALSE]), d$w[ix][ok]))
  }))
  ob <- S[dominio == dom & ciclo %in% c(2015, 2025), .(cnt, ciclo, share)]
  ob <- dcast(ob, cnt ~ ciclo, value.var = "share"); setnames(ob, c("cnt", "obs_2015", "obs_2025"))
  r <- merge(r, ob, by = "cnt")[, dominio := dom]
  out[[dom]] <- r
}
R <- rbindlist(out); fwrite(R, "output/tables/mean_shift.csv")
print(R[, .(N = .N, obs_2015 = 100 * mean(obs_2015), benchmark_2025 = 100 * mean(share_benchmark), obs_2025 = 100 * mean(obs_2025),
            paises_obs_mayor = sum(obs_2025 > share_benchmark)), by = dominio], digits = 3)
