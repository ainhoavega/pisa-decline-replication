# OECD averages of the change in mean scores with and without rapid guessers (simple average of OECD countries).
# The s.e. of an OECD average treats country samples as independent; the linking error between the two cycles
# (config/linkerrors.csv, common to all countries) is added once.
# Usage: Rscript scripts/effort_summary.R   Output: output/tables/effort_oecd.csv
if (!nzchar(Sys.getenv("FUNCAS_ROOT"))) Sys.setenv(FUNCAS_ROOT = getwd()); setwd(Sys.getenv("FUNCAS_ROOT"))
suppressPackageStartupMessages(library(data.table)); source("R/00_utils.R")
oe <- fread("config/oecd_flag.csv")[oecd == 1, cnt]
d <- fread("output/tables/effort_means.csv")[cnt %in% oe]
out <- list()
for (p in list(c(2015, 2025), c(2015, 2018), c(2018, 2022), c(2022, 2025))) for (dom in c("read", "math", "scie")) for (m in c("todos", "sin_rapidos")) {
  a <- d[dominio == dom & muestra == m & ciclo == p[1]]; b <- d[dominio == dom & muestra == m & ciclo == p[2]]
  k <- intersect(a$cnt, b$cnt); a <- a[match(k, cnt)]; b <- b[match(k, cnt)]
  L <- link_error(dom, p[1], p[2])
  out[[length(out) + 1]] <- data.table(par = paste(p, collapse = "-"), dominio = dom, muestra = m, N = length(k),
    cambio = mean(b$media - a$media), se = sqrt(sum(a$se^2 + b$se^2) / length(k)^2 + L^2),
    pct_rap_b = mean(a$pct_rapidos), pct_rap_t = mean(b$pct_rapidos),   # among students given the domain's items
    paises_caida_menor = NA_integer_)
}
r <- rbindlist(out)
# number of countries where the 2015-2025 fall is smaller without rapid guessers
for (dom in c("read", "math", "scie")) {
  w <- dcast(d[dominio == dom & ciclo %in% c(2015, 2025) & muestra != "rapidos"], cnt ~ muestra + ciclo, value.var = "media")
  w <- w[complete.cases(w)]
  r[par == "2015-2025" & dominio == dom & muestra == "sin_rapidos", paises_caida_menor := sum((w$sin_rapidos_2025 - w$sin_rapidos_2015) > (w$todos_2025 - w$todos_2015))]
}
# gap between rapid guessers and the other students of their country who were given items of the domain
# (OECD average over countries with at least 30 rapid guessers)
g <- dcast(d[muestra %in% c("rapidos", "otros_tomaron")], cnt + ciclo + dominio ~ muestra, value.var = "media")[!is.na(rapidos)]
gap <- g[, .(paises = .N, brecha = mean(otros_tomaron - rapidos)), by = .(dominio, ciclo)][order(dominio, ciclo)]
# share of rapid guessers among students given items of the domain, OECD average by cycle (s.e. treats
# countries as independent samples), with the share over all students and the coverage for reference
s <- unique(d[muestra == "todos", .(cnt, ciclo, dominio, pct_rapidos, se_pct, pct_rapidos_todos, cobertura)])
k <- s[, .N, by = cnt][N == max(N), cnt]                                       # countries present in every cycle and domain
sh <- s[cnt %in% k, .(paises = .N, pct = mean(pct_rapidos), se = sqrt(sum(se_pct^2)) / .N,
                      pct_todos = mean(pct_rapidos_todos), cobertura = mean(cobertura)), by = .(dominio, ciclo)][order(dominio, ciclo)]
# change 2015-2025 in the share, with its s.e., and number of countries where it rose
ch <- dcast(s[cnt %in% k & ciclo %in% c(2015, 2025)], cnt + dominio ~ ciclo, value.var = c("pct_rapidos", "se_pct"))
chg <- ch[, .(paises = .N, cambio = mean(pct_rapidos_2025 - pct_rapidos_2015), se = sqrt(sum(se_pct_2015^2 + se_pct_2025^2)) / .N,
              paises_sube = sum(pct_rapidos_2025 > pct_rapidos_2015)), by = dominio]
fwrite(r, "output/tables/effort_oecd.csv"); fwrite(gap, "output/tables/effort_gap.csv")
fwrite(sh, "output/tables/rapid_shares_oecd.csv"); fwrite(chg, "output/tables/rapid_shares_change.csv")
print(sh); print(chg)
print(r[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 2) else v)]); print(gap)
