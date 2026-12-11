# OECD averages of the change in mean scores with and without rapid guessers (simple average of OECD countries).
# The s.e. of an OECD average treats country samples as independent; the 2015-2025 linking error (common to all
# countries) is added once: mathematics 2.999, reading 3.791, none published for science.
# Usage: Rscript scripts/effort_summary.R   Output: output/tables/effort_oecd.csv
if (!nzchar(Sys.getenv("FUNCAS_ROOT"))) Sys.setenv(FUNCAS_ROOT = getwd()); setwd(Sys.getenv("FUNCAS_ROOT"))
suppressPackageStartupMessages(library(data.table))
oe <- fread("config/oecd_flag.csv")[oecd == 1, cnt]
le <- c(math = 2.999, read = 3.791, scie = 0)
d <- fread("output/tables/effort_means.csv")[cnt %in% oe]
out <- list()
for (p in list(c(2015, 2025), c(2015, 2018), c(2018, 2022), c(2022, 2025))) for (dom in c("read", "math", "scie")) for (m in c("todos", "sin_rapidos")) {
  a <- d[dominio == dom & muestra == m & ciclo == p[1]]; b <- d[dominio == dom & muestra == m & ciclo == p[2]]
  k <- intersect(a$cnt, b$cnt); a <- a[match(k, cnt)]; b <- b[match(k, cnt)]
  L <- if (identical(p, c(2015, 2025))) le[[dom]] else 0
  out[[length(out) + 1]] <- data.table(par = paste(p, collapse = "-"), dominio = dom, muestra = m, N = length(k),
    cambio = mean(b$media - a$media), se = sqrt(sum(a$se^2 + b$se^2) / length(k)^2 + L^2),
    pct_rap_b = mean(a$pct_rapidos), pct_rap_t = mean(b$pct_rapidos),
    paises_caida_menor = NA_integer_)
}
r <- rbindlist(out)
# number of countries where the 2015-2025 fall is smaller without rapid guessers
for (dom in c("read", "math", "scie")) {
  w <- dcast(d[dominio == dom & ciclo %in% c(2015, 2025) & muestra != "rapidos"], cnt ~ muestra + ciclo, value.var = "media")
  w <- w[complete.cases(w)]
  r[par == "2015-2025" & dominio == dom & muestra == "sin_rapidos", paises_caida_menor := sum((w$sin_rapidos_2025 - w$sin_rapidos_2015) > (w$todos_2025 - w$todos_2015))]
}
# gap between rapid guessers and the other students of their country (OECD average)
g <- dcast(d[muestra != "todos"], cnt + ciclo + dominio ~ muestra, value.var = "media")[!is.na(rapidos)]
gap <- g[, .(paises = .N, brecha = mean(sin_rapidos - rapidos)), by = .(dominio, ciclo)][order(dominio, ciclo)]
fwrite(r, "output/tables/effort_oecd.csv"); fwrite(gap, "output/tables/effort_gap.csv")
print(r[, lapply(.SD, function(v) if (is.numeric(v)) round(v, 2) else v)]); print(gap)
