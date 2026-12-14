# Figures 1-3 of the paper, from the output tables. Output: figures/fig1_timss_pirls, fig2_overperformance, fig3_countries (.pdf, .png)
if (!nzchar(Sys.getenv("FUNCAS_ROOT"))) Sys.setenv(FUNCAS_ROOT = getwd()); setwd(Sys.getenv("FUNCAS_ROOT"))
suppressPackageStartupMessages({ library(data.table); library(ggplot2); library(ggrepel) })
dir.create("figures", showWarnings = FALSE)
O <- fread("config/oecd_flag.csv")[oecd == 1, cnt]
FONT <- if (nzchar(Sys.which("fc-list")) && any(grepl("Liberation Serif", system("fc-list", intern = TRUE)))) "Liberation Serif" else "serif"   # Liberation Serif is metric-compatible with Times New Roman
th <- theme_bw(base_size = 9, base_family = FONT) +
  theme(panel.border = element_rect(colour = "grey40", linewidth = 0.3), panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(), panel.grid.major.y = element_line(colour = "grey92", linewidth = 0.25),
        axis.ticks = element_line(colour = "grey40", linewidth = 0.25), axis.text = element_text(colour = "grey15"),
        axis.title = element_text(size = 8.5), strip.background = element_blank(), strip.text = element_text(size = 9, hjust = 0),
        panel.spacing = unit(0.6, "lines"), plot.margin = margin(4, 6, 4, 4), legend.position = "none")
guarda <- function(p, f, w, h) for (e in c("pdf", "png")) ggsave(sprintf("figures/%s.%s", f, e), p, width = w, height = h, dpi = 300, device = if (e == "pdf") cairo_pdf else "png")

# Figure 1: change in PISA 2018-2025 against TIMSS grade 8 and PIRLS
V <- fread("output/tables/timss_pirls_countries.csv")[OCDE == TRUE]
lab <- c("Mathematics: TIMSS grade 8, 2019-2023" = "(a) Mathematics: TIMSS grade 8 vs PISA", "Science: TIMSS grade 8, 2019-2023" = "(b) Science: TIMSS grade 8 vs PISA",
         "Reading: PIRLS 2016-2021" = "(c) Reading: PIRLS vs PISA")
r <- V[, .(r = cor(cambio_IEA, cambio_PISA), k = .N), by = par]
V <- merge(V, r, by = "par"); V[, panel := factor(sprintf("%s\nr = %.2f, %d OECD countries", lab[par], r, k), levels = unique(sprintf("%s\nr = %.2f, %d OECD countries", lab[par], r, k))[order(match(unique(par), names(lab)))])]
p1 <- ggplot(V, aes(cambio_IEA, cambio_PISA)) + geom_hline(yintercept = 0, colour = "grey75", linewidth = 0.3) + geom_vline(xintercept = 0, colour = "grey75", linewidth = 0.3) +
  geom_errorbar(aes(ymin = cambio_PISA - 1.96 * se_PISA, ymax = cambio_PISA + 1.96 * se_PISA), colour = "grey82", linewidth = 0.25, width = 0) +
  geom_errorbarh(aes(xmin = cambio_IEA - 1.96 * se_IEA, xmax = cambio_IEA + 1.96 * se_IEA), colour = "grey82", linewidth = 0.25, height = 0) +
  geom_smooth(method = "lm", formula = y ~ x, se = FALSE, colour = "grey20", linewidth = 0.4, linetype = "dashed") +
  geom_point(shape = 21, fill = "grey20", colour = "white", size = 1.8, stroke = 0.3) +
  geom_text_repel(aes(label = cnt), size = 2.3, family = FONT, colour = "grey30", segment.size = 0.2, max.overlaps = 30, seed = 1) +
  facet_wrap(~panel, scales = "free_x") + labs(x = "Change in TIMSS grade 8 (2019 to 2023) or PIRLS (2016 to 2021), score points", y = "Change in PISA, 2018 to 2025 (score points)") + th
guarda(p1, "fig1_timss_pirls", 9, 3.4)

# Figure 2: share of overperforming students and D*, OECD average
cuatro <- function(x) { n <- x[, .(k = uniqueN(ciclo)), by = .(cnt, dominio)][, .(k = min(k)), by = cnt]; keep <- n[k == 4, cnt]; x[cnt %in% keep] }
S <- cuatro(fread("output/tables/sobre3_imp.csv", colClasses = list(character = "excluidas"))[cnt %in% O & excluidas == ""])
C <- fread("output/tables/conc3_imp.csv", colClasses = list(character = "excluidas"))[cnt %in% O & excluidas == ""]
n <- C[, .(k = uniqueN(ciclo)), by = cnt]; keep <- n[k == 4, cnt]; C <- C[cnt %in% keep]
nom <- c(read = "Reading", math = "Mathematics", scie = "Science")
sea <- function(s) sqrt(sum(s^2)) / length(s)
A <- rbind(S[, .(v = 100 * mean(share), se = 100 * sea(se)), by = .(dominio, ciclo)][, panel := "(a) Share of overperforming students (%)"],
           C[, .(v = mean(Dstar), se = sea(se)), by = .(dominio, ciclo)][, panel := "(b) Concentration in schools, D*"])
A[, x := ciclo + c(read = -0.25, math = 0, scie = 0.25)[dominio]]   # dodge so the intervals do not overlap
A[, dom := factor(nom[dominio], levels = nom)]
ends <- A[ciclo == 2025]
p2 <- ggplot(A, aes(x, v, linetype = dom, shape = dom)) +
  geom_hline(data = data.table(panel = "(a) Share of overperforming students (%)", y = 10), aes(yintercept = y), colour = "grey80", linewidth = 0.3) +
  geom_errorbar(aes(ymin = v - 1.96 * se, ymax = v + 1.96 * se), width = 0.35, colour = "grey45", linewidth = 0.35, linetype = "solid") +
  geom_line(colour = "grey20", linewidth = 0.45) + geom_point(colour = "grey20", fill = "white", size = 1.6) +
  geom_text_repel(data = ends, aes(x = 2025.8, label = dom), direction = "y", xlim = c(2025.8, NA), hjust = 0, size = 2.9, family = FONT, colour = "grey20", min.segment.length = Inf, box.padding = 0.1, seed = 1) +
  geom_blank(data = data.table(panel = rep(c("(a) Share of overperforming students (%)", "(b) Concentration in schools, D*"), each = 2), v = c(5, 11, 0.15, 0.35), x = 2015, dom = "Reading"), inherit.aes = FALSE, aes(x, v)) +
  scale_shape_manual(values = c(16, 15, 24)) + scale_x_continuous(breaks = c(2015, 2018, 2022, 2025), limits = c(2014.3, 2028.6), expand = c(0, 0)) +
  facet_wrap(~panel, scales = "free_y") + labs(x = NULL, y = NULL) + th
guarda(p2, "fig2_overperformance", 7, 2.9)

# Figure 3: share of overperforming students in reading by country, 2015 and 2025
nm <- fread("config/country_names.csv", encoding = "UTF-8")
W <- dcast(fread("output/tables/sobre3_imp.csv", colClasses = list(character = "excluidas"))[cnt %in% O & excluidas == "" & dominio == "read" & ciclo %in% c(2015, 2025)], cnt ~ ciclo, value.var = "share")
setnames(W, c("cnt", "s2015", "s2025")); W <- merge(W, nm, by = "cnt"); W[, name := factor(name, levels = name[order(s2025)])]
L <- melt(W, id.vars = c("cnt", "name"), measure.vars = c("s2015", "s2025"))[, year := factor(sub("s", "", variable))]
p3 <- ggplot(W, aes(y = name)) + geom_vline(xintercept = 10, linetype = "dashed", colour = "grey60", linewidth = 0.3) +
  geom_segment(aes(x = 100 * s2015, xend = 100 * s2025, yend = name), colour = "grey75", linewidth = 0.3) +
  geom_point(data = L, aes(x = 100 * value, shape = year), colour = "grey15", fill = "white", size = 1.7) +
  scale_shape_manual(values = c(`2015` = 21, `2025` = 16), name = NULL) + labs(x = "Share of overperforming students in reading (%)", y = NULL) +
  th + theme(legend.position = "top", legend.justification = "left", legend.margin = margin(0, 0, 0, 0), legend.text = element_text(size = 8.5))
guarda(p3, "fig3_countries", 4.8, 6.6)
message("FIN figures")
