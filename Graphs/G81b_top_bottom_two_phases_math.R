# G81b - Two phases in mathematics (AxE house style, for the Overleaf document): P90 (top) and P10 (bottom) by wave,
# Aprender secondary (2016-2024) and primary (2016-2023), in units of the 2016 SD; % Advanced annotated at both ends of
# the P90 line; secondary panel shaded by phase (1: 2016-2022 the top falls; 2: 2022-2024 the bottom falls).
# Data: Analysis/top_trajectory/TT1_trajectory_by_wave.csv (run TT1 first). Census, DESCRIPTIVE.
# Colours (approved map, tema_AxE.json): P90 #1B4D5C, P10 #BB4A4A; phase shading = heatmap low #F4F9FA.
# Font Verdana; title #333333 bold; axis/caption #545454; white background. 300 dpi.
suppressMessages({ library(ggplot2); library(writexl); library(data.table); library(patchwork) })
root <- Sys.getenv("SYPA_ROOT", getwd())
source(file.path(root, "Graphs", "student_base.R"))
R <- fread(file.path(root, "Analysis/top_trajectory/TT1_trajectory_by_wave.csv"))[subject == "Math"]
D <- R[stat %in% c("p90", "p10")][, line := factor(fifelse(stat == "p90", "Top (P90)", "Bottom (P10)"), c("Top (P90)", "Bottom (P10)"))]
ADV <- R[stat == "pct_advanced", .(level, year, adv = est)]
COL <- c(`Top (P90)` = "#1B4D5C", `Bottom (P10)` = "#BB4A4A")
YL <- c(-1.75, 1.85)                                    # shared y-axis across both panels
panel <- function(lv, ttl, phases = FALSE) {
  d <- D[level == lv]; a <- ADV[level == lv]; yrs <- sort(unique(d$year)); p90 <- d[stat == "p90"]
  ends <- merge(p90[year %in% range(yrs), .(year, est)], a, by = "year")
  ends[, `:=`(hj = fifelse(year == min(yrs), 0.1, 0.9), vj = fifelse(year == min(yrs), -0.6, 1.6))]   # inside the panel; right end below the point
  g <- ggplot(d, aes(year, est, colour = line))
  if (phases) g <- g + annotate("rect", xmin = 2015.5, xmax = 2022, ymin = -Inf, ymax = Inf, fill = "#F4F9FA") +
      geom_vline(xintercept = 2022, colour = "#545454", linewidth = .3, linetype = "dashed") +
      annotate("text", x = 2018.75, y = YL[2] - .05, label = "Phase 1: the top falls\n(2016-2022)", family = "Verdana", colour = "#333333", size = 3.1, vjust = 1) +
      annotate("text", x = 2023.15, y = YL[2] - .05, label = "Phase 2:\nthe bottom falls\n(2022-2024)", family = "Verdana", colour = "#333333", size = 3.1, vjust = 1)
  g + geom_hline(yintercept = 0, colour = "#545454", linewidth = .25) +
    geom_errorbar(aes(ymin = lo95, ymax = hi95), width = .25, linewidth = .4) +
    geom_line(linewidth = 1.1) + geom_point(size = 2.6) +
    geom_label(data = ends, aes(year, est, label = sprintf("Advanced: %.1f%%", adv), hjust = hj, vjust = vj), inherit.aes = FALSE, family = "Verdana", colour = "#1B4D5C",
               size = 2.9, linewidth = 0, fill = "white", label.padding = unit(.12, "lines")) +
    scale_colour_manual(values = COL, name = NULL) + scale_x_continuous(breaks = yrs, expand = expansion(add = .6)) +
    scale_y_continuous(limits = YL, breaks = seq(-1.5, 1.5, .5)) +
    labs(x = NULL, y = "Score (2016 SD units)", subtitle = ttl) + theme_axe() +
    theme(panel.grid.major.x = element_blank(), legend.position = "bottom", plot.subtitle = element_text(family = "Verdana", colour = "#333333"))
}
pa <- panel("Secondary", "A. Secondary mathematics (last year)", phases = TRUE)
pb <- panel("Primary", "B. Primary mathematics (6th grade)")
cap <- "Source: Aprender (census), Ministry of Education of Argentina; own calculations. Scores standardised to the 2016 distribution of each level (mean 0, SD 1), subject weights. Top = 90th percentile, bottom = 10th percentile; Advanced = official performance level 4. 95% intervals (barely visible): school-cluster bootstrap within province, a superpopulation measure, since the census has no sampling error. Secondary 2019 excludes Chubut (not tested); excluding it from every wave changes no change by more than 0.003 SD. Primary 2021 uses the corrected scores. Descriptive."
g <- (pa | pb) + plot_layout(guides = "collect") & theme(legend.position = "bottom")
g <- g + plot_annotation(title = "Mathematics: in secondary the top collapsed first and the bottom fell later; in primary the top kept falling",
  caption = paste(strwrap(cap, 190), collapse = "\n"),
  theme = theme(plot.title = element_text(family = "Verdana", colour = "#333333", face = "bold", size = 12.5),
                plot.caption = element_text(family = "Verdana", colour = "#545454", size = 7.5, hjust = 0), plot.background = element_rect(fill = "white", colour = NA)))
ggsave(file.path(root, "Graphs", "G81b_top_bottom_two_phases_math.png"), g, width = 12, height = 5.8, dpi = 300, bg = "white")
X <- merge(dcast(D, level + year ~ stat, value.var = c("est", "lo95", "hi95")), ADV, by = c("level", "year"))
setnames(X, c("level", "year", "p10_sd2016", "p90_sd2016", "p10_lo95", "p90_lo95", "p10_hi95", "p90_hi95", "pct_advanced")[match(names(X), c("level", "year", "est_p10", "est_p90", "lo95_p10", "lo95_p90", "hi95_p10", "hi95_p90", "adv"))])
write_xlsx(list(plotted_data = X, phases = data.table(level = "Secondary", phase = c("1: the top falls", "2: the bottom falls"), from = c(2016, 2022), to = c(2022, 2024))),
           file.path(root, "Graphs", "G81b_top_bottom_two_phases_math.xlsx"))
