# G22 - Variance decomposition of student scores: province -> sector -> school -> classroom -> student, all waves
# 2x2 panels (level x subject), one stacked 100% bar per year. Primary 2025 computed separately (Excel sheet), not plotted.
# Province and sector3 fixed (share = weighted variance of their means); school and classroom random components
# from the nested-ANOVA moment estimator (Graphs/vc_nested.R); student = residual. Subject weight.
# Classroom key = school x section (Graphs/vc_load.R). Source: *_clean_ra.dta (read-only); 2025 from CSV + RA2024_clean.
suppressMessages({library(ggplot2); library(writexl); library(data.table)})
source(file.path(Sys.getenv("SYPA_ROOT", getwd()), "Graphs/vc_load.R")); source(file.path(root, "Graphs", "student_base.R"))
stem <- "G22_variance_decomposition_classroom"

res <- vc_series(1)
stopifnot(all(abs(res$share_province + res$share_sector + res$share_school + res$share_classroom + res$share_student - 1) < 1e-9))
r25 <- rbindlist(lapply(c("l", "m"), function(sb) vc_row(load_vc_2025(sb), "primary", 2025, sb)))

comp_cols <- c(Province = "#168980", Sector = "#FDAB89", School = "#B59525", Classroom = "#4AC5BB", Student = "#7F898A")
long <- melt(res, id.vars = c("level", "year", "subject"), measure.vars = c("share_province", "share_sector", "share_school", "share_classroom", "share_student"),
             variable.name = "component", value.name = "share")
long[, component := factor(c(share_province = "Province", share_sector = "Sector", share_school = "School", share_classroom = "Classroom",
                              share_student = "Student")[as.character(component)], levels = rev(names(comp_cols)))]
long[, `:=`(panel_level = factor(tools::toTitleCase(level), levels = c("Primary", "Secondary")),
            subject = factor(subject, levels = c("Reading", "Math")), year_f = factor(year))]
long[, panel := factor(paste(panel_level, subject), levels = c("Primary Reading", "Primary Math", "Secondary Reading", "Secondary Math"))]

note <- paste0("Weighted (subject weight) nested decomposition of student score variance. Province and sector (State / Subsidized / Non-subsidized private) are fixed levels\n",
               "(share = variance of their means); school and classroom (school x section) are random components from the nested-ANOVA moment estimator; student = within-classroom residual.\n", "Descriptive, not causal. ",
               "Between classrooms includes how students are assigned to sections (shift, ability grouping): not a clean teacher effect. Within classroom includes test measurement error (single test).\n",
               "Primary 2025 reported separately (scale comparability unverified). Chubut missing in secondary 2019.")

p <- ggplot(long, aes(year_f, share, fill = component)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = ifelse(share >= 0.03, sprintf("%.0f%%", 100 * share), "")), position = position_stack(vjust = 0.5),
            family = "Verdana", size = 2.4, colour = "white") +
  facet_wrap(~ panel, ncol = 2, scales = "free_x") +
  scale_fill_manual(values = comp_cols, breaks = names(comp_cols), name = NULL) +
  scale_y_continuous(limits = c(0, 1.0001), breaks = seq(0, 1, .2), labels = function(x) paste0(100 * x, "%")) +
  labs(title = "Variance decomposition: province, sector, school, classroom, student",
       x = "Year", y = "Share of score variance", caption = note) +
  theme_axe() + theme(legend.position = "bottom", panel.grid.major.x = element_blank(),
                      strip.text = element_text(colour = "#333333", face = "bold", size = 10), plot.caption = element_text(size = 6.2))

ggsave(file.path(root, "Graphs", paste0(stem, ".png")), p, width = 11, height = 8.5, dpi = 200, bg = "white")
write_xlsx(list(decomposition = res, primary_2025_separate = r25), file.path(root, "Graphs", paste0(stem, ".xlsx")))
