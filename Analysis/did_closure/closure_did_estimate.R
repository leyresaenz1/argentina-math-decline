# STATUS: under revision. The closure dose is a first pass based largely on press sources and is not
# posted, and the bootstrap grid is being widened. Do not cite results from this script.
# =============================================================================
# Closure-exposure DiD (province level, primary and secondary) — FIRST PASS
# on a mostly press-sourced dose. IDENTIFIED design = dose-response (2020 had
# near-universal closure: no untreated group). 2026-11-10.
#
# Outcomes (per province, change between waves), for Math, Reading and the
# Math - Reading gap:
#   z = (score - mu_2016) / sd_2016, national weighted 2016 mean/SD of the
#   same level and subject (subject weight). Changes read in 2016 SD units.
#   stats: mean, P10, P90 (weighted quantiles), top-quartile mean (students
#   >= province P75) and rest mean (< province P75).
# Spec: dY_p = a + b * dose_p, one obs per province (unweighted).
#   dose in units of 10 lost weekdays. Secondary: dose_secondary; primary:
#   dose_primary; base and April-adjusted (v2 table).
# Inference: wild (cluster) bootstrap, restricted (WCR), Webb 6-point weights,
#   B = 1999, CR1 t-statistic; 95% CI by test inversion over a grid of
#   beta +/- 4.5 se in steps of 0.25 se (bounds = outermost accepted point). With one obs per
#   province the cluster = province (heteroskedastic wild bootstrap).
# Heterogeneity: stacked top-quartile vs rest, dY_pg = a + b dose + c top +
#   d dose x top, clusters = province.
# Pre-trends: same regression on pre-period changes (sec 2016->2019,
#   2017->2019; prim 2016->2018).
# Chubut is missing in secondary 2019 -> drops from 2019-based changes.
# Primary 2025 comes from the CSV; its score-scale comparability with
# 2016-2023 is UNVERIFIED (CLAUDE.md) -> flagged.
# Outputs: Analysis/did_closure/*.csv/.tex, panel for the figure scripts.
# =============================================================================
setwd(Sys.getenv("SYPA_ROOT", getwd()))
suppressPackageStartupMessages({ library(data.table); library(xtable) })
set.seed(20261110)
OUT <- "Analysis/did_closure"

# ---------------------------------------------------------------- data -----
x <- readRDS("Derived/student_characteristics.rds")[, .(level, year, province, score_l, score_m, w_l, w_m)]
jur <- c("02" = "CABA", "06" = "Buenos Aires", "10" = "Catamarca", "14" = "Córdoba", "18" = "Corrientes",
         "22" = "Chaco", "26" = "Chubut", "30" = "Entre Ríos", "34" = "Formosa", "38" = "Jujuy",
         "42" = "La Pampa", "46" = "La Rioja", "50" = "Mendoza", "54" = "Misiones", "58" = "Neuquén",
         "62" = "Río Negro", "66" = "Salta", "70" = "San Juan", "74" = "San Luis", "78" = "Santa Cruz",
         "82" = "Santa Fe", "86" = "Santiago del Estero", "90" = "Tucumán", "94" = "Tierra del Fuego")
p25 <- fread("2025/Aprender_2025_Estudiantes_6grado_Primaria_Censal.csv", sep = ";", dec = ",",
             select = c("jurisdiccion", "lpuntaje", "mpuntaje", "ponderL", "ponderM"),
             colClasses = list(character = "jurisdiccion"))
p25 <- p25[, .(level = "primary", year = 2025L, province = jur[sprintf("%02d", as.integer(jurisdiccion))],
               score_l = as.numeric(lpuntaje), score_m = as.numeric(mpuntaje),
               w_l = as.numeric(ponderL), w_m = as.numeric(ponderM))]
stopifnot(!anyNA(p25$province))
x <- rbind(x, p25)

# long by subject, base-2016 standardization
lg <- rbind(x[, .(level, year, province, subject = "Math", score = score_m, w = w_m)],
            x[, .(level, year, province, subject = "Reading", score = score_l, w = w_l)])
lg <- lg[!is.na(score) & !is.na(w) & w > 0]
base <- lg[year == 2016, .(mu = sum(w * score) / sum(w),
                           sdv = sqrt(sum(w * (score - sum(w * score) / sum(w))^2) / sum(w))), by = .(level, subject)]
lg <- merge(lg, base, by = c("level", "subject"))
lg[, z := (score - mu) / sdv]

wq <- function(v, w, p) { o <- order(v); v <- v[o]; w <- w[o]; cw <- cumsum(w) / sum(w); v[which(cw >= p)[1]] }
pstat <- lg[, {
  q75 <- wq(z, w, 0.75)
  .(mean = sum(w * z) / sum(w), p10 = wq(z, w, 0.10), p50 = wq(z, w, 0.50), p90 = wq(z, w, 0.90),
    top25 = sum((w * z)[z >= q75]) / sum(w[z >= q75]), rest75 = sum((w * z)[z < q75]) / sum(w[z < q75]),
    n = .N)
}, by = .(level, year, province, subject)]
pl <- melt(pstat, id.vars = c("level", "year", "province", "subject", "n"), variable.name = "stat", value.name = "value")
gap <- dcast(pl, level + year + province + stat ~ subject, value.var = "value")
gap <- gap[, .(level, year, province, stat, subject = "Gap (Math - Reading)", value = Math - Reading)]
pl <- rbind(pl[, .(level, year, province, stat, subject, value)], gap)
fwrite(pl, file.path(OUT, "province_panel_z2016.csv"), bom = TRUE)

# ---------------------------------------------------------------- dose -----
dz <- fread("Analysis/external/covid_closure_treatment_v2.csv", encoding = "UTF-8")
dz <- rbind(dz[, .(province = provincia, level = "primary", dose_base = dose_primary, dose_apriladj = dose_primary_apriladj)],
            dz[, .(province = provincia, level = "secondary", dose_base = dose_secondary, dose_apriladj = dose_secondary_apriladj)])
dz <- melt(dz, id.vars = c("province", "level"), variable.name = "dose_type", value.name = "dose")
dz[, dose_type := sub("dose_", "", dose_type)]
dz[, dose10 := dose / 10]

# ------------------------------------------------------ wild bootstrap -----
B <- 1999
webb <- c(-sqrt(1.5), -1, -sqrt(0.5), sqrt(0.5), 1, sqrt(1.5))
cr_se <- function(X, E, cl, k) {               # CR1 se of coef k for each column of E
  XtXi <- solve(crossprod(X)); h <- X %*% XtXi[, k]
  S <- rowsum(as.numeric(h) * E, cl)           # G x B
  G <- nrow(S); n <- nrow(X); K <- ncol(X)
  sqrt(G / (G - 1) * (n - 1) / (n - K) * colSums(S^2))
}
wcr <- function(y, X, k, cl, W, b0) {          # restricted wild bootstrap p-value, H0: beta_k = b0
  fit <- lm.fit(X, y); b <- fit$coefficients[k]
  t0 <- (b - b0) / cr_se(X, matrix(fit$residuals), cl, k)
  yr <- y - X[, k] * b0
  fr <- lm.fit(X[, -k, drop = FALSE], yr)
  Wn <- W[, match(cl, sort(unique(cl))), drop = FALSE]          # B x n
  Ys <- (fr$fitted.values + X[, k] * b0) + t(Wn) * fr$residuals # n x B
  Bt <- solve(crossprod(X), crossprod(X, Ys))
  Es <- Ys - X %*% Bt
  ts <- (Bt[k, ] - b0) / cr_se(X, Es, cl, k)
  mean(abs(ts) >= abs(t0))
}
wild <- function(y, X, k, cl) {
  G <- length(unique(cl))
  W <- matrix(sample(webb, B * G, replace = TRUE), B, G)
  fit <- lm.fit(X, y); b <- unname(fit$coefficients[k]); se <- cr_se(X, matrix(fit$residuals), cl, k)
  p0 <- wcr(y, X, k, cl, W, 0)
  grid <- b + se * seq(-4.5, 4.5, length.out = 37)   # step 0.25 se
  pg <- vapply(grid, function(g) wcr(y, X, k, cl, W, g), numeric(1))
  acc <- grid[pg >= 0.05]
  list(b = b, se_cr1 = se, p_wild = p0, ci_lo = if (length(acc)) min(acc) else NA, ci_hi = if (length(acc)) max(acc) else NA,
       ci_at_grid_edge = length(acc) > 0 && (min(acc) == min(grid) || max(acc) == max(grid)))
}

# ------------------------------------------------------------ changes -----
periods <- rbindlist(list(
  list("secondary", 2019L, 2022L, "post"), list("secondary", 2019L, 2024L, "post"),
  list("secondary", 2016L, 2019L, "pre"),  list("secondary", 2017L, 2019L, "pre"),
  list("primary", 2018L, 2021L, "post"),   list("primary", 2018L, 2023L, "post"),
  list("primary", 2018L, 2025L, "post"),   list("primary", 2016L, 2018L, "pre")))
setnames(periods, c("level", "y0", "y1", "type"))

delta <- function(lv, a, b) {
  w <- dcast(pl[level == lv & year %in% c(a, b)], province + stat + subject ~ year, value.var = "value")
  setnames(w, as.character(c(a, b)), c("v0", "v1"))
  w[, dy := v1 - v0][!is.na(dy)]
}

res <- list(); het <- list(); chg_out <- list()
for (i in seq_len(nrow(periods))) {
  pr <- periods[i]; d <- delta(pr$level, pr$y0, pr$y1)
  d[, `:=`(level = pr$level, y0 = pr$y0, y1 = pr$y1, type = pr$type)]
  chg_out[[i]] <- d
  for (dt in c("base", "apriladj")) for (smp in c("all", "noCABA")) {
    dd <- merge(d, dz[level == pr$level & dose_type == dt, .(province, dose10)], by = "province")
    if (smp == "noCABA") dd <- dd[province != "CABA"]
    for (sj in unique(dd$subject)) for (st in c("mean", "p10", "p50", "p90", "top25", "rest75")) {
      s <- dd[subject == sj & stat == st]
      X <- cbind(1, s$dose10)
      r <- wild(s$dy, X, 2, seq_len(nrow(s)))
      res[[length(res) + 1]] <- data.table(level = pr$level, period = paste0(pr$y0, "->", pr$y1), type = pr$type,
        outcome = sj, stat = st, sample = smp, dose = dt, n_prov = nrow(s), beta_per10days = r$b,
        se_cr1 = r$se_cr1, p_wild = r$p_wild, ci95_lo = r$ci_lo, ci95_hi = r$ci_hi, ci_grid_edge = r$ci_at_grid_edge,
        mean_dy = mean(s$dy))
    }
    # heterogeneity: stacked top25 vs rest75
    for (sj in unique(dd$subject)) {
      s <- dd[subject == sj & stat %in% c("top25", "rest75")]
      s[, top := as.integer(stat == "top25")]
      X <- cbind(1, s$dose10, s$top, s$dose10 * s$top)
      r <- wild(s$dy, X, 4, as.integer(factor(s$province)))
      het[[length(het) + 1]] <- data.table(level = pr$level, period = paste0(pr$y0, "->", pr$y1), type = pr$type,
        outcome = sj, sample = smp, dose = dt, n_prov = uniqueN(s$province),
        interaction_dose_x_top = r$b, se_cr1 = r$se_cr1, p_wild = r$p_wild, ci95_lo = r$ci_lo, ci95_hi = r$ci_hi)
    }
  }
  cat(pr$level, pr$y0, pr$y1, "done\n")
}
R <- rbindlist(res); H <- rbindlist(het)
R[, flag := fifelse(level == "primary" & grepl("2025", period), "primary 2025: score-scale comparability UNVERIFIED", "")]
H[, flag := fifelse(level == "primary" & grepl("2025", period), "primary 2025: score-scale comparability UNVERIFIED", "")]
R[, label := fifelse(type == "post", "IDENTIFIED (dose-response; first pass, press-sourced dose)", "PRE-TREND / placebo test")]
H[, label := fifelse(type == "post", "IDENTIFIED (dose-response; first pass, press-sourced dose)", "PRE-TREND / placebo test")]
fwrite(R, file.path(OUT, "did_closure_coefficients.csv"), bom = TRUE)
fwrite(H, file.path(OUT, "did_closure_top_interaction.csv"), bom = TRUE)
fwrite(rbindlist(chg_out), file.path(OUT, "province_changes.csv"), bom = TRUE)

# --------------------------------------------- event-study coefficients ----
# beta_t from regressing (z_pt - z_p,ref) on dose (mean, base dose) for every
# year; ref = 2019 (sec) / 2018 (prim). Feeds the pre-trend figures.
es <- list()
for (lv in c("secondary", "primary")) {
  ref <- if (lv == "secondary") 2019L else 2018L
  yrs <- sort(unique(pl[level == lv, year]))
  for (yy in setdiff(yrs, ref)) for (smp in c("all", "noCABA")) {
    d <- delta(lv, ref, yy)[stat == "mean"]
    d <- merge(d, dz[level == lv & dose_type == "base", .(province, dose10)], by = "province")
    if (smp == "noCABA") d <- d[province != "CABA"]
    for (sj in unique(d$subject)) {
      s <- d[subject == sj]
      r <- wild(s$dy, cbind(1, s$dose10), 2, seq_len(nrow(s)))
      es[[length(es) + 1]] <- data.table(level = lv, year = yy, ref = ref, outcome = sj, sample = smp,
                                         beta = r$b, ci_lo = r$ci_lo, ci_hi = r$ci_hi, p_wild = r$p_wild, n_prov = nrow(s))
    }
  }
}
ES <- rbindlist(es)
ES <- rbind(ES, unique(ES[, .(level, year = ref, ref, outcome, sample, beta = 0, ci_lo = 0, ci_hi = 0, p_wild = NA_real_, n_prov = NA_integer_)]))
fwrite(ES, file.path(OUT, "event_study_dose.csv"), bom = TRUE)

# --------------------------------------------------------------- .tex ------
f3 <- function(v) formatC(v, format = "f", digits = 3)
mk <- R[stat %in% c("mean", "p90")]
mk[, cell := paste0(f3(beta_per10days), " [", f3(ci95_lo), ", ", f3(ci95_hi), "]", fifelse(p_wild < 0.05, "*", ""))]
tt <- dcast(mk, level + period + type + stat + outcome ~ sample + dose, value.var = "cell")
setorder(tt, level, type, period, stat, outcome)
print(xtable(tt, caption = "Closure-exposure dose-response, province level. Coefficient = change in the province outcome (2016-base SD) per 10 weekdays of in-person schooling lost in 2021; 95\\% CI from restricted wild bootstrap (Webb weights, B=1999, test inversion); * p<0.05. Columns: sample x dose (base / April-adjusted). IDENTIFIED (dose-response; first pass on a press-sourced dose); pre rows are placebo tests.",
             label = "tab:did_closure"),
      file = file.path(OUT, "did_closure_coefficients.tex"), include.rownames = FALSE, size = "tiny")
mh <- copy(H)
mh[, cell := paste0(f3(interaction_dose_x_top), " [", f3(ci95_lo), ", ", f3(ci95_hi), "]", fifelse(p_wild < 0.05, "*", ""))]
th <- dcast(mh, level + period + type + outcome ~ sample + dose, value.var = "cell")
print(xtable(th, caption = "Heterogeneity: dose x TOP (top-quartile mean vs rest, stacked; province-clustered restricted wild bootstrap). Positive = the top changes more favourably than the rest where closures were longer.",
             label = "tab:did_closure_top"),
      file = file.path(OUT, "did_closure_top_interaction.tex"), include.rownames = FALSE, size = "tiny")
cat("done\n")
