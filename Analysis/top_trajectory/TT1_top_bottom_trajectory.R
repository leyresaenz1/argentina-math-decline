# =============================================================================
# TT1 - Aprender: wave-by-wave trajectory of the top (P90, % Advanced) and the
# bottom (P10) of the score distribution, secondary 2016-2024 and primary
# 2016-2023, Math and Reading. DESCRIPTIVE. Census.
# - Scores in units of the 2016 distribution of the same level x subject:
#   z = (score - mean_2016) / SD_2016, subject weights (lpondera / mpondera).
# - Statistics per wave: P10, P50, P90, mean, P90-P10, % Advanced (level 4).
# - Sub-period changes (consecutive waves and first -> last) to locate the
#   phase where the top falls and the phase where the bottom falls.
# - CI: Aprender is a census, so there is no sampling error. The 95% CIs are a
#   SUPERPOPULATION measure: school-cluster bootstrap (schools resampled with
#   replacement within province; school = id1), B replicates per wave, waves
#   resampled independently. They show how stable a statistic is to which
#   schools happened to be tested, not survey noise.
# - Chubut is missing from secondary 2019 (CLAUDE.md). Main results use all
#   provinces available; a sensitivity excluding Chubut from every secondary
#   wave is reported (point estimates).
# PARAMETERS: SYPA_ROOT; B (default 200); SEED (default 20261129).
# Inputs: Primaria/ and Secundaria/ *_clean_ra.dta (read only).
# Outputs: Analysis/top_trajectory/TT1_*.csv / .tex
# =============================================================================
ROOT <- Sys.getenv("SYPA_ROOT", getwd()); setwd(ROOT)
B <- as.integer(Sys.getenv("B", "200")); SEED <- as.integer(Sys.getenv("SEED", "20261129"))
suppressPackageStartupMessages({ library(haven); library(data.table); library(xtable) })
OUT <- "Analysis/top_trajectory"; dir.create(OUT, showWarnings = FALSE)
W <- rbind(data.table(level = "Secondary", year = c(2016, 2017, 2019, 2022, 2024)), data.table(level = "Primary", year = c(2016, 2018, 2021, 2023)))
W[, file := sprintf("%s/Base_%s_%d_clean_ra.dta", fifelse(level == "Secondary", "Secundaria", "Primaria"), tolower(fifelse(level == "Secondary", "secundaria", "primaria")), year)]
SUB <- list(Math = c("mpuntaje", "mpondera", "mdesemp"), Reading = c("lpuntaje", "lpondera", "ldesemp"))

# statistics for one weight vector (data sorted by z beforehand)
stat_fun <- function(z, adv, w) { cs <- cumsum(w); tot <- cs[length(cs)]
  q <- z[findInterval(c(.1, .5, .9) * tot, cs, left.open = TRUE) + 1L]
  c(p10 = q[1], p50 = q[2], p90 = q[3], mean = sum(w * z) / tot, p90_p10 = q[3] - q[1], pct_advanced = 100 * sum(w * adv) / tot) }

load_wave <- function(f, s) { d <- as.data.table(zap_labels(read_dta(f, col_select = all_of(c("id1", "provincia", SUB[[s]])))))
  setnames(d, SUB[[s]], c("y", "w", "lev")); d <- d[!is.na(y) & !is.na(w) & w > 0]; d[, `:=`(y = as.numeric(y), w = as.numeric(w))]; d }
set.seed(SEED)
res <- list(); sens <- list()
for (lv in unique(W$level)) for (s in names(SUB)) {
  b16 <- load_wave(W[level == lv & year == 2016, file], s); mu <- sum(b16$w * b16$y) / sum(b16$w); sdv <- sqrt(sum(b16$w * (b16$y - mu)^2) / sum(b16$w)); rm(b16)
  for (yr in W[level == lv, year]) {
    d <- load_wave(W[level == lv & year == yr, file], s); d[, z := (y - mu) / sdv]; setorder(d, z)
    adv <- as.numeric(d$lev %in% 4)
    est <- stat_fun(d$z, adv, d$w)
    # school-cluster bootstrap within province
    sch <- unique(d[, .(id1, provincia)]); sch[, sid := .I]; d[sch, sid := i.sid, on = .(id1, provincia)]
    sp <- split(sch$sid, sch$provincia)
    BT <- vapply(seq_len(B), function(b) { cnt <- tabulate(unlist(lapply(sp, function(v) v[sample.int(length(v), length(v), replace = TRUE)])), nbins = nrow(sch))
      stat_fun(d$z, adv, d$w * cnt[d$sid]) }, numeric(6))
    se <- apply(BT, 1, sd)
    res[[paste(lv, s, yr)]] <- data.table(level = lv, subject = s, year = yr, stat = names(est), est = est, se = se, lo95 = est - 1.96 * se, hi95 = est + 1.96 * se,
                                          n_students = nrow(d), n_schools = nrow(sch), mean_2016_points = mu, sd_2016_points = sdv)
    if (lv == "Secondary") { k <- !grepl("(?i)chubut", d$provincia); e2 <- stat_fun(d$z[k], adv[k], d$w[k]); sens[[paste(s, yr)]] <- data.table(level = lv, subject = s, year = yr, stat = names(e2), est_excl_chubut = e2) }
    cat(lv, s, yr, "n =", nrow(d), " P10", round(est["p10"], 3), " P90", round(est["p90"], 3), " %Adv", round(est["pct_advanced"], 1), "\n")
    rm(d, BT); gc(verbose = FALSE)
  }
}
R <- rbindlist(res); S <- rbindlist(sens)
R <- merge(R, S, by = c("level", "subject", "year", "stat"), all.x = TRUE)
R[, note := "z = units of the 2016 SD of the same level x subject (subject weights). 95% CI = school-cluster bootstrap within province (superpopulation; census has no sampling error). Secondary 2019 has no Chubut; est_excl_chubut drops Chubut from every secondary wave. DESCRIPTIVE."]
fwrite(R, file.path(OUT, "TT1_trajectory_by_wave.csv"), bom = TRUE)

# ---- sub-period changes ----------------------------------------------------------
PH <- rbindlist(lapply(split(R, by = c("level", "subject", "stat")), function(x) { setorder(x, year); n <- nrow(x)
  pr <- rbind(data.table(i = 1:(n - 1), j = 2:n), data.table(i = 1L, j = n))
  pr[, .(level = x$level[1], subject = x$subject[1], stat = x$stat[1], from = x$year[i], to = x$year[j], change = x$est[j] - x$est[i],
         se = sqrt(x$se[i]^2 + x$se[j]^2), change_excl_chubut = x$est_excl_chubut[j] - x$est_excl_chubut[i])] }))
PH[, `:=`(lo95 = change - 1.96 * se, hi95 = change + 1.96 * se, period = paste0(from, "-", to), whole = (to - from) == max(to - from)), by = .(level, subject)]
PH[, whole := (from == min(from) & to == max(to)), by = .(level, subject)]
# phase flags: sub-period with the largest fall in P90 / P10 (consecutive periods only)
PH[whole == FALSE, rank_fall := frank(change, ties.method = "first"), by = .(level, subject, stat)]
PH[, phase_flag := fifelse(!whole & rank_fall == 1 & stat == "p90", "largest top (P90) fall", fifelse(!whole & rank_fall == 1 & stat == "p10", "largest bottom (P10) fall", NA_character_))]
fwrite(PH, file.path(OUT, "TT1_subperiod_changes.csv"), bom = TRUE)

# ---- LaTeX -------------------------------------------------------------------------
f2 <- function(v) formatC(v, format = "f", digits = 2); f1 <- function(v) formatC(v, format = "f", digits = 1)
tw <- R[stat %in% c("p10", "p50", "p90", "pct_advanced")]
tw[, cell := fifelse(stat == "pct_advanced", paste0(f1(est), " [", f1(lo95), ", ", f1(hi95), "]"), paste0(f2(est), " [", f2(lo95), ", ", f2(hi95), "]"))]
tw <- dcast(tw, level + subject + year ~ stat, value.var = "cell"); setorder(tw, -level, subject, year)
setnames(tw, c("level", "subject", "year", "p10", "p50", "p90", "pct_advanced"), c("Level", "Subject", "Wave", "P10 (SD 2016)", "P50 (SD 2016)", "P90 (SD 2016)", "\\% Advanced"))
tw <- tw[, c("Level", "Subject", "Wave", "P10 (SD 2016)", "P50 (SD 2016)", "P90 (SD 2016)", "\\% Advanced"), with = FALSE]; tw[, Wave := as.character(Wave)]
print(xtable(tw, caption = "Aprender, top and bottom of the distribution by wave. Percentiles in units of the 2016 SD of the same level and subject (0 = 2016 mean); \\% Advanced = performance level 4. Subject weights. 95\\% CI in brackets: school-cluster bootstrap within province (superpopulation uncertainty; Aprender is a census with no sampling error). Secondary 2019 without Chubut. DESCRIPTIVE.", label = "tab:tt1_waves"),
      file = file.path(OUT, "TT1_trajectory_by_wave.tex"), include.rownames = FALSE, size = "scriptsize", sanitize.text.function = identity)
tp <- PH[stat %in% c("p10", "p90", "pct_advanced")][, cell := paste0(fifelse(stat == "pct_advanced", f1(change), f2(change)), " [", fifelse(stat == "pct_advanced", f1(lo95), f2(lo95)), ", ", fifelse(stat == "pct_advanced", f1(hi95), f2(hi95)), "]", fifelse(!is.na(phase_flag), "$^{*}$", ""))]
tp <- dcast(tp, level + subject + from + to + period ~ stat, value.var = "cell"); setorder(tp, -level, subject, from, -to)
tp <- tp[, .(Level = level, Subject = subject, `Sub-period` = period, `$\\Delta$ P10` = p10, `$\\Delta$ P90` = p90, `$\\Delta$ \\% Advanced` = pct_advanced)]
print(xtable(tp, caption = "Aprender, change by sub-period (consecutive waves; last row of each block = first to last wave). P10 and P90 changes in 2016-SD units; \\% Advanced in percentage points. $^{*}$ = sub-period with the largest fall of P90 (top) or P10 (bottom). 95\\% CI: school-cluster bootstrap, waves independent. DESCRIPTIVE.", label = "tab:tt1_phases"),
      file = file.path(OUT, "TT1_subperiod_changes.tex"), include.rownames = FALSE, size = "scriptsize", sanitize.text.function = identity)
options(width = 220)
print(dcast(R[stat %in% c("p10", "p90", "pct_advanced")], level + subject + year ~ stat, value.var = "est", fun.aggregate = function(v) round(v, 3)))
print(PH[stat %in% c("p10", "p90", "pct_advanced"), .(level, subject, stat, period, ch = round(change, 3), lo = round(lo95, 3), hi = round(hi95, 3), noChubut = round(change_excl_chubut, 3), phase_flag)], nrows = 200)
