# =============================================================================
# VALIDATION / QA: reproduce officially PUBLISHED figures with the project pipeline,
# and internal-consistency checks. DESCRIPTIVE. 2026-11-22.
# Official values and sources (verified this session unless stated):
#  [A] Informe tecnico "Analisis de la comparabilidad. Serie Aprender, nivel primario"
#      (DNEE, May 2024), p.15, corrected series (file in APRENDER/2021 .../informe_tecnico_-
#      _comparabilidad_aprender_2021-2023.pdf): primary 6th levels 2016, 2018, 2021, 2023.
#  [B] "Informe de resultados 2024 Educacion Secundaria" (updated Nov 2025, file
#      aprender_2024-_corr_23_12.pdf; NOT in the project folder): values as recorded in
#      CLAUDE.md after the 2026-09-25 check. The June-2025 press figures (Math 54.6/31.2/
#      14.2/0; Lengua 15.8/26.2/51.7/6.3) are SUPERSEDED by this revision.
#  [C] Besada & Nistal (2026), AxE, p.3 (citing Nistal et al. 2026): 2025 primary Math
#      sat+adv = 55%. Lengua 76.9% = official 2025 release as recorded in CLAUDE.md
#      (source document not in the project; not re-verified this session).
#  [D] OECD PISA 2022 Results Vol. I trend table: ARG Math 381 (2006), 388 (2009),
#      388 (2012), 379 (2018), 378 (2022); 27% at Level 2 or above in Math (2022).
#  [E] Sintesis de resultados PISA 2022 (Argentina, Dec 2023): Math 378, Reading 401,
#      Science 406.
#  [F] Math Level 5-6 = 0.3%: secondary sources only (press); not confirmed in a primary
#      document this session.
#  [G] Besada & Nistal (2026), p.9: 67.5% of 6th-grade teachers with math PD (2025);
#      p.7: math share of the primary teacher-training plan 8.8% (plan documents).
# Our definitions: Aprender levels = weighted (subject weight lpondera/mpondera, ponderL/
#  ponderM) share of students with a valid level code (1 below basic .. 4 advanced) in the
#  *_clean_ra.dta (2025: raw CSV). PISA: final student weight, all PVs averaged, BRR-Fay
#  (80 replicates) + imputation variance; level cut-offs: Level 2 = 420.07, Level 5 = 606.99.
# =============================================================================
setwd(Sys.getenv("SYPA_ROOT", getwd()))
suppressPackageStartupMessages({ library(data.table); library(haven); library(xtable) })
OUT <- "Analysis/validation"
V <- list(); add <- function(...) V[[length(V) + 1]] <<- data.table(...)
lev <- function(lvl, w) { ok <- lvl %in% 1:4 & !is.na(w) & w > 0; s <- sapply(1:4, function(k) 100 * sum(w[ok & lvl == k]) / sum(w[ok])); c(s, s[3] + s[4]) }
wm <- function(y, w) { ok <- !is.na(y) & !is.na(w) & w > 0; m <- sum(w[ok] * y[ok]) / sum(w[ok]); c(m, sqrt(sum(w[ok] * (y[ok] - m)^2) / sum(w[ok]))) }
LV <- c("Below basic", "Basic", "Satisfactory", "Advanced", "Satisfactory + advanced")
# ---- Aprender primary 2016-2023 vs [A] ----
offA <- list(`2016` = list(L = c(14.5, 18.7, 34.5, 32.3), M = c(18.1, 23.4, 38.9, 19.6)), `2018` = list(L = c(7.1, 17.6, 39.9, 35.4), M = c(19.6, 23.0, 37.9, 19.5)),
             `2021` = list(L = c(9.6, 19.5, 36.8, 34.1), M = c(22.4, 22.0, 39.6, 16.0)), `2023` = list(L = c(11.9, 21.7, 37.4, 29.0), M = c(24.1, 24.5, 40.4, 11.1)))
for (y in names(offA)) {
  d <- as.data.table(zap_labels(read_dta(sprintf("Primaria/Base_primaria_%s_clean_ra.dta", y), col_select = c("id1", "ldesemp", "mdesemp", "lpondera", "mpondera", "lpuntaje", "mpuntaje"))))
  for (sj in c("L", "M")) { o <- lev(d[[paste0(tolower(sj), "desemp")]], d[[paste0(tolower(sj), "pondera")]]); off <- offA[[y]][[sj]]; off <- c(off, off[3] + off[4])
    for (k in 1:5) add(block = "Aprender primary 6th", statistic = sprintf("%s %s: %% %s", y, c(L = "Lengua", M = "Math")[sj], LV[k]), ours = o[k], official = off[k], source = "[A] comparability report (May 2024) p.15, corrected series", tol = 0.15) }
  add(block = "Aprender primary 6th", statistic = sprintf("%s: N students with Math score", y), ours = sum(!is.na(d$mpuntaje)), official = NA, source = "(count; no official figure used)", tol = NA)
}
# ---- Aprender primary 2025 vs [C] ----
num <- function(x) suppressWarnings(as.numeric(gsub(",", ".", x, fixed = TRUE)))
x <- fread("2025/Aprender_2025_Estudiantes_6grado_Primaria_Censal.csv", sep = ";", colClasses = "character", select = c("ID", "mpuntaje", "lpuntaje", "mdesemp", "ldesemp", "ponderM", "ponderL"))
oM <- lev(num(x$mdesemp), num(x$ponderM)); oL <- lev(num(x$ldesemp), num(x$ponderL))
add(block = "Aprender primary 6th", statistic = "2025 Math: % satisfactory + advanced", ours = oM[5], official = 55.0, source = "[C] Besada & Nistal (2026) p.3 (rounded to integer: 55%)", tol = 0.5)
add(block = "Aprender primary 6th", statistic = "2025 Lengua: % satisfactory + advanced", ours = oL[5], official = 76.9, source = "[C] official 2025 release as recorded in CLAUDE.md (doc not in project)", tol = 0.15)
add(block = "Aprender primary 6th", statistic = "2025: N students with Math score / file rows (%)", ours = 100 * sum(x$mpuntaje != "") / nrow(x), official = 84, source = "target ~84% response rate: NOT verified (no official document in hand)", tol = NA)
add(block = "Aprender primary 6th", statistic = "2025: N students with Math score", ours = sum(x$mpuntaje != ""), official = NA, source = "(count)", tol = NA)
add(block = "Aprender primary 6th", statistic = "2025: N schools", ours = uniqueN(x$ID), official = NA, source = "(count)", tol = NA)
# ---- Aprender secondary 2024 vs [B] (current) and superseded June-2025 ----
d <- as.data.table(zap_labels(read_dta("Secundaria/Base_secundaria_2024_clean_ra.dta", col_select = c("id1", "ldesemp", "mdesemp", "lpondera", "mpondera", "lpuntaje", "mpuntaje"))))
setnames(d, c("lpondera", "mpondera"), c("ponderL", "ponderM"))   # harmonized names in the clean file (= raw ponderL/ponderM)
offB <- list(L = c(22.4, 20.7, 43.4, 13.4), M = c(54.3, 28.0, 17.5, 0.1)); offS <- list(L = c(15.8, 26.2, 51.7, 6.3), M = c(54.6, 31.2, 14.2, 0.0))
for (sj in c("L", "M")) { o <- lev(d[[paste0(tolower(sj), "desemp")]], d[[paste0("ponder", sj)]]); b <- c(offB[[sj]], sum(offB[[sj]][3:4])); s <- c(offS[[sj]], sum(offS[[sj]][3:4]))
  for (k in 1:5) { add(block = "Aprender secondary 2024", statistic = sprintf("2024 %s: %% %s", c(L = "Lengua", M = "Math")[sj], LV[k]), ours = o[k], official = b[k], source = "[B] official report updated Nov 2025 (current)", tol = 0.15)
    add(block = "Aprender secondary 2024", statistic = sprintf("2024 %s: %% %s [SUPERSEDED June-2025 figure]", c(L = "Lengua", M = "Math")[sj], LV[k]), ours = o[k], official = s[k], source = "June-2025 press figures (superseded by [B])", tol = 0.15) }
  ms <- wm(d[[paste0(tolower(sj), "puntaje")]], d[[paste0("ponder", sj)]])
  add(block = "Aprender secondary 2024", statistic = sprintf("2024 %s: mean", c(L = "Lengua", M = "Math")[sj]), ours = ms[1], official = c(L = 509.7, M = 466.3)[[sj]], source = "[B] §2.2.3 p.34", tol = 0.15)
  add(block = "Aprender secondary 2024", statistic = sprintf("2024 %s: SD", c(L = "Lengua", M = "Math")[sj]), ours = ms[2], official = c(L = 109.4, M = 72.4)[[sj]], source = "[B] §2.2.3 p.34", tol = 0.15) }
add(block = "Aprender secondary 2024", statistic = "2024: N students with Math score", ours = sum(!is.na(d$mpuntaje)), official = NA, source = "(count)", tol = NA)
add(block = "Aprender secondary 2024", statistic = "2024: N schools", ours = uniqueN(d$id1), official = NA, source = "(count)", tol = NA)
# ---- PISA ----
tr <- fread("Analysis/pisa/pisa_trajectory.csv")[country == "ARG" & stat == "mean"]
offD <- c(`2006` = 381, `2009` = 388, `2012` = 388, `2018` = 379, `2022` = 378)
for (y in names(offD)) add(block = "PISA Argentina", statistic = sprintf("%s Math mean", y), ours = tr[subject == "Math" & cycle == as.integer(y), est], official = offD[[y]],
                           source = "[D] OECD PISA 2022 Vol. I trend table (integer)", tol = 0.5)
add(block = "PISA Argentina", statistic = "2022 Reading mean", ours = tr[subject == "Reading" & cycle == 2022, est], official = 401, source = "[E] national synthesis PISA 2022 (integer)", tol = 0.5)
comb <- function(L) { M <- length(L); th0 <- matrix(sapply(L, function(m) m[1, ]), ncol = M)
  U <- rowMeans(matrix(sapply(L, function(m) colSums((m[-1, , drop = FALSE] - matrix(m[1, ], nrow(m) - 1, ncol(m), byrow = TRUE))^2) / 20), nrow = ncol(L[[1]])))
  list(est = rowMeans(th0), se = sqrt(U + (1 + 1 / M) * apply(th0, 1, var))) }
p <- as.data.table(zap_labels(read_dta("PISA/PISA2022/cy08msp_stu_qqq.dta", col_select = c("CNT", "W_FSTUWT", paste0("W_FSTURWT", 1:80), paste0("PV", 1:10, "MATH"), paste0("PV", 1:10, "SCIE")))))[CNT == "ARG"]
W <- as.matrix(p[, c("W_FSTUWT", paste0("W_FSTURWT", 1:80)), with = FALSE])
L <- lapply(1:10, function(m) { pm <- p[[paste0("PV", m, "MATH")]]; ps <- p[[paste0("PV", m, "SCIE")]]
  cbind(below2 = colSums(W * (pm < 420.07)) / colSums(W), l5 = colSums(W * (pm >= 606.99)) / colSums(W), scie = colSums(W * ps) / colSums(W), top10 = colSums(W * (pm > { o <- order(pm); pm[o][which(cumsum(p$W_FSTUWT[o]) / sum(p$W_FSTUWT) >= .9)[1]] })) / colSums(W)) })
cb <- comb(L)
add(block = "PISA Argentina", statistic = "2022 Science mean", ours = cb$est[3], official = 406, source = "[E] national synthesis PISA 2022 (integer)", tol = 0.5)
add(block = "PISA Argentina", statistic = "2022 Math: % below Level 2", ours = 100 * cb$est[1], official = 72.9, source = "[D] OECD: 27% at Level 2+ (=> 73); 72.9 from the task brief", tol = 0.15)
add(block = "PISA Argentina", statistic = "2022 Math: % at Levels 5-6", ours = 100 * cb$est[2], official = 0.3, source = "[F] secondary sources only (not confirmed in a primary document)", tol = 0.05)
# ---- AxE ----
pd <- fread("Analysis/teacher_pd/PD_national_by_year.csv")[group == "All respondents" & year == 2025]
add(block = "AxE 2026 report", statistic = "2025 % of 6th-grade teachers with math PD (last 3 years)", ours = pd$math_pd, official = 67.5, source = "[G] Besada & Nistal (2026) p.9", tol = 0.15)
ms <- fread("Analysis/mechanism/C_math_share_teacher_training_by_province.csv")
add(block = "AxE 2026 report", statistic = "Math share of primary teacher-training plan, simple mean of the 24 transcribed values", ours = mean(ms$math_share_pct), official = 8.8,
    source = "[G] p.7 - from plan DOCUMENTS, not microdata (transcription check only; national value may be weighted)", tol = 0.15)
VT <- rbindlist(V)
VT[, diff := ours - official]
VT[, match := fifelse(is.na(official) | is.na(tol), "n/a", fifelse(abs(diff) <= tol, "yes", "NO"))]
VT[statistic %like% "SUPERSEDED", match := paste0(match, " (superseded version: definition/version difference, not a bug)")]
fwrite(VT, file.path(OUT, "QA_validation_table.csv"), bom = TRUE)
fm <- function(v) ifelse(is.na(v), "", ifelse(abs(v) >= 1000, format(round(v), big.mark = ","), sprintf("%.1f", v)))
print(xtable(VT[, .(Block = block, Statistic = statistic, Ours = fm(ours), Official = fm(official), Difference = ifelse(is.na(diff), "", sprintf("%+.2f", diff)), Match = match, Source = source)],
  caption = "Validation: our pipeline vs officially published figures. Match = within rounding of the published precision (0.15 pp for one-decimal figures, 0.5 for integers). Sources in QA1_reproduce_official.R header and the validation note. DESCRIPTIVE.",
  label = "tab:QA_validation"), file = file.path(OUT, "QA_validation_table.tex"), include.rownames = FALSE, size = "tiny", floating.environment = "sidewaystable")

# ---- PART 2: internal consistency ----------------------------------------------------
IC <- list(); ic <- function(...) IC[[length(IC) + 1]] <<- data.table(...)
for (f in c("Analysis/change_regressions/windows_decomposition.csv", "Analysis/change_regressions/oaxaca_decomposition.csv")) {
  z <- fread(f); if ("total_change" %in% names(z)) setnames(z, "total_change", "total"); nm <- names(z)
  if (all(c("total", "composition", "returns") %in% nm)) { r <- z$total - z$composition - z$returns
    ic(check = "Composition + returns = total", file = basename(f), n = nrow(z), max_abs_residual = max(abs(r), na.rm = TRUE), detail = "all windows/levels/subjects/stats (mean, P10, P50, P90)") }
  else ic(check = "Composition + returns = total", file = basename(f), n = nrow(z), max_abs_residual = NA, detail = paste("columns:", paste(nm, collapse = " "))) }
gs <- fread("Analysis/top_decile/TD_aprender_group_weight_shares.csv")
ic(check = "Aprender: weighted share above P90 = 10% (top decile)", file = "TD_aprender_group_weight_shares.csv", n = nrow(gs), max_abs_residual = max(abs(gs$`Top 10%` - 10)), detail = "mid-rank percentiles, Math weight, 9 level-waves")
ic(check = "Aprender: weighted share above P95 = 5%", file = "TD_aprender_group_weight_shares.csv", n = nrow(gs), max_abs_residual = max(abs(gs$`Top 5%` - 5)), detail = "")
ic(check = "PISA 2022 ARG: weighted share above P90 = 10%", file = "(computed here)", n = 10, max_abs_residual = abs(100 * cb$est[4] - 10), detail = sprintf("share = %.2f%% (avg over PVs)", 100 * cb$est[4]))
sx <- fread("Analysis/pisa/pisa_subscales_ext_by_country.csv")[country == "ARG" & stat == "mean"]
for (cy in c(2012, 2022)) { s <- sx[cycle == cy]; ov <- s[subscale == "Mathematics (overall)", est]
  ct <- mean(s[subscale %in% c("Quantity", "Space & shape", "Change & relationships", "Uncertainty & data"), est]); pr <- mean(s[subscale %in% c("Formulating", "Employing", "Interpreting"), est])
  ic(check = sprintf("PISA %d ARG: mean of 4 content subscales - overall", cy), file = "pisa_subscales_ext_by_country.csv", n = 4, max_abs_residual = ct - ov, detail = sprintf("overall %.1f; content subscales %s", ov, paste(sprintf("%.0f", s[subscale %in% c("Quantity", "Space & shape", "Change & relationships", "Uncertainty & data"), est]), collapse = "/")))
  ic(check = sprintf("PISA %d ARG: mean of 3 process subscales - overall", cy), file = "pisa_subscales_ext_by_country.csv", n = 3, max_abs_residual = pr - ov, detail = sprintf("process subscales %s", paste(sprintf("%.0f", s[subscale %in% c("Formulating", "Employing", "Interpreting"), est]), collapse = "/"))) }
# reading placebo summary (saved results)
pdz <- fread("Analysis/teacher_pd/PD_section_associations.csv")[teacher_var == "no_lang_pd" & outcome == "gap" & fe == "school FE"]
for (i in seq_len(nrow(pdz))) ic(check = sprintf("Placebo: Lengua-PD of math teacher -> Math-Reading gap (%d, school FE)", pdz$year[i]), file = "PD_section_associations.csv", n = pdz$n_sections[i], max_abs_residual = pdz$coef[i], detail = sprintf("95%% CI [%.3f, %.3f]; expected ~0", pdz$lo95[i], pdz$hi95[i]))
p3 <- fread("Analysis/mechanism2/P3_absence_penalty_rif.csv")[level == "secondary"]
ic(check = "Placebo: absence penalty at P90, Reading vs Math (secondary, range over waves)", file = "P3_absence_penalty_rif.csv", n = p3[, uniqueN(year)], max_abs_residual = NA,
   detail = sprintf("Math P90 %.2f to %.2f; Reading P90 %.2f to %.2f", min(p3[subject == "Math", p90]), max(p3[subject == "Math", p90]), min(p3[subject == "Reading", p90]), max(p3[subject == "Reading", p90])))
wd <- fread("Analysis/change_regressions/windows_decomposition.csv")[level == "primary" & window == "2016->2018" & stat == "mean"]
ic(check = "Reading control: pre-pandemic returns, primary 2016->2018 (mean)", file = "windows_decomposition.csv", n = nrow(wd), max_abs_residual = NA,
   detail = paste(sprintf("%s returns %+.2f", wd$subject, wd$returns), collapse = "; "))
ICT <- rbindlist(IC)
fwrite(ICT, file.path(OUT, "QA_internal_consistency.csv"), bom = TRUE)
print(xtable(ICT[, .(Check = check, File = file, N = n, `Residual / value` = ifelse(is.na(max_abs_residual), "", sprintf("%.4g", max_abs_residual)), Detail = detail)],
  caption = "Internal-consistency checks. Decomposition residual = total - composition - returns (max absolute over all rows). Top-decile shares are by construction. Subscale rows: mean of subscale means minus the overall mean (scale points). Placebo rows report the reading-control estimate. DESCRIPTIVE.",
  label = "tab:QA_internal"), file = file.path(OUT, "QA_internal_consistency.tex"), include.rownames = FALSE, size = "tiny")
options(width = 250); print(VT[, .(block, statistic, ours = round(ours, 2), official, diff = round(diff, 2), match)]); print(ICT)
