# =============================================================================
# Change regressions — "what changed, and for whom". DESCRIPTIVE.
# Individual level, repeated cross-sections. 2026-11-11.
#
# Scores, two scales (judgment call, see NOTE):
#  * ABSOLUTE: z vs the national 2016 distribution of the same level x subject
#    (needed to decompose the actual fall; primary 2025 flagged, scale unverified)
#  * RELATIVE: z within wave (mean 0, SD 1; the instruction) -> the change in
#    the mean is 0 by construction; informative for gradients and quantiles.
# Characteristics (Derived/student_characteristics.rds harmonization, plus):
#   absent15 = >= 15/16 absences this year (>= 18 in 2016; categories differ,
#   FLAGGED; not asked in prim 2018 / 2025). Student work: NOT comparable
#   across waves -> excluded. Overage: sec 2019+, prim 2021+ only.
#   2025 harmonized here from the CSV (computer item = "only for you": FLAGGED).
#   Missing values -> explicit "miss" category (full tested population kept).
# Models: weighted OLS (subject weight) per wave; RIF regressions at P10/P50/
#   P90 (Firpo-Fortin-Lemieux; weighted kernel density at the quantile).
# Oaxaca-Blinder, twofold, pre-period coefficients as reference:
#   composition = (xbar1 - xbar0)' b0 ; returns = xbar1' (b1 - b0) (incl. intercept)
# =============================================================================
setwd(Sys.getenv("SYPA_ROOT", getwd()))
suppressPackageStartupMessages({ library(data.table); library(haven); library(xtable) })
OUT <- "Analysis/change_regressions"

x <- readRDS("Derived/student_characteristics.rds")
x[, rowid := seq_len(.N), by = .(level, year)]
# Secondary 2019 home internet (ap11_08): data say 14.8% "Sí" (code 1) vs 79.1% code 2, against 79% (2017) and 89%
# (2022) and 86% with >= 1 computer in 2019 -> codes almost surely inverted vs the dictionary. FLAGGED; flipped here.
x[level == "secondary" & year == 2019 & !is.na(internet), internet := 1 - internet]

# ---- absences from the clean bases (same row order as the rds) -------------
absmap <- list(
  "primary.2016" = list(v = "ap13", one = c(3, 4)), "primary.2021" = list(v = "ap30", one = c(5, 6)),
  "primary.2023" = list(v = "ap23", one = c(5, 6)), "secondary.2016" = list(v = "ap19", one = c(3, 4)),
  "secondary.2017" = list(v = "ausentismo", one = c(2, 3)), "secondary.2019" = list(v = "ap26", one = c(4, 5)),
  "secondary.2022" = list(v = "ap26", one = c(5, 6)), "secondary.2024" = list(v = "ap27", one = c(4, 5, 6)))
x[, absent15 := NA_real_]
for (k in names(absmap)) {
  p <- strsplit(k, ".", fixed = TRUE)[[1]]; fo <- if (p[1] == "primary") "Primaria" else "Secundaria"
  f <- sprintf("%s/Base_%s_%s_clean_ra.dta", fo, tolower(fo), p[2])
  a <- as.numeric(zap_labels(read_dta(f, col_select = any_of(absmap[[k]]$v))[[1]]))
  stopifnot(length(a) == x[level == p[1] & year == as.integer(p[2]), .N])
  vals <- ifelse(a %in% absmap[[k]]$one, 1, ifelse(a > 0, 0, NA))
  x[level == p[1] & year == as.integer(p[2]), absent15 := vals[rowid]]
}

# ---- 2025 primary from the CSV --------------------------------------------
c25 <- fread("2025/Aprender_2025_Estudiantes_6grado_Primaria_Censal.csv", sep = ";", dec = ",",
             select = c("lpuntaje", "mpuntaje", "ponderL", "ponderM", "ap03", "ap04", "ap06", "ap07", "ap21c", "ap21f",
                        "ap24", "Nivel_Ed_Madre", "Nivel_Ed_Padre", "sobreedad"))
ed_a <- c(1, 1, 1, 2, 3, 4, 4); m <- function(v, map) unname(map[as.character(v)])
p25 <- c25[, .(level = "primary", year = 2025L, score_l = as.numeric(lpuntaje), score_m = as.numeric(mpuntaje),
               w_l = as.numeric(ponderL), w_m = as.numeric(ponderM),
               educ_mother = ed_a[Nivel_Ed_Madre], educ_father = ed_a[Nivel_Ed_Padre],
               books = m(ap24, c("1" = 1, "2" = 2, "3" = 2, "4" = 3, "5" = 4)), preschool = m(ap06, c("1" = 1, "2" = 2, "3" = 3, "4" = 4)),
               computer = m(ap21c, c("1" = 1, "2" = 0)), internet = m(ap21f, c("1" = 1, "2" = 0)),
               female = m(ap03, c("1" = 0, "2" = 1)), repeated = m(ap07, c("1" = 0, "2" = 1, "3" = 1)),
               born_abroad = fifelse(ap04 == 1, 0, fifelse(ap04 %in% 2:9, 1, NA_real_)),
               overage = m(sobreedad, c("0" = 0, "1" = 0, "2" = 1, "3" = 1, "4" = 1)), absent15 = NA_real_)]
x <- rbind(x[, names(p25), with = FALSE], p25)

# ---- long by subject; absolute and relative z -----------------------------
CH <- c("educ_mother", "educ_father", "books", "preschool", "computer", "internet", "female", "repeated", "born_abroad", "overage", "absent15")
lg <- rbind(x[, c(list(subject = "Math", score = score_m, w = w_m), .SD), .SDcols = c("level", "year", CH)],
            x[, c(list(subject = "Reading", score = score_l, w = w_l), .SD), .SDcols = c("level", "year", CH)])
lg <- lg[!is.na(score) & !is.na(w) & w > 0]
wm <- function(v, w) sum(w * v) / sum(w); wsd <- function(v, w) sqrt(wm((v - wm(v, w))^2, w))
b16 <- lg[year == 2016, .(mu = wm(score, w), sdv = wsd(score, w)), by = .(level, subject)]
lg <- merge(lg, b16, by = c("level", "subject"))
lg[, z_abs := (score - mu) / sdv]
lg[, z_rel := (score - wm(score, w)) / wsd(score, w), by = .(level, year, subject)]
for (v in CH) lg[, (v) := factor(fifelse(is.na(get(v)), "miss", as.character(get(v))))]
lg[, `:=`(mu = NULL, sdv = NULL)]

# ---- (a) composition -------------------------------------------------------
lg[, top := { o <- order(z_rel); cw <- cumsum(w[o]) / sum(w); z_rel >= z_rel[o][which(cw >= 0.75)[1]] }, by = .(level, year, subject)]
comp <-rbindlist(lapply(CH, function(v) {
  d <- lg[subject == "Math"]
  rbind(d[, .(group = "All", category = levels(d[[v]]), share = sapply(levels(d[[v]]), function(l) wm(get(v) == l, w))), by = .(level, year)],
        d[, .(category = levels(d[[v]]), share = sapply(levels(d[[v]]), function(l) wm(get(v) == l, w))), by = .(level, year, group = fifelse(top, "Top quartile (Math)", "Rest (Math)"))])[, characteristic := v]
}))
comp[, comparable_flag := fcase(characteristic == "books" & year == 2016, "not asked in 2016",
                                characteristic == "absent15", "absence categories differ by wave (cut 15/16; 18 in 2016)",
                                characteristic == "overage" & ((level == "secondary" & year < 2019) | (level == "primary" & year < 2021)), "not available",
                                characteristic == "computer" & year == 2025, "2025 item = computer only for you",
                                characteristic == "internet" & level == "secondary" & year == 2019, "codes inverted vs dictionary; flipped",
                                characteristic == "books" & level == "primary" & year == 2021, "2021 adds 'No sé' (16.8%) -> lower shares; not comparable",
                                characteristic == "born_abroad" & level == "primary" & year == 2016, "not asked",
                                default = "")]
fwrite(comp, file.path(OUT, "composition_shares.csv"), bom = TRUE)

# ---- model helpers ---------------------------------------------------------
spec <- list(secondary = CH, primary = setdiff(CH, c("overage", "absent15")))
mm <- function(d, vars) {
  f <- as.formula(paste("~", paste(vars, collapse = " + ")))
  model.matrix(f, d)
}
rif <- function(y, w, tau) {
  q <- { o <- order(y); cw <- cumsum(w[o]) / sum(w); y[o][which(cw >= tau)[1]] }
  dens <- density(y, weights = w / sum(w), n = 1024)
  fq <- approx(dens$x, dens$y, xout = q)$y
  q + (tau - as.numeric(y <= q)) / fq
}
fit <- function(d, vars, yv) {
  X <- mm(d, vars); b <- lm.wfit(X, yv, d$w)$coefficients
  list(b = b, xbar = colSums(X * d$w) / sum(d$w))
}

# ---- (b1) returns over time (every wave; available characteristics) -------
R <- list()
for (lv in names(spec)) for (yy in sort(unique(lg[level == lv, year]))) for (sj in c("Math", "Reading")) {
  d <- lg[level == lv & year == yy & subject == sj]
  vars <- spec[[lv]][sapply(spec[[lv]], function(v) uniqueN(d[[v]]) > 1)]
  for (st in c("mean", "p10", "p50", "p90")) for (sc in c("z_rel", "z_abs")) {
    y <- if (st == "mean") d[[sc]] else rif(d[[sc]], d$w, c(p10 = .1, p50 = .5, p90 = .9)[[st]])
    f <- fit(d, vars, y)
    R[[length(R) + 1]] <- data.table(level = lv, year = yy, subject = sj, stat = st, scale = sc, term = names(f$b), beta = unname(f$b))
  }
}
R <- rbindlist(R)
R[, flag := fifelse(level == "primary" & year == 2025 & scale == "z_abs", "2025 absolute scale unverified", "")]
fwrite(R, file.path(OUT, "returns_over_time.csv"), bom = TRUE)

# ---- (b2-b3) Oaxaca, mean and quantiles ------------------------------------
pairs <- list(secondary = list(c(2019, 2022), c(2019, 2024)), primary = list(c(2018, 2021), c(2018, 2023), c(2018, 2025)))
O <- list()
for (lv in names(pairs)) for (pp in pairs[[lv]]) for (sj in c("Math", "Reading")) for (sc in c("z_abs", "z_rel")) for (st in c("mean", "p10", "p50", "p90")) {
  d0 <- lg[level == lv & year == pp[1] & subject == sj]; d1 <- lg[level == lv & year == pp[2] & subject == sj]
  vars <- spec[[lv]]
  common <- function(d) { for (v in vars) d[[v]] <- factor(as.character(d[[v]]), levels = union(levels(d0[[v]]), levels(d1[[v]]))); d }
  d0 <- common(d0); d1 <- common(d1)
  y0 <- if (st == "mean") d0[[sc]] else rif(d0[[sc]], d0$w, c(p10 = .1, p50 = .5, p90 = .9)[[st]])
  y1 <- if (st == "mean") d1[[sc]] else rif(d1[[sc]], d1$w, c(p10 = .1, p50 = .5, p90 = .9)[[st]])
  f0 <- fit(d0, vars, y0); f1 <- fit(d1, vars, y1)
  b0 <- f0$b; b1 <- f1$b; b0[is.na(b0)] <- 0; b1[is.na(b1)] <- 0
  total <- sum(f1$xbar * b1) - sum(f0$xbar * b0)
  compo <- sum((f1$xbar - f0$xbar) * b0)
  O[[length(O) + 1]] <- data.table(level = lv, period = paste0(pp[1], "->", pp[2]), subject = sj, scale = sc, stat = st,
                                   total_change = total, composition = compo, returns = total - compo,
                                   share_returns = (total - compo) / total)
}
O <- rbindlist(O)
gapO <- dcast(O, level + period + scale + stat ~ subject, value.var = c("total_change", "composition", "returns"))
gapO <- gapO[, .(level, period, scale, stat, subject = "Gap (Math - Reading)", total_change = total_change_Math - total_change_Reading,
                 composition = composition_Math - composition_Reading, returns = returns_Math - returns_Reading, share_returns = NA_real_)]
O <- rbind(O, gapO)
O[, flag := fifelse(grepl("2025", period) & scale == "z_abs", "2025 absolute scale unverified", "")]
O[scale == "z_rel" & stat == "mean", flag := "relative scale: total = 0 by construction"]
O[, label := "DESCRIPTIVE"]
fwrite(O, file.path(OUT, "oaxaca_decomposition.csv"), bom = TRUE)

# ---- same-background groups: quantiles by mother's education ---------------
G <- lg[educ_mother %in% c("1", "4"), {
  qf <- function(p) { o <- order(z_abs); cw <- cumsum(w[o]) / sum(w); z_abs[o][which(cw >= p)[1]] }
  .(p10 = qf(.1), p50 = qf(.5), p90 = qf(.9), mean = wm(z_abs, w), n = .N)
}, by = .(level, year, subject, group = fifelse(educ_mother == "4", "Mother higher education", "Mother primary or less"))]
fwrite(G, file.path(OUT, "same_background_quantiles.csv"), bom = TRUE)

# ---- tex -------------------------------------------------------------------
f3 <- function(v) formatC(v, format = "f", digits = 3)
tO <- O[scale == "z_abs"][, cell := paste0(f3(total_change), " = ", f3(composition), " + ", f3(returns))]
tO <- dcast(tO, level + period + subject ~ stat, value.var = "cell")
print(xtable(tO, caption = "Oaxaca-Blinder: change in score (SD of the national 2016 distribution) = composition + returns, at the mean and at P10/P50/P90 (RIF regressions); pre-period coefficients as reference. DESCRIPTIVE. Primary 2025 absolute scale unverified. Relative-scale results in the CSV.",
             label = "tab:oaxaca"), file = file.path(OUT, "oaxaca_decomposition.tex"), include.rownames = FALSE, size = "tiny")
keyterms <- c("educ_mother4", "educ_father4", "books4", "preschool4", "repeated1", "overage1", "absent151", "computer1", "internet1", "female1")
tR <- R[stat == "mean" & scale == "z_rel" & term %in% keyterms][, cell := f3(beta)]
tR <- dcast(tR, level + subject + term ~ year, value.var = "cell")
print(xtable(tR, caption = "Returns over time: coefficient of each characteristic on the within-wave standardized score (weighted OLS, one regression per wave; reference categories: parent primary or less, no books, preschool from age 3, 0 for binaries; missing coded as its own category). DESCRIPTIVE.",
             label = "tab:returns"), file = file.path(OUT, "returns_over_time.tex"), include.rownames = FALSE, size = "tiny")
print(O[scale == "z_abs", .(level, period, subject, stat, total = round(total_change, 3), comp = round(composition, 3), ret = round(returns, 3))], nrows = 200)
print(G[order(level, subject, group, year)][, .(level, subject, group, year, p10 = round(p10, 2), p50 = round(p50, 2), p90 = round(p90, 2))], nrows = 200)
