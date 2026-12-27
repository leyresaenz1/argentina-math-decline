# =============================================================================
# PISA Part 1 — cross-country trajectory of the score distribution. DESCRIPTIVE.
# EXTERNAL VALIDATION of the Aprender trend (PISA = 15-year-olds in school,
# sampled; Aprender = last year of secondary, census). 2026-11-11.
# Cycles 2006, 2009, 2012, 2018, 2022 (Argentina absent 2003; 2015 = CABA only
# (CNTRYID 974) + paper->computer change: excluded).
# Countries: Argentina; LatAm group (BRA, CHL, COL, MEX, PER, URY; average over the fixed set present in all\n# five cycles = without Peru, absent in 2006); OECD
# average = simple mean over a FIXED set: 2022 OECD members with data in all
# five cycles (CHL, COL, MEX also belong to the LatAm group).
# Statistics: mean, P10, P50, P90 of Math and Reading, and their difference
# (Math - Reading, same students and weights); means by ESCS quartile (within
# country-cycle, final-weight cut-offs).
# Method: each statistic with each plausible value (5 PVs 2006-2012, 10 PVs
# 2018-2022), averaged; sampling variance from the 80 BRR-Fay replicate
# weights (k = 0.5: V = sum((theta_r - theta)^2) / 20) averaged over PVs, plus
# (1 + 1/M) x between-PV variance. Group averages: SE = sqrt(sum SE^2) / N.
# Link errors between cycles are NOT added -> SEs of changes are understated.
# =============================================================================
setwd(Sys.getenv("SYPA_ROOT", getwd()))
suppressPackageStartupMessages({ library(haven); library(data.table); library(xtable) })
OUT <- "Analysis/pisa"
files <- c(`2006` = "PISA/PISA2006/PISA2006/int_stu06_dec07.dta", `2009` = "PISA/PISA2009/PISA2009/int_stu09_jan27.dta",
           `2012` = "PISA/PISA2012/PISA2012/stu/stu.dta", `2018` = "PISA/PISA2018/PISA2018_students.dta",
           `2022` = "PISA/PISA2022/cy08msp_stu_qqq.dta")
LATAM <- c("BRA", "CHL", "COL", "MEX", "PER", "URY")

# OECD members in 2022
o22 <- as.data.table(read_dta(files[["2022"]], col_select = c("CNT", "OECD")))
OECD22 <- unique(as.character(o22$CNT[as.numeric(o22$OECD) == 1])); rm(o22)
KEEP <- unique(c("ARG", LATAM, OECD22))

wq_cols <- function(y, W, p) {             # weighted quantile of y for each weight column
  o <- order(y); y <- y[o]; W <- W[o, , drop = FALSE]
  cs <- apply(W, 2, cumsum); tot <- cs[nrow(cs), ]
  vapply(seq_len(ncol(W)), function(j) y[which(cs[, j] >= p * tot[j])[1]], numeric(1))
}
stats_pv <- function(y, W, q) {            # returns matrix (stats x 81 weights)
  rn <- c("mean", "p10", "p50", "p90", paste0("escs_q", 1:4))
  ok <- !is.na(y)
  if (sum(ok) < 30) return(matrix(NA_real_, length(rn), ncol(W), dimnames = list(rn, NULL)))  # subject not reported
  y <- y[ok]; W <- W[ok, , drop = FALSE]; qq <- q[ok]
  mean <- colSums(W * y) / colSums(W)
  qs <- rbind(p10 = wq_cols(y, W, 0.10), p50 = wq_cols(y, W, 0.50), p90 = wq_cols(y, W, 0.90))
  gm <- matrix(NA_real_, 4, ncol(W), dimnames = list(paste0("escs_q", 1:4), NULL))
  k <- !is.na(qq)
  if (any(k)) {
    g <- rowsum(W[k, , drop = FALSE] * y[k], qq[k]) / rowsum(W[k, , drop = FALSE], qq[k])
    gm[paste0("escs_q", rownames(g)), ] <- g
  }
  rbind(mean = mean, qs, gm)
}
combine <- function(lst) {                 # lst: list over PVs of (stats x 81) matrices
  th0 <- sapply(lst, function(m) m[, 1]); M <- length(lst)
  U <- rowMeans(sapply(lst, function(m) rowSums((m[, -1] - m[, 1])^2) / 20))
  Bv <- apply(th0, 1, var)
  data.table(stat = rownames(lst[[1]]), est = rowMeans(th0), se = sqrt(U + (1 + 1 / M) * Bv))
}

res <- list()
for (cy in names(files)) {
  f <- files[[cy]]; nm <- names(read_dta(f, n_max = 0)); l <- tolower(nm)
  pick <- function(re) nm[grepl(re, l)]
  cols <- c(pick("^cnt$"), pick("^escs$"), pick("^w_fstuwt$"), pick("^w_fst(r|urwt)[0-9]+$"),
            pick("^pv[0-9]+math$"), pick("^pv[0-9]+read$"))
  d <- as.data.table(zap_labels(read_dta(f, col_select = all_of(cols))))
  setnames(d, tolower(names(d)))
  d[, cnt := as.character(cnt)]
  d <- d[cnt %in% KEEP]
  repc <- grep("^w_fst(r|urwt)[0-9]+$", names(d), value = TRUE)
  repc <- repc[order(as.integer(sub("\\D+", "", repc)))]
  stopifnot(length(repc) == 80)
  pvm <- grep("^pv[0-9]+math$", names(d), value = TRUE); pvr <- grep("^pv[0-9]+read$", names(d), value = TRUE)
  for (cc in unique(d$cnt)) {
    s <- d[cnt == cc]
    W <- as.matrix(s[, c("w_fstuwt", repc), with = FALSE])
    e <- as.numeric(s$escs); e[e > 900] <- NA
    cut <- if (sum(!is.na(e)) > 100) { o <- order(e); ee <- e[o]; ww <- s$w_fstuwt[o]; okk <- !is.na(ee)
      cw <- cumsum(ww[okk]) / sum(ww[okk]); ee <- ee[okk]
      c(ee[which(cw >= .25)[1]], ee[which(cw >= .5)[1]], ee[which(cw >= .75)[1]]) } else NULL
    q <- if (is.null(cut)) rep(NA_integer_, nrow(s)) else findInterval(e, cut, left.open = TRUE) + 1L
    lm_ <- lapply(pvm, function(v) stats_pv(as.numeric(s[[v]]), W, q))
    lr_ <- lapply(pvr, function(v) stats_pv(as.numeric(s[[v]]), W, q))
    if (all(is.na(unlist(lr_)))) lr_ <- NULL
    if (all(is.na(unlist(lm_)))) next
    m <- combine(lm_)[, subject := "Math"]
    out <- list(m)
    if (!is.null(lr_)) {
      out[[2]] <- combine(lr_)[, subject := "Reading"]
      out[[3]] <- combine(Map(function(a, b) a - b, lm_, lr_))[, subject := "Gap (Math - Reading)"]
    }
    res[[paste(cy, cc)]] <- rbindlist(out)[, `:=`(cycle = as.integer(cy), country = cc, n_students = nrow(s), n_pv = length(pvm))]
  }
  cat(cy, "done:", uniqueN(d$cnt), "countries\n"); rm(d); gc(verbose = FALSE)
}
R <- rbindlist(res)

# fixed OECD set: 2022 members with an estimate in all five cycles, per subject
full <- R[stat == "mean" & !is.na(est), .(n = uniqueN(cycle)), by = .(country, subject)][n == 5]
oset <- full[country %in% OECD22]
grp <- function(set_dt, name) {
  x <- merge(R, set_dt[, .(country, subject)], by = c("country", "subject"))
  x[, .(est = mean(est), se = sqrt(sum(se^2)) / .N, n_countries = .N), by = .(cycle, subject, stat)][, country := name]
}
# LatAm average = fixed set of the LatAm group present in all five cycles (Peru did not take part in 2006 -> excluded
# from the average, kept country by country)
lset <- full[country %in% LATAM]
G <- rbind(grp(oset, "OECD average"), grp(lset, "LatAm average"))
fwrite(lset[, .(country, subject)], file.path(OUT, "pisa_latam_fixed_set.csv"), bom = TRUE)
R[, group := fifelse(country == "ARG", "Argentina", fifelse(country %in% LATAM, "LatAm country", "OECD country"))]
ALL <- rbind(R, G[, `:=`(group = country, n_students = NA_integer_, n_pv = NA_integer_)], fill = TRUE)
ALL[, label := "DESCRIPTIVE (external validation; PISA = 15-year-olds in school)"]
fwrite(ALL, file.path(OUT, "pisa_trajectory.csv"), bom = TRUE)
fwrite(oset[, .(country, subject)], file.path(OUT, "pisa_oecd_fixed_set.csv"), bom = TRUE)

# tramo-by-tramo changes (Argentina, LatAm, OECD)
key <- ALL[country %in% c("ARG", "LatAm average", "OECD average")]
setorder(key, country, subject, stat, cycle)
TR <- key[, .(from = shift(cycle), to = cycle, change = est - shift(est), se_change = sqrt(se^2 + shift(se)^2)), by = .(country, subject, stat)][!is.na(from)]
TR[, note := "SE excludes PISA link error (understated)"]
fwrite(TR, file.path(OUT, "pisa_changes_by_tramo.csv"), bom = TRUE)

# Q4-SES regional ranking (Argentina among the 7 LatAm countries)
Q4 <- R[stat == "escs_q4" & country %in% c("ARG", LATAM)]
Q4 <- Q4[!is.na(est)]
Q4[, `:=`(rank_in_latam7 = frank(-est), n_ranked = .N), by = .(cycle, subject)]   # 2006: 6 countries (no Peru)
fwrite(Q4, file.path(OUT, "pisa_q4_ses_latam_ranking.csv"), bom = TRUE)

f1 <- function(v) formatC(v, format = "f", digits = 1)
tt <- key[stat %in% c("mean", "p10", "p50", "p90")][, cell := paste0(f1(est), " (", f1(se), ")")]
tt <- dcast(tt, country + subject + stat ~ cycle, value.var = "cell")
print(xtable(tt, caption = "PISA mean and percentiles by cycle (score points; SE in parentheses: PVs + 80 BRR-Fay replicates; group averages assume independence). Argentina vs LatAm average (fixed set BRA, CHL, COL, MEX, URY; Peru absent in 2006) vs OECD average (fixed set of 2022 members present in all five cycles). Gap = Math - Reading for the same students. 2015 excluded (Argentina: CABA only). DESCRIPTIVE.",
             label = "tab:pisa_trajectory"), file = file.path(OUT, "pisa_trajectory.tex"), include.rownames = FALSE, size = "tiny")
tq <- dcast(Q4[, cell := paste0(f1(est), " [", rank_in_latam7, "]")], country + subject ~ cycle, value.var = "cell")
print(xtable(tq, caption = "PISA mean score of the top ESCS quartile (Q4, within country-cycle) and its rank among the seven Latin American countries [1 = highest]. DESCRIPTIVE.",
             label = "tab:pisa_q4"), file = file.path(OUT, "pisa_q4_ses_latam_ranking.tex"), include.rownames = FALSE, size = "scriptsize")
print(TR[country == "ARG" & stat %in% c("mean", "p10", "p90"), .(subject, stat, from, to, change = round(change, 1), se = round(se_change, 1))], nrows = 100)
print(key[stat == "p90", .(country, subject, cycle, est = round(est, 1))][order(subject, country, cycle)], nrows = 100)
print(Q4[, .(country, subject, cycle, est = round(est, 1), rank_in_latam7)][order(subject, cycle, rank_in_latam7)], nrows = 100)
cat("OECD fixed set sizes:\n"); print(oset[, .N, by = subject])
