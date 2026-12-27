# Harmonized student characteristics, all waves (prim 2016/2018/2021/2023, sec 2016/2017/2019/2022/2024).
# Source: *_clean_ra.dta (read-only). Output (derived base, new file): Derived/student_characteristics.rds
# Harmonization rules (codes from the official dictionaries; "No sé" / blank / multimark / not available -> NA):
#   educ_mother / educ_father (4 levels): 1 = primary or less, 2 = secondary incomplete, 3 = secondary complete,
#       4 = higher (tertiary/university, complete or not). Prim 2016 asks only "fue a la primaria / secundaria incompleta /
#       completa / terciario-universidad", so "primary or less" is the coarsest common cut.
#   books (4 levels, not in 2016): 1 = none, 2 = 1-50, 3 = 51-100, 4 = more than 100.
#   preschool: 1 = from age 3 or earlier, 2 = from 4, 3 = from 5, 4 = did not attend.
#   computer / internet at home, own phone, female, repeated (ever), born abroad (not in prim 2016), overage (2019+ only): 0/1.
#   Own phone: prim 2021 = "can use a phone" AND "it is mine"; sec 2024 = item "own phone" in the household-goods list.
#   Sex: X and missing -> NA for female. Repeated (secondary): 1 if any cycle answered "yes"; 0 if all answered cycles "no".
suppressMessages({library(haven); library(data.table)})
root <- Sys.getenv("SYPA_ROOT", getwd())

rc <- function(x, map) { x <- as.character(as.numeric(zap_labels(x))); out <- unname(map[x]); as.numeric(out) }   # unmapped -> NA
yn12 <- c("1" = 1, "2" = 0); yn01 <- c("0" = 0, "1" = 1)
ed_a <- c("1" = 1, "2" = 1, "3" = 1, "4" = 2, "5" = 3, "6" = 4, "7" = 4, "8" = 4)          # 1-3 <=primary, 4 sec inc, 5 sec comp, 6+ higher
any_yes <- function(...) { m <- cbind(...); y <- rowSums(m == 1, na.rm = TRUE) > 0; a <- rowSums(!is.na(m)) > 0; ifelse(y, 1, ifelse(a, 0, NA)) }

SPEC <- list(
  "primary.2016" = list(sec = "seccion", f = function(d) list(
    educ_mother = rc(d$ap7, c("1" = 1, "2" = 2, "3" = 3, "4" = 4)), educ_father = rc(d$ap8, c("1" = 1, "2" = 2, "3" = 3, "4" = 4)),
    books = NA_real_, preschool = rc(d$ap11, c("1" = 1, "2" = 2, "3" = 3, "4" = 4)),
    computer = any_yes(rc(d$ap28a, yn01), rc(d$ap28b, yn01)), internet = rc(d$ap28j, yn01), phone = rc(d$ap29, yn12),
    female = rc(d$ap2, c("1" = 0, "2" = 1)), repeated = rc(d$ap12, c("1" = 0, "2" = 1, "3" = 1, "4" = 1)),
    born_abroad = NA_real_, overage = NA_real_)),
  "primary.2018" = list(sec = "claveseccion", f = function(d) list(
    educ_mother = rc(d$ap9, ed_a[1:7]), educ_father = rc(d$ap10, ed_a[1:7]),
    books = rc(d$ap8, c("1" = 1, "2" = 2, "3" = 2, "4" = 3, "5" = 4)), preschool = rc(d$ap16, c("1" = 1, "2" = 2, "3" = 3, "4" = 4)),
    computer = rc(d$ap7c, yn12), internet = rc(d$ap7a, yn12), phone = rc(d$ap27a, yn12),
    female = rc(d$ap2, c("1" = 0, "2" = 1)), repeated = rc(d$ap17, c("1" = 0, "2" = 1, "3" = 1, "4" = 1)),
    born_abroad = rc(d$ap3a, c("1" = 0, setNames(rep(1, 7), 2:8))), overage = NA_real_)),
  "primary.2021" = list(sec = "seccion", f = function(d) list(
    educ_mother = rc(d$nivel_ed_madre, ed_a), educ_father = rc(d$nivel_ed_padre, ed_a),
    books = rc(d$ap15, c("1" = 1, "2" = 2, "3" = 2, "4" = 3, "5" = 4)), preschool = rc(d$ap24, c("1" = 1, "2" = 2, "3" = 3, "4" = 4)),
    computer = rc(d$ap11d, c("1" = 0, "2" = 1, "3" = 1, "4" = 1)), internet = rc(d$ap10c, yn01),
    phone = { u <- rc(d$ap12, yn12); m <- rc(d$ap13, c("1" = 1, "2" = 0, "3" = 0)); ifelse(u == 0, 0, ifelse(u == 1, m, NA)) },
    female = rc(d$ap03, c("1" = 0, "2" = 1)), repeated = rc(d$ap25, c("1" = 0, "2" = 1, "3" = 1, "4" = 1)),
    born_abroad = rc(d$ap04a, c("1" = 0, setNames(rep(1, 10), 2:11))), overage = rc(d$sobreedad, c("0" = 0, "1" = 0, "2" = 1, "3" = 1, "4" = 1)))),
  "primary.2023" = list(sec = "seccion", f = function(d) list(
    educ_mother = rc(d$nivel_ed_madre, ed_a[1:7]), educ_father = rc(d$nivel_ed_padre, ed_a[1:7]),
    books = rc(d$ap10, c("1" = 1, "2" = 2, "3" = 2, "4" = 2, "5" = 3, "6" = 4)), preschool = rc(d$ap21, c("1" = 1, "2" = 2, "3" = 3, "4" = 4)),
    computer = rc(d$ap09i, yn12), internet = rc(d$ap09d, yn12), phone = rc(d$ap11, yn12),
    female = rc(d$ap03, c("1" = 0, "2" = 1)), repeated = rc(d$ap22, c("1" = 0, "2" = 1, "3" = 1, "4" = 1)),
    born_abroad = rc(d$ap04, c("1" = 0, setNames(rep(1, 14), 2:15))), overage = rc(d$sobreedad, c("0" = 0, "1" = 0, "2" = 1, "3" = 1, "4" = 1)))),
  "secondary.2016" = list(sec = "seccion", f = function(d) list(
    educ_mother = rc(d$ap7, c("1" = 1, "2" = 1, "3" = 2, "4" = 3, "5" = 4, "6" = 4)), educ_father = rc(d$ap8, c("1" = 1, "2" = 1, "3" = 2, "4" = 3, "5" = 4, "6" = 4)),
    books = NA_real_, preschool = rc(d$ap14, c("1" = 1, "2" = 2, "3" = 3, "4" = 4)),
    computer = any_yes(rc(d$ap40a, yn01), rc(d$ap40b, yn01)), internet = rc(d$ap40j, yn01), phone = rc(d$ap41, yn12),
    female = rc(d$ap2, c("1" = 0, "2" = 1)),
    repeated = any_yes(rc(d$ap15, c("1" = 0, "2" = 1, "3" = 1, "4" = 1)), rc(d$ap16, c("1" = 0, "2" = 1, "3" = 1, "4" = 1))),
    born_abroad = rc(d$ap3a, c("1" = 0, setNames(rep(1, 9), 2:10))), overage = NA_real_)),
  "secondary.2017" = list(sec = "claveseccion", f = function(d) list(
    educ_mother = rc(d$ap10, ed_a[1:7]), educ_father = rc(d$ap11, ed_a[1:7]),
    books = rc(d$ap9, c("1" = 1, "2" = 2, "3" = 2, "4" = 3, "5" = 4)), preschool = rc(d$ap19, c("1" = 1, "2" = 2, "3" = 3, "4" = 4)),
    computer = rc(d$ap8b, yn12), internet = rc(d$ap7d, yn12), phone = rc(d$ap46a, yn12),
    female = rc(d$ap2, c("1" = 0, "2" = 1)),
    repeated = any_yes(rc(d$ap20, c("1" = 0, "2" = 1, "3" = 1, "4" = 1)), rc(d$ap21, c("1" = 0, "2" = 1, "3" = 1, "4" = 1))),
    born_abroad = rc(d$ap3a, c("1" = 0, setNames(rep(1, 7), 2:8))), overage = NA_real_)),
  "secondary.2019" = list(sec = "claveseccion", f = function(d) list(
    educ_mother = rc(d$ap16, c("1" = 1, "2" = 1, "3" = 2, "4" = 3, "5" = 4, "6" = 4, "7" = 4)), educ_father = rc(d$ap17, c("1" = 1, "2" = 1, "3" = 2, "4" = 3, "5" = 4, "6" = 4, "7" = 4)),
    books = rc(d$ap15, c("1" = 1, "2" = 2, "3" = 3, "4" = 4)), preschool = rc(d$ap24, c("1" = 1, "2" = 2, "3" = 3, "4" = 4)),
    computer = rc(d$ap11_06, c("1" = 0, "2" = 1, "3" = 1, "4" = 1)), internet = rc(d$ap11_08, yn12), phone = rc(d$ap12, yn12),
    female = rc(d$ap02, c("1" = 0, "2" = 1)),
    repeated = any_yes(rc(d$ap25_01, c("1" = 0, "2" = 1, "3" = 1)), rc(d$ap25_02, c("1" = 0, "2" = 1, "3" = 1)), rc(d$ap25_03, c("1" = 0, "2" = 1, "3" = 1))),
    born_abroad = rc(d$ap03, c("1" = 0, setNames(rep(1, 14), 2:15))), overage = rc(d$sobreedad, c("0" = 0, "1" = 0, "2" = 1, "3" = 1, "4" = 1)))),
  "secondary.2022" = list(sec = "idseccion", f = function(d) list(
    educ_mother = rc(d$nivel_ed_madre, ed_a[1:7]), educ_father = rc(d$nivel_ed_padre, ed_a[1:7]),
    books = rc(d$ap15, c("1" = 1, "2" = 2, "3" = 2, "4" = 2, "5" = 3, "6" = 4)), preschool = rc(d$ap24, c("1" = 1, "2" = 2, "3" = 3, "4" = 4)),
    computer = rc(d$ap12g, yn12), internet = rc(d$ap12k, yn12), phone = rc(d$ap13, yn12),
    female = rc(d$ap03, c("1" = 0, "2" = 1)),
    repeated = any_yes(rc(d$ap25a, c("1" = 0, "2" = 1, "3" = 1, "4" = 1)), rc(d$ap25b, c("1" = 0, "2" = 1, "3" = 1, "4" = 1)), rc(d$ap25c, c("1" = 0, "2" = 1, "3" = 1, "4" = 1))),
    born_abroad = rc(d$ap04, c("1" = 0, setNames(rep(1, 13), 2:14))), overage = rc(d$sobreedad, c("0" = 0, "1" = 0, "2" = 1, "3" = 1, "4" = 1)))),
  "secondary.2024" = list(sec = "idseccion", f = function(d) list(
    educ_mother = rc(d$nivel_ed_madre, ed_a[1:7]), educ_father = rc(d$nivel_ed_padre, ed_a[1:7]),
    books = rc(d$ap19, c("1" = 1, "2" = 2, "3" = 2, "4" = 2, "5" = 3, "6" = 4)), preschool = rc(d$ap24, c("1" = 1, "2" = 2, "3" = 3, "4" = 4)),
    computer = rc(d$ap16g, yn12), internet = rc(d$ap16k, yn12), phone = rc(d$ap16f, yn12),
    female = rc(d$ap03, c("1" = 0, "2" = 1)),
    repeated = any_yes(rc(d$ap25a, c("1" = 0, "2" = 1, "3" = 1)), rc(d$ap25b, c("1" = 0, "2" = 1, "3" = 1)), rc(d$ap25c, c("1" = 0, "2" = 1, "3" = 1))),
    born_abroad = rc(d$ap04, c("1" = 0, setNames(rep(1, 14), 2:15))), overage = rc(d$sobreedad, c("0" = 0, "1" = 0, "2" = 1, "3" = 1, "4" = 1)))))

CHARS <- c("educ_mother", "educ_father", "books", "preschool", "computer", "internet", "phone", "female", "repeated", "born_abroad", "overage")

build_wave <- function(key) {
  p <- strsplit(key, ".", fixed = TRUE)[[1]]; folder <- c(primary = "Primaria", secondary = "Secundaria")[[p[1]]]
  f <- file.path(root, folder, sprintf("Base_%s_%s_clean_ra.dta", tolower(folder), p[2]))
  d <- as.data.frame(read_dta(f)); names(d) <- tolower(names(d))
  ch <- SPEC[[key]]$f(d); ch <- lapply(ch, function(v) if (length(v) == 1) rep(v, nrow(d)) else v)
  num <- function(v) as.numeric(zap_labels(v))
  out <- data.table(level = p[1], year = as.integer(p[2]), school = format(num(d$id1), scientific = FALSE, trim = TRUE),
                    section = trimws(as.character(d[[SPEC[[key]]$sec]])), province = as.character(as_factor(d$provincia)),
                    sector3 = num(d$sector3), rural = num(d$rural), score_l = num(d$lpuntaje), score_m = num(d$mpuntaje),
                    w_l = num(d$lpondera), w_m = num(d$mpondera), ponder = num(d$ponder), nse = num(d$nse_puntaje))
  out[, names(ch) := ch]
  out[, classroom := paste(school, section, sep = "_")]
  # NSE percentile within year (ponder-weighted, subject-weight fallback; students with a Reading or Math score; mid-rank)
  out[, wn := fifelse(is.na(ponder) | ponder <= 0, fifelse(!is.na(w_l), w_l, w_m), ponder)]
  k <- out[, (!is.na(score_l) | !is.na(score_m)) & !is.na(nse) & !is.na(wn)]
  v <- sort(unique(out$nse[k])); W <- as.numeric(rowsum(out$wn[k], match(out$nse[k], v)))
  out[, nse_pct := (100 * (cumsum(W) - W / 2) / sum(W))[match(nse, v)]]
  out[!k, nse_pct := NA]
  out[, nse_quartile := pmin(ceiling(nse_pct / 25), 4)]
  # z-score of each subject within year (weighted by the subject weight)
  for (s in c("l", "m")) { sc <- paste0("score_", s); ww <- paste0("w_", s)
    ok <- out[[sc]] > -Inf & !is.na(out[[sc]]) & !is.na(out[[ww]]) & out[[ww]] > 0
    mu <- sum(out[[ww]][ok] * out[[sc]][ok]) / sum(out[[ww]][ok]); sdv <- sqrt(sum(out[[ww]][ok] * (out[[sc]][ok] - mu)^2) / sum(out[[ww]][ok]))
    out[, (paste0("z_", s)) := fifelse(ok, (get(sc) - mu) / sdv, NA_real_)] }
  out[, wn := NULL]
  out
}

build_all <- function() rbindlist(lapply(names(SPEC), build_wave), use.names = TRUE)

if (sys.nframe() == 0) {
  x <- build_all()
  dir.create(file.path(root, "Derived"), showWarnings = FALSE)
  saveRDS(x, file.path(root, "Derived", "student_characteristics.rds"))
  cat("rows", nrow(x), "\n"); print(x[, lapply(.SD, function(v) round(100 * mean(!is.na(v)), 1)), by = .(level, year), .SDcols = CHARS])
}
