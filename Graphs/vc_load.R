# Loader for the classroom variance decomposition (G22/G23). Reads *_clean_ra.dta (read-only).
# Classroom key = school (id1) x section. Section variable by wave:
#   global code in prim 2016/2018, sec 2016/2017/2019; school-local number in prim 2021/2023, sec 2022/2024.
# The school x section key is correct in both cases.
suppressMessages({library(haven); library(data.table)})
source(file.path(Sys.getenv("SYPA_ROOT", getwd()), "Graphs/vc_nested.R"))

root <- Sys.getenv("SYPA_ROOT", getwd())
VC_WAVES <- list(primary = c(2016, 2018, 2021, 2023), secondary = c(2016, 2017, 2019, 2022, 2024))
SECVAR <- c("primary.2016" = "seccion", "primary.2018" = "claveseccion", "primary.2021" = "seccion", "primary.2023" = "seccion",
            "secondary.2016" = "seccion", "secondary.2017" = "claveseccion", "secondary.2019" = "claveseccion",
            "secondary.2022" = "idseccion", "secondary.2024" = "idseccion")

load_vc <- function(level, year, subject) {
  folder <- c(primary = "Primaria", secondary = "Secundaria")[[level]]
  f <- file.path(root, folder, sprintf("Base_%s_%d_clean_ra.dta", tolower(folder), year))
  sv <- SECVAR[[paste(level, year, sep = ".")]]
  cols <- c("id1", sv, paste0(subject, "puntaje"), paste0(subject, "pondera"), "provincia", "sector3")
  d <- as.data.table(read_dta(f, col_select = all_of(cols)))[, ..cols]
  setnames(d, c("id1", "sec", "y", "w", "prov", "sector"))
  d[, `:=`(y = as.numeric(y), w = as.numeric(w), prov = as.character(as_factor(prov)), sector = as.numeric(zap_labels(sector)),
           school = format(as.numeric(id1), scientific = FALSE, trim = TRUE), sec = trimws(as.character(sec)))]
  d[, class := paste(school, sec, sep = "_")]
  n_score <- d[!is.na(y) & !is.na(w) & w > 0, .N]
  d <- d[!is.na(y) & !is.na(w) & w > 0 & !is.na(prov) & prov != "" & !is.na(sector) & !is.na(sec) & sec != ""]
  attr(d, "excluded") <- n_score - nrow(d); attr(d, "n_score") <- n_score
  d
}

# Primary 2025 (CSV; separate case): sector3 = Aprender sector + RA 2024 primary subsidy flag (same rule as SYPA.do);
# province = jurisdiction code; classroom = ID x idseccion.
load_vc_2025 <- function(subject) {
  cols <- c("ID", "idseccion", paste0(subject, "puntaje"), paste0("ponder", toupper(subject)), "jurisdiccion", "sector")
  d <- fread(file.path(root, "2025/Aprender_2025_Estudiantes_6grado_Primaria_Censal.csv"), sep = ";", select = cols, colClasses = "character")[, ..cols]
  setnames(d, c("school", "sec", "y", "w", "prov", "sector_ap"))
  num <- function(x) suppressWarnings(as.numeric(gsub(",", ".", x, fixed = TRUE)))
  ra <- as.data.table(read_dta(file.path(root, "RA/RA2024_clean.dta"), col_select = c("id1", "subv_prim")))
  ra[, school := format(as.numeric(id1), scientific = FALSE, trim = TRUE)]
  d[, `:=`(y = num(y), w = num(w), school = format(as.numeric(school), scientific = FALSE, trim = TRUE), sec = trimws(sec))]
  d <- merge(d, ra[, .(school, subv_prim)], by = "school", all.x = TRUE)
  d[, sector := fifelse(sector_ap == "1", 1, fifelse(sector_ap == "2" & subv_prim == "X", 2, fifelse(sector_ap == "2" & subv_prim == "", 3, NA_real_)))]
  d[, class := paste(school, sec, sep = "_")]
  n_score <- d[!is.na(y) & !is.na(w) & w > 0, .N]
  d <- d[!is.na(y) & !is.na(w) & w > 0 & !is.na(prov) & prov != "" & !is.na(sector) & !is.na(sec) & sec != ""]
  attr(d, "excluded") <- n_score - nrow(d); attr(d, "n_score") <- n_score
  d
}

# One row per level x year x subject: five components, shares, within-school split and classroom structure.
# min_class: drop classrooms with fewer students (unweighted) before decomposing (robustness).
vc_row <- function(d, level, year, subject, min_class = 1) {
  excl <- attr(d, "excluded"); if (is.null(excl)) excl <- NA_real_
  if (min_class > 1) d <- d[, n_c := .N, by = class][n_c >= min_class]
  r <- vc_nested(d$y, d$w, d$prov, d$sector, d$school, d$class); st <- class_structure(d)
  wi <- r$comp[["classroom"]] + r$comp[["student"]]
  data.table(level, year, subject = ifelse(subject == "l", "Reading", "Math"), min_class_size = min_class,
             var_province = r$comp[["province"]], var_sector = r$comp[["sector"]], var_school = r$comp[["school"]],
             var_classroom = r$comp[["classroom"]], var_student = r$comp[["student"]],
             share_province = r$share[["province"]], share_sector = r$share[["sector"]], share_school = r$share[["school"]],
             share_classroom = r$share[["classroom"]], share_student = r$share[["student"]],
             within_school_between_classrooms = r$comp[["classroom"]] / wi, within_school_within_classroom = r$comp[["student"]] / wi,
             sum_components = sum(r$comp), observed_var = r$observed_var, gap_pct = 100 * (sum(r$comp) / r$observed_var - 1),
             any_negative = any(r$comp < 0), students = r$counts[["students"]], classrooms = r$counts[["classrooms"]],
             schools = r$counts[["schools"]], excluded_no_prov_sector_section = excl,
             pct_schools_multi_class = st[["pct_schools_multi_class"]], pct_students_in_multi_class_schools = st[["pct_students_in_multi_class_schools"]],
             median_students_per_class = st[["median_students_per_class"]], classes_with_1_student = st[["classes_with_1_student"]],
             classes_in_multiple_schools = r$checks[["classes_in_multiple_schools"]], schools_in_multiple_cells = r$checks[["schools_in_multiple_cells"]])
}

vc_series <- function(min_class = 1) {
  out <- list()
  for (lv in names(VC_WAVES)) for (y in VC_WAVES[[lv]]) for (sb in c("l", "m")) {
    d <- load_vc(lv, y, sb); out[[length(out) + 1]] <- vc_row(d, lv, y, sb, min_class) }
  rbindlist(out)
}

class_structure <- function(d) {
  ps <- d[, .(k = uniqueN(class), n = .N), by = school]; cs <- d[, .N, by = class]
  c(pct_schools_multi_class = 100 * mean(ps$k > 1), pct_students_in_multi_class_schools = 100 * sum(ps$n[ps$k > 1]) / sum(ps$n),
    median_students_per_class = median(cs$N), classes_with_1_student = sum(cs$N == 1),
    section_values_in_multiple_schools = d[, uniqueN(school), by = sec][V1 > 1, .N])
}
