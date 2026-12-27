# Nested variance decomposition: province -> sector (within province) -> school -> classroom -> student.
# Province and sector3 are fixed levels (24 and 3 units = the whole population): their share is the weighted
# variance of their means. School, classroom and student are random components estimated with the classical
# nested-ANOVA moment estimator (Searle 1971; Henderson method I for fully nested unbalanced designs),
# nested within province x sector cells. Weights: subject weight normalized to mean 1 (constant within classroom,
# so it acts as a classroom weight); group sizes n = sums of normalized weights.
# Classroom key = school x section (section IDs are school-local in 2021-2024).
suppressMessages({library(data.table)})

vc_nested <- function(y, w, prov, sector, school, class) {
  d <- data.table(y, w = w * length(w) / sum(w), p = prov, g = paste(prov, sector, sep = "|"), s = school, c = class)
  N <- nrow(d); mu <- d[, sum(w * y) / sum(w)]
  d[, m_p := sum(w * y) / sum(w), by = p][, m_g := sum(w * y) / sum(w), by = g]
  d[, m_s := sum(w * y) / sum(w), by = s][, m_c := sum(w * y) / sum(w), by = c]
  nc <- d[, .(n = sum(w), s = s[1], g = g[1]), by = c]
  ns <- d[, .(n = sum(w), g = g[1]), by = s]
  ng <- d[, .(n = sum(w)), by = g]
  C <- nrow(nc); S <- nrow(ns); G <- nrow(ng)
  SS_e <- d[, sum(w * (y - m_c)^2)]; SS_c <- d[, sum(w * (m_c - m_s)^2)]; SS_s <- d[, sum(w * (m_s - m_g)^2)]
  A_s <- sum(nc[, .(a = sum(n^2)), by = s][ns, on = "s"][, a / n])   # sum_s sum_c n_c^2 / n_s
  A_g <- sum(nc[, .(a = sum(n^2)), by = g][ng, on = "g"][, a / n])   # sum_g sum_c n_c^2 / n_g
  B_g <- sum(ns[, .(a = sum(n^2)), by = g][ng, on = "g"][, a / n])   # sum_g sum_s n_s^2 / n_g
  k1 <- (N - A_s) / (C - S); k2 <- (A_s - A_g) / (S - G); k3 <- (N - B_g) / (S - G)
  s2_e <- SS_e / (N - C)
  s2_c <- (SS_c / (C - S) - s2_e) / k1
  s2_s <- (SS_s / (S - G) - s2_e - k2 * s2_c) / k3
  v_p <- d[, sum(w * (m_p - mu)^2)] / N; v_g <- d[, sum(w * (m_g - m_p)^2)] / N
  comp <- c(province = v_p, sector = v_g, school = s2_s, classroom = s2_c, student = s2_e)
  list(comp = comp, share = comp / sum(comp), observed_var = d[, sum(w * (y - mu)^2)] / N,
       counts = c(students = N, classrooms = C, schools = S, cells = G, provinces = uniqueN(d$p)),
       checks = c(classes_in_multiple_schools = d[, uniqueN(s), by = c][V1 > 1, .N],
                  schools_in_multiple_cells = d[, uniqueN(g), by = s][V1 > 1, .N]))
}
