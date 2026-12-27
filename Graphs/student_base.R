# Shared student-level loader for the dispersion block (G4, G8, G9, G10, G14).
# Source: Stata-generated *_clean_ra.dta (read-only).
# load_students(level, year, subject) returns one row per student with a score in the subject:
#   id1, s (score), w (subject weight), nse, wn (ponder; subject weight if missing), sector3, rural,
#   quartile: national NSE quartile within year x subject (ponder-weighted mid-rank percentile,
#             students with a score in the subject and NSE; NA if NSE missing).
suppressMessages({library(haven)})

root <- Sys.getenv("SYPA_ROOT", getwd())
YEARS <- list(primary = c(2016, 2018, 2021, 2023), secondary = c(2016, 2017, 2019, 2022, 2024))
FOLDER <- c(primary = "Primaria", secondary = "Secundaria")

load_students <- function(level, year, subject) {
  folder <- FOLDER[[level]]
  f <- file.path(root, folder, sprintf("Base_%s_%d_clean_ra.dta", tolower(folder), year))
  cols <- c("id1", paste0(subject, "puntaje"), paste0(subject, "pondera"), "nse_puntaje", "ponder", "sector3", "rural", "provincia")
  d <- as.data.frame(read_dta(f, col_select = all_of(cols)))[, cols]   # select by name (file order varies)
  names(d) <- c("id1", "s", "w", "nse", "wn", "sector3", "rural", "provincia")
  num <- setdiff(names(d), "provincia")
  d[num] <- lapply(d[num], function(v) as.numeric(zap_labels(v)))
  d$provincia <- as.character(as_factor(d$provincia)); d$provincia[d$provincia == ""] <- NA
  d <- d[!is.na(d$s) & !is.na(d$w) & d$w > 0, ]
  d$wn[is.na(d$wn) | d$wn <= 0] <- d$w[is.na(d$wn) | d$wn <= 0]
  k <- !is.na(d$nse)
  v <- sort(unique(d$nse[k])); W <- as.numeric(rowsum(d$wn[k], match(d$nse[k], v)))   # exact matching
  pct <- (100 * (cumsum(W) - W / 2) / sum(W))[match(d$nse, v)]
  d$quartile <- ifelse(is.na(pct), NA, pmin(ceiling(pct / 25), 4))
  d
}

# Weighted helpers
wmean <- function(x, w) sum(w * x) / sum(w)
wsd   <- function(x, w) { m <- wmean(x, w); sqrt(sum(w * (x - m)^2) / sum(w)) }
wq    <- function(x, w, p) { o <- order(x); x <- x[o]; cw <- cumsum(w[o]) / sum(w); sapply(p, function(pp) x[which(cw >= pp)[1]]) }
# Weighted between-group share of variance (= weighted R2 of score on group dummies)
between_share <- function(s, w, g) {
  mu <- wmean(s, w); gm <- ave(s * w, g, FUN = sum) / ave(w, g, FUN = sum)
  sum(w * (gm - mu)^2) / sum(w * (s - mu)^2)
}

theme_axe <- function() {
  ggplot2::theme_minimal(base_family = "Verdana", base_size = 11) +
  ggplot2::theme(plot.title = ggplot2::element_text(colour = "#333333", face = "bold"),
        axis.title = ggplot2::element_text(colour = "#545454"), axis.text = ggplot2::element_text(colour = "#545454"),
        legend.title = ggplot2::element_text(colour = "#545454"), legend.text = ggplot2::element_text(colour = "#545454"),
        plot.caption = ggplot2::element_text(colour = "#545454", size = 7, hjust = 0),
        panel.grid.minor = ggplot2::element_blank())
}
