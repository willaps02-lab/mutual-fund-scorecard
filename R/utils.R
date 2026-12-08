# Small helpers shared by the app, the tests and the data pipeline.

#' Convert a Date to a monthly integer index (year * 12 + month - 1).
#' Consecutive months differ by exactly 1, which makes window math simple.
ym_index <- function(date) {
  date <- as.Date(date)
  as.integer(format(date, "%Y")) * 12L + as.integer(format(date, "%m")) - 1L
}

#' Convert a monthly integer index back to the last day of that month.
ym_to_date <- function(ym) {
  y <- ym %/% 12L
  m <- ym %% 12L + 1L
  first_next <- as.Date(sprintf("%04d-%02d-01", y + (m == 12L), ifelse(m == 12L, 1L, m + 1L)))
  first_next - 1
}

#' Sequence of month-end dates between two dates (inclusive).
month_ends <- function(start, end) {
  ym_to_date(seq(ym_index(start), ym_index(end)))
}

#' Format a decimal as a percent string, e.g. 0.0123 -> "1.23%".
fmt_pct <- function(x, digits = 2, plus = FALSE) {
  out <- formatC(100 * x, format = "f", digits = digits)
  if (plus) out <- ifelse(!is.na(x) & x > 0, paste0("+", out), out)
  ifelse(is.na(x), "n/a", paste0(out, "%"))
}

#' Okabe-Ito colour-blind-safe palette.
okabe_ito <- c(
  orange = "#E69F00", sky = "#56B4E9", green = "#009E73", yellow = "#F0E442",
  blue = "#0072B2", vermillion = "#D55E00", purple = "#CC79A7", grey = "#999999"
)

#' Colour and marker symbol for each fund style, so meaning is never carried
#' by colour alone.
style_palette <- c(Growth = "#0072B2", Blend = "#999999", Value = "#D55E00", Index = "#009E73")
style_symbols <- c(Growth = "triangle-up", Blend = "circle", Value = "square", Index = "diamond")
