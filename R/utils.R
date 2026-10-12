# R/utils.R
# Small shared helpers used across figure scripts.

# 7-day rolling average, centred by default.
roll7 <- function(x, align = "center") {
  zoo::rollmean(x, k = 7, fill = NA, align = align)
}