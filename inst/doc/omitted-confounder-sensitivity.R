## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>",
  fig.width = 6,
  fig.height = 4.5
)
library(RMediation)

## ----input-shape, eval = FALSE------------------------------------------------
# ml_omitted_confounder(
#   between = list(a = 0.3, b = 0.4, cov = S_between),
#   within  = list(a = 0.2, b = 0.5, cov = S_within),
#   r_za = c(0, 0.1, 0.3)
# )

## ----synthetic----------------------------------------------------------------
R <- matrix(c(1, .3, .2,
              .3, 1, .4,
              .2, .4, 1), 3)
res <- ml_omitted_confounder(
  between = list(a = 0.3, b = 0.4, cor = R, sd = c(1, 1, 1)),
  r_za = c(0, 0.1)
)
res

## ----summary------------------------------------------------------------------
invisible(summary(res))

## ----plot, fig.alt = "Heat map of the adjusted indirect effect over the confounder-mediator and confounder-outcome correlations"----
plot(res, r_za = 0.1, type = "region")

## ----paper--------------------------------------------------------------------
SW <- matrix(c(.351, .167, .062,
               .167, .474, .096,
               .062, .096, .793), 3)
SB <- matrix(c(.649, .475, -.001,
               .475, .526, -.024,
               -.001, -.024, .207), 3)
paper <- ml_omitted_confounder(
  between = list(a = 0.024, b = 0.784, cov = SB),
  within  = list(a = 0.086, b = 0.433, cov = SW),
  r_za = c(0, 0.1, 0.3), screen = "none",
  var_order = c("M", "Y", "A")
)
printed <- data.frame(
  printed_min = c(.017, -.087, -.372, .017, .011, -.016),
  printed_max = c(.032, .152, .447, .085, .121, .226)
)
knitr::kable(
  cbind(paper@ranges[, c("level", "r_za", "min", "max")], printed),
  digits = 4
)

## ----screens------------------------------------------------------------------
pd <- ml_omitted_confounder(
  between = list(a = 0.024, b = 0.784, cov = SB),
  r_za = 0.3, var_order = c("M", "Y", "A")
)
none <- ml_omitted_confounder(
  between = list(a = 0.024, b = 0.784, cov = SB),
  r_za = 0.3, screen = "none", var_order = c("M", "Y", "A")
)
rbind(
  pd   = unlist(pd@ranges[, c("min", "max", "n_admitted", "n_total")]),
  none = unlist(none@ranges[, c("min", "max", "n_admitted", "n_total")])
)

