## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----setup--------------------------------------------------------------------
library(MATH4753GLab3JMK)

## ----fig.width=7, fig.height=5------------------------------------------------
# Run example
ex <- ggmytable(ddt, x = "RIVER", y = "SPECIES", z = "DDT", Title = "DDT Example")

ex$summ
ex$bar_plot

