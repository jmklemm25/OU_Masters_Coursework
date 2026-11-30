## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----setup--------------------------------------------------------------------
library(MATH4753GLab12JMK)

## ----fig.width=7, fig.width=5-------------------------------------------------
# Run Example
y_sample <- c(4.5052, 5.4089, 4.8848, 5.0478, 6.9697, 4.4436, 3.8956, 5.9755, 4.6879, 6.1052)

res <- mylambda(y = y_sample, iter = 10000, alpha = 0.05)

res$loglamcut
res$ybarcut
res$ybarcutest

## -----------------------------------------------------------------------------
# Run Example
# mylambda_app()

## ----fig.width=7, fig.height=5------------------------------------------------
# Run Example
mypower(n = 10, delta = 2, sigma = 2, alpha = 0.05)

## -----------------------------------------------------------------------------
# Run Example
# mypower_app()

## -----------------------------------------------------------------------------
# Run Example
powerPY(delta = 0.5, sd = 1.0, power = 0.80, sig.level = 0.05)

