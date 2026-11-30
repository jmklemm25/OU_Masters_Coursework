## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----setup--------------------------------------------------------------------
library(MATH4753GJMKLab11)

## ----fig.width=7, fig.height=5------------------------------------------------
# Run example
ciNonSym(d = ddt$LENGTH[ddt$SPECIES == "CCATFISH"],
alpha = 0.05,
alpha2 = 0.02,
mu0 = 45,
epsilon = 4,
bins = 25,
species_name = "CCATFISH",
river_name = "ALL",
quant_name = "LENGTH")

## -----------------------------------------------------------------------------
# Run example 
# ciNonSym_app

## -----------------------------------------------------------------------------
# Normal use
dendiff(0.025, mu = 10, std = 5, alpha = 0.05)

# Root-finding
stats::uniroot(dendiff, interval = c(0,0.05))

## -----------------------------------------------------------------------------
# Normal use
dendiff_beta(0.008, a = 3, b = 10, alpha = 0.05)

# Root finding
stats::uniroot(dendiff_beta, interval = c(0,0.05))

## -----------------------------------------------------------------------------
# Run Example
hdicalc(stem = "beta", args = list(shape1 = 3, shape2 = 10), alpha = 0.05)

## -----------------------------------------------------------------------------
# Run Example
hdicalcCC(stem = "beta", args = list(shape1 = 3, shape2 = 10), alpha = 0.05)

