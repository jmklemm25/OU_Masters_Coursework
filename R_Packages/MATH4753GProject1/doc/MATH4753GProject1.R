## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----setup--------------------------------------------------------------------
library(MATH4753GProject1)

## ----fig.width=7, fig.height=5------------------------------------------------
# Discrete example
obj_fun_discrete(n = 200:220, N = 200, p = 0.95, gam = 0.2, plot = TRUE)

## ----fig.width=7, fig.height=5------------------------------------------------
# Continuous example
obj_fun_continuous(n = 200:220, N = 200, p = 0.95, gam = 0.2, plot = TRUE)

## ----fig.width=7, fig.height=5------------------------------------------------
# Combined example
overbooking_obj_funcs(200:220, 200, 0.95, 0.2, plot = "Both")

## -----------------------------------------------------------------------------
# Run the app
# overbook() - uncomment to run

