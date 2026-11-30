## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----setup--------------------------------------------------------------------
library(MATH4753GProject2JMK)

## ----fig.width=7, fig.height=5------------------------------------------------
# Define model
mod <- lm(PIPE~GUESS, data = dowsing)

# Get assessment results
results <- myciplot(lm_mod = mod, alpha = 0.05, f = 0.6)

# Show results
results

## -----------------------------------------------------------------------------
# Define variables
x <- spruce$BHDiameter
y <- spruce$Height
x_k <- 17

# Fit piecewise model
pcw <- lm(y ~ x + I((x-x_k)*(x>x_k)))

# Get coefficients
coeffs <- coef(pcw)

# Get yhat
pcwf(x = x[15], coeff = coeffs, xk = x_k)


## -----------------------------------------------------------------------------
# On its own
myknot(x_k = 10, x = spruce$BHDiameter, y = spruce$Height)

# Get optimal x_k
optimise(myknot, interval = c(10,20), x = spruce$BHDiameter, y = spruce$Height, maximum = TRUE)

## ----fig.width=7, fig.height=5------------------------------------------------
# Test function
results <- mypiece_oneknot(x = spruce$BHDiameter, y = spruce$Height, interval = c(10,20))

# Show results
results

## -----------------------------------------------------------------------------
# Run app
# pcwr_app()

