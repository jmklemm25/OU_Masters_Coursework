## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----setup--------------------------------------------------------------------
library(MATH5773Lab2JMK)

## ----fig.width=7, fig.height=5------------------------------------------------
# Example of function
mod1 <- mylm(spruce$BHDiameter, spruce$Height, alpha = 0.05)

# beta estimates
mod1$betahats

# CI for beta estimates
mod1$ci_est

# Design matrix
mod1$X

# Response variable matrix
mod1$Y

# Sum of Squared Errors
mod1$SSE

# Supplied alpha level
mod1$alpha

# Regression plot - already printed by default
# mod1$plot

## ----fig.width=7, fig.height=5------------------------------------------------
# Example
# Make design matrix
XX <- matrix(c(rep(1, length(fire$DISTANCE)), fire$DISTANCE), ncol = 2, byrow = FALSE)

# Set Y
YY <- matrix(fire$DAMAGE, ncol = 1)

# Make model
mod <- lm(DAMAGE~DISTANCE, data = fire)

# Run function
graddesc(binit = c(10,4), s  = 0.001, iter = 500, ylm = mod,  X = XX, Y = YY)

## -----------------------------------------------------------------------------
# Example
# Make model object
mod <- lm(DAMAGE~DISTANCE, data = fire)

# Run function
modbl <- lmblast(mod, alpha = 0.05)

# Model rsquared
modbl$Rsquared

# Model residuals
modbl$Residuals

# Model design matrix
modbl$Design_Matrix

# Model response vector
modbl$Response_Vector

# Model AIC
modbl$AIC_val

# Variance estimate from model
modbl$Variance

# Beta parameter CI 
modbl$CI_param

