## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----setup--------------------------------------------------------------------
library(MATH4753GLab10JMK)

## ----fig.width=7, fig.height=5------------------------------------------------
# Run Example
results <- mymaxlik(lfun = function(x,param) 
                    base::log(stats::dbinom(x,prob = param,size = 20)), 
                    x = base::c(9,10,11), 
                    param = base::seq(0, 1, by = 0.001), 
                    ylab = base::expression(log(L(p))), 
                    xlab = base::expression(p)
                    )

# Show Results
results

## ----fig.width=7, fig.height=5------------------------------------------------
# Run Example
results <- mymaxlikg(lfun = function(theta){
                            base::log(stats::dbinom(4,prob=theta,size=10))  + 
                            base::log(stats::dbinom(12,prob=theta,size=20)) +
                            base::log(stats::dbinom(7,prob=theta,size=30))},
                     theta = base::seq(0, 1, by = 0.0001)
                     )

# Show Results
results

## ----fig.width=7, fig.height=5------------------------------------------------
# Run Example
results <- mymld(lfun = function(x,param) base::log(stats::dpois(x,lambda=param)),
                 x = base::c(5,5,6,7), 
                 param = base::seq(0, 20, by = 0.001)
                 )

# Show Results
results

## ----fig.width=7, fig.height=5------------------------------------------------
# Run Example
results <- mymlnorm(x = base::c(5,7,7,8,10),
                    mu = base::seq(5, 10, by = 0.01),
                    sig = base::seq(0.5, 4, by = 0.01)
                    )

# Show Results
results

## ----fig.width=7, fig.height=5------------------------------------------------
# Run Example
results <- mynewt(x0 = 50, 
                  f = \(x) x**2 - 5*x + 6)

# Show Results
results

## ----fig.width=7, fig.height=5------------------------------------------------
# Run Example
myNRML(x0 = 0.1,
       delta = 0.000001,
       llik = function(x) base::log(stats::dpois(3, lambda = x) * stats::dpois(4, lambda = x)),
       xrange = base::c(0.1, 10),
       parameter = base::expression(lambda))

## ----fig.width=7, fig.height=5------------------------------------------------
# Run Example
myboot(iter = 10000,
       x = MATH4753GLab10JMK::ddt$WEIGHT[MATH4753GLab10JMK::ddt$SPECIES == "LMBASS"],
       fun = "mean",
       alpha = 0.05)

## -----------------------------------------------------------------------------
# Run Example
# myboot_app()

