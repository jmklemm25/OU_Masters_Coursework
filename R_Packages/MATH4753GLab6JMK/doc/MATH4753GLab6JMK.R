## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----setup--------------------------------------------------------------------
library(MATH4753GLab6JMK)
library(purrr)

## ----fig.width=7, fig.height=5------------------------------------------------
# Create variable with output
l <- mybincon(iter = 10, n = 10, p = 0.6)

# Shows specific class
class(l)

# Estimated proportions for each value in sample
l$estp

# The simulated experiements and the sampled successes and failures
head(l$sim)

# Midpoints from the barplot
l$mdpts

# Using purrr::map to show three different barplots of increasing iter
l <- purrr::map(c(100,1000,10000), 
                \(x) mybincon(iter = x, 
                              n = 10, 
                              p = 0.6, 
                              plot = TRUE, 
                              name = "Your name"))

## -----------------------------------------------------------------------------
# Create variable with output
l <- mybincon(iter = 100, n = 10, p = 0.6)

# Gets the stdev for each simulated experiment
summary(l)

## -----------------------------------------------------------------------------
# Give vector of iterations to compare
mybincon_ElucSQD(n = 10, p = 0.6, it = c(100, 1000, 10000))

## ----fig.width=7, fig.height=5------------------------------------------------
# With plot = TRUE
l <- mymultcon(iter = 10, n = 10, p = c(6,4)/10, plot = TRUE)

# Shows specific class
class(l)

# Estimated proportions for each value in sample
l$estp

# The simulated experiements and the sampled successes and failures
head(l$sim)

# Midpoints from the barplot
l$mdpts

## ----fig.width=7, fig.height=5------------------------------------------------
plot_mymultcon_converge(n = 10, p = c(2,3,5)/10, it = seq(10, 1000, by = 10))

## ----fig.width=7, fig.height=5------------------------------------------------
# Get output from function
l <- myhypergcon(iter = 1000, n = 10, N = 20, r = 12, plot = TRUE)

# Show relative frequencies
l$props

## -----------------------------------------------------------------------------
# Calculate the confidence level
conf_level_oneshot(n = 15, k = 1, p = 0.12)

## -----------------------------------------------------------------------------
# Calculate optimal ticket number to sell
overbook_binair(N = 200, p = 0.95, gam = 0.2)

