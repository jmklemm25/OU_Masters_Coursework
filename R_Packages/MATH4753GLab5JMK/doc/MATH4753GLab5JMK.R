## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----setup--------------------------------------------------------------------
library(MATH4753GLab5JMK)

## ----fig.width=7, fig.height=5------------------------------------------------
# Create object
l <- boxhist(ddt)

# Data frame of numeric variables
l$df_num

# Data frame of character variables
l$df_char

# Plots - boxplots and histograms
l$plots

# Boxplot summary statistics
l$taildata

# Z-score outliers
l$possibleout

# Number of character variables
l$n_char

# Number of numeric variables
l$n_num

## ----fig.width=7, fig.height=5------------------------------------------------
# Create object
l <- boxhist(ddt)

# Print by calling object - will require user input to move through plots
l

# Print by using function - will require user input to move through plots
print(l)

# Print with which to choose specific variable
print(l, which = 2)

## ----fig.width=7, fig.height=5------------------------------------------------
# Create object
l <- boxhist(ddt)

# Plot with which to choose specific variable
plot(l, which = 2)

# Plot without which - will require user input to move through plots
plot(l)

## -----------------------------------------------------------------------------
# Create object
l <- boxhist(ddt)

# Summary without which - will require user input to move through outputs
summary(l)

# Summary with which to choose specific variable
summary(l, which = 2)

