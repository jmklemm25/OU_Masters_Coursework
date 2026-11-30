## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----setup--------------------------------------------------------------------
library(MATH4753GLab4JMK)

## ----fig.width=7, fig.height=5------------------------------------------------
# First define the output to see what is in the list
l <- mybiplot(x = epagas$MPG, k = 1)
l$x
l$y
l$k

# This will show that it is of class "math4753biplot"
class(l)

# The summary gives the summary table specfied to this class
summary(l)

# The histogram is obtained through print() - specfied to this class
print(l)

## ----fig.width=7, fig.height=5------------------------------------------------
# First define the output to see what is in the list
l <- mybiplot(x = epagas$MPG, k = 2)
l$x
l$y
l$k

# This will show that it is of class "math4753biplot"
class(l)

# The summary gives the summary table specfied to this class
summary(l)

# The histogram is obtained through print() - specfied to this class
print(l)

## ----fig.width=7, fig.height=5------------------------------------------------
# First define the output to see what is in the list
l <- mybiplot(x = epagas$MPG, k = 3)
l$x
l$y
l$k

# This will show that it is of class "math4753biplot"
class(l)

# The summary gives the summary table specfied to this class
summary(l)

# The histogram is obtained through print() - specfied to this class
print(l)

