## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----setup--------------------------------------------------------------------
library(MATH5773Lab8JMK)

## -----------------------------------------------------------------------------
# First baseline 
df <- myrebase(df = epoxy, SYSTEM_base = 1, EXP_base = 1)
ylm <- lm(CORRATE ~ SYSTEM + `EXP-TIME`, data = df)
summary(ylm)

# Second baseline
df <- myrebase(df = epoxy, SYSTEM_base = 2, EXP_base = 60)
ylm <- lm(CORRATE ~ SYSTEM + `EXP-TIME`, data = df)
summary(ylm)

## ----fig.height=5, fig.width=7------------------------------------------------
# Example
dfr <- myrebase(SYSTEM_base = 2, EXP_base = 60)
gginterval(dfr, 0.05)

## -----------------------------------------------------------------------------
# Example
# epoxyapp()

