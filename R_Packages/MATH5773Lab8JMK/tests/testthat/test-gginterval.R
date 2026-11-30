test_that("gginterval function returns correct statistics and a ggplot object", {

  # Define data frame and alpha
  df <- epoxy
  alpha <- 0.05

  # Run the gginterval function
  result <- gginterval(df, alpha)

  # Check that it returns a list with the expected named elements
  expect_type(result, "list")
  expect_named(result, c("Point_Estimates", "Estimates_CI", "plot"))

  # Check that the point estimates match lm coefficients
  expected_fit <- lm(CORRATE ~ SYSTEM + `EXP-TIME`, data = df)
  expect_equal(result$Point_Estimates, coef(expected_fit))

  # Check that the confidence intervals match confint()
  expect_equal(result$Estimates_CI, confint(expected_fit, level = 0.95))

  # Check that the plot element is a valid ggplot object
  expect_s3_class(result$plot, "ggplot")
})
