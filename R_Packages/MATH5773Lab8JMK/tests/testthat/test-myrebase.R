test_that("Reference baseline changes occur when myrebase is run", {

  # Define data frame
  df <- epoxy

  # Rebase
  new_df <- myrebase(df, 4, 120)

  # Check if rebase occurred
  expect_equal(levels(new_df$SYSTEM)[1], "4")

  # Check if rebase occurred
  expect_equal(levels(new_df$`EXP-TIME`)[1], "120")

  # Check that all original levels are still present
  expect_equal(sort(levels(new_df$SYSTEM)), sort(c("1", "2", "3", "4")))

  # Check that all original levels are still present
  expect_equal(sort(levels(new_df$`EXP-TIME`)), sort(c("1", "60", "120")))

})


test_that("myrebase fails on invalid reference baselines", {

  # Define data frame
  df <- epoxy

  # Expect an error if the reference level doesn't exist
  expect_warning(myrebase(df, 7, 100))
})

test_that("Object returned from myrebase is a data frame", {

  # Define data frame
  df <- epoxy

  # Expect object to be data frame
  expect_s3_class(myrebase(df, 4, 120), "data.frame")
})
