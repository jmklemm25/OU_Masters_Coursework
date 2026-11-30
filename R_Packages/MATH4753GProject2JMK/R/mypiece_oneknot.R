#' mypiece_oneknot
#'
#' This is the Piecewise Regression function using only one change point that is a combination of all helper functions into one. It uses \code{optimise()} in conjunction with \code{myknot()} to find the Piecewise Regression model with the highest \eqn{R^2} value by searching through an interval of defined \eqn{x_k}. Once this is found the function will use that best fit to generate two plots and the output results.
#'
#' @param x The independent variable to be used.
#' @param y The dependent variable to be used.
#' @param interval The interval of \eqn{x_k} to search for the Piecewise Regression model with the highest \eqn{R^2} value.
#'
#' @returns This function returns two plots, the first being the Piecewise Regression plot showing a scatterplot of the data with the regression line and the second being a plot of \eqn{R^2} vs. \eqn{x_k} that allows for visualization of maxima. Addtionally the function returns a list of the following:
#' \describe{
#' \item{Optimal x_k}{The optimal \eqn{x_k} found on the supplied interval.}
#' \item{Optimized R Squared for Piecewise Model}{The \eqn{R^2} of the Piecewise Regression model using the optimal \eqn{x_k}.}
#' }
#' @export
#'
#' @examples
#' \dontrun{
#'
#' # Test function
#' results <- mypiece_oneknot(x = spruce$BHDiameter, y = spruce$Height, interval = c(10,20))
#'
#' # Show results
#' results
#'
#' }
mypiece_oneknot <- function(x, y, interval){

  # Get optimal x_k
  opk <- stats::optimise(MATH4753GProject2JMK::myknot, interval = interval, x = x, y = y, maximum = TRUE)

  # Fit piecewise model
  pcw <- stats::lm(y ~ x + base::I((x-opk[[1]])*(x>opk[[1]])))

  # Get coefficients
  coeffs <- stats::coef(pcw)

  # Piecewise regression plot
  base::plot(x = x, y = y,
       pch = 21,
       cex = 1.5,
       col = "black",
       bg = "green",
       main = "Generalized Piecewise Regression - One Knot")
  graphics::curve(MATH4753GProject2JMK::pcwf(x, coeffs, opk[[1]]), add = TRUE, col = "blue", lwd = 2)

  # R2 vs x_k plot with abline at optimal x_k
  x_k_seq <- base::seq(base::min(x), base::max(x), length = 1000)

  R2s <- base::vector(mode = "numeric", length = base::length(x_k_seq))
  for(i in 1:base::length(x_k_seq)){

    R2s[i] <- MATH4753GProject2JMK::myknot(x_k_seq[i], x = x, y = y)

  }

  # R2 vs x_k plot
  base::plot(x = x_k_seq, y = R2s,
       type = "l",
       col = "red",
       ylab = base::bquote(R^2),
       xlab = base::bquote(x[k]),
       main = base::bquote(R^2 ~ "vs." ~ x[k]))
  graphics::abline(v = opk[[1]], lwd = 2)

  # Return output data
  return(base::invisible(base::list(
    "Optimal x_k" = opk[[1]],
    "Optimized R Squared for Piecewise Model" = opk[[2]]
  )))

}
