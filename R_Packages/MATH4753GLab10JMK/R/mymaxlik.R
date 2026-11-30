#' mymaxlik
#'
#' This supplied function allows for the computation of point estimates using the method of Maximum Likelihood through Grid Approximation.
#'
#' @param lfun The log-likelihood function defined by the user.
#' @param x Values supplied as the values of your random variable.
#' @param param Parameter supplied as grid to be estimated by function.
#' @param ... Extra arguments passed to \code{plot()}.
#'
#' @returns This function returns a plot to visualize how the maximum likelihood estimate was determined and a list of the following elements:
#' \describe{
#' \item{i}{The index value of where the log-likelihood function is maximized. In other words, the position of the estimated parameter on the supplied grid.}
#' \item{parami}{The maximum likelihood estimate of the desired parameter.}
#' \item{yi}{The value of the log-likelihood function evaluated at the maximum likelihood estimate.}
#' \item{slope}{Five slope values calculated around the maximum likelihood estimate to confirm a local maximum via the first derivative test (showing a sign change from positive to negative slopes).}
#' }
#' @export
#'
#' @examples
#' \dontrun{
#'
#' results <- mymaxlik(lfun = function(x,param) base::log(stats::dbinom(x,prob = param,size = 20)),
#'                       x = base::c(9,10,11),
#'                       param = base::seq(0, 1, by = 0.001),
#'                       ylab = base::expression(log(L(p))),
#'                       xlab = base::expression(p)
#'                       )
#' results
#'
#' }
mymaxlik <- function(lfun, x, param, ...) {
  # how manyparam values are there? -- how large is the grid
  np <- base::length(param)
  # outer -- notice the order, x then param -- makes every combination of x and param and applies the function to those pairs
  # this produces a matrix
  z <- base::outer(x, param, lfun)
  # z is a matrix where each x,param is replaced with the function evaluated at those values

  y <- base::apply(z, 2, sum)

  # y is a vector made up of the column sums
  # Each y is the log lik for a new parameter value

  base::plot(param,
       y,
       col = "Blue",
       type = "l",
       lwd = 2,
       ...)

  # which gives the index for the value of y == max.
  # there could be a max between two values of the parameter, therefore 2 indices
  # the first max will take the larger index
  i <- base::max(base::which.max(y))

  graphics::abline(v = param[i], lwd = 2, col = "Red")

  # plots a nice point where the max lik is
  graphics::points(param[i],
         y[i],
         pch = 19,
         cex = 1.5,
         col = "Black")

  graphics::axis(3, param[i], base::round(param[i], 2))

  # Check slopes. If it is a max the slope shoud change sign from + to -
  # We should get three + and two -
  # First derivative test
  base::ifelse(i - 3 >= 1 & i + 2 <= np,
         slope <-  (y[(i - 2):(i + 2)] - y[(i - 3):(i + 1)]) / (param[(i -
                                                                         2):(i + 2)] - param[(i - 3):(i + 1)]),
         slope <- "NA")

  # Return list output
  return(base::invisible(base::list(
    i = i,
    parami = param[i],
    yi = y[i],
    slope = slope
  )))
}
