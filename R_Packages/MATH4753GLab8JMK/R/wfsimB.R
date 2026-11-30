#' wfsimB
#'
#' This function explores the simulation of the random variable B (total cycle time) from the UP-DOWN system maintenance example, where it was determined that B ~ Gamma(2,1), using the w-f theorem. The purpose is to see how when iterations increase the shape of the distribution and its parameters approach their theoretical characteristics.
#'
#' @param iter The number of iterations to compute for the simulation.
#' @param plot Logical argument to control plotting.
#' @param ... Extra arguments to pass to \code{hist()}
#'
#' @returns Returns a histogram plot of the simulated distribution with the theoretical curve overlay and the calculated output parameters for the chosen iterations in a list of the following:
#' \item{wfq}{The 25th, 50th and 97.5th quartile of the simulated distribution.}
#' \item{wfmeanB}{The mean (or expected value) of the simulated distribution.}
#' \item{wfvarB}{The variance of the simulated distribution.}
#' \item{wfvarBtheory}{The theoretical variance of the simulated distribution determined through first principles.}
#' @export
#'
#' @examples
#' \dontrun{
#'   wfsimB(iter = 10000)
#' }
wfsimB <- function(iter, plot = TRUE, ...){

  # Get values for w
  w <- stats::runif(iter)

  # Use vapply to apply wrapped function to each w value and output numeric values of length 1
  wfBsim <- base::vapply(w, function(w) {
    stats::optimise(function(b) {
      base::abs(w - (1 - ((b + 1) * base::exp(-b))))
    },
    base::c(0, 10))$minimum
  },
  FUN.VALUE = base::numeric(1))

  # Calculate statistics
  wfmeanB <- base::mean(wfBsim)
  wfvarB <- stats::var(wfBsim)
  wfq <- stats::quantile(wfBsim, probs = base::c(0.25, 0.5, 0.975))
  # This is the theoretical variance obtained in Task 1
  wfvarBtheory <- 2

  if(plot == TRUE){
  # Make histogram with the horizontal line at the theoretical density - used FD break algorithm for better bin auto-adjusting
  graphics::hist(wfBsim, freq = FALSE, xlim = base::c(0,10), ylim = base::c(0, 0.4), breaks = "FD", ...)
  graphics::curve(stats::dgamma(x, shape = 2, scale = 1), from = 0, to = 10, col = "blue", add = TRUE)
  }

  # Make output list
  out <- base::list(wfq = wfq, wfmeanB = wfmeanB, wfvarB = wfvarB, wfvarBtheory = wfvarBtheory)

  # Return output
  return(out)

}
