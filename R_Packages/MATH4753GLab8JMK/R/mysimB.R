#' mysimB
#'
#' This function explores the simulation of the random variable B (total cycle time) from the UP-DOWN system maintenance example, where it was determined that B ~ Gamma(2,1), using \code{rexp(iter, rate = 1)}. The purpose is to see how when iterations increase the shape of the distribution and its parameters approach their theoretical characteristics.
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
#'   mysimB(iter = 1000)
#' }
mysimB <- function(iter, plot = TRUE, ...){

  # Use rexp() to generate random sample for simulations
  X <- stats::rexp(iter, rate = 1)
  Y <- stats::rexp(iter, rate = 1)

  # Calculate B
  Bsim <- X + Y

  # Calculate statistics
  meanB <- base::mean(Bsim)
  varB <- stats::var(Bsim)
  q <- stats::quantile(Bsim, probs = base::c(0.25, 0.5, 0.975))
  # This is the theoretical variance obtained in Task 1
  varBtheory <- 2

  if(plot == TRUE){
  # Make histogram with the horizontal line at the theoretical density - used FD break algorithm for better bin auto-adjusting
  graphics::hist(Bsim, freq = FALSE, xlim = base::c(0,10), ylim = base::c(0, 0.4), breaks = "FD", ...)
  graphics::curve(stats::dgamma(x, shape = 2, scale = 1), from = 0, to = 10, col = "blue", add = TRUE)
  }

  # Make output list
  out <- base::list(q = q, meanB = meanB, varB = varB, varBtheory = varBtheory)

  # Return output
  return(out)

}
