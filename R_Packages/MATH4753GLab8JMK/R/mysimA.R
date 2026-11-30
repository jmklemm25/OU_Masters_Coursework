#' mysimA
#'
#' This function explores the simulation of the random variable A (cycle of availability) from the UP-DOWN system maintenance example, where it was determined that A ~ Unif(0,1), using \code{rexp(iter, rate = 1)}. The purpose is to see how when iterations increase the shape of the distribution and its parameters approach their theoretical characteristic
#'
#' @param iter The number of iterations to compute for the simulation.
#' @param plot Logical argument to control plotting.
#' @param ... Extra arguments to pass to \code{hist()}
#'
#' @returns Returns a histogram plot of the simulated distribution with the theoretical curve overlay and the calculated output parameters for the chosen iterations in a list of the following:
#' \item{q}{The 25th, 50th and 97.5th quartile of the simulated distribution.}
#' \item{meanA}{The mean (or expected value) of the simulated distribution.}
#' \item{varA}{The variance of the simulated distribution.}
#' \item{varAtheory}{The theoretical variance of the simulated distribution determined through first principles.}
#' @export
#'
#' @examples
#' \dontrun{
#'   mysimA(iter = 1000)
#' }
mysimA <- function(iter, plot = TRUE, ...){

  # Use rexp() to generate random sample for simulations
  X <- stats::rexp(iter, rate = 1)
  Y <- stats::rexp(iter, rate = 1)

  # Calculate A
  Asim <- X / (X + Y)

  # Calculate statistics
  meanA <- base::mean(Asim)
  varA <- stats::var(Asim)
  q <- stats::quantile(Asim, probs = base::c(0.25, 0.5, 0.975))
  # This is the theoretical variance obtained in Task 1
  varAtheory <- 1/12

  if(plot == TRUE){
  # Make histogram with the horizontal line at the theoretical density - used FD break algorithm for better bin auto-adjusting
  graphics::hist(Asim, freq = FALSE, xlim = base::c(0,1), ylim = base::c(0, 1.2), breaks = "FD", ...)
  graphics::abline(h = 1, col = "blue")
  }

  # Make output list
  out <- base::list(q = q, meanA = meanA, varA = varA, varAtheory = varAtheory)

  # Return output
  return(out)

}
