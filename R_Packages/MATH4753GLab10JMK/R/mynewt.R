#' mynewt
#'
#' This supplied function allows for the computation of point estimates using the Newton-Raphson method through the first principles of understanding derivatives. It is possible that the function to compute point estimates on has multiple roots and which one you get is dependent on \eqn{x_0}.
#'
#' @param x0 The starting x value from which to begin using the Newton-Raphson method.
#' @param delta Tolerance specifying how close f(x) (y) must be to 0 for convergence. Defaults to \code{0.001}.
#' @param f The function to compute point estimates on.
#' @param xlim The bounds on the x-axis for plot visualization. Defaults to \code{c(-x0, x0)}.
#'
#' @returns This function returns a plot to visualize how the point estimates were determined and a list of the following elements:
#' \describe{
#' \item{x}{A vector of x values as x converges to the root of \code{f(x)}.}
#' \item{y}{A vector of evaluations of \code{f(x)} corresponding to each step in \code{x}.}
#' }
#' @export
#'
#' @examples
#' \dontrun{
#'
#' results <- mynewt(x0 = 50, f = \(x) x**2 - 5*x + 6)
#'
#' results
#'
#' }
mynewt=function(x0,delta=0.001,f, xlim = base::c(-x0,x0)){
  d <- 100 # Number of iterations for algorithm
  i <- 0 # Start indexing at 0
  x <- base::c() # Empty vector for x
  y <- base::c() # Empty vector for x
  x[1] <- x0 # Starting point for x
  y[1] <- f(x[1]) # Starting point for y
  h <- 0.000001 # get as close to 0 as possible

  # Derivative of f(x) using first principles
  fdash <- function(x, h){

    (f(x + h/2) - f(x - h/2)) / h

  }

  # Run algorithm
  while(d > delta & i < 1000){
    i <- i+1
    x[i+1] <- x[i] - f(x[i])/fdash(x[i],h)
    y[i+1] <- f(x[i+1])
    d <- base::abs(y[i])
  }

  # Plot points, segments and curve
  graphics::curve(f(x),
        xlim = xlim,
        xaxt = "n",
        main = "Newton-Raphson Algorithm")

  graphics::points(x,
         y,
         col = "Red",
         pch = 19,
         cex = 1.5)

  graphics::axis(1,x,base::round(x,2),las=2)
  graphics::abline(h = 0,col = "Red")

  graphics::segments(x[1:(i-1)],y[1:(i-1)],x[2:i],base::rep(0,i-1),col="Blue",lwd=2)
  graphics::segments(x[2:i],base::rep(0,i-1),x[2:i],y[2:i],lwd=0.5,col="Pink")

  # Return output
  out <- base::list(x = x,y = y)

  return(out)
}
