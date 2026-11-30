#' myNRML
#'
#' This supplied function allows for the computation of point estimates using the Newton-Raphson method in the context of Maximum Likelihood.
#'
#' @param x0 The starting x value from which to begin using the Newton-Raphson method.
#' @param delta Tolerance specifying how close the derivative value (y) must be to 0 for convergence, as well as the step size for finite differences. Defaults to \code{0.001}.
#' @param llik The log-likelihood function defined by the user.
#' @param xrange The bounds on the x-axis for plot visualization.
#' @param parameter The parameter of interest supplied to be added to the plot's horizontal axis.
#'
#' @returns This function returns two plots to visualize the log-likelihood function and how the point estimates were determined and a list of the following elements:
#' \describe{
#' \item{x}{A vector of x values as x converges to the point estimate (i.e., the root of the derivative).}
#' \item{y}{A vector of derivative evaluations corresponding to each step in \code{x}.}
#' }
#' @export
#'
#' @examples
#' \dontrun{
#'
#' myNRML(x0 = 0.1,
#'        delta = 0.000001,
#'        llik = function(x) base::log(stats::dpois(3, lambda = x) * stats::dpois(4, lambda = x)),
#'        xrange = base::c(0.1, 10),
#'        parameter = base::expression(lambda)
#'        )
#'
#' }
myNRML <- function(x0,delta = 0.001,llik,xrange,parameter = "param"){
  # Functions for log-likelihood first and second derivative through first principles
  f <- function(x) (llik(x+delta)-llik(x))/delta
  fdash <- function(x) (f(x+delta)-f(x))/delta

  # Initialization
  d=1000 # Iterations of algorithm
  i=0 # Starting index value
  x=base::c() # Empty vector for x
  y=base::c() # Empty vector for y
  x[1]=x0 # Starting x value
  y[1]=f(x[1]) # Starting y value

  # Run algorithm
  while(d > delta & i<100){
    i=i+1
    x[i+1]=x[i]-f(x[i])/fdash(x[i])
    y[i+1]=f(x[i+1])
    d=base::abs(y[i+1])
  }

  # Plot points, segments and curves
  graphics::layout(base::matrix(1:2,nr=1,nc=2,byrow=TRUE),width=base::c(1,2))
  graphics::curve(llik(x), xlim=xrange,xlab=parameter,ylab="log Lik",main="Log Lik")
  graphics::curve(f(x),xlim=xrange,xaxt="n", xlab=parameter,ylab="derivative",main=  "Newton-Raphson Algorithm \n on the derivative")
  graphics::points(x,y,col="Red",pch=19,cex=1.5)
  graphics::axis(1,x,base::round(x,2),las=2)
  graphics::abline(h=0,col="Red")
  graphics::segments(x[1:(i-1)],y[1:(i-1)],x[2:i],base::rep(0,i-1),col="Blue",lwd=2)
  graphics::segments(x[2:i],base::rep(0,i-1),x[2:i],y[2:i],lwd=0.5,col="Green")

  # Return output
  out <- base::list(x=x,y=y)
  return(out)
}
