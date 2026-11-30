#' mymlnorm
#'
#' This supplied function allows for the computation of point estimates using the method of Maximum Likelihood through Grid Approximation for samples that come from normal distributions.
#'
#' @param x Values supplied as the values of your random variable.
#' @param mu \eqn{\mu} values supplied as grid to be estimated by function.
#' @param sig \eqn{\sigma} supplied as grid to be estimated by function.
#' @param ... Extra arguments passed to \code{contour()}.
#'
#' @returns This function returns a plot to visualize how the maximum likelihood estimate was determined and a list of the following elements:
#' \describe{
#' \item{x}{The vector of x values that represents your sample.}
#' \item{muest}{The maximum likelihood estimate of \eqn{\mu} for the data supplied.}
#' \item{sigest}{The maximum likelihood estimate of \eqn{\sigma} for the data supplied.}
#' \item{maxl}{The value of the likelihood function when evaluated at the computed estimates. It represents the maximum height (joint probability density) achieved by the likelihood surface.}
#' }
#' @export
#'
#' @examples
#' \dontrun{
#'
#' results <- mymlnorm(x = base::c(5,7,7,8,10),
#'                     mu = base::seq(5, 10, by = 0.01),
#'                     sig = base::seq(0.5, 4, by = 0.01)
#'                     )
#'
#' results
#'
#' }
mymlnorm=function(x,mu,sig,...){  #x sample vector
  nmu=base::length(mu) # number of values in mu
  nsig=base::length(sig) # number of values in sig
  n=base::length(x) # sample size
  zz=base::c()    ## initialize a new vector
  lfun=function(x,m,p) base::log(stats::dnorm(x,mean=m,sd=p))   # log lik for normal
  for(j in 1:nsig){
    z=base::outer(x,mu,lfun,p=sig[j]) # z a matrix
    # col 1 of z contains lfun evaluated at each x with first value of mu,
    # col2 each x with 2nd value of m
    # all with sig=sig[j]
    y=base::apply(z,2,sum)
    # y is a vector filled with log lik values,
    # each with a difft mu and all with the same sig[j]
    zz=base::cbind(zz,y)
    ## zz is the matrix with each column containing log L values, rows difft mu, cols difft sigmas
  }
  maxl=base::max(base::exp(zz))
  coord=base::which(base::exp(zz)==maxl,arr.ind=TRUE)
  maxlsig=base::apply(zz,1,max)
  graphics::contour(mu,sig,base::exp(zz),las=3,xlab=base::expression(mu),ylab=base::expression(sigma),axes=TRUE,
          main=base::expression(base::paste("L(",mu,",",sigma,")",sep="")),...)
  mlx=base::round(base::mean(x),2)  # theoretical
  mly=base::round(base::sqrt((n-1)/n)*stats::sd(x),2)
  #axis(1,at=c(0:20,mlx),labels=sort(c(0:20,mlx)))
  #axis(2,at=c(0:20,mly),labels=TRUE)
  graphics::abline(v=base::mean(x),lwd=2,col="Green")
  graphics::abline(h=base::sqrt((n-1)/n)*stats::sd(x),lwd=2,col="Red")

  # Now find the estimates from the co-ords
  muest=mu[coord[1]]
  sigest=sig[coord[2]]

  graphics::abline(v=muest, h=sigest)

  # Return estimates
  return(base::list(x = x, muest = muest, sigest = sigest, maxl = maxl))
}
