#' mymld
#'
#' This supplied function is an improved version of \code{mymaxlik()} that allows for the computation of point estimates using the method of Maximum Likelihood through Grid Approximation. The improvement here is the addition of the delta argument which allows for a fine detailed approach to visualizing and calculating the point estimates.
#'
#' @param lfun The log-likelihood function defined by the user.
#' @param x Values supplied as the values of your random variable.
#' @param param Parameter supplied as grid to be estimated by function.
#' @param delta Scalar value specifying the fine grid step size around the initial estimate. Defaults to \code{0.0001}.
#'
#' @returns This function returns the Maximum Likelihood Estimate and two plots to visualize how this value was determined. The left plot is the visualization from a broader view and the right plot shows the finer detailed visualization.
#' @export
#'
#' @examples
#' \dontrun{
#'
#' results <- mymld(lfun = function(x,param) base::log(stats::dpois(x,lambda=param)),
#'                     x = base::c(5,5,6,7),
#'                      param = base::seq(0, 20, by = 0.001))
#'
#' results
#'
#'}
mymld=function(lfun,x,param,delta=0.0001){    # param = parameter values, delta=accuracy, x=data
  z=base::outer(x,param,lfun)    # create outer product and evaluate at lfun
  y=base::apply(z,2,sum) # x by param, 2=columns , sum columns = sum of log lik

  i=base::max(base::which(y==base::max(y)))# the index for which y is biggest, if two then take the last one

  param2=base::seq(param[i-2],param[i+2],by=delta)# The maximum will be between these two, increments by delta
  zz=base::outer(x,param2,lfun) # new z, call it zz
  yy=base::apply(zz,2,sum)   # new y, call it yy
  ii=base::max(base::which(yy==base::max(yy)))# new i,  call it ii , if two, take max of them (last one)
  graphics::layout(base::matrix(base::c(1,2),nrow = 1,ncol = 2,byrow = TRUE))# divide plotting space for two graphs
  base::plot(param,y,col = "Blue",type = "l",lwd = 2,ylab = "Log. Lik.",xlab = base::expression(theta))# plot log lik Vs parameter values
  graphics::abline(v=param[i],lwd=2,col="Red") # Show vertical line at estimated value
  graphics::axis(3,param[i],base::round(param[i],2))
  graphics::points(param[i],y[i],pch=19,cex=1.5,col="Black")# Plot the point
  base::plot(param2,yy,col="Blue",type="l",lwd=2,ylab="Log. Lik.",xlab=base::expression(theta)) # construct new plot for refined estimate
  graphics::abline(v=param2[ii],lwd=2,col="Red")  # new verical line
  val=base::round(param2[ii],base::abs(base::log10(delta))) ## rounds to the nth place where n is st delta=10^-n.
  graphics::axis(3,param2[ii],val)
  graphics::points(param2[ii],yy[ii],pch=19,cex=1.5,col="Black")

  # Return estimate
  out <- param2[ii]
  return(out)
}
