#' myboot
#'
#' This supplied function allows for the computation of point and interval estimates using the bootstrap method.
#'
#' @param iter Number of iterations to perform in bootstrap. Defaults to \code{10000}.
#' @param x Vector containing sample to be used in bootstrap.
#' @param fun Desired function to bootstrap and obtain a point and interval estimate for. Defaults to \code{"mean"}.
#' @param alpha Desired significance level of confidence intervals. Defaults to \code{0.05}.
#' @param cx Argument to adjust text overlay size on plot. Defaults to \code{1.5}.
#' @param ... Extra arguments passed to \code{hist()}.
#'
#' @returns The function returns a histogram plot with the desired parameter point and interval estimates overlay, as well as a list with the following:
#' \describe{
#' \item{ci}{The confidence interval estimates for the chosen alpha level for the desired parameter.}
#' \item{fun}{The function used to calculate the parameter of interest.}
#' \item{x}{The values from the sample used in the bootstrap.}
#' }
#' @export
#'
#' @examples
#' \dontrun{
#'
#' myboot(iter = 10000,
#'        x = MATH4753GLab10JMK::ddt$WEIGHT[MATH4753GLab10JMK::ddt$SPECIES == "LMBASS"],
#'         fun = "mean",
#'         alpha = 0.05)
#'
#'
#' }
myboot <- function(iter = 10000,x,fun = "mean",alpha = 0.05,cx = 1.5,...){  #Notice where the ... is repeated in the code
  n <- base::length(x)   #sample size

  y <- base::sample(x, n * iter,replace = TRUE) # Generate vector of re-sampled values
  rs.mat <- base::matrix(y,nr = n,nc = iter,byrow = TRUE) # store re-sampled values in matrix
  xstat <- base::apply(rs.mat,2,fun) # xstat is a vector and will have iter values in it - applied function to re-sample matrix by column
  ci <- stats::quantile(xstat,base::c(alpha/2,1-alpha/2))# Nice way to form a confidence interval - get quantiles for lower and upper bounds
  # A histogram follows
  # The object para will contain the parameters used to make the histogram
  para <- graphics::hist(xstat,
               freq = FALSE,
               las = 1,
               main = base::paste("Histogram of Bootstrap sample statistics",
                            "\n","alpha=",alpha," iter=",iter,sep=""),
               ...)

  #mat will be a matrix that contains the data, this is done so that I can use apply()
  mat <- base::matrix(x,nr=base::length(x),nc=1,byrow=TRUE)

  #pte is the point estimate
  #This uses whatever fun is
  pte <- base::apply(mat,2,fun)
  graphics::abline(v=pte,lwd=3,col="Black")# Vertical line
  graphics::segments(ci[1],0,ci[2],0,lwd=4)      #Make the segment for the ci
  graphics::text(ci[1],0,base::paste("(",base::round(ci[1],2),sep=""),col="Red",cex=cx)
  graphics::text(ci[2],0,base::paste(base::round(ci[2],2),")",sep=""),col="Red",cex=cx)

  # plot the point estimate 1/2 way up the density
  graphics::text(pte,base::max(para$density)/2,base::round(pte,2),cex=cx)

  base::invisible(base::list(ci = ci,fun = fun,x = x))# Some output to use if necessary
}
