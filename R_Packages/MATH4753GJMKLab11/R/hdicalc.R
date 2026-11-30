#' hdicalc
#'
#' This function calculates Highest Density Intervals (HDI) and Equal Tail Intervals (ETI) for a given stem name and supplied parameters. In the case of HDI this is done by utilizing a modified version of the \code{dendiff()} function to find the root value (representing \eqn{\alpha_1}) where the function represents a difference in density that is equal to 0 and the \eqn{alpha_1} and \eqn{alpha_2} values sum to the desired \eqn{\alpha} level. Essentially this interval ensures that all points within the interval have higher density than those outside it. For ETI the same function is used but the root is not computed and instead \eqn{\alpha} is equally split on the lower and upper tails. The two methods and interval types are compared in the output.
#'
#' @param stem The stem name that represents the distribution to use.
#' @param args A list of the argument parameters for the given stem function.
#' @param alpha The desired significance level to construct the intervals from.
#'
#' @returns This function returns a list of the following:
#' \describe{
#' \item{alpha}{The supplied and desired significance level for the intervals.}
#' \item{alpha1}{The lower-tail probability used for the construction of the HDI.}
#' \item{alpha2}{The upper-tail probability used for the construction of the HDI.}
#' \item{HDI}{The High Density Interval constructed using the calculated \eqn{\alpha_1} and \eqn{\alpha_2} values at the desired \eqn{\alpha} significance level.}
#' \item{RHDI}{The length of the HDI from the \eqn{\alpha_1} quantile to the \eqn{\alpha_2} quantile.}
#' \item{ETI}{The Equal Tail Interval constructed using \eqn{\alpha/2} and \eqn{1-\alpha/2}values for the lower and upper tails respectively at the desired \eqn{\alpha} significance level.}
#' \item{RETI}{The length of the ETI from the \eqn{\alpha/2} quantile to the \eqn{1-\alpha_2} quantile.}
#' }
#' @export
#'
#' @examples
#' \dontrun{
#'
#' hdicalc(stem = "beta", args = list(shape1 = 3, shape2 = 10), alpha = 0.05)
#'
#' }
hdicalc <- function(stem = "norm", args = base::list(mean = 10,sd = 5), alpha = 0.05){

  # function to find the difference in densities
  # Note that this function will toggle to calculating HDI ci's, nr = TRUE (used for newton raphson)
  dendiff <- function(x, nr = TRUE){
    a2 <- alpha - x # get alpha 2
    f <- glue::glue("d", {stem}) # define dstem
    q <- glue::glue("q", {stem}) # define qstem

    qa1 <- base::do.call(q, base::c(base::list(p = x), args)) # quantile1 using do.call applied to concat args
    qa2 <- base::do.call(q, base::c(base::list(p = 1-a2), args)) # quantile2 using do.call applied to concat args
    if(nr == TRUE){ # get diff in densities
      base::do.call(f, base::c(base::list(x = qa1), args)) - do.call(f, base::c(base::list(x = qa2), args)) # diff in densities using do.call applied to concat args
    }else(base::c(qa1,qa2)) # hdi upper and lower
  }
  # find the root of the dendiff function
  l <- stats::uniroot(dendiff, interval = base::c(0,alpha))
  #  Not for NR BUT HDI's
  ll <- dendiff(x = l$root, nr = FALSE)
  # Not for  NR but ETI's
  ll2 <- dendiff(x = alpha/2, nr = FALSE)

  # Return results
  base::list(alpha = alpha, alpha1 = l$root,alpha2 = alpha-l$root,
       HDI = ll, RHDI = ll[2]-ll[1], ETI = ll2, RETI = ll2[2] - ll2[1])
}
