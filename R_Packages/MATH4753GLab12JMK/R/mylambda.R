#' mylambda
#'
#' This function is an exploration of hypothesis testing using the Fisher Likelihood Ratio where \eqn{\lambda = \frac{L(0)}{L(\bar{y})}} for the hypotheses \eqn{H_0: \mu = 0} and \eqn{H_1: \mu > 0}. Further derivation of this likelihood ratio reveals the rejection rule \eqn{\Lambda \le \lambda_\alpha} which is equal to \eqn{\bar{Y} \ge \bar{y_\alpha}}. With this we use the bootstrap and Monte Carlo simulation techniques to generate distributions for the test statistics \eqn{\ln(\lambda)} and \eqn{\bar{Y}} where we can apply those derived rejection rules to interpret the empirically obtained distributions to assess our original hypotheses.
#'
#' @param y A vector containing a sample of observed data.
#' @param iter The number of iterations for the bootstrap to undergo.
#' @param alpha The desired significance level (\eqn{\alpha}) used to calculate the rejection-acceptance cut-off values for the \eqn{\ln(\lambda)} and \eqn{\bar{Y}} test statistics.
#'
#' @returns This function generates two distribution plots for each of the test statistics \eqn{\ln(\lambda)} and \eqn{\bar{Y}} with the theoretically derived rejection rule boundaries, as well as a list containing the following:
#' \describe{
#'
#' \item{xstat1}{Bootstrap values of \eqn{\ln(\lambda)}.}
#' \item{xstat2}{Bootstrap values of \eqn{\bar{Y}}.}
#' \item{loglamcut}{The empirical cutoff for the \eqn{\ln(\lambda)} distribution.}
#' \item{ybarcut}{The empirical cutoff for the \eqn{\bar{Y}} distribution.}
#' \item{sam}{Vector of re-sampled data of length \code{n * iter}.}
#' \item{mat}{Matrix of re-sampled data of dimension \code{n x iter}.}
#' \item{ybarcutest}{The \eqn{\bar{Y}} cutoff calculated via the theoretically derived formula \eqn{\sqrt{\frac{-2*\ln{\lambda_\alpha}}{n}}}.}
#'
#' }
#' @export
#'
#' @examples
#' \dontrun{
#' y_sample <- c(4.5052, 5.4089, 4.8848, 5.0478, 6.9697, 4.4436, 3.8956, 5.9755, 4.6879, 6.1052)
#' res <- mylambda(y = y_sample, iter = 10000, alpha = 0.05)
#' }
mylambda <- function(y, iter, alpha) {
  # Get useful data objects and nested lambda conversion function
  y <- y
  n <- base::length(y)
  ybar <- base::mean(y)
  log_lambdafy <- function(y_col) {
    ybr <- base::mean(y_col)

    return((-n * (ybr)^2) / 2)

  }

  # Bootstrap setup
  yboot <- base::sample(y, n * iter, replace = TRUE)
  boot_mat <- base::matrix(yboot,
                     nr = n,
                     nc = iter,
                     byrow = TRUE)

  # Xstat calcs
  xstat1 <- base::apply(boot_mat, 2, log_lambdafy)
  xstat2 <- base::apply(boot_mat, 2, mean)

  # Generate crit values from bootstrap
  loglamcut <- stats::quantile(xstat1, probs = alpha) # lower
  ybarcut <- stats::quantile(xstat2, probs = 1 - alpha) # upper

  # Get the xstat1 ratio for dynamic coloring of hist plot
  h1 <- graphics::hist(xstat1, plot = FALSE)
  hcol1 <- h1$density / base::max(h1$density)

  # Histogram of xstat1
  graphics::hist(
    xstat1,
    freq = FALSE,
    col = grDevices::rgb(hcol1, hcol1^2, 0),
    xlab = base::expression(ln(lambda)),
    main = base::bquote(bold("Distribution of" ~ ln(lambda)))
  )
  graphics::abline(v = loglamcut,
         lwd = 2,
         col = "blue")

  # Get the xstat2 ratio for dynamic coloring of hist plot
  h2 <- graphics::hist(xstat2, plot = FALSE)
  hcol2 <- h2$density / base::max(h2$density)

  # Histogram of xstat2
  graphics::hist(
    xstat2,
    freq = FALSE,
    col = grDevices::rgb(hcol2, hcol2^2, 0),
    xlab = base::expression(bar(Y)),
    main = base::bquote(bold("Distribution of" ~ bar(Y)))
  )
  graphics::abline(v = ybarcut,
         lwd = 2,
         col = "blue")

  # Ybar cut-off estimate
  ybarcutest <- base::sqrt((-2 * loglamcut) / n)

  # Output list
  out <- base::list(
    xstat1 = xstat1,
    xstat2 = xstat2,
    loglamcut = loglamcut,
    ybarcut = ybarcut,
    sam = yboot,
    mat = boot_mat,
    ybarcutest = ybarcutest
  )

  return(base::invisible(out))

}
