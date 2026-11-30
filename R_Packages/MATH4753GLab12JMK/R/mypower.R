#' mypower
#'
#' Calculates the statistical power and type II error rate (\eqn{\beta}) assuming a known population standard deviation.
#'
#' @param n The sample size of your observed data.
#' @param delta The difference between the true mean under \eqn{H_1} and the null mean under \eqn{H_0} (\eqn{\delta = \mu - \mu_0}).
#' @param sigma The known population standard deviation.
#' @param alpha The desired significance level (\eqn{\alpha}).
#'
#' @returns This function generates a plot showing calculated statistical power over a range of sample sizes and a list of the following:
#' \describe{
#'
#'   \item{power}{Calculated statistical power (\eqn{1 - \beta}).}
#'   \item{beta}{Calculated Type II error probability (\eqn{\beta}).}
#'   \item{n}{The provided sample size.}
#'   \item{delta}{The provided mean difference.}
#'   \item{alpha}{The provided significance level.}
#'
#' }
#' @export
#'
#' @examples
#' \dontrun{
#'
#' mypower(n = 10, delta = 2, sigma = 2, alpha = 0.05)
#'
#' }
mypower <- function(n, delta, sigma, alpha) {
  # Get Zbeta
  Zbeta <- (delta * base::sqrt(n) / sigma) - stats::qnorm(1 - alpha / 2, 0 , 1)
  pwr <- stats::pnorm(q = Zbeta, mean = 0, sd = 1)

  # Get beta
  beta <- 1 - pwr

  # Plot
  nseq <- base::seq(0.001, n + 20, length = 1000)
  Zbetas <- (delta * base::sqrt(nseq) / sigma) - stats::qnorm(1 - alpha / 2, 0 , 1)
  pwrs <- stats::pnorm(q = Zbetas, mean = 0, sd = 1)
  base::plot(
    nseq,
    pwrs,
    type = "l",
    main =  base::bquote(bold(
      paste(
        "Power Calculation: ",
        delta,
        " = ",
        .(delta),
        ", ",
        sigma,
        " = ",
        .(sigma),
        ", ",
        alpha,
        " = ",
        .(alpha)
      )
    )),
    xlab = "n",
    ylab = "Power"
  )

  # Outputs
  out <- base::list(
    power = pwr,
    beta = beta,
    n = n,
    delta = delta,
    alpha = alpha
  )

  return(base::invisible(out))

}
