#' myciplot
#'
#' This function allows you to assess a Linear Regression model and consolidate important details such as parameter estimations and their confidence intervals. Essentially this function extracts information about your model and generates diagnostic plots to assess whether it should be used for downstream analysis.
#'
#' @param lm_mod The Linear Regression model of the class \code{lm}.
#' @param alpha The desired \eqn{\alpha} level to calculate the confidence intervals for.
#' @param f An argument to adjust the smoother span for the 'lowess' line drawn on the Residuals vs. Fitted-Values plot.
#'
#' @returns This function returns two diagnostic plots with the first being a distribution of the Residuals overlayed with the theoretical curve for normality and the second being the Residuals vs. Fitted-Values plot that allows you to assess the assumptions of constant variance and model specification. Addtionally the function returns a list containing the following:
#' \describe{
#' \item{hbeta0}{The estimated \eqn{\hat{\beta}_0} intercept value for the Linear model.}
#' \item{hbeta1}{The estimated \eqn{\hat{\beta}_1} slope value for the Linear model.}
#' \item{hsigma2}{The estimated \eqn{\hat{sigma}^2} variance for the Linear model.}
#' \item{beta0_ci}{The \eqn{100(1-\alpha)\%} confidence interval for \eqn{\beta_0}.}
#' \item{beta1_ci}{The \eqn{100(1-\alpha)\%} confidence interval for \eqn{\beta_1}.}
#' \item{sigma2_ci}{The \eqn{100(1-\alpha)\%} confidence interval for \eqn{\sigma^2}.}
#' \item{residuals}{The calculated residuals for the Linear model obtain from the supplied \code{lm_mod}.}
#' \item{fitted_values}{The calculated fitted-values for the Linear model obtain from the supplied \code{lm_mod}.}
#' }
#' @export
#'
#' @examples
#' \dontrun{
#'
#' mod <- lm(PIPE~GUESS, data = dowsing)
#'
#' results <- myciplot(lm_mod = mod, alpha = 0.05, f = 0.6)
#'
#' results
#'
#' }
myciplot <- function(lm_mod, alpha = 0.05, f = 2/3){

  # Get useful values
  res <- stats::residuals(lm_mod)
  fitval <- stats::fitted.values(lm_mod)

  # Get summary of your linear model
  sm <- base::summary(lm_mod)

  # Get ci for beta parameters
  ci <- stats::confint(lm_mod, level = 1-alpha)

  # Define estimates for beta0, beta1 and sigma2
  hbeta0 <- sm$coefficients[1,1]
  hbeta1 <- sm$coefficients[2,1]
  hsigma2 <- sm$sigma**2

  # Define the 100(1-alpha)% ci for each parameter above
  beta0_ci <- ci[1,]
  beta1_ci <- ci[2,]
  low_sig <- base::paste0(alpha/2 *100, "%")
  high_sig <- base::paste0((1-alpha/2)*100, "%")
  sigma2_ci <- stats::setNames(base::c((sm$df[2]*hsigma2 / stats::qchisq(1-alpha/2, sm$df[2])),
                           (sm$df[2]*hsigma2 / stats::qchisq(alpha/2, sm$df[2]))),
                         base::c(low_sig, high_sig))

  # Histogram of residuals
  h <- graphics::hist(res, plot = FALSE)
  hcol <- h$density / base::max(h$density)

  graphics::hist(res,
       freq = FALSE,
       col = grDevices::rgb(hcol, hcol^2, 0),
       xlab = "Residuals",
       ylab = "Density",
       main = "Distribution of Residuals")
  graphics::curve(stats::dnorm(x, mean = 0, sd = sm$sigma), col = "green", add = TRUE, lwd = 2)

  # Diagnostic plot
  base::plot(x = fitval, y = res,
       pch = 21,
       cex = 1.5,
       col = "black",
       bg = "green",
       main = "Diagnostic Plot",
       ylab = "Residuals",
       xlab = "Fitted Values",
       panel.first = {graphics::grid(col = "lightgray", lty = "dotted")
       graphics::abline(h = 0, col = "red", lty = 2)})
  graphics::lines(stats::lowess(x = fitval, y = res, f = f), lwd = 2, col = "blue")


  # Output list
  out <- base::list(hbeta0 = hbeta0,
              hbeta1 = hbeta1,
              hsigma2 = hsigma2,
              beta0_ci = beta0_ci,
              beta1_ci = beta1_ci,
              sigma2_ci = sigma2_ci,
              residuals = res,
              fitted_values = fitval)

  # Return output
  return(base::invisible(out))

}
