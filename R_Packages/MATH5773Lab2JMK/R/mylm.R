#' mylm
#'
#' This function performs simple linear regression from first principles using matrix algebra.
#'
#' @param x A vector containing the values of the independent variable.
#' @param y A vector containing the values of the dependent variable (Response).
#' @param alpha Desired significance level for the computation of \eqn{\beta} parameter confidence intervals.
#'
#' @returns This function returns a scatterplot of the supplied data fitted with the regression line and a list of the following:
#' \describe{
#' \item{betahats}{A matrix object containing \eqn{\hat{\beta_0}} and \eqn{\hat{\beta_1}}.}
#' \item{ci_est}{A matrix object containing the \eqn{100(1-\alpha)\%} confidence intervals for the \eqn{\beta} parameters.}
#' \item{X}{The design matrix for the regression analysis.}
#' \item{Y}{A matrix containing the values of the response variable.}
#' \item{SSE}{The Sum of Squared Errors value.}
#' \item{plot}{The \code{ggplot} object of the regression plot.}
#' \item{alpha}{The supplied significance level for the computation of \eqn{\beta} parameter confidence intervals.}
#' }
#' @export
#'
#' @examples
#' \dontrun{
#'
#' mod1 <- mylm(spruce$BHDiameter, spruce$Height, alpha = 0.05)
#'
#' mod1$betahats
#' mod1$ci_est
#'
#' }
mylm <- function(x, y, alpha = 0.05){

  # Make design matrix X
  X <- base::matrix(base::c(base::rep(1, base::length(x)), x), ncol = 2, byrow = FALSE)

  # Set Y
  Y <- base::matrix(y, ncol = 1)

  # Beta estimates using formula from book
  beta_est <- base::solve(base::t(X)%*%X)%*%(base::t(X)%*%Y)
  base::rownames(beta_est) <- base::c("beta[0]", "beta[1]")

  # Get S2 using formula from the book
  SSE <- base::t(Y)%*%Y - (base::t(beta_est)%*%t(X)%*%Y)
  s2 <- SSE / (base::length(x) - 2)

  # Make plot with ggplot
  plot <- ggplot2::ggplot(mapping = ggplot2::aes(x = x, y = y)) +
    ggplot2::geom_point(shape = 21, fill = "green", color = "black", size = 2) +
    ggplot2::geom_segment(ggplot2::aes(x = base::min(x), y = beta_est[1]+beta_est[2]*base::min(x), xend = base::max(x), yend = beta_est[1]+beta_est[2]*base::max(x)), color = "blue") +
    ggplot2::ylim(0, base::max(y)*1.1) +
    ggplot2::annotate("text",x = 22, y = 3, label = base::as.expression(base::bquote("Regression Line Equation:" ~ hat(y) == .(base::round(beta_est[1],4)) + (.(base::round(beta_est[2],4))) * x))) +
    ggplot2::theme_bw() +
    ggplot2::labs(title = "SLR Model for y vs. x", x = "x", y = "y") +
    ggplot2::theme(
      panel.grid.major = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(face = "bold", hjust = 0.5)
    )

  # Show plot
  base::print(plot)

  # Get CI for betahats
  cmat <- base::solve(base::t(X)%*%X)
  t_crit <- stats::qt(1-alpha/2, df = base::length(x) - 2)
  s <- base::sqrt(s2)

  ci_lower_b0 <- beta_est[1] - (t_crit*s*base::sqrt(cmat[1,1]))
  ci_upper_b0 <- beta_est[1] + (t_crit*s*base::sqrt(cmat[1,1]))
  ci_lower_b1 <- beta_est[2] - (t_crit*s*base::sqrt(cmat[2,2]))
  ci_upper_b1 <- beta_est[2] + (t_crit*s*base::sqrt(cmat[2,2]))

  ci_mat <- base::matrix(base::c(ci_lower_b0, ci_upper_b0, ci_lower_b1, ci_upper_b1), ncol = 2, nrow = 2, dimnames = base::list(base::c("beta[0]", "beta[1]"), base::c(base::paste0(alpha/2*100, " %"), base::paste0((1-alpha/2)*100, " %"))), byrow = TRUE)

  # Return invisible list
  return(base::invisible(base::list(
    betahats = beta_est,
    ci_est = ci_mat,
    X = X,
    Y = Y,
    SSE = base::as.numeric(SSE),
    plot = plot,
    alpha = alpha
  )))

}
