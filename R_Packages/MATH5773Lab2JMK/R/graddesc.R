#' graddesc
#'
#' This function is used to demonstrate gradient descent in the context of least squares estimation for simple linear regression. The concept here is that with initial values for \eqn{\mathbf{\hat{\beta}}} we can demonstrate convergence to the \eqn{\mathbf{\hat{\beta}}} where the Sum of Squared Errors (SSE) is minimized using the following formula:
#' \deqn{\hat{\beta}_{i+1} = \hat{\beta}_i - s \nabla_{\hat{\beta}} SSE}
#'
#' @param binit A vector containing the initial estimates for \eqn{\beta_0} and \eqn{\beta_1} respectively.
#' @param s The learning rate used in the gradient descent formula which determines the step size / rate of convergence.
#' @param iter The number of iterations to perform for gradient descent.
#' @param ylm A model object of class \code{lm}
#' @param X The design matrix of the data.
#' @param Y A matrix of the response variable.
#'
#' @returns This function returns the tail output of gradient descent showing the convergence of the \eqn{\hat{\beta}} parameters at the minimized SSE, and the following plots:
#' \enumerate{
#' \item A plot showing the convergence of \eqn{\hat{\beta_0}} to the value determined by \code{lm()} through each iteration of gradient descent.
#' \item A plot showing the convergence of \eqn{\hat{\beta_1}} to the value determined by \code{lm()} through each iteration of gradient descent.
#' \item A plot showing how the value of SSE is minimized through each iteration of gradient descent.
#' }
#'
#' @seealso [lm()]
#' @export
#'
#' @examples
#' \dontrun{
#'
#' XX <- matrix(c(rep(1, length(fire$DISTANCE)), fire$DISTANCE), ncol = 2, byrow = FALSE)
#' YY <- matrix(fire$DAMAGE, ncol = 1)
#' mod <- lm(DAMAGE~DISTANCE, data = fire)
#'
#' graddesc(binit = c(10,4), s  = 0.001, iter = 500, ylm = mod,  X = XX, Y = YY)
#'
#'
#' }
graddesc <- function(binit, s, iter, ylm, X, Y){

  # Define matrix for beta
  beta <- base::matrix(data = NA, nrow = 2, ncol = iter + 1)

  # Add initial estimates as first column - beta0 above beta1
  beta[, 1] <- binit

  # Define vector of gradient magnitudes for plotting
  gradmag <- base::vector(mode = "numeric", length = iter + 1)

  # Start loop to get estimates and values
  for (i in 1:iter){

    grad <- -2*((base::t(X)%*%Y) - (base::t(X)%*%X%*%beta[, i]))
    gradmag[i] <- base::sqrt(base::t(grad)%*%grad)
    beta[, i + 1] <- beta[, i]-s*grad

  }

  # Separate the betas for plotting
  beta0 <- beta[1, ]
  beta1 <- beta[2, ]

  # Get coef from ylm for abline - LS estimates
  coeffs <- stats::coef(ylm)
  tbeta0 <- coeffs[1]
  tbeta1 <- coeffs[2]

  # Plots
  graphics::par(mfrow = base::c(3,1))

  # Intercept plot
  base::plot(beta0, type = "p", ylim = base::c((tbeta0-0.3), (tbeta0+0.1)), ylab = "Intercept")
  graphics::abline(h = tbeta0, col = "blue")

  # Slope plot
  base::plot(beta1, type = "p", ylim = base::c((tbeta1-0.3), (tbeta1+0.1)), ylab = "Slope")
  graphics::abline(h = tbeta1, col = "blue")

  # Gradient plot
  base::plot(gradmag, type = "l", ylim = base::c(0, base::max(gradmag)), ylab = "Gradient of SSE")

  # Print tail outputs for the beta estimate convergence
  base::print(utils::tail(beta0))
  base::print(utils::tail(beta1))

  # Reset plot windowing
  graphics::par(mfrow = base::c(1,1))

}
