#' lmblast
#'
#' This function extracts and consolidates regression analysis metrics and parameters so that they can be collected into one place for further interpretation, analysis and model consideration or refinement.
#'
#' @param ylm The model object of class \code{lm}.
#' @param alpha Desired significance level for the computation of \eqn{\beta} parameter confidence intervals.
#'
#' @returns This function returns a list of the following:
#' \describe{
#' \item{Rsquared}{The \eqn{R^2} value of the provided model.}
#' \item{Residuals}{The calculated residuals of the provided model.}
#' \item{Design_Matrix}{The design matrix of the provided model.}
#' \item{Response_Vector}{A vector of the response variable values from the provided model.}
#' \item{AIC_val}{The Akaike Information Criterion value for the provided model.}
#' \item{Variance}{The estimated population variance.}
#' \item{CI_param}{A matrix object containing the \eqn{100(1-\alpha)\%} confidence intervals for the \eqn{\beta} parameters.}
#' }
#' @seealso [lm()]
#' @export
#'
#' @examples
#' \dontrun{
#'
#' mod <- lm(DAMAGE~DISTANCE, data = fire)
#'
#' lmblast(mod, alpha = 0.05)
#'
#' }
lmblast <- function(ylm, alpha){

  # Get all important information from model summary
  sm <- base::summary(ylm)

  # Make result variables
  r2 <- sm$r.squared
  res <- stats::residuals(ylm)
  X <- stats::model.matrix(ylm)
  Y <- stats::model.response(stats::model.frame(ylm))
  aic <- stats::AIC(ylm, k = 2)
  s2 <- sm$sigma^2

  # CI
  ci <- stats::confint(ylm, level = 1-alpha)

  # Make and return output
  return(base::invisible(base::list(Rsquared = r2,
              Residuals = res,
              Design_Matrix = X,
              Response_Vector = Y,
              AIC_val = aic,
              Variance = s2,
              CI_param = ci)))

}
