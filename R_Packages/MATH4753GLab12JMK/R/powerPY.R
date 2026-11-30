#' powerPY
#'
#' This function is a direct counterpart to R's \code{\link[stats]{power.t.test}} where statistical power is calculated under the assumption that the population standard deviation is unknown. The function itself calculates statistical power utilizing the \eqn{t}-distribution under \eqn{H_1} where it is a non-central \eqn{t}-distribution \eqn{T\sim t_{df}(\delta)}
#'
#' @param n Sample size (number of observations per group).
#' @param delta Difference in means (\eqn{\mu_1 - \mu_2} or \eqn{\mu - \mu_0}).
#' @param sd Standard deviation of the population/differences.
#' @param power Power of the test (\eqn{1 - \beta}).
#' @param sig.level Significance level (\eqn{\alpha}).
#' @param alternative Character string specifying the alternative hypothesis; must be either \code{"two.sided"} (default) or \code{"one.sided"}.
#' @param type String specifying the type of t-test; must be one of \code{"two.sample"} (default), \code{"one.sample"}, or \code{"paired"}.
#' @param strict Logical. If \code{TRUE}, two-sided power includes the probability of rejection in the opposite direction.
#' @param tol Numerical tolerance used in root-finding solvers.
#'
#' @returns An object of class \code{"power.htest"}, which is a list containing the calculated parameter alongside the user-supplied arguments (formatted identically to the output of \code{\link[stats]{power.t.test}}).
#' @export
#'
#' @examples
#' \dontrun{
#'
#' powerPY(delta = 0.5, sd = 1.0, power = 0.80, sig.level = 0.05)
#'
#' }
powerPY <- function(n = NULL,
                    delta = NULL,
                    sd = 1.0,
                    power = NULL,
                    sig.level = 0.05,
                    alternative = c("two.sided", "one.sided"),
                    type = c("two.sample", "one.sample", "paired"),
                    strict = FALSE,
                    tol = 1e-8) {
  alternative <- base::match.arg(alternative)
  type <- base::match.arg(type)


  py_path <- base::system.file("python", "power.py", package = "MATH4753GLab12JMK")


  reticulate::source_python(py_path)

  res <- power_t_test(
    n = n,
    delta = delta,
    sd = sd,
    power = power,
    sig_level = sig.level,
    alternative = alternative,
    type = type,
    strict = strict,
    tol = tol
  )

  base::class(res) <- "power.htest"
  return(res)
}
