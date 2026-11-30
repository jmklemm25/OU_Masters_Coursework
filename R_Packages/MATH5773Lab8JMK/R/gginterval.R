#' gginterval
#'
#' This function is to be used in conjunction with the included EPOXY data set where the desired reference baselines for SYSTEM and EXP-TIME are selected. Using the desired data the purpose of this function is to calculate point estimates for the \eqn{\beta} coefficients and their respective \eqn{100(1-\alpha)\%} \eqn{\beta} confidence intervals, as well as provide a plot showing boxplots of the corrosion rates for each exposure time.
#'
#' @param df The EPOXY data in data frame format with desired reference baselines.
#' @param alpha The desired significance level for the \eqn{100(1-\alpha)\%} \eqn{\beta} estimate confidence interval calculations.
#'
#' @returns This function returns a plot containing boxplots of the corrosion rates for each exposure time. Additionally it returns a named list containing the following:
#' \item{Point_Estimates}{The point estimates for the \eqn{\beta} coefficients.}
#' \item{Estimates_CI}{The \eqn{100(1-\alpha)\%} \eqn{\beta} estimate confidence intervals.}
#' \item{Plot}{The ggplot object of the boxplots.}
#' @export
#'
#' @examples
#' \dontrun{
#'
#' dfr <- myrebase(SYSTEM_base = 2, EXP_base = 60)
#' gginterval(dfr, 0.05)
#'
#' }
gginterval <- function(df, alpha = 0.05){

  # Make plot
  p <- df |> ggplot2::ggplot(ggplot2::aes(x = `EXP-TIME`, y = CORRATE, fill = `EXP-TIME`)) +
    ggplot2::geom_boxplot() +
    ggplot2::geom_point()

  # Get beta estimates and CIs
  mod <- stats::lm(CORRATE ~ SYSTEM + `EXP-TIME`, data = df)
  est <- stats::coef(mod)
  est_ci <- stats::confint(mod, level = 1 - alpha)

  # Make output list
  out <- base::list(Point_Estimates = est,
              Estimates_CI = est_ci,
              plot = p)

  # Return output
  base::return(out)
}
