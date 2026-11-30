#' ciNonSym
#'
#' This function calculates the Non-Symmetric Confidence Interval and performs a hypothesis test for the population mean of supplied data and parameters. The Non-Symmetric Confidence Interval is determined by first finding \eqn{\alpha_1} and \eqn{\alpha_2} values that sum to \eqn{\alpha}, and then by finding the upper and lower bounds through the use of the \eqn{T} statistic. The hypothesis test utilizes the ball method to test whether \eqn{\mu_0 \pm \epsilon} is within the Non-Symmetric Interval. Additionally this function was specifically made to be used with the DDT data set (included in package) and can be altered to fit any needs outside of this data.
#'
#' @param data The quantitative vector data used to construct the Non-Symmetric Interval for and perform the hypothesis test on.
#' @param alpha The desired \eqn{\alpha} value used to calculate \eqn{\alpha_1}. Represents the total significance level of the interval.
#' @param alpha2 The desired \eqn{\alpha_2} value used to calculate \eqn{\alpha_1}. Represents the upper tail probability of the interval.
#' @param mu0 The hypothesized mean value of the data to form the \eqn{H_0: \mu = \mu_0}.
#' @param epsilon The value used to construct the ball around which \eqn{mu_0} is evaluated.
#' @param bins The number of bins to have in the histogram output.
#' @param species_name The species name used for plot title.
#' @param river_name The river name used for plot title.
#' @param quant_name The quantitative variable used for plot title.
#'
#' @returns This function returns a list with the following:
#' \describe{
#' \item{Plot}{The printable \code{ggplot} object that is a histogram plot which shows the distribution of data where values are colored based on if they're within the Non-Symmetric Confidence Interval or not.}
#' \item{ci}{The Non-Symmetric Confidence Interval lower and upper bounds.}
#' \item{t}{The calculated \eqn{T_{calc}} values at the Non-Symmetric Confidence Interval bounds.}
#' \item{test}{The result of the hypothesis test indicating whether ball interval around \eqn{\mu_0 \pm \epsilon} is contained within the Non-Symmetric Confidence Interval}
#' \item{ball}{The lower and upper values of the ball interval.}
#'
#' }
#' @export
#'
#' @examples
#' \dontrun{
#'
#' ciNonSym(d = ddt$LENGTH[ddt$SPECIES == "CCATFISH"],
#' alpha = 0.05,
#' alpha2 = 0.02,
#' mu0 = 45,
#' epsilon = 4,
#' bins = 25,
#' species_name = "CCATFISH",
#' river_name = "ALL",
#' quant_name = "LENGTH")
#'
#' }
ciNonSym <- function(data, alpha , alpha2 , mu0, epsilon, bins, species_name, river_name, quant_name) {
  # Get important values for calculations
  n <- base::length(data)
  y_bar <- base::mean(data)
  s <- stats::sd(data)

  # Get alpha1
  alpha1 <- alpha - alpha2

  # Get critical t-values
  t_a2 <- stats::qt(1 - alpha2, df = n - 1)
  t_a1 <- stats::qt(1 - alpha1, df = n - 1)

  # Get ci bounds
  lower_bound <- y_bar - t_a2 * (s / base::sqrt(n))
  upper_bound <- y_bar + t_a1 * (s / base::sqrt(n))

  # Test our H0
  ball_lower <- mu0 - epsilon
  ball_upper <- mu0 + epsilon
  test_result <- (ball_lower >= lower_bound) & (ball_upper <= upper_bound)

  # Plot the histogram and fill by within ci bounds
  df <- base::data.frame(x = data) |>
    dplyr::mutate(CI = dplyr::case_when(x < lower_bound | x > upper_bound ~ "Out",
                          x >= lower_bound & x <= upper_bound ~ "In"))

  # Have plot generate dynamic title based on what data is used
  p <- ggplot2::ggplot(df, ggplot2::aes(x = x)) +
    ggplot2::geom_histogram(ggplot2::aes(fill = CI), bins = bins) +
    ggplot2::labs(title = base::bquote(
      .(base::paste0(species_name, " Species From ", river_name, " River(s) Tested against ")) *  H[0] * ":" ~ mu == .(mu0) %+-% .(epsilon) * .(base::paste0(" for ", quant_name)))) +
    ggplot2::theme(plot.title = ggplot2::element_text(size=12))

  # Return results
  return(base::list(
    plot = p, # added for shiny app functionality
    ci = base::c(lower_bound, upper_bound),
    t = base::c(-t_a2, t_a1), # Set lower critical value as negative
    test = test_result,
    ball = base::c(ball_lower, ball_upper)
  ))
}
