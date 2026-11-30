#' ptrain
#'
#' This function represents the Cumulative Distribution Function of the Train Lateness Model. The function takes in a specific \eqn{y} value and outputs the lower-tail probability that the train is arriving no later than \eqn{y}. In other words this function calculates \eqn{P(Y \le y)}.
#'
#' @param y Specific value of the random variable \eqn{Y}. The value represents the minutes early (negative) or late (positive) a train is when arriving.
#'
#' @returns This function returns a single value that is the lower-tail probability \eqn{P(Y \le y)}. This represents the probability that the train is no arriving not later than \eqn{y}.
#' @export
#'
#' @examples
#' \dontrun{
#'
#' ptrain(y = 0)
#'
#' }
ptrain <- function(y){

  # Use case_when to get correct cdf

  dplyr::case_when(
    y <= -5          ~ 0,
    y > -5 & y < 5   ~ (3/20)*y - (1/500)*(y^3) + (1/2),
    y >= 5           ~ 1
  )

}
