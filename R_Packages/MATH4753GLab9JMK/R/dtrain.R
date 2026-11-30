#' dtrain
#'
#'This function represents the Probability Density Function of the Train Lateness Model. The function takes in a specific \eqn{y} value and outputs the density at a specific value along the distribution.
#'
#' @param y Specific value of the random variable \eqn{Y}. The value represents the minutes early (negative) or late (positive) a train is when arriving.
#'
#' @returns This function returns a single value that is the density at a specific \eqn{y} value. This density is the height along the distribution curve at the specific \eqn{y} point and can be described as the relative likelihood.
#' @export
#'
#' @examples
#' \dontrun{
#'
#' dtrain(y = 0)
#'
#' }
dtrain <- function(y){

  # Use ifelse to make correct pdf
  base::ifelse(y > -5 & y < 5, (3/500)*(25 - y**2), 0)

}
