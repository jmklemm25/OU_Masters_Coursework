#' conf_level_oneshot
#'
#' A supplementary function used to calculate confidence levels for one shot device reliability.
#'
#' @param n The number of experiments that are being performed.
#' @param k The maximum allowable number of observed failures in n experiments.
#' @param p The failure rate of the one-shot device.
#'
#' @returns A confidence level approximation for one-shot device reliability.
#' @export
#'
#' @examples
#' \dontrun{
#'  conf_level_oneshot(n = 15, k = 1, p = 0.12)
#' }
conf_level_oneshot <- function(n, k, p){

  # Calculate the confidence level
  conf_level <- 1 - stats::pbinom(k, n, p)

  # Return the value
  return(conf_level)

}
