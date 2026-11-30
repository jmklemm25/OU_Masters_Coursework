#' overbook_binair
#'
#' This supplemental function is used to solve the airline overbooking problem. The optimal n value for tickets sold is determined through minimizing the absolute value of the objective function defined as \code{pbinom(N, n, p) - 1 + gam}. The n range is determine by the N being the minimum and the maximum being N * (1.25), which is reasonable given it wouldn't be wise for an airline to overbook a flight more than 25\% (also making sure to round up for discrete distributions).
#'
#' @param N The number of seats on the flight.
#' @param p The probability that a ticket purchaser will show up to the flight.
#' @param gam The probability (gamma) of overbooking the flight (The probability of more people showing up than seats on the plane when overbooked).
#'
#' @returns The optimal number of tickets to sell such that the probability of overbooking is closest to gamma.
#' @export
#'
#' @examples
#' \dontrun{
#'
#' overbook_binair(N = 200, p = 0.95, gam = 0.2)
#'
#' }
overbook_binair <- function(N, p, gam){
  # Get suitable n range to test
  lwr <- N
  upr <- ceiling(N * (1.25))
  n <- lwr:upr

  # Define objective function
  fn <- stats::pbinom(N, n, p) - 1 + gam

  # Get minimum index value
  mins <- which.min(abs(fn))

  # Isolate minimum ticket number
  optimal_n <- n[mins]

  # Show result
  optimal_n


}
