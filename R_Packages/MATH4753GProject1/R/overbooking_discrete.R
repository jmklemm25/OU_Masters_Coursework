#' Airline Overbooking Optimization Discrete Case
#'
#' This standalone function defines an objective function that is a function of n for solving the airline overbooking problem using the Binomial distribution. It utilizes the absolute value of the objective function to determine a minimum where the chosen number of tickets to sell satisfies the chosen conditions.
#'
#' @param n An integer range of ticket values to be sold. Input choice is open for any range but it is highly recommended to set minimum as N and define a reasonable upper limit.
#' @param N The total number of seats on the airplane.
#' @param p The probability that a ticket holder will show up to the flight.
#' @param gam The probability of overbooking the flight (i.e. the probability that more people show up to the flight than there are seats).
#' @param plot Option to allow for optional plot generation (TRUE or FALSE).
#'
#' @returns A plot of the objective function and the absolute value of the objective function with lines intersecting where optimal number of tickets to be sold is. Additionally the numeric value of the optimal amount of tickets to be sold given the parameters chosen.
#' @export
#'
#' @examples
#' \dontrun{
#'
#'   obj_fun_discrete(200:220, 200, 0.95, 0.2, plot = TRUE)
#'
#' }
obj_fun_discrete <- function(n, N, p, gam, plot = TRUE) {

  # Set n range
  n_seq_discrete <- floor(min(n):max(n))

  # Calculate fnvals
  fnvals_discrete <- 1 - stats::pbinom(N, n_seq_discrete, p) - gam

  # Get absolute values to assist in getting minimum value
  abs_fnvals_discrete <- abs(fnvals_discrete)

  # Get minimum index value of the absolute function
  mins_discrete <- which.min(abs_fnvals_discrete)

  # Get optimal ticket number
  optimal_n_discrete <- n_seq_discrete[mins_discrete]

  if (plot == TRUE){
  # Create the plot structure
  plot(n_seq_discrete, fnvals_discrete, type = "n",
       ylab = "Objective", xlab = "n",
       main = paste0("Objective Vs n to find optimal tickets sold\n(", optimal_n_discrete, ") gamma = ", gam, " N = ", N,  " discrete"))

  # Add the dashed line connecting the raw function values
  graphics::lines(n_seq_discrete, fnvals_discrete, lty = 2)

  # Add the red points for the absolute value function
  graphics::points(n_seq_discrete, abs_fnvals_discrete, pch = 21, bg = "red", col = "black")

  # Add the blue points for the raw function
  graphics::points(n_seq_discrete, fnvals_discrete, pch = 21, bg = "blue", col = "black")

  # Add the horizontal zero line
  graphics::abline(h = 0, col = "red")

  # Add the vertical line at the optimal n
  graphics::abline(v = optimal_n_discrete, col = "red")
  }

  out <- c("Optimal n" = optimal_n_discrete)

  # Return result
  return(out)

}
