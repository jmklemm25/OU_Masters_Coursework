#' Airline Overbooking Optimization Continuous Case
#'
#' This standalone function defines an objective function as a function of n for solving the airline overbooking problem using the Normal approximation to the Binomial distribution. It utilizes the absolute value of the objective function to determine a minimum where the chosen number of tickets to sell satisfies the chosen conditions. Additionally this function computes the root of the objective function to give an exact value for where the objective function is minimized.
#'
#' @param n An integer range of ticket values to be sold. Input choice is open for any range but it is highly recommended to set minimum as N and define a reasonable upper limit.
#' @param N The total number of seats on the airplane.
#' @param p The probability that a ticket holder will show up to the flight.
#' @param gam The probability of overbooking the flight (i.e. the probability that more people show up to the flight than there are seats).
#' @param plot Option to allow for optional plot generation (TRUE or FALSE).
#'
#' @returns A plot of the objective function with lines intersecting where optimal number of tickets to be sold is. The intersection happens at the determined minimum from taking the absolute value of the objective function, not the root value. Additionally the numeric values of the optimal amount of tickets to be sold given the parameters chosen through the absolute value minimum method and the root method.
#' @export
#'
#' @examples
#' \dontrun{
#'
#'   obj_fun_continuous(200:220, 200, 0.95, 0.2, plot = TRUE)
#'
#' }
obj_fun_continuous <- function(n, N, p, gam, plot = TRUE) {

  # Inner mathematical function for root finding
  obj_fun_math <- function(x, N_val, p_val, gam_val) {
    Nc <- N_val + 0.5                             # Continuity correction
    mus <- x * p_val                              # Means
    sds <- sqrt(x * p_val * (1 - p_val))          # Standard deviations
    return(1 - stats::pnorm(Nc, mus, sds) - gam_val)     # Return raw objective values
  }

  # Create a continuous sequence from n range
  n_seq_continuous <- seq(floor(min(n)), floor(max(n)), length.out = 10000)

  # Calculate fnvals using our inner function
  fnvals_continuous <- obj_fun_math(n_seq_continuous, N_val = N, p_val = p, gam_val = gam)

  # Get absolute values to assist in getting minimum value
  abs_fnvals_continuous <- abs(fnvals_continuous)

  # Get minimum index value of the absolute function
  mins_continuous <- which.min(abs_fnvals_continuous)

  # Get optimal ticket number (Grid Search approximation)
  optimal_n_continuous <- n_seq_continuous[mins_continuous]

  if (plot == TRUE){
  # Plot the curve
  plot(n_seq_continuous, fnvals_continuous, type = "l",
       main = paste0("Objective Vs n to find optimal tickets sold\n(",
                     round(optimal_n_continuous, 4), ") gamma = ", gam, " N = ", N, " continuous"),
       xlab = "n", ylab = "Objective")

  # Add the zero-line and the optimal n intersection
    graphics::abline(h = 0, col = "blue")
    graphics::abline(v = optimal_n_continuous, col = "blue")
  }

  # Find the precise root
  root_n <- rootSolve::uniroot.all(
    f = obj_fun_math,
    interval = c(min(n_seq_continuous), max(n_seq_continuous)),
    N_val = N,
    p_val = p,
    gam_val = gam
  )

  # Fallback if no root is found in the interval
  if (length(root_n) == 0) root_n <- NA

  # Named vector of results
  out <- c("Optimal n" = optimal_n_continuous, "Root Estimate" = root_n[1])

  # Return results
  return(out)
}

