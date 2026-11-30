#' mybincon_ElucSQD
#'
#' Supplementary function to \code{mybincon} that allows you to compare true theoretical proportions to the simulated proportions through the use of Euclidean Squared Distances.
#'
#' @param n The number of trials in each binomial experiment.
#' @param p The probability of a success occurring.
#' @param it The number of iterations to be run by \code{mybincon} - can be a single value or a vector multiple values.
#'
#' @returns A numeric vector containing the Euclidean Squared Distances between the calculated true theoretical proportions and the simulated proportions from \code{mybincon}.
#' @export
#'
#' @examples
#' \dontrun{
#' mybin_ElucSQD(n = 10, p = 0.6, it = c(100, 1000, 10000))
#' }
mybincon_ElucSQD <- function(n, p, it){
  # Define function for Euclidean Squared Distance
  ElucSQD <- function(u,v){

    sum((u - v)**2)

  }

  # Get true proportions
  True_PMF <- stats::dbinom(x = 0:n, size = n, prob = p)

  # Run simulations
  l_all <- purrr::map(it, \(x) MATH4753GLab6JMK::mybincon(iter = x, n = n, p = p, plot = FALSE))

  # Calculate the squared Euclidean distances - map_dbl allows for a vector to be returned instead of list
  distances <- purrr::map_dbl(l_all, \(sim_result) ElucSQD(True_PMF, sim_result$estp))

  # Return the results
  return(distances)
}
