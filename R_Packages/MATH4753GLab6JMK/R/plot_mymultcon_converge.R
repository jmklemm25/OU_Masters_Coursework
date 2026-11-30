#' plot_mymultcon_converge
#'
#' Supplemental function that computes and plots the convergence of simulated relative frequencies for multinomial experiments. By calculating the squared distances between successive iteration steps this function shows that as the number of iterations (\code{it}) increases the simulated relative frequency values stabilize.
#'
#' @param n The number of experiments in each simulation.
#' @param p The defined probability of success.
#' @param it The number of multinomial experiment simulations to run.
#' @param ... Extra arguments passed to the \code{base::plot()} function.
#'
#' @returns A vector containing the squared distances between step i and step i+1 as iter increases, and a plot showing how this value stabilizes.
#' @export
#' @examples
#' \dontrun{
#'
#' plot_mymultcon_converge(n = 10, p = c(2,3,5)/10, it = seq(10, 1000, by = 10))
#'
#' }
plot_mymultcon_converge <- function(n, p, it, ...){

# Get list of relative frequencies
phats <- purrr::map(it, \(x) mymultcon(iter = x, n = n, p = p,  plot = FALSE))

# Inititalize empty vector
conv <- numeric(length(phats) - 1)

# Use for loop to go through and perform the calculations of squared distance
for (i in 1:(length(phats) - 1)) { # Doing -1 here to account for initial index not having a previous iter

  # Variable stores updated value
  diff_step <- phats[[i+1]]$estp - phats[[i]]$estp # Use indexing to get next minus previous values

  # Store the squared distance value at its respective index in conv - builds vector following convergence
  conv[i] <- sum(diff_step^2)
}

# Print the results
print(conv)

# Plot the convergence values
return(plot(
  conv,
  type = "l",
  xlab = "iteration",
  ylab = "Squared distance",
  main = "Measuring convergence",
  ...
)
)
}
