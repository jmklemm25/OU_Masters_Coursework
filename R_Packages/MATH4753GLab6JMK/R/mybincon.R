#' mybincon
#'
#' A constructor function for binomial distribution simulations.
#'
#' @param iter The number of binomial experiment simulations to run.
#' @param n The number of experiments in each simulation.
#' @param p The defined probability of success.
#' @param name The desired name to add in the title of the barplot.
#' @param plot Logical argument for whether to create barplot or not.
#' @param ... Extra arguments passed to the \code{graphics::barplot()} function.
#'
#' @returns A list containing the following values:
#' \item{estp}{A table containing the estimated proportions (relative frequencies) for each possible number of successes observed.}
#' \item{sim}{A matrix containing the simulated values of success and failure for each iteration.}
#' \item{mdpts}{The midpoints for each bar present in the barplot.}
#' @export
#'
#' @examples
#' \dontrun{
#'   l <- mybincon(iter = 100, n = 10, p = 0.6)
#'   class(l)}
mybincon <-  function(iter, n, p, name = NULL, plot = FALSE, ...) {
  # make a matrix to hold the samples
  # initially filled with NA's
  sam_mat <- matrix(NA,
                    nrow = n,
                    ncol = iter,
                    byrow = TRUE)

  # Make a vector to hold the number of successes in each trial
  succ <- vector(mode = "numeric",
                 length = iter)

  for (i in 1:iter) {
    # Fill each column with a new sample
    sam_mat[, i] <- sample(
      x = c(1, 0),
      size = n,
      replace = TRUE,
      prob = c(p, 1 - p)
    )
    # Calculate a statistic from the sample (this case it is the sum)
    succ[i] <- sum(sam_mat[, i])
  }
  # Make a table of successes
  succ.tab <- table(factor(succ, levels = 0:n))

  # Get the heights
  props <- succ.tab / iter

  # Normalize the heights
  intensity <- props / max(props)

  # Make a barplot of the proportions
  mdpts <- graphics::barplot(
    height = succ.tab / iter,
    col = grDevices::rgb(intensity, 0.2, 1 - intensity), # Use normalized heights to make color scheme
    main = paste0("Binomial simulation (iter = ", iter, ") \n", name ) , # Add iter and also name below title - paste0 to put string and variables together
    xlab = "Number of successes",
    plot = plot, # FALSE by Default
    ...
  )

  # Create structure and define class
  structure(list(estp = succ.tab / iter, # Relative frequencies
                 sim = sam_mat, # Simulated values of success or failure per iteration
                 mdpts = mdpts), # Midpoints of the bars in the barplot
            class = "MATH4753GLab6") # Object class
}
