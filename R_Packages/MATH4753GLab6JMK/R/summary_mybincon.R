#' summary.MATH4753GLab6
#'
#' Summary method for objects of the class 'MATH4753GLab6'. The method computes the standard deviation of each column in the simulated matrix - the standard deviation for each experiment iteration. Useful to see sampling variability between iterations.
#'
#' @param object The object of class 'MATH4753GLab6'.
#' @param ... Extra argumements to be passed to the \code{apply()} function.
#'
#' @returns A vector containing the standard deviation for each simulated experiment - length is determined by number of iterations.
#' @export
#'
#' @examples
#' \dontrun{
#'   l <- mybincon(iter = 100, n = 10, p = 0.6)
#'   summary(l)}
summary.MATH4753GLab6 <- function(object, ...){

# Calculate the stdev of each simulated experiment - column wise
stdev <- apply(object$sim, MARGIN = 2, FUN = stats::sd, ...)

# Print the results with descriptive header
cat("Standard Deviation per Iteration:\n")
print(stdev)

}
