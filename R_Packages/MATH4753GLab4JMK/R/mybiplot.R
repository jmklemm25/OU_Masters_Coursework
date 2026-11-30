#' mybiplot
#'
#' Classifies a quantitative vector of continuous values into groups defined by whether they are within, above or below 'k' standard deviations of their mean.
#'
#' @param x A quantitative vector of continuous values.
#' @param k A double constant value.
#'
#' @returns A list containing the 'x' input values, the transformed 'x' values into 'inout' condition as 'y', and the chosen 'k' scalar for standard deviations.
#' @export
#'
#' @examples
#' \dontrun{
#' mybiplot(x = epagas$MPG[1:5], k = 1)
#' }
mybiplot <- function(x = double(), k = double()){

  stopifnot(is.double(x)) # Checks if x is of double type
  stopifnot(is.double(k)) # Checks if k is of double type

  xbar <- base::mean(x, na.rm = TRUE) # Creates mean of 'x' and handles NA
  stdev <- stats::sd(x,  na.rm = TRUE) # Creates stdev of 'x' and handles NA

  y <- dplyr::case_when(x > xbar - (k*stdev) & x < xbar + (k*stdev) ~ "in",
                        x > xbar + (k*stdev) ~ "outu",
                        .default = "outl") # Use dplyr to handle cases of when x is within or outside k*stdev of the mean

  l <- list(x = x, y = y, k = k) # Create list containing all information
  structure(.Data = l, class = "math4753biplot") # Define class of function as 'math4753biplot' so we can create tailored methods
}
