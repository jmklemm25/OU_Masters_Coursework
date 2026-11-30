#' print.math4753biplot
#'
#' Specific \code{print()} method for objects of the 'math4753biplot' class. Allows for the generation of a histogram based on classifications from the \code{mybiplot()} function output.
#'
#' @param x The resulting list output from mybiplot of class 'math4753biplot'.
#' @param ... Ellipsis for additional arguments in \code{ggplot2::geom_histogram()}.
#'
#' @returns A histogram showing the distribution of values within, above and below 'k' standard deviations of their mean.
#' @importFrom rlang .data
#' @export
#'
#' @examples
#' \dontrun{
#' ll <- mybiplot(x = epagas$MPG, k = 1)
#' print(ll)
#' }
print.math4753biplot <- function(x, ...){

  df <- data.frame(x = x$x, inout = x$y) # Create data frame containing the 'x' values and 'y' values (as 'inout') from mybiplot output

  p <- df |> # Pipe in the data frame
          ggplot2::ggplot(ggplot2::aes(x = .data$x, fill = .data$inout)) + # Pass to ggplot and define x as 'x' and the fill as 'inout'
            ggplot2::geom_histogram(...) + # Define the plot geometry as a histogram allowing for changes through the ellipsis (i.e. bin adjustments)
              ggplot2::labs(title = paste0("Biplot,", " k=", x$k)) # Set the title using labs containing the chosen 'k' value

  print(p) # Print the resulting plot
}
