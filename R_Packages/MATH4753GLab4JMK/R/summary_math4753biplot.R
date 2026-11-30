#' summary.math4753biplot
#'
#' Specific \code{summary()} method for objects of the 'math4753biplot' class. Allows for the generation of a grouped summary table consisting of a default set of statistics with the option of additions.
#'
#' @param object The resulting list output from mybiplot of class 'math4753biplot'.
#' @param ... Ellipsis for additional arguments in \code{dplyr::summarise()}.
#'
#' @returns A summary table of the resulting mybiplot computation. The table is grouped by 'inout' and contains mean, median, IQR, and number of observations for each group.
#' @importFrom rlang .data
#' @export
#'
#' @examples
#' \dontrun{
#' ll <- mybiplot(x = epagas$MPG, k = 1)
#' summary(ll)
#' }
summary.math4753biplot <- function(object, ...){

  x <- object # Use object for S3 generic method consistency -- changed back to x

  df <- data.frame( x = x$x, inout = x$y) # Create data frame containing the 'x' values and 'y' values (as 'inout') from mybiplot output

  s <- df |> # Pipe in the data frame
          dplyr::group_by(.data$inout) |> # Use dplyr to group the data by 'inout'
            dplyr::summarise(mean = mean(x),
                             median = stats::median(x),
                             IQR = stats::IQR(x),
                             n = dplyr::n(),
                             ...,
                             .groups = "drop") # Calculate the desired statistics for the data and allow for additional calculations through the Ellipsis.

    print(s) # Print the summary table
}
