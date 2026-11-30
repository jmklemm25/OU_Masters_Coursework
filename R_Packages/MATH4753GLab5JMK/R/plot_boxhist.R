#' plot.boxhist
#'
#' Specific \code{plot()} method for objects of the 'boxhist' class. Allows for the display of a barplot for a chosen character variable or each character plot generated and shown separately.
#'
#' @param x The output from the \code{boxhist()} function. Is a list object containing various elements including a data frame of character variables.
#' @param which Specified value that selects which character variable to use for plot generation.
#' @param ... Extra arguments that will be passed to \code{graphics::barplot()} if 'which' is not NULL
#'
#' @returns A barplot for the chosen character variable or for all character variables if 'which' is NULL.
#' @export
#'
#' @examples
#' \dontrun{
#' l <-boxhist(ddt)
#' plot(l, which = 2)
#' }

# Define method with 'which' as NULL by default
plot.boxhist <- function(x, which = NULL, ...) {

  # If which is NULL display each plot by user input
  if (is.null(which)) {
    for (i in 1:x$n_char) {
      if (i > 1 && interactive()) {
        readline(prompt = "Hit <Return> to see next plot: ")
      }

      # Get the correct character variable and its name
      char_vector <- x$df_char[[i]]
      var_name <- names(x$df_char)[i]

      # Make the barplot from a contingency table and use the barplot function
      graphics::barplot(
        table(char_vector),
        main = paste("Barplot of", var_name),
        col = grDevices::rgb(0, 0, seq(0.5, 1, length.out = length(
          table(char_vector) # Use rgb to get a continuous scale of colors based on length of the table
        ))),
        ...
      )
    }

    # If which is specified then use that to get correct indices and do the same as above
  } else {
    stopifnot(which > 0 & which <= x$n_char)
    char_vector <- x$df_char[[which]]
    var_name <- names(x$df_char)[which]
    graphics::barplot(
      table(char_vector),
      main = paste("Barplot of", var_name),
      col = grDevices::rgb(0, 0, seq(0.5, 1, length.out = length(
        table(char_vector)
      ))),
      ...
    )
  }
}
