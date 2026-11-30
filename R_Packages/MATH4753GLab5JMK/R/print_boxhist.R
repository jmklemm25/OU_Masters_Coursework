#' print.boxhist
#'
#'Specific \code{print()} method for objects of the 'boxhist' class. Allows for the display of a boxplot and histogram for a chosen numeric variable or each numeric plot generated and shown separately.
#'
#' @param x The output from the \code{boxhist()} function. Is a list object containing various elements including plots.
#' @param which Specified value that selects which variable plots to display.
#' @param ... Extra arguments that will be passed to \code{patchwork::wrap_plots()} if 'which' is not NULL.
#'
#' @returns Boxplots and histograms for all numeric variables if 'which' is NULL, or a specified pair of plots for one specified numeric variable if 'which' is specified.
#' @export
#'
#' @examples
#' \dontrun{
#' l <-boxhist(ddt)
#' print(x = l, which = 2)
#' }

# Define method with 'which' as NULL by default
print.boxhist <- function(x, which = NULL, ...) {

  # If which is NULL display each plot pair by user input
  if (is.null(which)) {
    plots <- x$plots
    for (i in 1:x$n_num) {
      if (i > 1 && interactive()) {
        readline(prompt = "Hit <Return> to see next plot pair: ")
      }
      indices <- c(i * 2 - 1, i * 2) # Correct indices to select the plot pairs of the same variable
      plots <- x$plots[indices]
      print(patchwork::wrap_plots(plots, ncol = 1, heights = c(1, 2)), ...)
    }

    # If which is specified then use that to get correct indices
  } else{
    indices <- c(which * 2 - 1, which * 2)
    plots <- x$plots[indices]
    print(patchwork::wrap_plots(plots, ncol = 1, heights = c(1, 2)), ...)
  }
}
