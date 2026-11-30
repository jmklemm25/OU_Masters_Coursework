#' summary.boxhist
#'
#' Specific \code{summary()} method for objects of the 'boxhist' class. Allows for the display of outliers derived from the boxplot and Z-score method.
#'
#' @param object The output from the \code{boxhist()} function. Is a list object containing various elements including information about outliers derived from the boxplot and Z-score method.
#' @param which Specified value that selects which numeric variable to give an outlier summary for. If NULL then outliers for each numeric variable will be displayed.
#' @param ... Extra arguments that will be passed to \code{cat()} to the numeric variable title on output.
#'
#' @returns The boxplot and Z-score derived outliers.
#' @export
#'
#' @examples
#' \dontrun{
#' l <-boxhist(ddt)
#' summary(l, which = 2)
#' }

# Define method with 'which' as NULL by default
summary.boxhist <- function(object, which = NULL, ...) {

  # If which is NULL display each summary by user input
  if (is.null(which)) {
    for (i in 1:object$n_num) {
      if (i > 1 && interactive()) {
        readline(prompt = "Hit <Return> to see next summary: ")
      }

      # Define the names in the output using cat and get the outlier data from the 'boxhist' object
      var_name <- names(object$df_num)[i]
      cat("Variable:", var_name, "\n", ...)
      cat("Boxplot Outliers:", object$taildata[[var_name]]$out, "\n")
      cat("Z-method Outliers:", object$possibleout[[var_name]], "\n")
    }

    # If which is specified then use that to get correct indices and do the same as above
  } else{
    var_name <- names(object$df_num)[which]
    cat("Variable:", var_name, "\n", ...)
    cat("Boxplot Outliers:", object$taildata[[var_name]]$out, "\n")
    cat("Z-method Outliers:", object$possibleout[[var_name]], "\n")
  }
}
