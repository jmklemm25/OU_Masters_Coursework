#' boxhist
#'
#' Takes data frame and separates out numeric and character variables for the generation of boxplots and histograms as well as the analysis of outliers within the data.
#'
#' @param df A data frame containing numeric and character variables.
#' @param ... Extra arguments that will are passed to \code{ggplot2::geom_histogram(...)}.
#'
#' @importFrom rlang .data
#'
#' @returns A list containing the following:
#' \item{plots}{A boxplot and histogram for each numeric variable in the data frame.}
#' \item{taildata}{The collection of boxplot statistics obtained from \code{graphics::boxplot()} that includes stats(extreme low, lower quartile, median, upper quartile and extreme high), n number of observations, the lower and upper extremes of the notch, outliers, group and name. Range is also set as 1.5 times the IQR by default.}
#' \item{possibleout}{Outliers and possible outliers defined by the Z-score method (\code{abs(z-score >= 2)}).}
#' \item{n_char}{The number of character variables in the data frame.}
#' \item{n_num}{The number of numeric variables in the data frame.}
#' \item{df_char}{A new data frame containing only the character variables.}
#' \item{df_num}{A new data frame containing only the numeric variables.}
#' @export
#'
#' @examples
#' \dontrun{
#' l <-boxhist(ddt)
#' l$df_num %>% head(1)
#' l$df_char %>% head(1)
#' }

# Define our function - use ... for ggplot2::geom_hist() in case we need bin adjustments
boxhist <- function(df, ...) {

  # Make sure input is a data frame
  stopifnot(is.data.frame(df))

  # Wrangle the data frame and separate numeric from character variables - make sure to include factors as character variables
  df_num <- df |>
    dplyr::select(dplyr::all_of(sort(names(df)))) |>
    dplyr::select(dplyr::where(is.numeric))
  df_char <- df |>
    dplyr::select(dplyr::all_of(sort(names(df)))) |>
    dplyr::select(dplyr::where(is.character) |
                    dplyr::where(is.factor))

  # Define number of numeric and character columns and also the column names
  n_num <- ncol(df_num)
  n_char <- ncol(df_char)
  var <- names(df_num)

  # Use purrr::map() to loop through numeric data and get plots and stats
  master_list <- purrr::map(var, \(v) { # Used anonymous function per recommendations in the purrr documentation
    # Get boxplot stats
    stats <- graphics::boxplot(df_num[[v]], plot = FALSE)

    # Define z-scores
    z_scores <- as.vector(scale(df_num[[v]]))

    # Get z-score outliers - includes possible outliers
    z_outliers <- df_num[[v]][abs(z_scores) >= 2]

    # Create new data frame containing 'inout' distinction for plotting - use dplyr::case_when()
    plot_df <- data.frame(value = df_num[[v]]) |>
      dplyr::mutate(
        inout = dplyr::case_when( # Use boxplot stats to generate conditions
          .data$value < stats$stats[1] | .data$value > stats$stats[5] ~ "out", # For values outside the 1.5 * IQR bounds
          .data$value >= stats$stats[2] & .data$value <= stats$stats[4] ~ "iqr", # For values within the lower and upper quartiles
          TRUE ~ "in" # For values within the fences but outside the IQR
        ),
        inout = factor(.data$inout, levels = c("in", "iqr", "out")) # Define as factors
      )

    # Make boxplots using the previously made plotting data frame
    p_box <- ggplot2::ggplot(plot_df, ggplot2::aes(x = .data$value)) +
      ggplot2::geom_boxplot(
        fill = "green",
        outlier.colour = "blue",
        width = 0.4
      ) +
      ggplot2::labs(title = paste("Boxplot of", v)) +
      ggplot2::theme_minimal() +
      ggplot2::theme(axis.title.x = ggplot2::element_blank())

    # Make histograms using the previously made plotting data frame
    p_hist <- ggplot2::ggplot(plot_df, ggplot2::aes(x = .data$value, fill = .data$inout)) +
      ggplot2::geom_histogram() +
      ggplot2::labs(title = paste("Histogram of", v), x = v) +
      ggplot2::theme_minimal()

    # Collect everything into a list
    list(
      plots = rlang::set_names(list(p_box, p_hist), c(
        paste0(v, "_boxplot"), paste0(v, "_histogram")
      )),
      stats = stats,
      z_outliers = z_outliers
    )
  }) |> rlang::set_names(var) # Define names for all lists generated in the loop based on the names in the original data frame

  # Transpose the list so that its by list element and within that by variable
  transposed_list <- purrr::list_transpose(master_list)

  # Define structure and new list containing all required elements
  structure(
    list(
      plots = purrr::list_flatten(transposed_list$plots), # Flatten list of plots to get them as a single list
      taildata = transposed_list$stats,
      possibleout = transposed_list$z_outliers,
      n_char = n_char,
      n_num = n_num,
      df_num = df_num,
      df_char = df_char
    ),
    class = "boxhist"
  )
}
