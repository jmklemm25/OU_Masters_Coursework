# Function

#' ggmytable
#'
#' Creates a list containing a summary table and bar plot. The summary table contains computed mean and number of observations based on specified grouping, and the barplot is a representation of count based on specified grouping.
#'
#' @param df A data frame object containing the desired variables in vector format.
#' @param x A categorical variable contained as a vector in 'df'. This must be in factor or character data type.
#' @param y A categorical variable contained as a vector in 'df'. This is the designated grouping variable and must be in factor or character data type.
#' @param z A quantitative variable contained as a vector in 'df'. This must be in numeric data type.
#' @param Title Bar plot title that must be in character data type.
#'
#' @returns A list containing a summary table and bar plot. The summary table is grouped based on 'y' and includes the mean of 'z' as well as the number of observations for each 'y' group.
#' @export
#' @importFrom rlang .data
#' @examples
#'  \dontrun{
#'  test <- ggmytable(mtbe, "MTBE-Detect", "Aquifier", "MTBE-Level", "Example Plot")
#'  test$summ
#'  test$bar_plot
#'  test2 <- ggmytable(ddt,"SPECIES","RIVER", "LENGTH")
#'  test2$summ
#'  test2$bar_plot}
#'
ggmytable <- function(df, x, y, z, Title = NULL){

  # Various checks to ensure that inputs for each argument are correct
  if (!is.data.frame(df)) { # Check if df is a data frame
    stop("Dataframe not supplied to function. Please provide a dataframe.")
  }

  if (!is.factor(df[[x]]) & !is.character(df[[x]])) { # Check if x is either factor or character
    stop("First element (x) is not categorical. Please provide a factor or character vector.")
  }

  if (!is.factor(df[[y]]) & !is.character(df[[y]])) { # Check if y is either factor or character
    stop("Second element (y) is not categorical. Please provide a factor or character vector.")
  }

  if (!is.numeric(df[[z]])) { # Check if z is numeric
    stop("Third element (z) is not quantitative. Please provide a numeric vector.")
  }

  if (!is.null(Title) & !is.character(Title)) { # Check if Title is character
    stop("Title is not character or NULL. Please provide a character string or leave NULL by default.")
  }

  # Creates the summary table using dplyr
  summ_T <- df |> # Pipe in 'df'
                dplyr::group_by(.data[[y]]) |> # Group by 'y'
                  dplyr::summarise(mean = base::mean(.data[[z]], na.rm = TRUE), n = dplyr::n(), .groups = "drop") # Summarize using 'z' - drop grouping and NA values

  # Creates bar plot using ggplot2
  plot_obj <- df |> # Pipe in 'df'
                  ggplot2::ggplot(ggplot2::aes(x = .data[[x]])) + # Creates ggplot using 'x' from 'df'
                    ggplot2::geom_bar() + # Selects bar plot geometry
                      ggplot2::facet_wrap(~.data[[y]]) + # Facet wrap to get bar plot for 'y' grouping
                        ggplot2::labs(title = {{Title}}) # Adds desired Title to bar plot

  # Puts summary table and bar plot into a list
  out <- base::list(summ = summ_T, bar_plot = plot_obj)

  # Returns list as function output
  return(out)

}
