#' myhypergcon
#'
#' A constructor function for hypergeometric distribution simulations.
#'
#' @param iter The number of hypergeometric experiment simulations to run.
#' @param N The total number of elements.
#' @param r The initial total number of successful elements in the population (N).
#' @param n The sample size (number of elements drawn without replacement) in each iteration.
#' @param plot Logical argument for whether to show the barplot or not.
#' @param ... Extra arguments passed to the \code{ggplot2::labs()}.
#'
#' @importFrom rlang .data
#'
#' @returns A barplot of the distribution if \code{plot = TRUE} and a list containing a table of the relative frequencies for each possible number of successes observed.
#' @export
#'
#' @examples
#' \dontrun{
#' l <- myhypergcon(iter = 1000, n = 10, N = 20, r = 12, plot = TRUE)
#' l
#' }
myhypergcon <- function(iter, N, r, n, plot = FALSE, ...){
  # Make a matrix to hold the samples
  # Initially filled with NA's
  sam_mat <- matrix(NA,
                    nrow = n,
                    ncol = iter,
                    byrow=TRUE)
  # Make a vector to hold the number of successes over the trials
  succ <- vector(mode = "numeric", length = iter)
  for( i in 1:iter){
    #F ill each column with a new sample
    sam_mat[,i] <- sample(x = rep(c(1,0),c(r,N-r)),size = n,replace = FALSE)
    # Calculate a statistic from the sample (this case it is the sum)
    succ[i] <- sum(sam_mat[,i])
  }
  # Make a table of successes
  succ.tab <- table(factor(succ,levels=0:n))
  props <- succ.tab/iter # Get relative frequencies
  succ_df <- as.data.frame(props) # Put into data frame
  nams <- c("Successes", "Relative Frequency") # Define new column names
  names(succ_df) <- nams # Set new column names

  # Make plot
  p <- ggplot2::ggplot(data = succ_df, # Use new data frame
              ggplot2::aes(x = .data$Successes, y = .data$`Relative Frequency`, # Set axes
                  fill = .data$`Relative Frequency`)) +
    ggplot2::geom_bar(stat = "identity") + # Leave data as is
    ggplot2::labs(title = "HYPERGEOMETRIC simulation", x = "Number of successes", ...)

  # Show plot
  if(plot == TRUE){
  print(p)
  }
  # Create structure and define class
  structure(list(props = props), # Relative frequencies
            class = "myhypergcon") # Object class
}
