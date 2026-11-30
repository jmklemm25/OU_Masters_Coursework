#' mymultcon
#'
#' A constructor function for multinomial distribution simulations.
#'
#' @param iter The number of multinomial experiment simulations to run.
#' @param n The number of trials (sample size) drawn in each iteration.
#' @param p A numeric vector containing the defined probabilities for each category.
#' @param plot Logical argument for whether to create barplot or not.
#' @param ... Extra arguments passed to the \code{graphics::barplot()} function
#'
#' @returns A list containing the following values:
#' \item{estp}{A table containing the estimated proportions (relative frequencies) for each possible number of successes observed.}
#' \item{sim}{A matrix containing the simulated values of success and failure for each iteration.}
#' \item{mdpts}{The midpoints for each bar present in the barplot.}
#' @export
#'
#' @examples
#' \dontrun{
#' mymultcon(iter = 1000, n = 10, p = c(6,4)/10)
#' }
mymultcon <- function(iter,n, p, plot = FALSE, ...){
  # Make a matrix to hold the samples
  # Initially filled with NA's
  sam.mat <- matrix(NA,
                    nrow = n,
                    ncol = iter,
                    byrow = TRUE)
  # The number of categories is k
  k <- length(p)
  # Make a matrix that will hold the frequencies in each sample
  tab.mat <- matrix(NA,
                    nrow = k,
                    ncol = iter,
                    byrow=TRUE)


  for(i in 1:iter){
    # Fill each column with a new sample
    sam.mat[,i] <- sample(x = 1:k,
                          size = n,
                          replace = TRUE,
                          prob = p) # p a vector
    # Collect all the frequencies of each of the k values
    tab.mat[,i] <- table(factor(sam.mat[,i],levels=1:k))
  }
  # sum the frequecies
  freq <- apply(tab.mat,1,sum)
  # put names to them
  names(freq) <- 1:k
  # create a barplot of relative freq
 mdpts <- graphics::barplot(freq/(n*iter),
          col=grDevices::rainbow(k),
          plot = plot, # FALSE by Default
           ...)
 estp <- freq/(n*iter)

 # Create structure and define class
 structure(list(estp = estp, # Relative frequencies
                sim = sam.mat, # Simulated values of success or failure per iteration
                mdpts = mdpts), # Midpoints of the bars in the barplot
           class = "mymultcon") # Object class
}
