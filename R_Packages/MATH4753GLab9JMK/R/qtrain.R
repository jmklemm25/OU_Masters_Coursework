#' qtrain
#'
#' This function represents the Quantile Function of the Train Lateness Model. The function takes in a specific lower-tail probability value that the train is no arriving not later than \eqn{y} and outputs the specific quantile value for that probability. The function utilizes the w-f theorem and finding the roots of an objective function to find the specific quantile for the supplied probability
#'
#' @param p Specific probability value to find a quantile for. The value represents the probability that train is arriving no later than the quantile you're calculating for.
#'
#' @returns This function returns a single quantile value for the lower-tail probability value supplied to the function.
#' @export
#'
#' @examples
#' \dontrun{
#'
#' qtrain(0.95)
#'
#' }
qtrain <- function(p) {

  # Define the objective function
  obj_f <- function(y) ((3/20)*y - (1/500)*(y**3) + (1/2)) - p

  # Find the root for the specific p value
  stats::uniroot(obj_f, interval = c(-5, 5))$root
}
