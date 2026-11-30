#' mytrain
#'
#' This function is a composite of the \code{ptrain()} and \code{dtrain()} functions allowing you to visualize the Probability Density Function and the area enclosed by the Cumulative Distribution Function defined by the endpoints \eqn{a} and \eqn{b}. Essentially the function calculates \eqn{P(a \le Y \le b)} and provides a visual representation of this calculation.
#'
#' @param a The first endpoint that used to calculate \eqn{P(a \le Y \le b)}. A specific \eqn{y} value represents the number of minutes early (negative) or the late (positive) a train is when arriving.
#' @param b The second endpoint that used to calculate \eqn{P(a \le Y \le b)}. A specific \eqn{y} value represents the number of minutes early (negative) or the late (positive) a train is when arriving.
#'
#' @returns This function returns a plot consisting of the Probability Density Function curve and the colored area enclosed by the Cumulative Distribution Function for the supplied endpoints. Additionally, the value for area is placed on the plot for convenience and can be obtaining through assigning the function output to a variable.
#' @export
#'
#' @examples
#' \dontrun{
#'
#' mytrain(a = -3, b = 2)
#'
#' }
mytrain <- function(a, b){

  # Calculate prob area using ptrain()
  prob <- MATH4753GLab9JMK::ptrain(b) - MATH4753GLab9JMK::ptrain(a)

  # Round the area to 4 decimal places
  dec <- base::round(prob, 4)

  # Generate density values to plot the pdf
  x <- base::seq(-10, 10, length = 10000)
  y <- MATH4753GLab9JMK::dtrain(x)

  # Plot the pdf
  graphics::plot(x, y, type = "l", col = "blue", xlab = "Y", ylab = "Density", main = "Time a train is late", lwd = 2)
  # Use polygon with calculations for x and y to draw the correct area
  graphics::polygon(base::c(a, base::seq(a, b, length = 10000), b), base::c(0, MATH4753GLab9JMK::dtrain(base::seq(a, b, length = 10000)), 0), col = "red" )
  # Use axis to define useful ticks that show the ends of the area polygon and pdf curve
  graphics::axis(side = 1, at = base::c(-10, -5, 0, 5, 10), labels = base::c("-10", "-5", "0", "5", "10"))
  graphics::axis(side = 1, at = a, labels = base::round(a, 4))
  graphics::axis(side = 1, at = b, labels = base::round(b, 4))
  # Show what the area of the polygon is on the plot
  graphics::text(x = 5, y = 0.1, label = base::paste0("Area = ", dec))

  return(dec)

}
