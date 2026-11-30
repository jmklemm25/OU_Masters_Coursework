#' Airline Overbooking Optimization Combined
#'
#' This function is used for the combined output of two optimization methods - discrete and continuous. The two functions used are both included in this package and are \code{MATH4753GProject1::obj_fun_discrete()} and \code{MATH4753GProject1::obj_fun_continuous()}. For details about those two please consult their documentation and the vingette of the package.
#'
#' @param nposs An integer range of ticket values to be sold. Input choice is open for any range but it is highly recommended to set minimum as N and define a reasonable upper limit.
#' @param N The total number of seats on the airplane.
#' @param p The probability that a ticket holder will show up to the flight.
#' @param gam The probability of overbooking the flight (i.e. the probability that more people show up to the flight than there are seats).
#' @param plot Option to allow for optional plot generation. Options include "Both", "Discrete", "Continuous" and "None".
#'
#' @returns Both plots from \code{MATH4753GProject1::obj_fun_discrete()} and \code{MATH4753GProject1::obj_fun_continuous()}, as well as a list of the following values:
#' \item{nd}{The optimal number of tickets to sell using the discrete computation method.}
#' \item{nc}{The optimal number of tickets to sell using the continuous absolute value minimum computation method.}
#' \item{N}{The total number of seats on the flight.}
#' \item{p}{The probability that a ticket holder will show up to the flight.}
#' \item{gamma}{The probability of overbooking the flight (i.e. the probability that more people show up to the flight than there are seats).}
#' \item{root}{The optimal number of tickets to sell using the continuous root computation method.}
#' @export
#'
#' @examples
#' \dontrun{
#'
#'   overbooking_obj_funcs(200:220, 200, 0.95, 0.2, plot = "Both")
#'
#' }
overbooking_obj_funcs <- function(nposs, N, p, gam, plot = "Both"){

  if(plot == "Both"){
    ## Discrete case
    dis <- MATH4753GProject1::obj_fun_discrete(n = nposs, N = N, p = p, gam = gam, plot = TRUE)

    #############################################################

    ## Continuous case
    con <- MATH4753GProject1::obj_fun_continuous(n = nposs, N = N, p = p, gam = gam, plot = TRUE)

    #############################################################

    ## Output
    out <- list(nd = dis[[1]], nc = con[[1]], N = N, p = p, gamma = gam, root = con[[2]])
  }

  if(plot == "Discrete"){
    ## Discrete case
    dis <- MATH4753GProject1::obj_fun_discrete(n = nposs, N = N, p = p, gam = gam, plot = TRUE)

    #############################################################

    ## Continuous case
    con <- MATH4753GProject1::obj_fun_continuous(n = nposs, N = N, p = p, gam = gam, plot = FALSE)

    #############################################################

    ## Output
    out <- list(nd = dis[[1]], nc = con[[1]], N = N, p = p, gamma = gam, root = con[[2]])
  }

  if(plot == "Continuous"){
    ## Discrete case
    dis <- MATH4753GProject1::obj_fun_discrete(n = nposs, N = N, p = p, gam = gam, plot = FALSE)

    #############################################################

    ## Continuous case
    con <- MATH4753GProject1::obj_fun_continuous(n = nposs, N = N, p = p, gam = gam, plot = TRUE)

    #############################################################

    ## Output
    out <- list(nd = dis[[1]], nc = con[[1]], N = N, p = p, gamma = gam, root = con[[2]])
  }

  if(plot == "None"){
    ## Discrete case
    dis <- MATH4753GProject1::obj_fun_discrete(n = nposs, N = N, p = p, gam = gam, plot = FALSE)

    #############################################################

    ## Continuous case
    con <- MATH4753GProject1::obj_fun_continuous(n = nposs, N = N, p = p, gam = gam, plot = FALSE)

    #############################################################

    ## Output
    out <- list(nd = dis[[1]], nc = con[[1]], N = N, p = p, gamma = gam, root = con[[2]])
  }

  return(out)
}
