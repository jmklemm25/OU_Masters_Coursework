#' mylambda_app
#'
#' This function is an extension of \code{mylambda} and calls a Shiny app for the interactive exploration of that function. It allows for the adjustment of \eqn{\alpha} and the bootstrap iterations in real-time.
#'
#' @returns An interactive Shiny app for \code{mylambda}.
#' @export
#'
#' @examples
#' \dontrun{
#'
#' mylambda_app()
#'
#' }
mylambda_app <- function(){
  # Given data
  y <- base::c(4.5052, 5.4089, 4.8848, 5.0478, 6.9697, 4.4436, 3.8956, 5.9755, 4.6879, 6.1052)

  # Define the UI
  ui <- bslib::page_sidebar(
    title = "Bootstrap Distributions of \\(\\ln(\\lambda)\\) and \\(\\bar{Y}\\)",
    theme = bslib::bs_theme(bootswatch = "flatly"),
    fillable = TRUE,
    shiny::withMathJax(),
    sidebar = bslib::sidebar(
      title = "Input Adjustments",
      width = "30%",

      # Alpha level selection
      shiny::sliderInput("alpha",
                  shiny::withMathJax("\\(\\alpha\\) value:"),
                  min = 0, max = 0.2, value = 0.05, step = 0.01),

      # Update alpha button
      shiny::actionButton("update_alpha",
                   "Update Alpha",
                   class = "btn-primary",
                   width = "100%"),

      # Iteration selection
      shiny::sliderInput("iter",
                  "Iteration value:",
                  min = 100, max = 100000, value = 10000, step = 100),

      # Update Bootstrap button
      shiny::actionButton("update_boot",
                   "Update Bootstrap",
                   class = "btn-primary",
                   width = "100%"),

    ),
    bslib::layout_column_wrap( # Put plots into side-by-side cards
      width = 1/2,
      bslib::card(
        bslib::card_header("Distribution of \\(\\ln(\\lambda)\\) "),
        shiny::plotOutput("log", height = "100%")
      ),
      bslib::card(
        bslib::card_header("Distribution of \\(\\bar{Y}\\)"),
        shiny::plotOutput("ybar", height = "100%")
      )
    ),
    shiny::tableOutput("listout")
  )

  # Define server logic
  server <- function(input, output) {

    # Reactive Input
    alph <- shiny::eventReactive(input$update_alpha, {
      shiny::req(input$alpha)
      base::list(
        alpha = input$alpha
      )

    },ignoreNULL = FALSE)

    # Reactive Input
    boot <- shiny::eventReactive(input$update_boot, {
      shiny::req(input$iter)
      base::list(
        iter = input$iter
      )

    },ignoreNULL = FALSE)

    # Bootstrap

    data <- shiny::reactive({

      args <- boot()

      # Get useful data objects and nested lambda conversion function
      y <- y
      n <- base::length(y)
      ybar <- base::mean(y)
      log_lambdafy <- function(y_col){

        ybr <- base::mean(y_col)

        return((-n * (ybr)^2) / 2)

      }

      # Bootstrap setup
      yboot <- base::sample(y, n * args$iter,replace = TRUE)
      boot_mat <- base::matrix(yboot,nr = n,nc = args$iter,byrow = TRUE)

      # Xstat calcs
      xstat1 <- base::apply(boot_mat, 2, log_lambdafy)
      xstat2 <- base::apply(boot_mat, 2, mean)

      # Output list
      out <- base::list(xstat1 = xstat1,
                  xstat2 = xstat2)

      return(base::invisible(out))



    })

    # Estimates

    est <- shiny::reactive({
      args <- alph()
      dat <- data()
      n <- base::length(y)
      # Generate crit values from bootstrap
      loglamcut <- stats::quantile(dat$xstat1, probs = args$alpha) # lower
      ybarcut <- stats::quantile(dat$xstat2, probs = 1-args$alpha) # upper

      # Ybar cut-off estimate
      ybarcutest <- base::sqrt((-2*loglamcut)/n)

      # Output list
      out <- base::list(loglamcut = loglamcut,
                  ybarcut = ybarcut,
                  ybarcutest = ybarcutest)

      return(base::invisible(out))

    })

    # Plots

    output$log <- shiny::renderPlot({

      dat <- data()
      est <- est()

      # Get the xstat1 ratio for dynamic coloring of hist plot
      h1 <- graphics::hist(dat$xstat1, plot = FALSE)
      hcol1 <- h1$density / base::max(h1$density)

      # Histogram of xstat1
      graphics::hist(dat$xstat1,
           freq = FALSE,
           col = grDevices::rgb(hcol1, hcol1^2, 0),
           xlab = base::expression(ln(lambda)),
           main = base::bquote(bold("Distribution of" ~ ln(lambda))))
      graphics::abline(v = est$loglamcut, lwd = 2, col = "blue")},
      res = 96
    )

    output$ybar <- shiny::renderPlot({

      dat <- data()
      est <- est()

      # Get the xstat2 ratio for dynamic coloring of hist plot
      h2 <- graphics::hist(dat$xstat2, plot = FALSE)
      hcol2 <- h2$density / base::max(h2$density)

      # Histogram of xstat2
      graphics::hist(dat$xstat2,
           freq = FALSE,
           col = grDevices::rgb(hcol2, hcol2^2, 0),
           xlab = base::expression(bar(Y)),
           main = base::bquote(bold("Distribution of" ~ bar(Y))))
      graphics::abline(v = est$ybarcut, lwd = 2, col = "blue")},
      res = 96
    )

    output$listout <-shiny::renderTable({

      res <- est()

      base::data.frame(
        "loglamcut" = res$loglamcut,
        "ybarcut" = res$ybarcut,
        "ybarcutest" = res$ybarcutest,
        "alpha" = input$alpha,
        check.names  = FALSE
      )
    }, align = "c", bordered = TRUE)

  }

  # Run app
  shiny::shinyApp(ui = ui, server = server)
}
