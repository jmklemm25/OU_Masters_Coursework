#' mypower_app
#'
#' This function is an extension of \code{mypower} and calls a Shiny app for the interactive exploration of that function. It allows for the adjustment of all parameters in real-time and includes click interactivity to output power along the plot.
#'
#' @returns An interactive Shiny app for \code{mypower}.
#' @export
#'
#' @examples
#' \dontrun{
#'
#' mypower_app()
#'
#' }
mypower_app <- function(){

  # Define the UI
  ui <- bslib::page_sidebar(
    title = "Test to Determine Power",
    theme = bslib::bs_theme(bootswatch = "flatly"),
    fillable = TRUE,
    shiny::withMathJax(),
    sidebar = bslib::sidebar(
      title = "Input Adjustments",
      width = "30%",

      # n selection
      shiny::sliderInput("n",
                  "n value:",
                  min = 1, max = 100, value = 10, step = 1),

      # delta selection
      shiny::sliderInput("delta",
                  "\\(\\delta\\) value:",
                  min = 1, max = 10, value = 2, step = 1),

      # sigma selection
      shiny::sliderInput("sigma",
                  "\\(\\sigma\\) value:",
                  min = 1, max = 10, value = 2, step = 1),

      # Alpha level selection
      shiny::sliderInput("alpha",
                  shiny::withMathJax("\\(\\alpha\\) value:"),
                  min = 0, max = 0.2, value = 0.05, step = 0.01),

      # Update button
      shiny::actionButton("update",
                   "Update Calculations",
                   class = "btn-primary",
                   width = "100%"),
      # Card for calculation estimates
      bslib::card(
        bslib::card_header("Calculation Estimates"),
        shiny::tableOutput("listout")
      ),
      # Card for help and usage
      bslib::card(
        bslib::card_header("Help and Usage for Clicks"),
        shiny::uiOutput("help")
      )
    ),
    bslib::card(
      bslib::card_header("Power Calculation"),
      shiny::plotOutput("pwr", height = "100%", click = "plot_click", dblclick = "dbl_click")
    ),
    # Output for click
    shiny::tableOutput("clickout")
  )

  # Define server logic
  server <- function(input, output) {

    # Reactive arguments - updating calculations only when button clicked
    args <- shiny::eventReactive(input$update,{
      shiny::req(input$n, input$delta, input$sigma, input$alpha)
      base::list(
        n = input$n,
        delta = input$delta,
        sigma = input$sigma,
        alpha = input$alpha
      )

    }, ignoreNULL = FALSE)

    # Get results
    res <- shiny::reactive({

      args <- args()

      # Get Zbeta
      Zbeta <- (args$delta*base::sqrt(args$n)/args$sigma)-stats::qnorm(1-args$alpha/2, 0 , 1)
      pwr <- stats::pnorm(q = Zbeta, mean = 0,sd = 1)

      # Get beta
      beta <- 1-pwr

      # Plot
      nseq <- base::seq(0.001, args$n+20, length = 1000)
      Zbetas <- (args$delta*base::sqrt(nseq)/args$sigma)-stats::qnorm(1-args$alpha/2, 0 , 1)
      pwrs <- stats::pnorm(q = Zbetas, mean = 0,sd = 1)

      # Outputs
      out <- base::list(power = pwr,
                  beta = beta,
                  n = args$n,
                  delta = args$delta,
                  alpha = args$alpha,
                  sigma = args$sigma,
                  nseq = nseq,
                  Zbetas = Zbetas,
                  pwrs = pwrs)

      return(base::invisible(out))

    })

    # Click logic
    clck <- shiny::reactiveVal(NULL)

    # Get n and pwr values
    shiny::observeEvent(input$plot_click, {
      shiny::req(input$plot_click)


      current_args <- args()


      x <- input$plot_click$x


      Zbeta <- (current_args$delta * base::sqrt(x) / current_args$sigma) - stats::qnorm(1 - current_args$alpha / 2, 0, 1)
      pwr <- stats::pnorm(q = Zbeta, mean = 0, sd = 1)

      out <- base::list(pwr = pwr, x = x)

      clck(out)
    })

    # Click reset to remove crosshairs on plot
    shiny::observeEvent(input$dbl_click,{
      shiny::req(input$dbl_click)

      clck(NULL)

    })

    # Update to remove crosshairs on plot
    shiny::observeEvent(input$update,{
      shiny::req(input$update)

      clck(NULL)

    })

    # Plot for power calculations
    output$pwr <- shiny::renderPlot({

      res <- res()
      clck_val <- clck()

      # Main plot
      base::plot(res$nseq, res$pwrs, type = "l",
           main =  base::bquote(bold(paste("Power Calculation: ",
                                     delta, " = ", .(res$delta), ", ",
                                     sigma, " = ", .(res$sigma), ", ",
                                     alpha, " = ", .(res$alpha)))),
           xlab = "n",
           ylab = "Power")

      # Crosshairs for click
      if (!base::is.null(clck_val)) {
        graphics::abline(v = clck_val$x, col = "blue", lty = 2)
        graphics::abline(h = clck_val$pwr, col = "blue", lty = 2)
        graphics::points(clck_val$x, clck_val$pwr, col = "blue", pch = 19, cex = 1.2)
      }

    })



    # Output for estimate calculations
    output$listout <- shiny::renderTable({
      res <- res()

      base::data.frame(
        "Power" = res$power,
        "Beta" = res$beta,
        "n" = res$n,
        "Delta" = res$delta,
        "Alpha" = res$alpha,
        check.names = FALSE
      )
    }, align = "c", bordered = TRUE)

    # Output for click
    output$clickout <- shiny::renderTable({
      res <- clck()

      pwr <- if (base::is.list(res)) res$pwr else NA

      base::data.frame(
        "Power Calculation Along Curve From Click" = pwr,
        check.names = FALSE
      )
    }, align = "c", bordered = TRUE, digits = 4)

    # Output for the help card so user knows click options etc.
    output$help <- shiny::renderUI({
      shiny::HTML("Clicking anywhere on the plot will lock onto the plot curve and give you the calculated power at that point. Double click the plot to reset and remove the crosshairs.")
    })
  }

  # Run app
  shiny::shinyApp(ui = ui, server = server)



}
