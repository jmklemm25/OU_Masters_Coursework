#' pcwr_app
#'
#' This an interactive Shiny app that allows you to explore Piecewise Regression with the included SPRUCE data set. Within the app are two plots, the first is the piecewise regression of the data indicating the regression line and the local and global maxima for the determined change points, the second is the \eqn{R^2} vs. \eqn{x_k} plot that allows you to see where maxima occur and for which change point values. Additionally, you will see output results for a tested change point value which can also be changed by clicking on the regression plot.
#'
#' @returns An interactive Shiny app exploring Piecewise Regression.
#' @export
#'
#' @examples
#' \dontrun{
#'
#' pcwr_app()
#'
#' }
pcwr_app <- function(){

  # Define UI
  ui <- bslib::page_sidebar(
    title = "Piecewise Regression Example",
    theme = bslib::bs_theme(bootswatch = "cosmo"),
    fillable = TRUE,

    # Sidebar
    sidebar = bslib::sidebar(

      # x_k selection
      shiny::sliderInput("x_k",
                         shiny::withMathJax("\\(x_k\\) value:"),
                  min = 0, max = 30, value = 17.44, step = 0.01),

      # Iteration selection
      shiny::sliderInput("bound",
                  shiny::withMathJax("Range of \\(x_k\\) for Maximum Searching:"),
                  min = 5, max = 30, value = base::c(10,20), step = 0.01),

      # Output for test x_k
      bslib::card(
        bslib::card_header("Output for Tested \\(x_k\\)"),
        shiny::verbatimTextOutput("test")
      )
    ),
    # Plot card for regression plot
    bslib::card(
      bslib::card_header("Piecewise Regression Plot"),
      shiny::plotOutput("reg", click = "plot_click")
    ),
    # Plot card for R2 vs x_k plot
    bslib::card(
      bslib::card_header("\\(R^2\\) vs. \\(x_k\\) Plot"),
      shiny::plotOutput("R2")
    )
  )

  # Define server
  server <- function(input, output) {

    # Define the variables and x_k sequence for maximum searching
    x <- spruce$BHDiameter
    y <- spruce$Height
    x_k_seq <- base::seq(base::min(x), base::max(x), length = 1000)

    # Click functionality
    shiny::observeEvent(input$plot_click, {
      shiny::req(input$plot_click)
      new <- input$plot_click
      shiny::updateSliderInput(inputId = "x_k", value = new$x)
    })


    # Tested x_k output - R2
    xk_test <- shiny::reactive({

      r2 <- MATH4753GProject2JMK::myknot(x_k = input$x_k, x = x, y = y)

      out <- base::list("x_k" = input$x_k,
                  "R_Squared" = r2)

      return(out)

    })

    # Output for tested value
    output$test <- shiny::renderPrint(xk_test())


    # Global max x_k
    gblmax <- shiny::reactive({

      out <- stats::optimise(MATH4753GProject2JMK::myknot, interval = base::c(10,20), x = x, y = y, maximum = TRUE)

      return(out[[1]])

    })

    # Global max R2
    gblmaxr <- shiny::reactive({

      out <- stats::optimise(MATH4753GProject2JMK::myknot, interval = base::c(10,20), x = x, y = y, maximum = TRUE)

      return(out[[2]])

    })

    # Local max x_k from maximum searching
    lclmax <- shiny::reactive({

      out <- stats::optimise(MATH4753GProject2JMK::myknot, interval = base::c(input$bound[1],input$bound[2]), x = x, y = y, maximum = TRUE)

      return(out[[1]])

    })

    # Update input when range is changed
    shiny::observeEvent(input$bound, {
      shiny::req(input$bound)
      shiny::updateSliderInput(inputId = "x_k", value = lclmax())
    })

    # Fit piecewise model
    pcw <- shiny::reactive(stats::lm(y ~ x + base::I((x-gblmax())*(x>gblmax())), data = spruce))

    # Get coefficients
    coeffs <- shiny::reactive(stats::coef(pcw()))

    # Define the piecewise regression line for curve()
    pcwf <- function(x, coeff, xk){

      coeff[1] + coeff[2]*(x) + coeff[3]*(x-xk)*(x-xk>0)

    }

    # Piecewise regression plot
    output$reg <- shiny::renderPlot({

      base::plot(x = x, y = y,
           pch = 16,
           col = "navy",
           main = "Height vs BHDiameter Piecewise Regression",
           ylab = "Height",
           xlab = "BHDiameter",
           ylim = base::c(7, 24))
      graphics::curve(MATH4753GProject2JMK::pcwf(x, coeffs(), gblmax()), add = TRUE, col = "blue", lwd = 2)

      # Add points for global and local maxima as well as global max R2
      graphics::points(x = gblmax(), y = MATH4753GProject2JMK::pcwf(gblmax(), coeffs(), gblmax()), col = "black", pch = 21, cex = 2.0, bg = "green")
      graphics::text(x = gblmax(), y = MATH4753GProject2JMK::pcwf(gblmax(), coeffs(), gblmax()) - 2, labels = base::paste0("R sq: ", base::round(gblmaxr(), 4)))
      graphics::points(x = lclmax(), y = MATH4753GProject2JMK::pcwf(lclmax(), coeffs(), lclmax()), col = "black", pch = 21, cex = 1.3, bg = "purple")

    })

    # Get sequence of R2s
    R2s <- shiny::reactive({

      R <- base::vector(mode = "numeric", length = base::length(x_k_seq))
      for(i in 1:base::length(x_k_seq)){

        R[i] <- MATH4753GProject2JMK::myknot(x_k_seq[i], x = x, y = y)

      }

      return(R)
    })

    # R2 vs x_k plot
    output$R2 <- shiny::renderPlot({

      base::plot(x = x_k_seq, y = R2s(),
           type = "l",
           col = "red",
           ylab = base::bquote(R^2),
           xlab = base::bquote(x[k]),
           ylim = base::c(0.65, 0.8))

      # Make title here so plot info isn't overlapping
      graphics::title(main = base::bquote(bold(R^2 ~ "vs." ~ x[k])), line = 3)

      # Lines and info for x_k and R2 on margins
      graphics::abline(v = input$x_k)
      graphics::axis(side = 3, at = input$x_k, labels = base::round(input$x_k, 3))
      opt <- xk_test()
      graphics::abline(h = opt$R_Squared)
      graphics::axis(side = 4, at = opt$R_Squared, labels = base::round(opt$R_Squared, 3), col.ticks = "red")
      graphics::text(x = input$x_k, y = MATH4753GProject2JMK::myknot(x_k = input$x_k, x = x, y = y), labels = paste0("Knot is: ", round(input$x_k, 3)), pos = 3)


    })
  }

  # Run the application
  shiny::shinyApp(ui = ui, server = server)

}
