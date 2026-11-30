#' SLR_app
#'
#' Launches an interactive Shiny application demonstrating LOESS, Linear, and Quadratic fits on the spruce data with interactive point removal.
#'
#' @return A Shiny app object.
#' @export
#'
#' @examples
#' \dontrun{
#' SLR_app()
#' }
SLR_app <- function() {

  ui <- bslib::page_sidebar(
    title = "Regression Techniques",
    theme = bslib::bs_theme(bootswatch = "cosmo"),
    fillable = TRUE,

    # Sidebar with instructions
    sidebar = bslib::sidebar(
      shiny::p("Drag to select and remove points from all plots."),
      shiny::p("Double-click any plot to reset the dataset."),
    ),

    shiny::withMathJax(),

    # Main area content
    bslib::layout_column_wrap(
      width = 1/3,
      bslib::card(
        bslib::card_header("Spruce Data with LOESS Fit"),
        shiny::plotOutput("loess", height = "100%", brush = "plot_brush", dblclick = "reset")
      ),
      bslib::card(
        bslib::card_header("Spruce Data with Linear Fit"),
        shiny::plotOutput("linear", height = "100%", brush = "plot_brush", dblclick = "reset")
      ),
      bslib::card(
        bslib::card_header("Spruce Data with Quadratic Fit"),
        shiny::plotOutput("quad", height = "100%", brush = "plot_brush", dblclick = "reset")
      )
    )
  )

  server <- function(input, output, session) {

    # Make reactive data
    df <- shiny::reactiveVal(spruce)

    # Brush to remove rows of data
    shiny::observeEvent(input$plot_brush, {
      current_data <- df()


      brushed <- shiny::brushedPoints(current_data, input$plot_brush, allRows = TRUE)

      df(current_data[!brushed$selected_, ])
    })

    # Double-click reset on plots
    shiny::observeEvent(input$reset, {
      df(spruce)
    })

    # LOESS Plot
    output$loess <- shiny::renderPlot({
      ggplot2::ggplot(df(), ggplot2::aes(x = BHDiameter, y = Height)) +
        ggplot2::geom_point(colour = "navy") +
        ggplot2::labs(title = "loess fit") +
        ggplot2::stat_smooth(method = "loess", formula = y ~ x)
    }, res = 96)

    # Linear Fit Plot
    output$linear <- shiny::renderPlot({
      ggplot2::ggplot(df(), ggplot2::aes(x = BHDiameter, y = Height)) +
        ggplot2::geom_point(colour = "navy") +
        ggplot2::labs(title = "lm fit") +
        ggplot2::stat_smooth(method = "lm", formula = y ~ x)
    }, res = 96)

    # Quadratic Fit Plot
    output$quad <- shiny::renderPlot({
      ggplot2::ggplot(df(), ggplot2::aes(x = BHDiameter, y = Height)) +
        ggplot2::geom_point(colour = "navy") +
        ggplot2::labs(title = "quad fit") +
        ggplot2::stat_smooth(method = "lm", formula = y ~ x + I(x^2))
    }, res = 96)

  }

  shiny::shinyApp(ui = ui, server = server)
}
