#' mytrain_app
#'
#' This function calls a Shiny app interface for the \code{mytrain()} function. It allows for the interactive exploration of the \code{mytrain()} function by changing the \eqn{a} and \eqn{b} endpoints while seeing the plot and calculations update in real-time. The app also supports brush and click inputs to change endpoint range and get plot coordinates respectively.
#'
#' @returns A a Shiny app interface for the \code{mytrain()} function
#' @export
#'
#' @examples
#' \dontrun{
#'
#' mytrain_app()
#'
#' }
mytrain_app <- function(){

  ui <- bslib::page_sidebar(
    title = "Train Lateness Model", # Gives title
    theme = bslib::bs_theme(bootswatch = "flatly"), # Sets theme as flatly
    fillable = TRUE, # Makes app fill screen

    sidebar = bslib::sidebar( # Sidebar with specific width
      title = "Interval for F(y)",
      width = "30%",
      shiny::sliderInput("interval", "Interval for a to b in P(a<=Y<=b)", c(-3, 2), min = -10, max = 10), # Slider input for interval of (a,b)
      bslib::card( # Card for click output
        bslib::card_header("Click Output"),
        shiny::verbatimTextOutput("click_info")
      ),
      bslib::card( # Card for help and usage
        bslib::card_header("Help and Usage"),
        shiny::uiOutput("help")
      )
    ),
    bslib::card( # Main card holding the pdf plot
      bslib::card_header("PDF of Train Lateness Model"),
      shiny::plotOutput("plot", click = "plot_click", brush = "plot_brush", dblclick = "plot_reset"),
      shiny::verbatimTextOutput("info")
    )
  )


  server <- function(input, output){

    output$click_info <- shiny::renderPrint({
      # Check if the user has clicked yet
      if (base::is.null(input$plot_click)) {
        base::cat("Waiting for new click...")
      } else {
        # Once clicked format and print the coordinates on the plot
        x <- base::round(input$plot_click$x, 2)
        y <- base::round(input$plot_click$y, 2)
        base::cat("[x coordinate:", x, ", y coordinate:", y, "]", sep = "")
      }
    })

    # Brush output that updates the slider based on the area selected - the min and max of horizontal axis
    shiny::observeEvent(input$plot_brush, {
      brush <- input$plot_brush

      if (!base::is.null(brush)) {
        shiny::updateSliderInput(
          session = shiny::getDefaultReactiveDomain(),
          "interval",
          value = base::c(brush$xmin, brush$xmax),
          step = 0.0001 # Change step to make selected area fine tuned
        )
      }
    })

    # Use double-click to reset the slider step
    shiny::observeEvent(input$plot_reset, {
      shiny::req(input$plot_reset)
      shiny::updateSliderInput(
        session = shiny::getDefaultReactiveDomain(),
        "interval",
        step = 1
      )

    })

    # Output for the plot
    output$plot <- shiny::renderPlot({
      MATH4753GLab9JMK::mytrain(a = input$interval[1], b = input$interval[2])}
      , res = 96)

    # Output for the info card
    output$info <- shiny::renderPrint({
      # Pull values directly from the slider
      a <- input$interval[1]
      b <- input$interval[2]

      # Calculate area without calling the plotting function
      prob <- MATH4753GLab9JMK::ptrain(b) - MATH4753GLab9JMK::ptrain(a)
      dec <- base::round(prob, 4)

      # Print the formatted output
      base::cat("P[", base::round(a, 4), "<=Y<=", base::round(b, 4), "]=", dec, sep = "")
    })

    # Output for the help card so user knows click options etc.
    output$help <- shiny::renderUI({
      shiny::HTML("To use this app you can select the 'a' and 'b' range with the slider, or click and drag to select an area interval. To reset the slider step after drag select just double click on the plot. This will also round the endpoints back to integers. <br><br>Additionally you can click on the plot to get the x and y coordinates. Keep in mind this will clear back to its default placeholder when you use drag select or the slider.")
    })
  }

  # Run the application
  shiny::shinyApp(ui = ui, server = server)

}
