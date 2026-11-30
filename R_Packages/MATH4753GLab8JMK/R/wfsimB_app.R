#' wfsimB_app
#'
#' This app explores the simulation of the random variable B (total cycle time) from the UP-DOWN system maintenance example, where it was determined that B ~ Gamma(2,1), using the w-f theorem. The purpose is to see how when iterations increase the shape of the distribution and its parameters approach their theoretical characteristics.
#'
#' @returns Opens a Shiny app where you see a histogram plot of the simulated distribution with the theoretical curve overlay and the calculated output parameters for the chosen iterations in a list of the following:
#' \item{wfq}{The 25th, 50th and 97.5th quartile of the simulated distribution.}
#' \item{wfmeanB}{The mean (or expected value) of the simulated distribution.}
#' \item{wfvarB}{The variance of the simulated distribution.}
#' \item{wfvarBtheory}{The theoretical variance of the simulated distribution determined through first principles.}
#' @export
#'
#' @examples
#' \dontrun{
#'   wfsimB_app()
#' }
wfsimB_app <- function(){
  # Define UI using bslib
  ui <- bslib::page_sidebar(
    title = "Simulation of B using w-f Theorem", # Gives title
    theme = bslib::bs_theme(bootswatch = "pulse"), # Sets theme as pulse
    fillable = TRUE, # Makes app fill screen

    sidebar = bslib::sidebar( # Sidebar with specific width
      title = "Iterations and Output Data",
      width = "30%",
      shiny::numericInput("iter", "Number of Iterations", 1000, min = 0), # Numeric input for iterations
      shiny::actionButton("update", "Update Calculations", class = "btn-primary", width = "100%"), # Action button to update the calculations
      bslib::card( # Separate card for output data on sidebar
        bslib::card_header("Output Data"),
        shiny::verbatimTextOutput("data")
    )
    ),
    bslib::card( # Main card holding the histogram
      bslib::card_header("Histogram of Simulated B Values"),
      shiny::plotOutput("plot", height = "100%")
    )
  )
  # Define server logic
  server <- function(input, output) {

    # Reactive input parameter for iter
    sim_arg <- shiny::eventReactive(input$update, {
      shiny::req(input$iter)
      iter = input$iter
    }, ignoreNULL = FALSE)

    # Get the output plot and data
    output$plot <- shiny::renderPlot({
      MATH4753GLab8JMK::wfsimB(iter = sim_arg())},
      res = 96)
    output$data <- shiny::renderPrint({
      MATH4753GLab8JMK::wfsimB(iter = sim_arg(), plot = FALSE)}
      )

  }

  # Define app
  shiny::shinyApp(ui, server)

}
