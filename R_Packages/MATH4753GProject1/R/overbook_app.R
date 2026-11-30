#' Airline Overbooking Optimization App
#'
#' An app used to explore the airline optimization problem using the \code{MATH4753GProject1::overbooking_obj_funcs()}.
#'
#' @returns Opens an interactive app in the browser to explore the optimization of the airline overbooking problem. The app displays outputs from the \code{overbooking()} function which includes plots for both the discrete and continuous cases of tickets sold (n) and optimal ticket calculations.
#' @export
#'
#' @examples
#' \dontrun{
#' overbook()
#' }
overbook <- function() {
  # Define UI using bslib
  ui <- bslib::page_sidebar(
    title = "Airline Overbooking Optimization", # Gives title
    theme = bslib::bs_theme(bootswatch = "minty"), # Sets theme as minty
    fillable = TRUE, # Makes app fill screen

    sidebar = bslib::sidebar( # Sidebar with specific width
      width = "30%",
      bslib::accordion( # Use accordion for sidebar
        open = c("Simulation Parameters", "Output Data"),

        # Parameters and Action Button
        bslib::accordion_panel(
          "Simulation Parameters",
          shiny::sliderInput("N", "Number of seats on the plane", value = 200, min = 0, max = 600), # N
          shiny::sliderInput("p", "Probability ticket holder shows up", value = 0.95, min = 0, max = 1, step = 0.01), # p
          shiny::sliderInput("gamma", "Overbooking probability", value = 0.2, min = 0, max = 1, step = 0.01), # gamma
          shiny::sliderInput("nposs", "Range of tickets sold", value = c(200, 220), min = 0, max = 600), # n possible
          shiny::actionButton("update", "Update Calculations", class = "btn-primary", width = "100%") # Update calculations action button
        ),

        # Data output
        bslib::accordion_panel(
          "Output Data",
          shiny::verbatimTextOutput("data")
        )
      )
    ),
    bslib::layout_column_wrap( # Put plots into side-by-side cards
      width = 1/2,
      bslib::card(
        bslib::card_header("Discrete Optimization"),
        shiny::plotOutput("discrete", height = "100%")
      ),
      bslib::card(
        bslib::card_header("Continuous Optimization"),
        shiny::plotOutput("continuous", height = "100%")
      )
    )
  )

  # Define server logic
  server <- function(input, output) {

    # Reactive input parameter list
    sim_args <- shiny::eventReactive(input$update, {
      shiny::req(input$nposs, input$N, input$p, input$gamma)
      list(
        nposs = input$nposs[1]:input$nposs[2],
        N = input$N,
        p = input$p,
        gam = input$gamma
      )
    }, ignoreNULL = FALSE)

    # Outputs
    output$discrete <- shiny::renderPlot({
      args <- sim_args()
      MATH4753GProject1::overbooking_obj_funcs(
        nposs = args$nposs, N = args$N, p = args$p, gam = args$gam, plot = "Discrete"
      )
    }, res = 96)

    output$continuous <- shiny::renderPlot({
      args <- sim_args()
      MATH4753GProject1::overbooking_obj_funcs(
        nposs = args$nposs, N = args$N, p = args$p, gam = args$gam, plot = "Continuous"
      )
    }, res = 96)

    output$data <- shiny::renderPrint({
      args <- sim_args()
      MATH4753GProject1::overbooking_obj_funcs(
        nposs = args$nposs, N = args$N, p = args$p, gam = args$gam, plot = "None"
      )
    })
  }

  # Run the application
  shiny::shinyApp(ui = ui, server = server)
}
