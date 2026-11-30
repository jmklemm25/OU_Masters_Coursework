#' epoxyapp
#'
#' This function calls the SHINY application that allows you to interactively use the other two functions, \code{myrebase()} and \code{gginterval()}, to explore the EPOXY data set included in the package. The app allows you to rebase the EXP-TIME and SYSTEM factors and change the desired \eqn{\alpha} level. These changes update the calculations for point estimates and \eqn{100(1-\alpha)\%} \eqn{\beta} confidence interval for the estimated \eqn{\beta} coefficients, as well as the displayed boxplots.
#'
#' @returns This function returns/opens the interactive SHINY application.
#'
#' @export
#'
#' @examples
#' \dontrun{
#'
#' epoxyapp()
#'
#' }
epoxyapp <- function(){

  # Define the ui
  ui <- bslib::page_sidebar(
    title = "Anti-Corrosive Behavior of Epoxy Coatings", # Gives title
    theme = bslib::bs_theme(bootswatch = "flatly"), # Sets theme as flatly
    fillable = TRUE, # Makes app fill screen
    shiny::withMathJax(),
    sidebar = bslib::sidebar(
      title = "Reference Baseline Adjustments",
      width = "40%",

      # Exposure Time baseline selection
      shiny::selectInput("exp_time",
                  "Exposure Time Baseline:",
                  choices = c(1, 60, 120),
                  multiple = FALSE,
                  selected = 1),

      # System baseline selection
      shiny::selectInput("system",
                  "Coating System Baseline:",
                  choices = c(1, 2, 3, 4),
                  multiple = FALSE,
                  selected = 1),

      # Alpha level selection
      shiny::sliderInput("alpha",
                         shiny::withMathJax("\\(\\alpha\\) value:"),
                  min = 0, max = 0.2, value = 0.05, step = 0.01),

      # Separate card for output data on sidebar
      bslib::card(
        bslib::card_header("Point Estimates and Confidence Intervals"),
        shiny::verbatimTextOutput("data"))
    ),

    # Main card holding plot
    bslib::card(
      bslib::card_header("Corrosion Rate vs. Exposure Time"),
      shiny::plotOutput("BoxPlot")
    )
  )

  # Define server logic
  server <- function(input, output, session) {

    # Define the data frame
    df <- epoxy

    # Make new baseline df
    dat <- shiny::reactive({
      shiny::req(input$exp_time, input$system)

      MATH5773Lab8JMK::myrebase(df, input$system, input$exp_time)

    })

    # Make plot and interval list
    analysis_results <- shiny::reactive({
      shiny::req(input$alpha)

      df <- dat()
      alpha <- input$alpha

      MATH5773Lab8JMK::gginterval(df, alpha)

    })

    # Plot output
    output$BoxPlot <- shiny::renderPlot({
      res <- analysis_results()
      res$plot
    })

    # Display output data
    output$data <- shiny::renderPrint({
      res <- analysis_results()
      base::list(Point_Estimates = res$Point_Estimates,
           Estimates_CI = res$Estimates_CI)}
    )

  }

  # Run app
  shiny::shinyApp(ui = ui, server = server)



}
