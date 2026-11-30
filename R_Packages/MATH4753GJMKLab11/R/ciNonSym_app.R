#' ciNonSym_app
#'
#' This function calls the Shiny app that allows for the interactive exploration of \code{ciNonSym()}. The app allows for the dynamic adjustment of each parameter and provides and output of the plot and a table of the list output.
#'
#' @returns This function returns the interactive Shiny app for \code{ciNonSym()}.
#' @export
#'
#' @examples
#' \dontrun{
#'
#' ciNonSym_app()
#'
#' }
ciNonSym_app <- function(){

  # Initialize DDT data set
  ddt <- MATH4753GJMKLab11::ddt

  # Define the UI
  ui <- bslib::page_sidebar(
    title = "Non-Symmetric CI Calculations",
    theme = bslib::bs_theme(bootswatch = "flatly"),
    fillable = TRUE,
    shiny::withMathJax(),
    sidebar = bslib::sidebar(
      title = "Input Adjustments",
      width = "30%",

      # Primary filter controls
      shiny::selectInput("dataevalS",
                  "Species Selection:",
                  choices = base::c("All", "Subset"),
                  multiple = FALSE,
                  selected = "Subset"),

      # Rendered only when "Subset" is picked above
      shiny::uiOutput("species_ui"),

      shiny::selectInput("dataevalR",
                  "River Selection:",
                  choices = base::c("All", "Subset"),
                  multiple = FALSE,
                  selected = "All"),

      # Rendered only when "Subset" is picked above
      shiny::uiOutput("river_ui"),

      # Selection for quantitative variable
      shiny::selectInput("quant",
                  "Quantitative Data:",
                  choices = base::c("DDT", "LENGTH", "WEIGHT"),
                  multiple = FALSE,
                  selected = "LENGTH"),

      # Slider for alpha
      shiny::sliderInput("alpha",
                         shiny::withMathJax("\\(\\alpha\\) value:"),
                  min = 0, max = 0.2, value = 0.05, step = 0.01),

      # Slider for alpha2
      shiny::sliderInput("alpha2",
                  shiny::withMathJax("\\(\\alpha_2\\) value:"),
                  min = 0, max = 0.2, value = 0.02, step = 0.01),

      # Slider for epsilon
      shiny::sliderInput("epsilon",
                  shiny::withMathJax("\\(\\epsilon\\) value:"),
                  min = 0, max = 50, value = 4, step = 0.1),

      # Slider for m0
      shiny::sliderInput("mu0",
                  shiny::withMathJax("\\(\\mu_0\\) value:"),
                  min = 0, max = 100, value = 45, step = 0.1),

      # Slider for number of bins
      shiny::sliderInput("bins",
                  "Number of Bins:",
                  min = 0, max = 100, value = 25, step = 1)
    ),

    # Main card that holds plot and output table below it
    bslib::card(
      bslib::card_header("Hypothesis Test Histogram"),
      shiny::plotOutput("HypothPlot", click = "plot_click"),
      shiny::tableOutput("listout")
    )
  )

  # Define server logic
  server <- function(input, output, session) {

    # Allows for specific species to be picked if a subset is desired
    output$species_ui <- shiny::renderUI({
      shiny::req(input$dataevalS)
      if (input$dataevalS == "Subset") {
        shiny::selectInput("species",
                    "Fish Species:",
                    choices = base::c("SMBUFFALO", "LMBASS", "CCATFISH"),
                    multiple = TRUE,
                    selected = "CCATFISH")
      }
    })

    # Allows for specific rivers to be picked if a subset is desired
    output$river_ui <- shiny::renderUI({
      shiny::req(input$dataevalR)
      if (input$dataevalR == "Subset") {
        shiny::selectInput("river",
                    "River Location:",
                    choices = base::c("FCM", "LCM", "SCM", "TRM"),
                    multiple = TRUE,
                    selected = "FCM")
      }
    })

    # Makes the final data to be used in the ciNonSym function based on selections
    dat <- shiny::reactive({
      shiny::req(input$dataevalR, input$dataevalS, input$quant)

      filtered_df <- ddt

      # Filter species if Subset is selected
      if (input$dataevalS == "Subset") {
        shiny::req(input$species) # Wait for species UI
        filtered_df <- filtered_df |> dplyr::filter(SPECIES %in% input$species)
      }

      # Filter river if Subset is selected
      if (input$dataevalR == "Subset") {
        shiny::req(input$river) # Wait for river UI
        filtered_df <- filtered_df |> dplyr::filter(RIVER %in% input$river)
      }

      # Return the final data
      return(filtered_df[[input$quant]])
    })

    # Update mu0 with clicks on the plot
    shiny::observeEvent(input$plot_click, {
      click <- input$plot_click
      if (!base::is.null(click$x)) {
        shiny::updateSliderInput(session = session,
                          "mu0",
                          value = base::round(click$x, 1))
      }
    })

    # Run the ciNonSym function on selected data but ensure that there are actual values to use
    analysis_results <- shiny::reactive({
      data <- dat()
      shiny::req(base::length(data) > 0)

      MATH4753GJMKLab11::ciNonSym(
        data = data,
        alpha = input$alpha,
        alpha2 = input$alpha2,
        mu0 = input$mu0,
        epsilon = input$epsilon,
        bins = input$bins,
        species_name = if (input$dataevalS == "Subset") input$species else "All",
        river_name   = if (input$dataevalR == "Subset") input$river else "All",
        quant_name   = input$quant
      )
    })

    # Render the plot in the main card
    output$HypothPlot <- shiny::renderPlot({
      res <- analysis_results()
      res$plot
    })

    # Render the output table below the plot with the following information only
    output$listout <- shiny::renderTable({
      res <- analysis_results()

      base::data.frame(
        "Lower CI"    = res$ci[1],
        "Upper CI"    = res$ci[2],
        "Lower t"     = res$t[1],
        "Upper t"     = res$t[2],
        "Test Result" = base::as.character(res$test),
        "Ball Lower"  = res$ball[1],
        "Ball Upper"  = res$ball[2],
        check.names   = FALSE
      )
    }, align = "c", bordered = TRUE)

  }

  # Define app
  shiny::shinyApp(ui = ui, server = server)

}
