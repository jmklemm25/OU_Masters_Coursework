library(bslib)
library(shiny)
library(dplyr)
library(ggplot2)
library(readxl)
# Initialize the data set used by the app
ddt <- read_xls("data/DDT.XLS")

# Useful function 
ciNonSym <- function(data, alpha , alpha2 , mu0, epsilon, bins, species_name, river_name, quant_name) {
  # Get important values for calculations
  n <- length(data)
  y_bar <- mean(data)
  s <- sd(data)
  
  # Get alpha1
  alpha1 <- alpha - alpha2
  
  # Get critical t-values
  t_a2 <- qt(1 - alpha2, df = n - 1)
  t_a1 <- qt(1 - alpha1, df = n - 1)
  
  # Get ci bounds
  lower_bound <- y_bar - t_a2 * (s / sqrt(n))
  upper_bound <- y_bar + t_a1 * (s / sqrt(n))
  
  # Test our H0
  ball_lower <- mu0 - epsilon
  ball_upper <- mu0 + epsilon
  test_result <- (ball_lower >= lower_bound) & (ball_upper <= upper_bound)
  
  # Plot the histogram and fill by within ci bounds
  df <- data.frame(x = data) |> 
    mutate(CI = case_when(x < lower_bound | x > upper_bound ~ "Out", 
                          x >= lower_bound & x <= upper_bound ~ "In"))
  
  p <- ggplot(df, aes(x = x)) +
    geom_histogram(aes(fill = CI), bins = bins) +
    labs(title = bquote(
      .(paste0(species_name, " Species From ", river_name, " River(s) Tested against ")) * 
        H[0] * ":" ~ mu == .(mu0) %+-% .(epsilon) * 
        .(paste0(" for ", quant_name)))) + 
    theme(plot.title = element_text(size=12))
  
  # Return results 
  return(list(
    plot = p,
    ci = c(lower_bound, upper_bound),
    t = c(-t_a2, t_a1), 
    test = test_result,
    ball = c(ball_lower, ball_upper)
  ))
}

# Define the UI
ui <- page_sidebar(
  title = "Non-Symmetric CI Calculations",
  theme = bs_theme(bootswatch = "flatly"),
  fillable = TRUE,
  withMathJax(),
  sidebar = sidebar(
    title = "Input Adjustments",
    width = "30%",
    
    # Primary filter 
    selectInput("dataevalS",
                "Species Selection:",
                choices = c("All", "Subset"),
                multiple = FALSE,
                selected = "Subset"),
    
    # Dynamically rendered only when "Subset" is picked above
    uiOutput("species_ui"),
    
    # River selection
    selectInput("dataevalR",
                "River Selection:",
                choices = c("All", "Subset"),
                multiple = FALSE,
                selected = "All"),
    
    # Dynamically rendered only when "Subset" is picked above
    uiOutput("river_ui"),
    
    # Quantitative data selection
    selectInput("quant",
                "Quantitative Data:",
                choices = c("DDT", "LENGTH", "WEIGHT"),
                multiple = FALSE,
                selected = "LENGTH"),
    
    # Alpha level selection
    sliderInput("alpha",
                withMathJax("\\(\\alpha\\) value:"),
                min = 0, max = 0.2, value = 0.05, step = 0.01),
    
    # Alpha2 selection
    sliderInput("alpha2",
                withMathJax("\\(\\alpha_2\\) value:"),
                min = 0, max = 0.2, value = 0.02, step = 0.01),
    
    # Epsilon selection
    sliderInput("epsilon",
                withMathJax("\\(\\epsilon\\) value:"),
                min = 0, max = 50, value = 4, step = 0.1),
    
    # Mu0 selection
    sliderInput("mu0",
                withMathJax("\\(\\mu_0\\) value:"),
                min = 0, max = 100, value = 45, step = 0.1),
    
    # Select number of bins
    sliderInput("bins",
                "Number of Bins:",
                min = 0, max = 100, value = 25, step = 1)
  ),
  # Main card holding plot and table of output
  card(
    card_header("Hypothesis Test Histogram"),
    plotOutput("HypothPlot", click = "plot_click"),
    tableOutput("listout")
  )
)

# Define server logic
server <- function(input, output, session) {
  
  # Conditionally render Species UI
  output$species_ui <- renderUI({
    req(input$dataevalS)
    if (input$dataevalS == "Subset") {
      selectInput("species",
                  "Fish Species:",
                  choices = c("SMBUFFALO", "LMBASS", "CCATFISH"),
                  multiple = TRUE,
                  selected = "CCATFISH")
    }
  })
  
  # Conditionally render River UI
  output$river_ui <- renderUI({
    req(input$dataevalR)
    if (input$dataevalR == "Subset") {
      selectInput("river",
                  "River Location:",
                  choices = c("FCM", "LCM", "SCM", "TRM"),
                  multiple = TRUE,
                  selected = "FCM")
    }
  })
  
  # Reactive dataset generator with safe fallback values
  dat <- reactive({
    req(input$dataevalR, input$dataevalS, input$quant)
    
    filtered_df <- ddt
    
    # Filter species if Subset is selected
    if (input$dataevalS == "Subset") {
      req(input$species) # Wait for species UI 
      filtered_df <- filtered_df |> filter(SPECIES %in% input$species)
    }
    
    # Filter river if Subset is selected
    if (input$dataevalR == "Subset") {
      req(input$river) # Wait for river UI 
      filtered_df <- filtered_df |> filter(RIVER %in% input$river)
    }
    
    return(filtered_df[[input$quant]])
  })
  
  # Plot click to update mu0
  observeEvent(input$plot_click, {
    click <- input$plot_click
    if (!is.null(click$x)) {
      updateSliderInput(session = session,
                        "mu0",
                        value = round(click$x, 1))
    }
  })
  
  # Get function output
  analysis_results <- reactive({
    data <- dat()
    req(length(data) > 0)
    
    ciNonSym(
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
  
  # Plot output 
  output$HypothPlot <- renderPlot({
    res <- analysis_results()
    res$plot
  })
  
  # Table of output
  output$listout <- renderTable({
    res <- analysis_results()
    
    data.frame(
      "Lower CI"    = res$ci[1],
      "Upper CI"    = res$ci[2],
      "Lower t"     = res$t[1],
      "Upper t"     = res$t[2],
      "Test Result" = as.character(res$test),
      "Ball Lower"  = res$ball[1],
      "Ball Upper"  = res$ball[2],
      check.names   = FALSE
    )
  }, align = "c", bordered = TRUE)
  
}

# Run app
shinyApp(ui = ui, server = server)

