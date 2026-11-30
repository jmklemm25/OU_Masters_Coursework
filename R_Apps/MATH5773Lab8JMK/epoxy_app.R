library(shiny)
library(bslib)
library(readxl)
library(forcats)
library(tidyverse)
library(ggplot2)

# Read in epoxy data
epoxy <- read_xls("data/EPOXY.XLS")

# Define the ui
ui <- page_sidebar(
  title = "Anti-Corrosive Behavior of Epoxy Coatings", # Gives title
  theme = bs_theme(bootswatch = "flatly"), # Sets theme as flatly
  fillable = TRUE, # Makes app fill screen
  withMathJax(),
  sidebar = sidebar(
    title = "Reference Baseline Adjustments",
    width = "40%",
    
    # Exposure Time baseline selection 
    selectInput("exp_time",
                "Exposure Time Baseline:",
                choices = c(1, 60, 120),
                multiple = FALSE,
                selected = 1),
    
    # System baseline selection 
    selectInput("system",
                "Coating System Baseline:",
                choices = c(1, 2, 3, 4),
                multiple = FALSE,
                selected = 1),
    
    # Alpha level selection
    sliderInput("alpha",
                withMathJax("\\(\\alpha\\) value:"),
                min = 0, max = 0.2, value = 0.05, step = 0.01),
    
    # Separate card for output data on sidebar
    card( 
      card_header("Point Estimates and Confidence Intervals"),
      verbatimTextOutput("data"))
    ),
  
  # Main card holding plot
  card(
    card_header("Corrosion Rate vs. Exposure Time"),
    plotOutput("BoxPlot")
  )
)

# Define server logic
server <- function(input, output, session) {
  
  # Define the data frame
  df <- epoxy
  
  # Make new baseline df
  dat <- reactive({
    req(input$exp_time, input$system)
    
    
    df <- # Make sure the two variables are factors
      if (!is.factor(df$SYSTEM) & !is.factor(df$`EXP-TIME`)){
        
        df <- df |> mutate(`EXP-TIME` = as.factor(`EXP-TIME`), 
                           SYSTEM = as.factor(SYSTEM))
        
      }
    
    # Do rebase
    df <- df |> mutate(`EXP-TIME` = fct_relevel(`EXP-TIME`, as.character(input$exp_time)), 
                       SYSTEM= fct_relevel(SYSTEM, as.character(input$system)))
    
  })
  
  # Make plot and interval list
  analysis_results <- reactive({
    req(input$alpha)
    
    df <- dat()
    alpha <- input$alpha
    
    p <- df |> ggplot(aes(x = `EXP-TIME`, y = CORRATE, fill = `EXP-TIME`)) +
      geom_boxplot() +
      geom_point()
    
    # Get beta estimates and CIs
    mod <- lm(CORRATE ~ SYSTEM + `EXP-TIME`, data = df)
    est <- coef(mod)
    est_ci <- confint(mod, level = 1 - alpha)
    
    out <- list(Point_Estimates = est,
                Estimates_CI = est_ci,
                plot = p)
    
  })
  
  # Plot output 
  output$BoxPlot <- renderPlot({
    res <- analysis_results()
    res$plot
  })
  
  # Display output data
  output$data <- renderPrint({
    res <- analysis_results()
    list(Point_Estimates = res$Point_Estimates,
         Estimates_CI = res$Estimates_CI)}
  )
  
}

# Run app
shinyApp(ui = ui, server = server)
