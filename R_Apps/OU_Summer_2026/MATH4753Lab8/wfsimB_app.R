library(shiny)
library(bslib)

########################################################
# Function for w-f simulation of B

wfsimB <- function(iter, plot = TRUE, ...){
  
  # Get values for w
  w <- runif(iter)
  
  # Use vapply to apply wrapped function to each w value and output numeric values of length 1
  wfBsim <- vapply(w, function(w) {
    optimise(function(b) {
      abs(w - (1 - ((b + 1) * exp(-b))))
    },
    c(0, 10))$minimum
  },
  FUN.VALUE = numeric(1))
  
  # Calculate statistics
  wfmeanB <- mean(wfBsim)
  wfvarB <- var(wfBsim)
  wfq <- quantile(wfBsim, probs = c(0.25, 0.5, 0.975))
  # This is the theoretical variance obtained in Task 1
  wfvarBtheory <- 2
  
  if(plot == TRUE){
    # Make histogram with the horizontal line at the theoretical density - used FD break algorithm for better bin auto-adjusting
    hist(wfBsim, freq = FALSE, xlim = c(0,10), ylim = c(0, 0.4), breaks = "FD", ...)
    curve(stats::dgamma(x, shape = 2, scale = 1), from = 0, to = 10, col = "blue", add = TRUE)
  }
  
  # Make output list
  out <- list(wfq = wfq, wfmeanB = wfmeanB, wfvarB = wfvarB, wfvarBtheory = wfvarBtheory)
  
  # Return output
  return(out)
  
}

########################################################

  # Define UI using bslib
  ui <- page_sidebar(
    title = "Simulation of B using w-f Theorem", # Gives title
    theme = bs_theme(bootswatch = "pulse"), # Sets theme as pulse
    fillable = TRUE, # Makes app fill screen
    
    sidebar = sidebar( # Sidebar with specific width
      title = "Iterations and Output Data",
      width = "30%",
      numericInput("iter", "Number of Iterations", 1000, min = 0), # Numeric input for iterations
      actionButton("update", "Update Calculations", class = "btn-primary", width = "100%"), # Action button to update the calculations
      card( # Separate card for output data on sidebar
        card_header("Output Data"),
        verbatimTextOutput("data")
      )
    ),
    card( # Main card holding the histogram
      card_header("Histogram of Simulated B Values"),
      plotOutput("plot", height = "100%")
    )
  )
  # Define server logic
  server <- function(input, output) {
    
    # Reactive input parameter for iter
    sim_arg <- eventReactive(input$update, {
      req(input$iter)
      iter = input$iter
    }, ignoreNULL = FALSE)
    
    # Get the output plot and data
    output$plot <- renderPlot({
      wfsimB(iter = sim_arg())},
      res = 96)
    output$data <- renderPrint({
      wfsimB(iter = sim_arg(), plot = FALSE)}
    )
    
  }
  
  # Define app
  shiny::shinyApp(ui, server)