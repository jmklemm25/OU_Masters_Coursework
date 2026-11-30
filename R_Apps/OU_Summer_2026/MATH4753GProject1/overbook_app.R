library(shiny)
library(bslib)
library(rootSolve)
#######################################################################

# Calculations to push app
obj_fun_discrete <- function(n, N, p, gam, plot = TRUE) {
  
  # Set n range
  n_seq_discrete <- floor(min(n):max(n))
  
  # Calculate fnvals
  fnvals_discrete <- 1 - stats::pbinom(N, n_seq_discrete, p) - gam
  
  # Get absolute values to assist in getting minimum value
  abs_fnvals_discrete <- abs(fnvals_discrete)
  
  # Get minimum index value of the absolute function
  mins_discrete <- which.min(abs_fnvals_discrete)
  
  # Get optimal ticket number
  optimal_n_discrete <- n_seq_discrete[mins_discrete]
  
  if (plot == TRUE){
    # Create the plot structure
    plot(n_seq_discrete, fnvals_discrete, type = "n",
         ylab = "Objective", xlab = "n",
         main = paste0("Objective Vs n to find optimal tickets sold\n(", optimal_n_discrete, ") gamma = ", gam, " N = ", N,  " discrete"))
    
    # Add the dashed line connecting the raw function values
    graphics::lines(n_seq_discrete, fnvals_discrete, lty = 2)
    
    # Add the red points for the absolute value function
    graphics::points(n_seq_discrete, abs_fnvals_discrete, pch = 21, bg = "red", col = "black")
    
    # Add the blue points for the raw function
    graphics::points(n_seq_discrete, fnvals_discrete, pch = 21, bg = "blue", col = "black")
    
    # Add the horizontal zero line
    graphics::abline(h = 0, col = "red")
    
    # Add the vertical line at the optimal n
    graphics::abline(v = optimal_n_discrete, col = "red")
  }
  
  out <- c("Optimal n" = optimal_n_discrete)
  
  # Return result
  return(out)
  
}

obj_fun_continuous <- function(n, N, p, gam, plot = TRUE) {
  
  # Inner mathematical function for root finding
  obj_fun_math <- function(x, N_val, p_val, gam_val) {
    Nc <- N_val + 0.5                             # Continuity correction
    mus <- x * p_val                              # Means
    sds <- sqrt(x * p_val * (1 - p_val))          # Standard deviations
    return(1 - stats::pnorm(Nc, mus, sds) - gam_val)     # Return raw objective values
  }
  
  # Create a continuous sequence from n range
  n_seq_continuous <- seq(floor(min(n)), floor(max(n)), length.out = 10000)
  
  # Calculate fnvals using our inner function
  fnvals_continuous <- obj_fun_math(n_seq_continuous, N_val = N, p_val = p, gam_val = gam)
  
  # Get absolute values to assist in getting minimum value
  abs_fnvals_continuous <- abs(fnvals_continuous)
  
  # Get minimum index value of the absolute function
  mins_continuous <- which.min(abs_fnvals_continuous)
  
  # Get optimal ticket number (Grid Search approximation)
  optimal_n_continuous <- n_seq_continuous[mins_continuous]
  
  if (plot == TRUE){
    # Plot the curve
    plot(n_seq_continuous, fnvals_continuous, type = "l",
         main = paste0("Objective Vs n to find optimal tickets sold\n(",
                       round(optimal_n_continuous, 4), ") gamma = ", gam, " N = ", N, " continuous"),
         xlab = "n", ylab = "Objective")
    
    # Add the zero-line and the optimal n intersection
    graphics::abline(h = 0, col = "blue")
    graphics::abline(v = optimal_n_continuous, col = "blue")
  }
  
  # Find the precise root
  root_n <- rootSolve::uniroot.all(
    f = obj_fun_math,
    interval = c(min(n_seq_continuous), max(n_seq_continuous)),
    N_val = N,
    p_val = p,
    gam_val = gam
  )
  
  # Fallback if no root is found in the interval
  if (length(root_n) == 0) root_n <- NA
  
  # Named vector of results
  out <- c("Optimal n" = optimal_n_continuous, "Root Estimate" = root_n[1])
  
  # Return results
  return(out)
}

overbooking_obj_funcs <- function(nposs, N, p, gam, plot = "Both"){
  
  if(plot == "Both"){
    ## Discrete case
    dis <- obj_fun_discrete(n = nposs, N = N, p = p, gam = gam, plot = TRUE)
    
    #############################################################
    
    ## Continuous case
    con <- obj_fun_continuous(n = nposs, N = N, p = p, gam = gam, plot = TRUE)
    
    #############################################################
    
    ## Output
    out <- list(nd = dis[[1]], nc = con[[1]], N = N, p = p, gamma = gam, root = con[[2]])
  }
  
  if(plot == "Discrete"){
    ## Discrete case
    dis <- obj_fun_discrete(n = nposs, N = N, p = p, gam = gam, plot = TRUE)
    
    #############################################################
    
    ## Continuous case
    con <- obj_fun_continuous(n = nposs, N = N, p = p, gam = gam, plot = FALSE)
    
    #############################################################
    
    ## Output
    out <- list(nd = dis[[1]], nc = con[[1]], N = N, p = p, gamma = gam, root = con[[2]])
  }
  
  if(plot == "Continuous"){
    ## Discrete case
    dis <- obj_fun_discrete(n = nposs, N = N, p = p, gam = gam, plot = FALSE)
    
    #############################################################
    
    ## Continuous case
    con <- obj_fun_continuous(n = nposs, N = N, p = p, gam = gam, plot = TRUE)
    
    #############################################################
    
    ## Output
    out <- list(nd = dis[[1]], nc = con[[1]], N = N, p = p, gamma = gam, root = con[[2]])
  }
  
  if(plot == "None"){
    ## Discrete case
    dis <- obj_fun_discrete(n = nposs, N = N, p = p, gam = gam, plot = FALSE)
    
    #############################################################
    
    ## Continuous case
    con <- obj_fun_continuous(n = nposs, N = N, p = p, gam = gam, plot = FALSE)
    
    #############################################################
    
    ## Output
    out <- list(nd = dis[[1]], nc = con[[1]], N = N, p = p, gamma = gam, root = con[[2]])
  }
  
  return(out)
}

#######################################################################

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
    overbooking_obj_funcs(
      nposs = args$nposs, N = args$N, p = args$p, gam = args$gam, plot = "Discrete"
    )
  }, res = 96)
  
  output$continuous <- shiny::renderPlot({
    args <- sim_args()
    overbooking_obj_funcs(
      nposs = args$nposs, N = args$N, p = args$p, gam = args$gam, plot = "Continuous"
    )
  }, res = 96)
  
  output$data <- shiny::renderPrint({
    args <- sim_args()
    overbooking_obj_funcs(
      nposs = args$nposs, N = args$N, p = args$p, gam = args$gam, plot = "None"
    )
  })
}

# Run the application
shiny::shinyApp(ui = ui, server = server)
