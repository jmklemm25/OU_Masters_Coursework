library(shiny)
library(bslib)
library(readxl)

# Read in spruce data
spruce <- read_xls("data/SPRUCE.XLS")

# Define UI 
  ui <- page_sidebar(
    title = "Piecewise Regression Example",
    theme = bs_theme(bootswatch = "cosmo"),
    fillable = TRUE,
    
    # Sidebar 
    sidebar = sidebar(
      
      # x_k selection
      sliderInput("x_k",
                  withMathJax("\\(x_k\\) value:"),
                  min = 0, max = 30, value = 17.44, step = 0.01),
      
      # Iteration selection
      sliderInput("bound",
                  withMathJax("Range of \\(x_k\\) for Maximum Searching:"),
                  min = 5, max = 30, value = c(10,20), step = 0.01),
      
      # Output for test x_k
      card(
        card_header("Output for Tested \\(x_k\\)"),
        verbatimTextOutput("test")
      )
    ),
    # Plot card for regression plot
    card(
      card_header("Piecewise Regression Plot"),
      plotOutput("reg", click = "plot_click")
    ),
    # Plot card for R2 vs x_k plot
    card(
      card_header("\\(R^2\\) vs. \\(x_k\\) Plot"),
      plotOutput("R2")
    )
)

# Define server 
server <- function(input, output) {
  
  # Define useful function
  myknot <- function(x_k, x, y){
    
    # Get the adjustment term
    a <- (x - x_k)*(x>x_k)
    
    # Get the model
    mod <- lm(y ~ x + a)
    
    # Get r2
    out <- summary(mod)$r.squared
    
    # Return value
    return(out)
    
  }
  
  # Define the variables and x_k sequence for maximum searching
  x <- spruce$BHDiameter
  y <- spruce$Height
  x_k_seq <- seq(min(x),max(x), length = 1000)
  
  # Click functionality
  observeEvent(input$plot_click, {
    req(input$plot_click)
    new <- input$plot_click
    updateSliderInput(inputId = "x_k", value = new$x)
  })
  
  
  # Tested x_k output - R2
  xk_test <- reactive({
    
    r2 <- myknot(x_k = input$x_k, x = x, y = y)
    
    out <- list("x_k" = input$x_k,
                "R_Squared" = r2)
    
    return(out)
    
  })
  
  # Output for tested value
  output$test <- renderPrint(xk_test())
  
  
  # Global max x_k
  gblmax <- reactive({
    
    out <- optimise(myknot, interval = c(10,20), x = x, y = y, maximum = TRUE)
    
    return(out[[1]])
    
  })
  
  # Global max R2
  gblmaxr <- reactive({
    
    out <- optimise(myknot, interval = c(10,20), x = x, y = y, maximum = TRUE)
    
    return(out[[2]])
    
  })
  
  # Local max x_k from maximum searching 
  lclmax <- reactive({
    
    out <- optimise(myknot, interval = c(input$bound[1],input$bound[2]), x = x, y = y, maximum = TRUE)
    
    return(out[[1]])
    
  })
  
  # Update input when range is changed
  observeEvent(input$bound, {
    req(input$bound)
    updateSliderInput(inputId = "x_k", value = lclmax())
  })
  
  # Fit piecewise model
  pcw <- reactive(lm(y ~ x + I((x-gblmax())*(x>gblmax())), data = spruce))
  
  # Get coefficients
  coeffs <- reactive(coef(pcw()))
  
  # Define the piecewise regression line for curve()
  pcwf <- function(x, coeff, xk){
    
    coeff[[1]] + coeff[[2]]*(x) + coeff[[3]]*(x-xk)*(x-xk>0)
    
  }
  
  # Piecewise regression plot
  output$reg <- renderPlot({
  
    plot(x = x, y = y,
         pch = 16,
          col = "navy",
         main = "Height vs BHDiameter Piecewise Regression",
         ylab = "Height",
         xlab = "BHDiameter",
         ylim = c(7, 24))
    curve(pcwf(x, coeffs(), gblmax()), add = TRUE, col = "blue", lwd = 2)
    
    # Add points for global and local maxima as well as global max R2
    points(x = gblmax(), y = pcwf(gblmax(), coeffs(), gblmax()), col = "black", pch = 21, cex = 2.0, bg = "green")
    text(x = gblmax(), y = pcwf(gblmax(), coeffs(), gblmax()) - 2, labels = paste0("R sq: ", round(gblmaxr(), 4)))
    points(x = lclmax(), y = pcwf(lclmax(), coeffs(), lclmax()), col = "black", pch = 21, cex = 1.3, bg = "purple")
    
  })
  
  # Get sequence of R2s
  R2s <- reactive({
    
    R <- vector(mode = "numeric", length = length(x_k_seq))
    for(i in 1:length(x_k_seq)){
      
      R[i] <- myknot(x_k_seq[i], x = x, y = y)
      
    }
    
    return(R)
  })
  
  # R2 vs x_k plot
  output$R2 <- renderPlot({
    
    plot(x = x_k_seq, y = R2s(), 
         type = "l", 
         col = "red",
         ylab = bquote(R^2),
         xlab = bquote(x[k]),
         ylim = c(0.65, 0.8))
    
    # Make title here so plot info isn't overlapping
    title(main = bquote(bold(R^2 ~ "vs." ~ x[k])), line = 3)
    
    # Lines and info for x_k and R2 on margins
    abline(v = input$x_k)
    axis(side = 3, at = input$x_k, labels = round(input$x_k, 3))
    opt <- xk_test()
    abline(h = opt$R_Squared)
    axis(side = 4, at = opt$R_Squared, labels = round(opt$R_Squared, 3), col.ticks = "red")
    text(x = input$x_k, y = myknot(x_k = input$x_k, x = x, y = y), labels = paste0("Knot is: ", round(input$x_k, 3)), pos = 3)
    
  })
}

# Run the application 
shinyApp(ui = ui, server = server)
