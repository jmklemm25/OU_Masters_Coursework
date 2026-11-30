library(bslib)
library(shiny)
library(dplyr)
library(readxl)
# Initialize the data set used by the app
ddt <- read_xls("data/DDT.XLS")
df <- ddt |> filter(SPECIES == "SMBUFFALO")
L <- df$LENGTH

# Define the ui
ui <- page_sidebar(
  title = "Bootstrapping", # Gives title
  theme = bs_theme(bootswatch = "flatly"), # Sets theme as flatly
  fillable = TRUE, # Makes app fill screen
  
  sidebar = sidebar( # Sidebar with specific width
    title = "Input Adjustments",
    width = "30%",
    sliderInput("iter",
                       "Number of iterations:",
                       min = 100,
                       max = 10000,
                       value = 500,
                       step = 100),
    
    sliderInput("alpha",
                       "Alpha value:",
                       min = 0,
                       max = 0.2,
                       value = 0.05,
                       step = 0.01),
    
    selectInput(inputId = "fun",
                       label = "Function to calculate stats",
                       choices = c("mean","var","sd", "IQR") ) # Lets you select the statistic you want to compute
  ),
  card( # Main card holding the pdf plot
    card_header("Bootstrap Histogram"),
    plotOutput("bootPlot"),
    textOutput("ci")
  )
)


server <- function(input, output) {
  
  # Reactive expression solely for generating the bootstrap re-sample matrix
  boot_mat <- reactive({
    n <- length(L)
    n_iter <- input$iter
    
    # Re-sample all iterations at once
    matrix(
      sample(L, size = n * n_iter, replace = TRUE),
      nrow = n,
      ncol = n_iter
    )
  })
  
  # Reactive expression for calculating stats and CI based on matrix + function
  v <- reactive({
    alp <- input$alpha
    fn <- match.fun(input$fun)
    
    # Apply the selected function down the columns of the existing matrix
    xs <- apply(boot_mat(), 2, fn)
    
    # Calculate Confidence Interval
    ci <- quantile(xs, probs = c(alp / 2, 1 - alp / 2))
    
    pte <- fn(L)
    
    list(xs = xs, ci = ci, pte = pte)
  })
  
  # Output the hist plot
  output$bootPlot <- renderPlot({
    res <- v()
    
    # Get the ratio for dynamic coloring of hist plot
    h <- hist(res$xs, plot = FALSE)
    hcol <- h$density / max(h$density)
    
    # Generate the hist plot
    hist(res$xs,
                   freq = FALSE,
                   xlab = "Length",
                   ylab = "Density",
                   main = paste0("SMBUFFALO Lengths (", input$fun, "), Iterations = ", input$iter),
                   col = rgb(hcol, hcol^2, 0))
    
    # Add CI lines onto the hist plot
    abline(v = res$ci, col = "red", lwd = 2, lty = 2)
    abline(v=res$pte,lwd=3,col="Black")# Vertical line
    # plot the point estimate 1/2 way up the density
    text(res$pte,max(h$density)/2,round(res$pte,2),cex=1.5)
  }, res = 96)
  
  # Output the ci on the interface
  output$ci <- renderText({
    res <- v()
    paste0(100 * (1 - input$alpha), "% Confidence Interval: [",
                 round(res$ci[1], 2), ", ",
                 round(res$ci[2], 2), "]")
  })
}

# Run the application
shinyApp(ui = ui, server = server)
