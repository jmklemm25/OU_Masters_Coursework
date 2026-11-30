library(shiny)
library(bslib)
library(dplyr)
ptrain <- function(y){
  
  # Use case_when to get correct cdf
  
  case_when(
    y <= -5          ~ 0,
    y > -5 & y < 5   ~ (3/20)*y - (1/500)*(y^3) + (1/2),
    y >= 5           ~ 1
  )
  
}

# Define function for densities called dtrain()
dtrain <- function(y){
  
  # Use ifelse to make correct pdf 
  ifelse(y > -5 & y < 5, (3/500)*(25 - y**2), 0)
  
}


# Define function for mytrain()
mytrain <- function(a, b){
  
  # Calculate prob area using ptrain()
  prob <- ptrain(b) - ptrain(a)
  
  # Round the area to 4 decimal places
  dec <- round(prob, 4)
  
  # Generate density values to plot the pdf
  x <- seq(-10, 10, length = 10000)
  y <- dtrain(x)
  
  # Plot the pdf
  plot(x, y, type = "l", col = "blue", xlab = "Y", ylab = "Density", main = "Time a train is late", lwd = 2)
  # Use polygon with calculations for x and y to draw the correct area
  polygon(c(a, seq(a, b, length = 10000), b), c(0, dtrain(seq(a, b, length = 10000)), 0), col = "red" )
  # Use axis to define useful ticks that show the ends of the area polygon and pdf curve
  axis(side = 1, at = c(-10, -5, 0, 5, 10), labels = c("-10", "-5", "0", "5", "10"))
  axis(side = 1, at = a, labels = round(a, 4))
  axis(side = 1, at = b, labels = round(b, 4))
  # Show what the area of the polygon is on the plot
  text(x = 5, y = 0.1, label = paste0("Area = ", dec))
  
  return(dec)
  
}


ui <- bslib::page_sidebar(
  title = "Train Lateness Model", # Gives title
  theme = bslib::bs_theme(bootswatch = "flatly"), # Sets theme as flatly
  fillable = TRUE, # Makes app fill screen
  
  sidebar = sidebar( # Sidebar with specific width
    title = "Interval for F(y)",
    width = "30%",
    sliderInput("interval", "Interval for a to b in P(a<=Y<=b)", c(-3, 2), min = -10, max = 10), # Slider input for interval of (a,b)
    card( # Card for click output
      card_header("Click Output"),
      verbatimTextOutput("click_info")
    ),
    card( # Card for help and usage
      card_header("Help and Usage"),
      uiOutput("help")
    )
 ),
  card( # Main card holding the pdf plot
    card_header("PDF of Train Lateness Model"),
    plotOutput("plot", click = "plot_click", brush = "plot_brush", dblclick = "plot_reset"),
    verbatimTextOutput("info")
  )
)


server <- function(input, output){
  
  output$click_info <- renderPrint({
    # Check if the user has clicked yet
    if (is.null(input$plot_click)) {
      cat("Waiting for new click...")
    } else {
      # Once clicked format and print the coordinates on the plot
      x <- round(input$plot_click$x, 2)
      y <- round(input$plot_click$y, 2)
      cat("[x coordinate:", x, ", y coordinate:", y, "]", sep = "")
    }
  })
    
  
  # Brush output that updates the slider based on the area selected - the min and max of horizontal axis
  observeEvent(input$plot_brush, {
    brush <- input$plot_brush
    
    if (!is.null(brush)) {
      updateSliderInput(
        session = getDefaultReactiveDomain(),
        "interval", 
        value = c(brush$xmin, brush$xmax),
        step = 0.0001 # Change step to make selected area fine tuned
      )
    }
  })
  
  # Use double-click to reset the slider step
  observeEvent(input$plot_reset, {
    req(input$plot_reset)
      updateSliderInput(
        session = getDefaultReactiveDomain(),
        "interval", 
        step = 1
      )

  })
  
    # Output for the plot
    output$plot <- renderPlot({
      mytrain(a = input$interval[1], b = input$interval[2])}
                              , res = 96)
    
    output$info <- renderPrint({
      # Pull values directly from the slider
      a <- input$interval[1]
      b <- input$interval[2]
      
      # Calculate area without calling the plotting function
      prob <- ptrain(b) - ptrain(a)
      dec <- round(prob, 4)
      
      # Print the formatted output
      cat("P[", round(a, 4), "<=Y<=", round(b, 4), "]=", dec, sep = "")
    })
    
    # Output for the help card so user knows click options etc.
    output$help <- renderUI({
      HTML("To use this app you can select the 'a' and 'b' range with the slider, or click and drag to select an area interval. To reset the slider step after drag select just double click on the plot. This will also round the endpoints back to integers. <br><br>Additionally you can click on the plot to get the x and y coordinates. Keep in mind this will clear back to its default placeholder when you use drag select or the slider.")
    })
  }

# Run the application 
shinyApp(ui = ui, server = server)
