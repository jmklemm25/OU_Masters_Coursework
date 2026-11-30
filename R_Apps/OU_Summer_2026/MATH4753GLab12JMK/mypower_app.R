library(bslib)
library(shiny)

# Define the UI
ui <- page_sidebar(
  title = "Test to Determine Power",
  theme = bs_theme(bootswatch = "flatly"),
  fillable = TRUE,
  withMathJax(),
  sidebar = sidebar(
    title = "Input Adjustments",
    width = "30%",
    
    # n selection
    sliderInput("n",
                "n value:",
                min = 1, max = 100, value = 10, step = 1),
    
    # delta selection
    sliderInput("delta",
                "\\(\\delta\\) value:",
                min = 1, max = 10, value = 2, step = 1),
    
    # sigma selection
    sliderInput("sigma",
                "\\(\\sigma\\) value:",
                min = 1, max = 10, value = 2, step = 1),
    
    # Alpha level selection
    sliderInput("alpha",
                withMathJax("\\(\\alpha\\) value:"),
                min = 0, max = 0.2, value = 0.05, step = 0.01),
    
    # Update button
    actionButton("update", 
                 "Update Calculations", 
                 class = "btn-primary", 
                 width = "100%"),
    # Card for calculation estimates
    card(
      card_header("Calculation Estimates"),
    tableOutput("listout")
    ),
    # Card for help and usage
    card( 
      card_header("Help and Usage for Clicks"),
      uiOutput("help")
    )
  ),
    bslib::card(
      bslib::card_header("Power Calculation"),
      shiny::plotOutput("pwr", height = "100%", click = "plot_click", dblclick = "dbl_click")
  ),
  # Output for click
  tableOutput("clickout")
)

# Define server logic
server <- function(input, output) {
  
  # Reactive arguments - updating calculations only when button clicked
  args <- eventReactive(input$update,{
    req(input$n, input$delta, input$sigma, input$alpha)
    list(
      n = input$n,
      delta = input$delta,
      sigma = input$sigma,
      alpha = input$alpha
    )
    
  }, ignoreNULL = FALSE)
  
  # Get results
  res <- reactive({
    
    args <- args()
    
    # Get Zbeta
    Zbeta <- (args$delta*sqrt(args$n)/args$sigma)-qnorm(1-args$alpha/2, 0 , 1)
    pwr <- pnorm(q = Zbeta, mean = 0,sd = 1)
    
    # Get beta
    beta <- 1-pwr
    
    # Plot
    nseq <- seq(0.001, args$n+20, length = 1000)
    Zbetas <- (args$delta*sqrt(nseq)/args$sigma)-qnorm(1-args$alpha/2, 0 , 1)
    pwrs <- pnorm(q = Zbetas, mean = 0,sd = 1)
    
    # Outputs
    out <- list(power = pwr,
                beta = beta,
                n = args$n,
                delta = args$delta,
                alpha = args$alpha,
                sigma = args$sigma,
                nseq = nseq,
                Zbetas = Zbetas,
                pwrs = pwrs)
    
    return(invisible(out))
    
  })
  
  # Click logic
  clck <- reactiveVal(NULL)
  
  # Get n and pwr values
  observeEvent(input$plot_click, {
    req(input$plot_click)
    
    
    current_args <- args()
    
    
    x <- input$plot_click$x
    
    
    Zbeta <- (current_args$delta * sqrt(x) / current_args$sigma) - qnorm(1 - current_args$alpha / 2, 0, 1)
    pwr <- pnorm(q = Zbeta, mean = 0, sd = 1)
    
    out <- list(pwr = pwr, x = x)
    
    clck(out)
  })
  
  # Click reset to remove crosshairs on plot
  observeEvent(input$dbl_click,{
    req(input$dbl_click)
    
    clck(NULL)
    
  })
  
  # Update to remove crosshairs on plot
  observeEvent(input$update,{
    req(input$update)
    
    clck(NULL)
    
  })
  
  # Plot for power calculations
  output$pwr <- renderPlot({
    
    res <- res()
    clck_val <- clck()
    
    # Main plot
    plot(res$nseq, res$pwrs, type = "l", 
         main =  bquote(bold(paste("Power Calculation: ",
                                   delta, " = ", .(res$delta), ", ",
                                   sigma, " = ", .(res$sigma), ", ",
                                   alpha, " = ", .(res$alpha)))),
         xlab = "n",
         ylab = "Power")
    
    # Crosshairs for click
    if (!is.null(clck_val)) {
      abline(v = clck_val$x, col = "blue", lty = 2)
      abline(h = clck_val$pwr, col = "blue", lty = 2)
      points(clck_val$x, clck_val$pwr, col = "blue", pch = 19, cex = 1.2)
    }
    
  })
  
 
  
  # Output for estimate calculations
  output$listout <- renderTable({
    res <- res()
    
    data.frame(
      "Power" = res$power,
      "Beta" = res$beta,
      "n" = res$n,
      "Delta" = res$delta,
      "Alpha" = res$alpha,
      check.names = FALSE
    )
  }, align = "c", bordered = TRUE)
  
  # Output for click
  output$clickout <- renderTable({
    res <- clck()
    
    pwr <- if (is.list(res)) res$pwr else NA
    
    data.frame(
     "Power Calculation Along Curve From Click" = pwr,
      check.names = FALSE
    )
  }, align = "c", bordered = TRUE, digits = 4)
  
  # Output for the help card so user knows click options etc.
  output$help <- renderUI({
    HTML("Clicking anywhere on the plot will lock onto the plot curve and give you the calculated power at that point. Double click the plot to reset and remove the crosshairs.")
  })
}

# Run app
shinyApp(ui = ui, server = server)
