library(bslib)
library(shiny)

# Given data
y <- c(4.5052, 5.4089, 4.8848, 5.0478, 6.9697, 4.4436, 3.8956, 5.9755, 4.6879, 6.1052)

# Define the UI
ui <- page_sidebar(
  title = "Bootstrap Distributions of \\(\\ln(\\lambda)\\) and \\(\\bar{Y}\\)",
  theme = bs_theme(bootswatch = "flatly"),
  fillable = TRUE,
  withMathJax(),
  sidebar = sidebar(
    title = "Input Adjustments",
    width = "30%",
    
    # Alpha level selection
    sliderInput("alpha",
                withMathJax("\\(\\alpha\\) value:"),
                min = 0, max = 0.2, value = 0.05, step = 0.01),
    
    # Update alpha button
    actionButton("update_alpha", 
                 "Update Alpha", 
                 class = "btn-primary", 
                 width = "100%"),
    
    # Iteration selection
    sliderInput("iter",
                "Iteration value:",
                min = 100, max = 100000, value = 10000, step = 100),
    
    # Update Bootstrap button
    actionButton("update_boot", 
                 "Update Bootstrap", 
                 class = "btn-primary", 
                 width = "100%"),
    
  ),
  bslib::layout_column_wrap( # Put plots into side-by-side cards
    width = 1/2,
    bslib::card(
      bslib::card_header("Distribution of \\(\\ln(\\lambda)\\) "),
      shiny::plotOutput("log", height = "100%")
    ),
    bslib::card(
      bslib::card_header("Distribution of \\(\\bar{Y}\\)"),
      shiny::plotOutput("ybar", height = "100%")
    )
  ),
  tableOutput("listout")
)

# Define server logic
server <- function(input, output) {
 
  # Reactive Input
  alph <- eventReactive(input$update_alpha, {
    req(input$alpha)
    list(
      alpha = input$alpha
    )
    
  },ignoreNULL = FALSE) 
  
  # Reactive Input
  boot <- eventReactive(input$update_boot, {
    req(input$iter)
    list(
      iter = input$iter
    )
    
  },ignoreNULL = FALSE) 
 
  # Bootstrap
  
  data <- reactive({
    
    args <- boot()
    
    # Get useful data objects and nested lambda conversion function
    y <- y
    n <- length(y)
    ybar <- mean(y)
    log_lambdafy <- function(y_col){
      
      ybr <- mean(y_col)
      
      return((-n * (ybr)^2) / 2)
      
    }
    
    # Bootstrap setup
    yboot <- sample(y, n * args$iter,replace = TRUE)
    boot_mat <- matrix(yboot,nr = n,nc = args$iter,byrow = TRUE)
    
    # Xstat calcs
    xstat1 <- apply(boot_mat, 2, log_lambdafy)
    xstat2 <- apply(boot_mat, 2, mean)
    
    # Output list
    out <- list(xstat1 = xstat1,
                xstat2 = xstat2)
    
    return(invisible(out))
    
    
    
  })
  
  # Estimates
  
  est <- reactive({
    args <- alph()
    dat <- data()
    n <- length(y)
    # Generate crit values from bootstrap
    loglamcut <- quantile(dat$xstat1, probs = args$alpha) # lower
    ybarcut <- quantile(dat$xstat2, probs = 1-args$alpha) # upper
    
    # Ybar cut-off estimate
    ybarcutest <- sqrt((-2*loglamcut)/n)
    
    # Output list
    out <- list(loglamcut = loglamcut,
                ybarcut = ybarcut,
                ybarcutest = ybarcutest)
    
    return(invisible(out))
    
  })
  
  # Plots
  
  output$log <- renderPlot({
    
    dat <- data()
    est <- est()
    
    # Get the xstat1 ratio for dynamic coloring of hist plot
    h1 <- hist(dat$xstat1, plot = FALSE)
    hcol1 <- h1$density / max(h1$density)
    
    # Histogram of xstat1
    hist(dat$xstat1, 
         freq = FALSE, 
         col = rgb(hcol1, hcol1^2, 0),
         xlab = expression(ln(lambda)),
         main = bquote(bold("Distribution of" ~ ln(lambda))))
    abline(v = est$loglamcut, lwd = 2, col = "blue")},
    res = 96
  )
  
  output$ybar <- renderPlot({
    
    dat <- data()
    est <- est()
    
    # Get the xstat2 ratio for dynamic coloring of hist plot
    h2 <- hist(dat$xstat2, plot = FALSE)
    hcol2 <- h2$density / max(h2$density)
    
    # Histogram of xstat2
    hist(dat$xstat2, 
         freq = FALSE, 
         col = rgb(hcol2, hcol2^2, 0),
         xlab = expression(bar(Y)),
         main = bquote(bold("Distribution of" ~ bar(Y))))
    abline(v = est$ybarcut, lwd = 2, col = "blue")},
    res = 96
  )
  
  output$listout <- renderTable({
    
    res <- est()
    
    data.frame(
      "loglamcut" = res$loglamcut,
      "ybarcut" = res$ybarcut,
      "ybarcutest" = res$ybarcutest,
      "alpha" = input$alpha,
      check.names  = FALSE
    )
  }, align = "c", bordered = TRUE)
  
}

# Run app
shinyApp(ui = ui, server = server)


