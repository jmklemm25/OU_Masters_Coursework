#' myboot_app
#'
#' This supplied app is an extension of the bootstrap method to compute point and interval estimates.
#'
#' @returns A Shiny app interface to compute point and interval estimates.
#' @export
#'
#' @examples
#' \dontrun{
#'
#' myboot_app()
#'
#' }
myboot_app <- function(){

# Initialize the data set used by the app
df <- MATH4753GLab10JMK::ddt |> dplyr::filter(SPECIES == "SMBUFFALO")
L <- df$LENGTH

# Define the ui

ui <- bslib::page_sidebar(
  title = "Bootstrapping", # Gives title
  theme = bslib::bs_theme(bootswatch = "flatly"), # Sets theme as flatly
  fillable = TRUE, # Makes app fill screen

  sidebar = bslib::sidebar( # Sidebar with specific width
    title = "Input Adjustments",
    width = "30%",
    shiny::sliderInput("iter",
                       "Number of iterations:",
                       min = 100,
                       max = 10000,
                       value = 500,
                       step = 100),

    shiny::sliderInput("alpha",
                       "Alpha value:",
                       min = 0,
                       max = 0.2,
                       value = 0.05,
                       step = 0.01),

    shiny::selectInput(inputId = "fun",
                       label = "Function to calculate stats",
                       choices = c("mean","var","sd", "IQR") ) # Lets you select the statistic you want to compute
  ),
  bslib::card( # Main card holding the pdf plot
    bslib::card_header("Bootstrap Histogram"),
    shiny::plotOutput("bootPlot"),
    shiny::textOutput("ci")
  )
)


server <- function(input, output) {

  # Reactive expression solely for generating the bootstrap re-sample matrix
  boot_mat <- shiny::reactive({
    n <- base::length(L)
    n_iter <- input$iter

    # Re-sample all iterations at once
    base::matrix(
      base::sample(L, size = n * n_iter, replace = TRUE),
      nrow = n,
      ncol = n_iter
    )
  })

  # Reactive expression for calculating stats and CI based on matrix + function
  v <- shiny::reactive({
    alp <- input$alpha
    fn <- base::match.fun(input$fun)

    # Apply the selected function down the columns of the existing matrix
    xs <- base::apply(boot_mat(), 2, fn)

    # Calculate Confidence Interval
    ci <- stats::quantile(xs, probs = base::c(alp / 2, 1 - alp / 2))

    pte <- fn(L)

    base::list(xs = xs, ci = ci, pte = pte)
  })

  # Output the hist plot
  output$bootPlot <- shiny::renderPlot({
    res <- v()

  # Get the ratio for dynamic coloring of hist plot
    h <- graphics::hist(res$xs, plot = FALSE)
    hcol <- h$density / base::max(h$density)

  # Generate the hist plot
    graphics::hist(res$xs,
                   freq = FALSE,
                   xlab = "Length",
                   ylab = "Density",
                   main = base::paste0("SMBUFFALO Lengths (", input$fun, "), Iterations = ", input$iter),
                   col = grDevices::rgb(hcol, hcol^2, 0))

    # Add CI lines onto the hist plot
    graphics::abline(v = res$ci, col = "red", lwd = 2, lty = 2)
    graphics::abline(v=res$pte,lwd=3,col="Black")# Vertical line
    # plot the point estimate 1/2 way up the density
    graphics::text(res$pte,base::max(h$density)/2,base::round(res$pte,2),cex=1.5)

  }, res = 96)

  # Output the ci on the interface
  output$ci <- shiny::renderText({
    res <- v()
    base::paste0(100 * (1 - input$alpha), "% Confidence Interval: [",
                 base::round(res$ci[1], 2), ", ",
                 base::round(res$ci[2], 2), "]")
  })
}

# Run the application
shiny::shinyApp(ui = ui, server = server)
}
