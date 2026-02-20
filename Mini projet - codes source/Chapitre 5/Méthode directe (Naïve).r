library(shiny)

direct_interpolation <- function(t, rho, new_t) {
  n <- length(t)
  A <- matrix(0, n, n)
  for (i in 1:n) {
    for (j in 1:n) {
      A[i, j] <- t[i]^(j-1)
    }
  }
  coeffs <- solve(A, rho)
  poly_eval <- function(t_val) {
    sum(coeffs * t_val^(0:(n-1)))
  }
  sapply(new_t, poly_eval)
}

ui <- fluidPage(
  titlePanel("Interpolation Polynomiale Directe"),
  sidebarLayout(
    sidebarPanel(
      textInput("t_values", "Valeurs de t (séparées par des virgules)", "0,1,2"),
      textInput("rho_values", "Valeurs de densité (séparées par des virgules)", "1,2,4"),
      actionButton("interpolate", "Interpoler")
    ),
    mainPanel(
      plotOutput("interp_plot")
    )
  )
)

server <- function(input, output) {
  observeEvent(input$interpolate, {
    t <- as.numeric(strsplit(input$t_values, ",")[[1]])
    rho <- as.numeric(strsplit(input$rho_values, ",")[[1]])
    new_t <- seq(min(t), max(t), length.out = 100)
    new_rho <- direct_interpolation(t, rho, new_t)

    output$interp_plot <- renderPlot({
      plot(t, rho, col = "red", pch = 19, xlab = "t", ylab = expression(rho), main = "Interpolation Polynomiale")
      lines(new_t, new_rho, col = "blue", lwd = 2)
      legend("topleft", legend = c("Points d'origine", "Interpolation"), col = c("red", "blue"), pch = c(19, NA), lty = c(NA, 1))
    })
  })
}

shinyApp(ui = ui, server = server)
