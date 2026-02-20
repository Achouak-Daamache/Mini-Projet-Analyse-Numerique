library(shiny)

lagrange_interpolation <- function(t, rho, new_t) {
  n <- length(t)
  lagrange_basis <- function(i, t_val) {
    basis <- 1
    for (j in 1:n) {
      if (j != i) {
        basis <- basis * (t_val - t[j]) / (t[i] - t[j])
      }
    }
    return(basis)
  }
  poly_eval <- function(t_val) {
    sum(rho * sapply(1:n, lagrange_basis, t_val = t_val))
  }
  sapply(new_t, poly_eval)
}

ui <- fluidPage(
  titlePanel("Interpolation de Lagrange pour ρ(t)"),
  
  sidebarLayout(
    sidebarPanel(
      textInput("t_values", "Entrer les valeurs de t (séparées par des virgules):", "0,1,2"),
      textInput("rho_values", "Entrer les valeurs de ρ (séparées par des virgules):", "1,2,4"),
      numericInput("step", "Pas d'évaluation :", 0.1, min = 0.01, step = 0.01),
      actionButton("interpolate", "Interpoler")
    ),
    
    mainPanel(
      plotOutput("lagrangePlot")
    )
  )
)

server <- function(input, output) {
  observeEvent(input$interpolate, {
    t_vals <- as.numeric(unlist(strsplit(input$t_values, ",")))
    rho_vals <- as.numeric(unlist(strsplit(input$rho_values, ",")))
    
    new_t <- seq(min(t_vals), max(t_vals), input$step)
    interpolated_rho <- lagrange_interpolation(t_vals, rho_vals, new_t)
    
    output$lagrangePlot <- renderPlot({
      plot(t_vals, rho_vals, pch = 19, col = "red", main = expression(paste("Interpolation de Lagrange pour ", rho, "(t)")),
           xlab = "t", ylab = expression(rho(t)))
      lines(new_t, interpolated_rho, col = "blue", lwd = 2)
      points(new_t, interpolated_rho, col = "blue", pch = 20)
      legend("topleft", legend = c("Points originaux", "Interpolation"), 
             col = c("red", "blue"), pch = c(19, 20), lwd = c(1, 2))
    })
  })
}

shinyApp(ui, server)
