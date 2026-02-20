library(shiny)

finite_differences <- function(t, rho, new_t) {
  n <- length(t)
  h <- t[2] - t[1]
  delta <- matrix(0, n, n)
  delta[,1] <- rho

  for (j in 2:n) {
    for (i in 1:(n-j+1)) {
      delta[i,j] <- delta[i+1,j-1] - delta[i,j-1]
    }
  }

  poly_eval <- function(t_val) {
    s <- (t_val - t[1]) / h
    result <- rho[1]
    term <- 1
    for (j in 2:n) {
      term <- term * (s - (j-2)) / (j-1)
      result <- result + term * delta[1,j]
    }
    return(result)
  }

  sapply(new_t, poly_eval)
}

ui <- fluidPage(
  titlePanel("Différences Finies"),
  sidebarLayout(
    sidebarPanel(
      textInput("t_values", "Valeurs de t (séparées par des virgules) :", "0, 1, 2"),
      textInput("rho_values", "Valeurs de ρ (séparées par des virgules) :", "1, 2, 4"),
      numericInput("step", "Pas pour les nouveaux t :", 0.1),
      actionButton("compute", "Calculer")
    ),
    mainPanel(
      plotOutput("plot")
    )
  )
)

server <- function(input, output) {
  observeEvent(input$compute, {
    t <- as.numeric(unlist(strsplit(input$t_values, ",")))
    rho <- as.numeric(unlist(strsplit(input$rho_values, ",")))
    new_t <- seq(min(t), max(t), by = input$step)
    
    results <- finite_differences(t, rho, new_t)
    
    output$plot <- renderPlot({
      plot(new_t, results, type = "l", col = "blue", lwd = 2, xlab = "t", ylab = "ρ(t)")
      points(t, rho, col = "red", pch = 19)
    })
  })
}

shinyApp(ui = ui, server = server)