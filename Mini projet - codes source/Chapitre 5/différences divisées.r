library(shiny)

divided_differences <- function(t, rho) {
  n <- length(t)
  coef <- rho
  for (j in 2:n) {
    for (i in n:j) {
      coef[i] <- (coef[i] - coef[i-1]) / (t[i] - t[i-j+1])
    }
  }
  return(coef)
}

newton_interpolation <- function(t, rho, new_t) {
  coef <- divided_differences(t, rho)
  poly_eval <- function(t_val) {
    n <- length(t)
    result <- coef[n]
    for (i in (n-1):1) {
      result <- result * (t_val - t[i]) + coef[i]
    }
    return(result)
  }
  sapply(new_t, poly_eval)
}

ui <- fluidPage(
  titlePanel("Méthode des différences divisées"),
  
  sidebarLayout(
    sidebarPanel(
      textInput("t_values", "Valeurs de t (séparées par des virgules)", "0,1,2"),
      textInput("rho_values", "Valeurs de ρ (séparées par des virgules)", "1,2,4"),
      numericInput("step", "Pas de calcul pour new_t", 0.1, min = 0.01),
      actionButton("compute", "Interpoler")
    ),
    
    mainPanel(
      plotOutput("plot")
    )
  )
)

server <- function(input, output) {
  
  result <- eventReactive(input$compute, {
    t <- as.numeric(unlist(strsplit(input$t_values, ",")))
    rho <- as.numeric(unlist(strsplit(input$rho_values, ",")))
    new_t <- seq(min(t), max(t), input$step)
    new_rho <- newton_interpolation(t, rho, new_t)
    
    list(new_t = new_t, new_rho = new_rho, t = t, rho = rho)
  })
  
  output$plot <- renderPlot({
    res <- result()
    plot(res$t, res$rho, col = "red", pch = 19, xlab = "t", ylab = expression(rho), main = "Méthode des différences divisées")
    lines(res$new_t, res$new_rho, col = "blue", lwd = 2)
  })
}

shinyApp(ui = ui, server = server)
