library(shiny)
library(ggplot2)

# Fonction pour la méthode de dichotomie
dichotomie <- function(f, a, b, tol = 1e-6, max_iter = 100) {
  iter <- 0
  while ((b - a) / 2 > tol && iter < max_iter) {
    c <- (a + b) / 2
    if (f(c) == 0) {
      break
    } else if (f(a) * f(c) < 0) {
      b <- c
    } else {
      a <- c
    }
    iter <- iter + 1
  }
  return(list(root = (a + b) / 2, iterations = iter))
}

# Interface Shiny
ui <- fluidPage(
  titlePanel("Optimisation des feux de circulation - Méthode de Dichotomie"),
  sidebarLayout(
    sidebarPanel(
      numericInput("rho", "Densité de véhicules (ρ):", 50),
      numericInput("T_optimal", "Temps de feu optimal (T_optimal):", 45000),
      numericInput("a", "Borne inférieure (a):", 0),
      numericInput("b", "Borne supérieure (b):", 1000),
      numericInput("tol", "Tolérance (tol):", 1e-6),
      numericInput("max_iter", "Nombre maximal d'itérations:", 100),
      actionButton("run", "Exécuter")
    ),
    mainPanel(
      verbatimTextOutput("result"),
      plotOutput("plot")
    )
  )
)

server <- function(input, output) {
  observeEvent(input$run, {
    # Définir la fonction f(t)
    f <- function(t) {
      return(input$rho * t^2 - input$T_optimal)
    }
    
    # Appeler la méthode de dichotomie
    result <- dichotomie(f, input$a, input$b, input$tol, input$max_iter)
    
    # Afficher les résultats
    output$result <- renderPrint({
      cat("Racine trouvée (temps optimal) : ", result$root, "\n")
      cat("Nombre d'itérations : ", result$iterations, "\n")
    })
    
    # Tracer la fonction et les itérations
    output$plot <- renderPlot({
      t_values <- seq(input$a, input$b, length.out = 100)
      f_values <- sapply(t_values, f)
      ggplot(data.frame(t = t_values, f = f_values), aes(x = t, y = f)) +
        geom_line() +
        geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
        geom_vline(xintercept = result$root, color = "blue") +
        labs(title = "Fonction f(t) = ρ * t^2 - T_optimal", x = "Temps (t)", y = "f(t)")
    })
  })
}

# Lancer l'application Shiny
shinyApp(ui = ui, server = server)