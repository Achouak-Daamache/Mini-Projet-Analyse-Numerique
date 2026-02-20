library(shiny)
library(ggplot2)

# Fonction pour la méthode du point fixe
point_fixe <- function(g, x0, tol = 1e-6, max_iter = 100) {
  iter <- 0
  x <- x0
  while (iter < max_iter) {
    x_new <- g(x)
    if (abs(x_new - x) < tol) {
      break
    }
    x <- x_new
    iter <- iter + 1
  }
  return(list(root = x, iterations = iter))
}

# Interface Shiny
ui <- fluidPage(
  titlePanel("Optimisation des feux de circulation - Méthode du Point Fixe"),
  sidebarLayout(
    sidebarPanel(
      numericInput("rho", "Densité de véhicules (ρ):", 50),
      numericInput("T_optimal", "Temps de feu optimal (T_optimal):", 45000),
      numericInput("x0", "Valeur initiale (x0):", 500),  # Valeur initiale plus éloignée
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
    
    # Définir la fonction g(t) pour la méthode du point fixe
    g <- function(t) {
      return(t - f(t) / (input$rho * 2 * t))  # Fonction g(t) dépendante de t
    }
    
    # Appeler la méthode du point fixe
    result <- point_fixe(g, input$x0, input$tol, input$max_iter)
    
    # Afficher les résultats
    output$result <- renderPrint({
      cat("Racine trouvée (temps optimal) : ", result$root, "\n")
      cat("Nombre d'itérations : ", result$iterations, "\n")
    })
    
    # Tracer la fonction et les itérations
    output$plot <- renderPlot({
      t_values <- seq(0, 1000, length.out = 100)
      f_values <- sapply(t_values, f)
      ggplot(data.frame(t = t_values, f = f_values), aes(x = t, y = f)) +
        geom_line() +
        geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
        geom_vline(xintercept = result$root, color = "blue") +
        geom_point(aes(x = result$root, y = 0), color = "green", size = 4) +  # Point vert pour la racine
        labs(title = "Fonction f(t) = ρ * t^2 - T_optimal", x = "Temps (t)", y = "f(t)")
    })
  })
}

# Lancer l'application Shiny
shinyApp(ui = ui, server = server)