# Chargement des bibliothèques nécessaires
library(ggplot2)
library(shiny)

# Fonction à intégrer : densité de véhicules en fonction du temps
density_function <- function(t) {
  return(100 * sin(0.1 * t) + 200)  # Exemple de fonction de densité
}

# Dérivée seconde de la fonction density_function
density_second_derivative <- function(t) {
  return(-1 * sin(0.1 * t))  # Dérivée seconde de 100 * sin(0.1 * t) + 200
}

# Méthode des trapèzes
trapezoidal_method <- function(f, a, b) {
  return((b - a) * (f(a) + f(b)) / 2)
}

# Définition de l'interface utilisateur Shiny
ui <- fluidPage(
  titlePanel("Intégration Numérique - Méthode des Trapèzes"),
  
  sidebarLayout(
    sidebarPanel(
      numericInput("a", "Valeur de a (début de l'intervalle):", value = 0),
      numericInput("b", "Valeur de b (fin de l'intervalle):", value = 20),
      actionButton("calculate", "Calculer l'intégrale")
    ),
    
    mainPanel(
      plotOutput("densityPlot"),
      verbatimTextOutput("result"),
      verbatimTextOutput("error")  # Ajout d'un affichage pour l'erreur
    )
  )
)

# Définition du serveur Shiny
server <- function(input, output) {
  
  observeEvent(input$calculate, {
    a <- input$a
    b <- input$b
    
    # Calcul de l'intégrale approximative avec la méthode des trapèzes
    trapezoidal_result <- trapezoidal_method(density_function, a, b)
    
    # Calcul de l'erreur pour la méthode des trapèzes
    # Formule d'erreur pour la méthode des trapèzes : R(f) = - (b - a)^3 / 12 * f''(xi)
    xi <- (a + b) / 2  # Approximation de xi
    f_double_prime_xi <- density_second_derivative(xi)
    error <- abs((b - a)^3 / 12 * f_double_prime_xi)
    
    # Affichage du résultat de l'intégrale
    output$result <- renderText({
      paste("Méthode des trapèzes :", trapezoidal_result)
    })
    
    # Affichage de l'erreur estimée
    output$error <- renderText({
      paste("Erreur estimée :", error)
    })
    
    # Visualisation de la méthode des trapèzes
    t <- seq(a, b, length.out = 100)
    density_values <- sapply(t, density_function)
    data <- data.frame(t, density_values)
    
    output$densityPlot <- renderPlot({
      ggplot(data, aes(x = t, y = density_values)) +
        geom_line(color = "blue") +
        geom_area(fill = "lightblue", alpha = 0.5) +
        labs(title = "Méthode des Trapèzes",
             x = "Temps (s)",
             y = "Densité (véhicules/km)") +
        theme_minimal()
    })
  })
}

# Lancement de l'application Shiny
shinyApp(ui = ui, server = server)