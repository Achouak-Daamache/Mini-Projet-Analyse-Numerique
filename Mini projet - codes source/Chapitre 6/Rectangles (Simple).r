# Chargement des bibliothèques nécessaires
library(ggplot2)
library(shiny)

# Fonction à intégrer : densité de véhicules en fonction du temps
density_function <- function(t) {
  return(100 * sin(0.1 * t) + 200)  # Exemple de fonction de densité
}

# Dérivée de la fonction density_function
density_derivative <- function(t) {
  return(10 * cos(0.1 * t))  # Dérivée de 100 * sin(0.1 * t) + 200
}

# Méthode des rectangles à gauche
rectangle_left <- function(f, a, b) {
  return((b - a) * f(a))  # Utilisation de f(a)
}

# Méthode des rectangles à droite
rectangle_right <- function(f, a, b) {
  return((b - a) * f(b))  # Utilisation de f(b)
}

# Définition de l'interface utilisateur Shiny
ui <- fluidPage(
  titlePanel("Intégration Numérique - Méthode des Rectangles"),
  
  sidebarLayout(
    sidebarPanel(
      numericInput("a", "Valeur de a (début de l'intervalle):", value = 0),
      numericInput("b", "Valeur de b (fin de l'intervalle):", value = 20),
      actionButton("calculate", "Calculer l'intégrale")
    ),
    
    mainPanel(
      plotOutput("densityPlot"),
      verbatimTextOutput("result_left"),
      verbatimTextOutput("result_right"),
      verbatimTextOutput("error_left"),
      verbatimTextOutput("error_right")
    )
  )
)

# Définition du serveur Shiny
server <- function(input, output) {
  
  observeEvent(input$calculate, {
    a <- input$a
    b <- input$b
    
    # Calcul de l'intégrale approximative avec la méthode des rectangles à gauche
    rectangle_left_result <- rectangle_left(density_function, a, b)
    
    # Calcul de l'intégrale approximative avec la méthode des rectangles à droite
    rectangle_right_result <- rectangle_right(density_function, a, b)
    
    # Calcul de l'erreur pour la méthode des rectangles à gauche
    xi_left <- a  # Point xi pour la méthode des rectangles à gauche
    f_prime_xi_left <- density_derivative(xi_left)
    error_left <- abs((b - a) / 2 * f_prime_xi_left)
    
    # Calcul de l'erreur pour la méthode des rectangles à droite
    xi_right <- b  # Point xi pour la méthode des rectangles à droite
    f_prime_xi_right <- density_derivative(xi_right)
    error_right <- abs((b - a) / 2 * f_prime_xi_right)
    
    # Affichage des résultats de l'intégrale
    output$result_left <- renderText({
      paste("Méthode des rectangles à gauche :", rectangle_left_result)
    })
    
    output$result_right <- renderText({
      paste("Méthode des rectangles à droite :", rectangle_right_result)
    })
    
    # Affichage des erreurs estimées
    output$error_left <- renderText({
      paste("Erreur estimée (rectangles à gauche) :", error_left)
    })
    
    output$error_right <- renderText({
      paste("Erreur estimée (rectangles à droite) :", error_right)
    })
    
    # Visualisation de la méthode des rectangles
    t <- seq(a, b, length.out = 100)
    density_values <- sapply(t, density_function)
    data <- data.frame(t, density_values)
    
    output$densityPlot <- renderPlot({
      ggplot(data, aes(x = t, y = density_values)) +
        geom_line(color = "blue") +
        geom_area(fill = "lightblue", alpha = 0.5) +
        labs(title = "Méthode des Rectangles",
             x = "Temps (s)",
             y = "Densité (véhicules/km)") +
        theme_minimal()
    })
  })
}

# Lancement de l'application Shiny
shinyApp(ui = ui, server = server)