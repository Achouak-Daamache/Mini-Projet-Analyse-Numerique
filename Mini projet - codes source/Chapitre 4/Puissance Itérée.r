# Charger les bibliothèques nécessaires
library(shiny)

# Définir l'interface utilisateur
ui <- fluidPage(
  titlePanel("Méthode de la Puissance Itérée pour la Gestion du Trafic"),
  sidebarLayout(
    sidebarPanel(
      numericInput("size", "Taille de la matrice (n x n):", 2),  # Pas de limite minimale
      uiOutput("matrixInput"),
      uiOutput("vectorInput"),
      numericInput("epsilon", "Précision (epsilon):", 1e-6, min = 1e-10),
      actionButton("compute", "Calculer")
    ),
    mainPanel(
      h3("Résultats de la Méthode de la Puissance Itérée"),
      tableOutput("results"),
      h3("Analyse de Stabilité du Système"),
      verbatimTextOutput("stability")
    )
  )
)

# Définir le serveur
server <- function(input, output, session) {
  
  # Générer les champs de saisie pour la matrice
  output$matrixInput <- renderUI({
    lapply(1:input$size, function(i) {
      lapply(1:input$size, function(j) {
        numericInput(paste0("a", i, j), paste("A[", i, ",", j, "]:"), value = ifelse(i == j, 1, 0))
      })
    })
  })
  
  # Générer les champs de saisie pour le vecteur initial
  output$vectorInput <- renderUI({
    lapply(1:input$size, function(i) {
      numericInput(paste0("x", i), paste("X[", i, "]:"), value = 1)
    })
  })
  
  # Calculer la méthode de la puissance itérée
  observeEvent(input$compute, {
    # Récupérer la matrice A
    A <- matrix(0, nrow = input$size, ncol = input$size)
    for (i in 1:input$size) {
      for (j in 1:input$size) {
        A[i, j] <- input[[paste0("a", i, j)]]
      }
    }
    
    # Récupérer le vecteur initial X
    X <- numeric(input$size)
    for (i in 1:input$size) {
      X[i] <- input[[paste0("x", i)]]
    }
    
    # Initialiser les variables
    Y <- X
    lambda_prev <- 0
    epsilon <- input$epsilon
    results <- data.frame(Iteration = integer(), Lambda = numeric(), Eigenvector = character(), stringsAsFactors = FALSE)
    
    # Appliquer la méthode de la puissance itérée
    for (k in 1:1000) {
      X_new <- A %*% Y
      p <- which.max(abs(X_new))
      lambda <- X_new[p]
      Y <- X_new / lambda
      
      # Convertir le vecteur propre en chaîne de caractères pour l'affichage
      eigenvector_str <- paste(round(Y, 4), collapse = ", ")
      
      # Ajouter les résultats à la table
      results <- rbind(results, data.frame(Iteration = k, Lambda = round(lambda, 4), Eigenvector = eigenvector_str))
      
      if (abs(lambda - lambda_prev) < epsilon) {
        break
      }
      lambda_prev <- lambda
    }
    
    # Afficher les résultats de la méthode de la puissance itérée
    output$results <- renderTable({
      results
    }, rownames = FALSE)
    
    # Calculer les valeurs propres de la matrice A
    eigenvalues <- eigen(A)$values
    
    # Analyser la stabilité du système
    stability <- if (all(abs(eigenvalues) < 1)) {
      "Le système est stable (toutes les valeurs propres ont un module inférieur à 1)."
    } else {
      "Le système est instable (au moins une valeur propre a un module supérieur ou égal à 1)."
    }
    
    # Afficher l'analyse de stabilité
    output$stability <- renderText({
      paste("Valeurs propres de A :", paste(round(eigenvalues, 4), collapse = ", "), "\n", stability)
    })
  })
}

# Lancer l'application Shiny
shinyApp(ui = ui, server = server)