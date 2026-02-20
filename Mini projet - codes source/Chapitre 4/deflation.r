# Charger les bibliothèques nécessaires
library(shiny)

# Définir l'interface utilisateur
ui <- fluidPage(
  titlePanel("Méthode de Déflation pour les Valeurs Propres et Analyse de Stabilité"),
  sidebarLayout(
    sidebarPanel(
      numericInput("size", "Taille de la matrice (n x n):", 2, min = 2),
      uiOutput("matrixInput"),
      numericInput("epsilon", "Précision (epsilon):", 1e-6, min = 1e-10),
      actionButton("compute", "Calculer")
    ),
    mainPanel(
      h3("Résultats de la Méthode de Déflation"),
      tableOutput("results"),
      h3("Valeurs Propres et Vecteurs Propres"),
      verbatimTextOutput("eigen"),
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
  
  # Calculer la méthode de déflation
  observeEvent(input$compute, {
    # Récupérer la matrice A
    A <- matrix(0, nrow = input$size, ncol = input$size)
    for (i in 1:input$size) {
      for (j in 1:input$size) {
        A[i, j] <- input[[paste0("a", i, j)]]
      }
    }
    
    # Initialiser les variables
    n <- input$size
    epsilon <- input$epsilon
    results <- data.frame(Iteration = integer(), Lambda = numeric(), Eigenvector = character(), stringsAsFactors = FALSE)
    eigenvalues <- numeric(n)
    eigenvectors <- matrix(0, nrow = n, ncol = n)
    
    # Appliquer la méthode de déflation
    for (k in 1:n) {
      # Appliquer la méthode de la puissance itérée pour trouver la valeur propre dominante
      Y <- rep(1, n)  # Vecteur initial
      lambda_prev <- 0
      for (iter in 1:1000) {
        X_new <- A %*% Y
        p <- which.max(abs(X_new))
        lambda <- X_new[p]
        Y <- X_new / lambda
        
        if (abs(lambda - lambda_prev) < epsilon) {
          break
        }
        lambda_prev <- lambda
      }
      
      # Stocker la valeur propre et le vecteur propre
      eigenvalues[k] <- lambda
      eigenvectors[, k] <- Y
      
      # Afficher les résultats de l'itération
      eigenvector_str <- paste(round(Y, 4), collapse = ", ")
      results <- rbind(results, data.frame(Iteration = k, Lambda = round(lambda, 4), Eigenvector = eigenvector_str))
      
      # Déflation : Calculer la nouvelle matrice A
      if (k < n) {
        v <- eigen(t(A))$vectors[, 1]  # Vecteur propre de A^t associé à lambda_max
        A <- A - lambda * (Y %*% t(v)) / as.numeric(t(v) %*% Y)
      }
    }
    
    # Afficher les résultats de la méthode de déflation
    output$results <- renderTable({
      results
    }, rownames = FALSE)
    
    # Afficher les valeurs propres et les vecteurs propres
    output$eigen <- renderText({
      paste("Valeurs propres :", paste(round(eigenvalues, 4), collapse = ", "), "\n",
            "Vecteurs propres :\n", paste(apply(eigenvectors, 2, function(x) paste(round(x, 4), collapse = ", ")), collapse = "\n"))
    })
    
    # Analyser la stabilité du système
    stability <- if (all(abs(eigenvalues) < 1)) {
      "Le système est stable (toutes les valeurs propres ont un module inférieur à 1)."
    } else {
      "Le système est instable (au moins une valeur propre a un module supérieur ou égal à 1)."
    }
    
    # Afficher l'analyse de stabilité
    output$stability <- renderText({
      stability
    })
  })
}

# Lancer l'application Shiny
shinyApp(ui = ui, server = server)