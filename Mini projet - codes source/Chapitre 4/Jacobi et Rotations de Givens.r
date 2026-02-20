# Charger la bibliothèque Shiny
library(shiny)

# Définir la fonction jacobi_method
jacobi_method <- function(A, tol = 1e-6, max_iter = 1000) {
  n <- nrow(A)
  D <- A  # Copie de la matrice A
  V <- diag(n)  # Matrice de transformation initialisée à l'identité
  iterations <- 0  # Compteur d'itérations
  steps <- list()  # Pour stocker les matrices T et D à chaque étape
  
  for (iter in 1:max_iter) {
    iterations <- iter
    # Trouver l'élément hors diagonale maximal
    off_diag <- D - diag(diag(D))  # Supprimer la diagonale
    max_off_diag <- max(abs(off_diag))  # Trouver le maximum hors diagonale
    
    # Condition d'arrêt : si tous les éléments hors diagonale sont suffisamment petits
    if (max_off_diag < tol) {
      break
    }
    
    # Trouver les indices (p, q) de l'élément maximal hors diagonale
    indices <- which(abs(off_diag) == max_off_diag, arr.ind = TRUE)
    p <- indices[1, 1]
    q <- indices[1, 2]
    
    # Calculer l'angle de rotation theta
    if (D[p, p] == D[q, q]) {
      theta <- pi / 4  # Si les éléments diagonaux sont égaux, theta = pi/4
    } else {
      theta <- 0.5 * atan(2 * D[p, q] / (D[p, p] - D[q, q]))
    }
    
    # Construire la matrice de rotation P
    P <- diag(n)
    P[p, p] <- cos(theta)
    P[q, q] <- cos(theta)
    P[p, q] <- sin(theta)
    P[q, p] <- -sin(theta)
    
    # Appliquer la rotation : D = P^T * D * P
    D_new <- t(P) %*% D %*% P
    
    # Stocker les matrices T et D pour cette étape
    steps[[iter]] <- list(
      T_matrix = P,
      D_matrix = D_new
    )
    
    # Mettre à jour la matrice D
    D <- D_new
    # Mettre à jour la matrice de transformation V = V * P
    V <- V %*% P
  }
  
  # Les valeurs propres sont les éléments diagonaux de D
  eigenvalues <- diag(D)
  # Les vecteurs propres sont les colonnes de V
  eigenvectors <- V
  
  return(list(eigenvalues = eigenvalues, eigenvectors = eigenvectors, iterations = iterations, steps = steps))
}

# Définir l'interface utilisateur (UI)
ui <- fluidPage(
  titlePanel("Analyse de stabilité d'un système dynamique avec affichage des étapes"),
  
  sidebarLayout(
    sidebarPanel(
      h4("Entrez la taille de la matrice A (n x n) :"),
      numericInput("size", "Taille de la matrice (n)", value = 2, min = 2, max = 10),
      uiOutput("matrix_inputs"),  # Interface dynamique pour entrer les valeurs de la matrice
      actionButton("calculate", "Calculer")
    ),
    
    mainPanel(
      h3("Résultats :"),
      verbatimTextOutput("eigenvalues"),
      verbatimTextOutput("stability"),
      verbatimTextOutput("iterations"),
      h3("Détails des étapes :"),
      uiOutput("step_details")  # Affichage des matrices T et D à chaque étape
    )
  )
)

# Définir le serveur
server <- function(input, output, session) {
  # Générer dynamiquement les champs pour entrer les valeurs de la matrice
  output$matrix_inputs <- renderUI({
    n <- input$size
    matrix_inputs <- lapply(1:n, function(i) {
      lapply(1:n, function(j) {
        numericInput(paste0("a", i, j), paste0("A[", i, ",", j, "]"), value = 0)
      })
    })
    do.call(tagList, unlist(matrix_inputs, recursive = FALSE))
  })
  
  # Fonction pour analyser la stabilité du système
  analyze_stability <- function(A) {
    # Rendre la matrice symétrique si elle ne l'est pas
    A_sym <- (A + t(A)) / 2
    
    # Calculer les valeurs propres avec la méthode de Jacobi
    result <- jacobi_method(A_sym)
    eigenvalues <- result$eigenvalues
    iterations <- result$iterations
    steps <- result$steps
    
    # Vérifier la stabilité
    if (all(abs(eigenvalues) < 1)) {
      stability <- "Le système est stable (toutes les valeurs propres ont un module < 1)."
    } else {
      stability <- "Le système est instable (au moins une valeur propre a un module >= 1)."
    }
    
    return(list(eigenvalues = eigenvalues, stability = stability, iterations = iterations, steps = steps))
  }
  
  # Observer l'événement du bouton "Calculer"
  observeEvent(input$calculate, {
    # Récupérer la taille de la matrice
    n <- input$size
    
    # Construire la matrice A à partir des entrées utilisateur
    A <- matrix(0, nrow = n, ncol = n)
    for (i in 1:n) {
      for (j in 1:n) {
        A[i, j] <- input[[paste0("a", i, j)]]
      }
    }
    
    # Analyser la stabilité
    result <- analyze_stability(A)
    
    # Afficher les résultats
    output$eigenvalues <- renderPrint({
      cat("Valeurs propres :\n")
      print(result$eigenvalues)
    })
    
    output$stability <- renderPrint({
      cat("Analyse de stabilité :\n")
      print(result$stability)
    })
    
    output$iterations <- renderPrint({
      cat("Nombre d'itérations :\n")
      print(result$iterations)
    })
    
    # Afficher les détails des étapes
    output$step_details <- renderUI({
      steps <- result$steps
      lapply(1:length(steps), function(i) {
        step <- steps[[i]]
        tagList(
          h4(paste("Étape", i, ":")),
          h5("Matrice de rotation T :"),
          pre(paste(capture.output(print(step$T_matrix)), collapse = "\n")),
          h5("Matrice résultante D :"),
          pre(paste(capture.output(print(step$D_matrix)), collapse = "\n")),
          hr()
        )
      })
    })
  })
}

# Lancer l'application Shiny
shinyApp(ui = ui, server = server)