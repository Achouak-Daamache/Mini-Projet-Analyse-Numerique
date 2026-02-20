library(shiny)

is_symmetric <- function(A) {
  return(all(A == t(A)))
}
is_positive_definite <- function(A) {
  eigenvalues <- eigen(A)$values
  return(all(eigenvalues > 0))
}


is_symmetric_and_positive_definite <- function(A) {
  return(is_symmetric(A) && is_positive_definite(A))
}

is_symmetric_and_positive_definite <- function(A) {
  return(is_symmetric(A) && is_positive_definite(A))
}

decomposition_Cholesky <- function(A, b) {
  n <- nrow(A)
  if (!is_symmetric_and_positive_definite(A)) {
    stop("La matrice n'est pas symétrique et définie positive.")
  }
  
  R <- matrix(0, n, n) 
  nb_operations <- (1 / 3) * n^3  
  
  for (i in 1:n) {
    for (j in 1:i) {
      if (i == j) {
        R[i, i] <- sqrt(A[i, i] - sum(R[i, 1:(i-1)]^2))  
      } else {
        R[i, j] <- (A[i, j] - sum(R[i, 1:(j-1)] * R[j, 1:(j-1)])) / R[j, j]  
      }
    }
  }
  
  y <- solve(R)%*%b
  x <- solve(t(R))%*%y
  
  return(list(R = R, solution = x, operations = nb_operations))  
}

ui <- fluidPage(
  titlePanel("Méthode de Décomposition Cholesky"),
  
  sidebarLayout(
    sidebarPanel(
      textAreaInput("matrice", "Entrez la matrice A (lignes séparées par des retours à la ligne)", 
                    value = "4 -1 0\n-1 4 -1\n0 -1 4", rows = 6),
      textAreaInput("vecteur", "Entrez le vecteur b (valeurs séparées par des retours à la ligne)", 
                    value = "1\n2\n3", rows = 3),
      actionButton("calculer", "Calculer la solution")
    ),
    
    mainPanel(
      verbatimTextOutput("R_matrix"), 
      verbatimTextOutput("solution"),
      verbatimTextOutput("operations"),
      verbatimTextOutput("temps")
    )
  )
)

server <- function(input, output) {
  observeEvent(input$calculer, {
    A_text <- input$matrice
    b_text <- input$vecteur
    
    A <- tryCatch({
      as.matrix(read.table(text = A_text, header = FALSE))
    }, error = function(e) NULL)
    
    b <- tryCatch({
      as.numeric(unlist(strsplit(b_text, "\n")) )
    }, error = function(e) NULL)
    
    if (is.null(A) || is.null(b)) {
      output$solution <- renderText("Erreur : Veuillez entrer des valeurs valides pour la matrice A et le vecteur b.")
      output$operations <- renderText("Nombre d'opérations : /")
      output$temps <- renderText("Temps d'exécution : /")
      output$R_matrix <- renderText("Matrice R : /") 
      return()
    }
    
    if (nrow(A) != length(b) || ncol(A) != length(b)) {
      output$solution <- renderText("Erreur : La taille de la matrice A et du vecteur b ne correspondent pas.")
      output$operations <- renderText("Nombre d'opérations : /")
      output$temps <- renderText("Temps d'exécution : /")
      output$R_matrix <- renderText("Matrice R : /")  
      return()
    }
    
    start_time <- Sys.time() 
    
    result <- tryCatch({
      decomposition_Cholesky(A, b)
    }, error = function(e) list(error = e$message))
    
    end_time <- Sys.time()  
    
    exec_time_seconds <- as.numeric(difftime(end_time, start_time, units = "secs"))
    
    if (!is.null(result$error)) {
      output$solution <- renderText(paste("Erreur :", result$error))
      output$operations <- renderText("Nombre d'opérations : /")
      output$temps <- renderText("Temps d'exécution : /")
      output$R_matrix <- renderText("Matrice R : /")  
    } else {
      output$solution <- renderText({
        paste("Solution :\n", paste(round(result$solution, 6), collapse = "\n"))
      })
      output$operations <- renderText({
        paste("Nombre d'opérations :", round(result$operations))
      })
      output$temps <- renderText({
        paste("Temps d'exécution :", round(exec_time_seconds, 6), "secondes")
      })
      
      output$R_matrix <- renderText({
        paste("Matrice R :\n", paste(apply(result$R, 1, function(x) paste(round(x, 6), collapse = " ")), collapse = "\n"))
      })
    }
  })
}

shinyApp(ui = ui, server = server)
