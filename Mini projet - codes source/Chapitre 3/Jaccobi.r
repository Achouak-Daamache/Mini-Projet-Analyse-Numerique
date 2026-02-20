library(shiny)

jacobi_prepare <- function(A, b) {
  E <- -lower.tri(A) * A
  F <- -upper.tri(A) * A
  D_full <- diag(diag(A))
  D_inv <- solve(D_full)
  BJ <- D_inv %*% (E + F)
  cJ <- D_inv %*% b
  return(list(BJ = BJ, cJ = cJ, D_inv = D_inv))
}

jacobi_solve <- function(BJ, cJ, eps = 1e-6, max_iter = 100) {
  x0 <- rep(0, length(cJ))
  x <- x0
  iter <- 0
  start_time <- Sys.time() 
  while (iter < max_iter) {
    x_new <- BJ %*% x + cJ
    if (max(abs(x_new - x)) < eps) {
      exec_time <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
      return(list(solution = x_new, exec_time = exec_time))
    }
    x <- x_new
    iter <- iter + 1
  }
  
  exec_time <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
  warning("La méthode de Jacobi n'a pas convergé.")
  return(list(solution = x, exec_time = exec_time))
}

ui <- fluidPage(
  titlePanel("Méthode de Jacobi pour la Résolution des Systèmes Linéaires"),
  
  sidebarLayout(
    sidebarPanel(
      textAreaInput("matrice", "Entrez la matrice A (lignes séparées par des retours à la ligne)", 
                    value = "10 1 -1 3\n2 8 1 -1\n3 2 8 -1\n1 4 2 10", rows = 6),
      textAreaInput("vecteur", "Entrez le vecteur b (valeurs séparées par des retours à la ligne)", 
                    value = "10\n11\n12\n13", rows = 3),
      numericInput("epsilon", "epsilon", value = 1e-4, step = 1e-5),
      numericInput("max_iter", "Nombre maximal d'itérations", value = 100, min = 1),
      actionButton("calculer", "Calculer la solution")
    ),
    
    mainPanel(
  verbatimTextOutput("message"),
  verbatimTextOutput("BJ_matrix"),
  verbatimTextOutput("cJ_vector"),
  verbatimTextOutput("execution_time"),
  verbatimTextOutput("solution")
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
      as.numeric(unlist(strsplit(b_text, "\n")))
    }, error = function(e) NULL)
    
    if (is.null(A) || is.null(b)) {
      output$solution <- renderText("Erreur : Veuillez entrer des valeurs valides pour la matrice A et le vecteur b.")
      output$execution_time <- renderText("")
      output$BJ_matrix <- renderText("")
      output$cJ_vector <- renderText("")
      output$message <- renderText("")
      return()
    }
    
    if (nrow(A) != length(b) || ncol(A) != nrow(A)) {
      output$solution <- renderText("Erreur : La taille de la matrice A et du vecteur b ne correspondent pas.")
      output$execution_time <- renderText("")
      output$BJ_matrix <- renderText("")
      output$cJ_vector <- renderText("")
      output$message <- renderText("")
      return()
    }
    
    result_prepare <- tryCatch({
      jacobi_prepare(A, b)
    }, error = function(e) list(error = e$message))
    
    if (!is.null(result_prepare$error)) {
      output$solution <- renderText(paste("Erreur :", result_prepare$error))
      output$execution_time <- renderText("")
      output$BJ_matrix <- renderText("")
      output$cJ_vector <- renderText("")
      output$message <- renderText("")
      return()
    }
    
    BJ <- result_prepare$BJ
    cJ <- result_prepare$cJ
    
    result_solve <- tryCatch({
      jacobi_solve(BJ, cJ, eps = input$epsilon, max_iter = input$max_iter)
    }, error = function(e) list(solution = NULL, exec_time = NULL, error = e$message))
    
    if (!is.null(result_solve$error)) {
      output$solution <- renderText(paste("Erreur :", result_solve$error))
      output$execution_time <- renderText("")
      output$BJ_matrix <- renderText("")
      output$cJ_vector <- renderText("")
      output$message <- renderText("")
    } else {
      output$message <- renderText({
          "La méthode a convergé avec succès."
      })
      output$BJ_matrix <- renderText({
        paste("Matrice B_J :\n", paste(apply(BJ, 1, function(x) paste(round(x, 6), collapse = " ")), collapse = "\n"))
      })
      output$cJ_vector <- renderText({
        paste("Vecteur c_J :\n", paste(round(cJ, 6), collapse = "\n"))
      })
      output$solution <- renderText({
        paste("Solution :\n", paste(round(result_solve$solution, 6), collapse = "\n"))
      })
      output$execution_time <- renderText({
        paste("Temps d'exécution :", round(result_solve$exec_time, 6), "secondes")
      })
    }
  })
}

shinyApp(ui = ui, server = server)
