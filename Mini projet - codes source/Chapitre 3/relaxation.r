library(shiny)

relaxation_prepare <- function(A, b, omega) {
  L <- -lower.tri(A, diag = FALSE) * A
  U <- -upper.tri(A, diag = FALSE) * A
  D <- diag(diag(A))
  inv_D_omega_L <- solve((1 / omega) * D - L)
  BR <- inv_D_omega_L %*% (U - (1 - 1 / omega) * D)
  return(list(BR = BR, inv_D_omega_L = inv_D_omega_L))
}

relaxation_solve <- function(BR, b, inv_D_omega_L, eps = 1e-6, max_iter = 100) {
  x <- rep(0, length(b))
  iter <- 0
  start_time <- Sys.time()
  while (iter < max_iter) {
    x_new <- BR %*% x + inv_D_omega_L %*% b
    if (max(abs(x_new - x)) < eps) {
      exec_time <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
      return(list(solution = x_new, exec_time = exec_time, converged = TRUE, iterations = iter + 1))
    }
    x <- x_new
    iter <- iter + 1
  }

  exec_time <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
  warning("La méthode de relaxation n'a pas convergé.")
  return(list(solution = x, exec_time = exec_time, converged = FALSE, iterations = max_iter))
}

ui <- fluidPage(
  titlePanel("Méthode de Relaxation pour la Résolution des Systèmes Linéaires"),
  
  sidebarLayout(
    sidebarPanel(
      textAreaInput("matrice", "Entrez la matrice A (lignes séparées par des retours à la ligne)", 
                    value = "10 1 -1 3\n2 8 1 -1\n3 2 8 -1\n1 4 2 10", rows = 6),
      textAreaInput("vecteur", "Entrez le vecteur b (valeurs séparées par des retours à la ligne)", 
                    value = "10\n11\n12\n13", rows = 3),
      numericInput("omega", "Paramètre de relaxation (omega)", value = 1.25, step = 0.01),
      numericInput("epsilon", "epsilon", value = 1e-4, step = 1e-5),
      numericInput("max_iter", "Nombre maximal d'itérations", value = 100, min = 1),
      actionButton("calculer", "Calculer la solution")
    ),
    
    mainPanel(
      verbatimTextOutput("message"),
      verbatimTextOutput("BR_matrix"),
      verbatimTextOutput("solution"),
      verbatimTextOutput("execution_time")
    )
  )
)

server <- function(input, output) {
  observeEvent(input$calculer, {
    A_text <- input$matrice
    b_text <- input$vecteur
    omega <- input$omega
    
    A <- tryCatch({
      as.matrix(read.table(text = A_text, header = FALSE))
    }, error = function(e) NULL)
    
    b <- tryCatch({
      as.numeric(unlist(strsplit(b_text, "\n")))
    }, error = function(e) NULL)
    
    if (is.null(A) || is.null(b)) {
      output$solution <- renderText("Erreur : Veuillez entrer des valeurs valides pour la matrice A et le vecteur b.")
      output$execution_time <- renderText("")
      output$BR_matrix <- renderText("")
      output$message <- renderText("")
      return()
    }
    
    if (nrow(A) != length(b) || ncol(A) != nrow(A)) {
      output$solution <- renderText("Erreur : La taille de la matrice A et du vecteur b ne correspondent pas.")
      output$execution_time <- renderText("")
      output$BR_matrix <- renderText("")
      output$message <- renderText("")
      return()
    }
    
    result_prepare <- tryCatch({
      relaxation_prepare(A, b, omega)
    }, error = function(e) list(error = e$message))
    
    if (!is.null(result_prepare$error)) {
      output$solution <- renderText(paste("Erreur :", result_prepare$error))
      output$execution_time <- renderText("")
      output$BR_matrix <- renderText("")
      output$message <- renderText("")
      return()
    }
    
    BR <- result_prepare$BR
    inv_D_omega_L <- result_prepare$inv_D_omega_L
    
    result_solve <- tryCatch({
      relaxation_solve(BR, b, inv_D_omega_L, eps = input$epsilon, max_iter = input$max_iter)
    }, error = function(e) list(solution = NULL, exec_time = NULL, error = e$message))
    
    if (!is.null(result_solve$error)) {
      output$solution <- renderText(paste("Erreur :", result_solve$error))
      output$execution_time <- renderText("")
      output$BR_matrix <- renderText("")
      output$message <- renderText("")
    } else if (!result_solve$converged) {
      output$message <- renderText("La méthode de relaxation n'a pas convergé.")
      output$BR_matrix <- renderText("")
      output$solution <- renderText({
        paste("Solution approchée (non convergée) :\n", paste(round(result_solve$solution, 6), collapse = "\n"))
      })
      output$execution_time <- renderText({
        paste("Temps d'exécution :", round(result_solve$exec_time, 6), "secondes")
      })
    } else {
      output$message <- renderText("La méthode a convergé avec succès.")
      output$BR_matrix <- renderText({
        paste("Matrice B_R :\n", paste(apply(BR, 1, function(x) paste(round(x, 6), collapse = " ")), collapse = "\n"))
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
