library(shiny)

elimination_de_gauss_pivot_total <- function(A, b) {
  n <- nrow(A)
  nb_operations <- (2 * n^3) / 3
  
  for (i in 1:(n - 1)) {
    # Recherche du plus grand pivot (en valeur absolue) dans la sous-matrice A[i:n, i:n]
    submatrix <- A[i:n, i:n]
    max_value <- max(abs(submatrix))
    max_position <- which(abs(submatrix) == max_value, arr.ind = TRUE)[1, ]
    
    # Si le plus grand pivot n'est pas A[i, i], on échange les lignes et les colonnes correspondantes
    if (max_position[1] != 1) {
      A[c(i, i + max_position[1] - 1), ] <- A[c(i + max_position[1] - 1, i), ]
      b[c(i, i + max_position[1] - 1)] <- b[c(i + max_position[1] - 1, i)]
    }
    if (max_position[2] != 1) {
      A[, c(i, i + max_position[2] - 1)] <- A[, c(i + max_position[2] - 1, i)]
    }
    
    # Procédure d'élimination (réduction)
    for (j in (i + 1):n) {
      div <- A[j, i] / A[i, i]
      A[j, ] <- A[j, ] - div * A[i, ]
      b[j] <- b[j] - div * b[i]
    }
  }
  
  x <- numeric(n)
  x[n] <- b[n] / A[n, n]
  for (i in (n - 1):1) {
    x[i] <- (b[i] - sum(A[i, (i + 1):n] * x[(i + 1):n])) / A[i, i]
  }
  
  return(list(solution = x, operations = nb_operations))
}

ui <- fluidPage(
  titlePanel("Méthode de Gauss avec pivot total"),
  
  sidebarLayout(
    sidebarPanel(
      textAreaInput("matrice", "Entrez la matrice A (lignes séparées par des retours à la ligne)", 
                    value = "4 -1 0\n-1 5 -2\n0 -2 6", rows = 6),
      textAreaInput("vecteur", "Entrez le vecteur b (valeurs séparées par des retours à la ligne)", 
                    value = "120\n100\n150", rows = 3),
      actionButton("calculer", "Calculer la solution")
    ),
    
    mainPanel(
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
      return()
    }
    
    if (nrow(A) != length(b) || ncol(A) != length(b)) {
      output$solution <- renderText("Erreur : La taille de la matrice A et du vecteur b ne correspondent pas.")
      output$operations <- renderText("Nombre d'opérations : /")
      output$temps <- renderText("Temps d'exécution : /")
      return()
    }
    
    start_time <- Sys.time() 
    
    result <- tryCatch({
      elimination_de_gauss_pivot_total(A, b)
    }, error = function(e) list(error = e$message))
    
    end_time <- Sys.time()  
    
    exec_time_seconds <- as.numeric(difftime(end_time, start_time, units = "secs"))
    
    if (!is.null(result$error)) {
      output$solution <- renderText(paste("Erreur :", result$error))
      output$operations <- renderText("Nombre d'opérations : /")
      output$temps <- renderText("Temps d'exécution : /")
    } else {
      if (any(is.nan(result$solution)) || any(is.infinite(result$solution))) {
        output$solution <- renderText({
          "Pivot nul détecté. La méthode du pivot total ne peut pas être appliquée."
        })
        output$operations <- renderText("Nombre d'opérations : /")
        output$temps <- renderText("Temps d'exécution : /")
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
      }
    }
  })
}

shinyApp(ui = ui, server = server)
