library(shiny)

elimination_de_gauss_pivot <- function(A, b) {
  n <- nrow(A)
  nb_operations <- (2 * n^3) / 3
  
  for (i in 1:(n - 1)) {
    pivot_row <- which.max(abs(A[i:n, i])) + (i - 1)
    
    if (A[pivot_row, i] == 0) {
      return(list(error = "Pivot nul détecté. La méthode ne peut pas être appliquée."))
    }
    
    if (pivot_row != i) {
      A[c(i, pivot_row), ] <- A[c(pivot_row, i), ]
      b[c(i, pivot_row)] <- b[c(pivot_row, i)]
    }
    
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
  titlePanel("Méthode de Gauss avec pivot partiel"),
  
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
      as.numeric(unlist(strsplit(b_text, "\n")))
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
      elimination_de_gauss_pivot(A, b)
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
          "Pivot nul détecté. La méthode ne peut pas être appliquée."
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