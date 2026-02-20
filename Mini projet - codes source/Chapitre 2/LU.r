library(shiny)

decomposition_LU <- function(A, b) {
  n <- nrow(A)
  L <- diag(n)
  U <- matrix(0, n, n)
  nb_operations <- (2 * n^3) / 3
    
  for (i in 1:(n - 1)) {
    if (A[i, i] == 0) {
      stop("Le pivot est nul. La méthode A=LU ne peut pas être appliquée.")
    }
    for (j in (i + 1):n) {
      div <- A[j, i] / A[i, i]
      L[j, i] <- div 
      A[j, ] <- A[j, ] - div * A[i, ]
      b[j] <- b[j] - div * b[i]
    }
  }
  U <- A
  Y <- solve(L, b)
  X <- solve(U, Y)
  
  return(list(L = L, U = U, solution = X, operations = nb_operations))
}

ui <- fluidPage(
  titlePanel("Méthode de Décomposition LU"),
  
  sidebarLayout(
    sidebarPanel(
      textAreaInput("matrice", "Entrez la matrice A (lignes séparées par des retours à la ligne)", 
                    value = "4 -1 0\n-1 5 -2\n0 -2 6", rows = 6),
      textAreaInput("vecteur", "Entrez le vecteur b (valeurs séparées par des retours à la ligne)", 
                    value = "120\n100\n150", rows = 3),
      actionButton("calculer", "Calculer la solution")
    ),
    
    mainPanel(
      verbatimTextOutput("L_matrix"),
      verbatimTextOutput("U_matrix"),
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
      output$L_matrix <- renderText("Matrice L : /")
      output$U_matrix <- renderText("Matrice U : /")
      return()
    }
    
    if (nrow(A) != length(b) || ncol(A) != length(b)) {
      output$solution <- renderText("Erreur : La taille de la matrice A et du vecteur b ne correspondent pas.")
      output$operations <- renderText("Nombre d'opérations : /")
      output$temps <- renderText("Temps d'exécution : /")
      output$L_matrix <- renderText("Matrice L : /")
      output$U_matrix <- renderText("Matrice U : /")
      return()
    }
    
    start_time <- Sys.time() 
    
    result <- tryCatch({
      decomposition_LU(A, b)
    }, error = function(e) list(error = e$message))
    
    end_time <- Sys.time()  
    
    exec_time_seconds <- as.numeric(difftime(end_time, start_time, units = "secs"))
    
    if (!is.null(result$error)) {
      output$solution <- renderText(paste("Erreur :", result$error))
      output$operations <- renderText("Nombre d'opérations : /")
      output$temps <- renderText("Temps d'exécution : /")
      output$L_matrix <- renderText("Matrice L : /")
      output$U_matrix <- renderText("Matrice U : /")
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
      
      output$L_matrix <- renderText({
        paste("Matrice L :\n", paste(apply(result$L, 1, function(x) paste(round(x, 6), collapse = " ")), collapse = "\n"))
      })
      
      output$U_matrix <- renderText({
        paste("Matrice U :\n", paste(apply(result$U, 1, function(x) paste(round(x, 6), collapse = " ")), collapse = "\n"))
      })
    }
  })
}

shinyApp(ui = ui, server = server)
