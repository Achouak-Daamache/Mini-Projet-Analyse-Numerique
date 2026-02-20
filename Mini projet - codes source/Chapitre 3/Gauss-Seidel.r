library(shiny)

gauss_seidel_prepare <- function(A, b) {
  L <- -lower.tri(A, diag = TRUE) * A
  U <- -upper.tri(A) * A
  D_L_inv <- solve(-L)
  BG <- D_L_inv %*% U
  cG <- D_L_inv %*% b
  return(list(BG = BG, cG = cG, D_L_inv = D_L_inv))
}

gauss_seidel_solve <- function(BG, cG, eps = 1e-6, max_iter = 100) {
  x <- rep(0, length(cG))
  iter <- 0
  start_time <- Sys.time()
  while (iter < max_iter) {
    x_new <- BG %*% x + cG
    if (max(abs(x_new - x)) < eps) {
      exec_time <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
      return(list(solution = x_new, exec_time = exec_time))
    }
    x <- x_new
    iter <- iter + 1
  }

  exec_time <- as.numeric(difftime(Sys.time(), start_time, units = "secs"))
  warning("La méthode de Gauss-Seidel n'a pas convergé.")
  return(list(solution = x, exec_time = exec_time))
}

ui <- fluidPage(
  titlePanel("Méthode de Gauss-Seidel pour la Résolution des Systèmes Linéaires"),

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
      verbatimTextOutput("BG_matrix"),
      verbatimTextOutput("cG_vector"),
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
      output$BG_matrix <- renderText("")
      output$cG_vector <- renderText("")
      output$message <- renderText("")
      return()
    }

    if (nrow(A) != length(b) || ncol(A) != nrow(A)) {
      output$solution <- renderText("Erreur : La taille de la matrice A et du vecteur b ne correspondent pas.")
      output$execution_time <- renderText("")
      output$BG_matrix <- renderText("")
      output$cG_vector <- renderText("")
      output$message <- renderText("")
      return()
    }

    result_prepare <- tryCatch({
      gauss_seidel_prepare(A, b)
    }, error = function(e) list(error = e$message))

    if (!is.null(result_prepare$error)) {
      output$solution <- renderText(paste("Erreur :", result_prepare$error))
      output$execution_time <- renderText("")
      output$BG_matrix <- renderText("")
      output$cG_vector <- renderText("")
      output$message <- renderText("")
      return()
    }

    BG <- result_prepare$BG
    cG <- result_prepare$cG

    result_solve <- tryCatch({
      gauss_seidel_solve(BG, cG, eps = input$epsilon, max_iter = input$max_iter)
    }, error = function(e) list(solution = NULL, exec_time = NULL, error = e$message))

    if (!is.null(result_solve$error)) {
      output$solution <- renderText(paste("Erreur :", result_solve$error))
      output$execution_time <- renderText("")
      output$BG_matrix <- renderText("")
      output$cG_vector <- renderText("")
      output$message <- renderText("")
    } else {
      output$message <- renderText({
        "La méthode a convergé avec succès."
      })
      output$BG_matrix <- renderText({
        paste("Matrice B_G :\n", paste(apply(BG, 1, function(x) paste(round(x, 6), collapse = " ")), collapse = "\n"))
      })
      output$cG_vector <- renderText({
        paste("Vecteur c_G :\n", paste(round(cG, 6), collapse = "\n"))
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
