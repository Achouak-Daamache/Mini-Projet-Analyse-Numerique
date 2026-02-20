# simpson_simple_shiny.R
library(shiny)
library(ggplot2)

# Fonction à intégrer
density_function <- function(t) {
  return(100 * sin(0.1 * t) + 200)
}

# Méthode de Simpson (simple)
simpson_simple <- function(f, a, b) {
  return((b - a) * (f(a) + 4 * f((a + b) / 2) + f(b)) / 6)
}

# Interface utilisateur
ui <- fluidPage(
  titlePanel("Méthode de Simpson Simple - Analyse de Trafic"),
  
  sidebarLayout(
    sidebarPanel(
      numericInput("a", "Début de l'intervalle (a):", value = 0, min = 0),
      numericInput("b", "Fin de l'intervalle (b):", value = 20, min = 1),
      sliderInput("n_points", "Points de visualisation:", min = 10, max = 500, value = 100),
      actionButton("calculate", "Calculer"),
      hr(),
      downloadButton("download_plot", "Télécharger le graphique"),
      downloadButton("download_data", "Télécharger les résultats")
    ),
    
    mainPanel(
      plotOutput("plot"),
      h4("Résultats de l'intégration:"),
      verbatimTextOutput("results"),
      h4("Paramètres utilisés:"),
      tableOutput("params_table")
    )
  )
)

# Logique serveur
server <- function(input, output) {
  
  # Calcul réactif
  results <- eventReactive(input$calculate, {
    a <- input$a
    b <- input$b
    
    # Calcul numérique
    approx <- simpson_simple(density_function, a, b)
    
    # Calcul exact
    exact <- 100 * (-10) * (cos(0.1 * b) - cos(0.1 * a)) + 200 * (b - a)
    error <- abs(exact - approx)
    
    list(
      approx = approx,
      exact = exact,
      error = error,
      params = data.frame(a = a, b = b, n_points = input$n_points)
    )
  })
  
  # Affichage des résultats
  output$results <- renderPrint({
    res <- results()
    cat("Valeur approximative:", round(res$approx, 4), "\n")
    cat("Valeur exacte:", round(res$exact, 4), "\n")
    cat("Erreur absolue:", round(res$error, 4), "\n")
  })
  
  # Tableau des paramètres
  output$params_table <- renderTable({
    results()$params
  })
  
  # Visualisation
  output$plot <- renderPlot({
    req(results())
    df <- data.frame(
      t = seq(input$a, input$b, length.out = input$n_points),
      density = density_function(seq(input$a, input$b, length.out = input$n_points))
    )
    
    ggplot(df, aes(x = t, y = density)) +
      geom_line(color = "blue", linewidth = 1) +
      geom_area(fill = "lightpink", alpha = 0.5) +
      labs(title = "Densité de Trafic avec Méthode de Simpson",
           x = "Temps (secondes)",
           y = "Densité (véhicules/km)") +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5, face = "bold"))
  })
  
  # Téléchargement du graphique
  output$download_plot <- downloadHandler(
    filename = function() {
      paste("simpson-plot-", Sys.Date(), ".png", sep = "")
    },
    content = function(file) {
      ggsave(file, plot = output$plot(), device = "png", width = 10, height = 6)
    }
  )
  
  # Téléchargement des données
  output$download_data <- downloadHandler(
    filename = function() {
      paste("simpson-data-", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      res <- results()
      data <- data.frame(
        Paramètre = c("a", "b", "Approximation", "Exact", "Erreur"),
        Valeur = c(res$params$a, res$params$b, res$approx, res$exact, res$error)
      )
      write.csv2(data, file, row.names = FALSE)
    }
  )
}

# Lancer l'application
shinyApp(ui = ui, server = server)