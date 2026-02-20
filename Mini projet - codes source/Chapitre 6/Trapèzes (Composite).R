# trapeze_composite_shiny.R
library(shiny)
library(ggplot2)
library(dplyr)

# Fonction à intégrer
density_function <- function(t) {
  return(100 * sin(0.1 * t) + 200)
}

# Méthode des trapèzes composite
trapeze_composite <- function(f, a, b, n) {
  h <- (b - a) / n
  sum <- (f(a) + f(b)) / 2
  for (i in 1:(n - 1)) {
    sum <- sum + f(a + i * h)
  }
  return(h * sum)
}

# Interface utilisateur
ui <- fluidPage(
  titlePanel("Intégration par Trapèzes Composite - Gestion du Trafic"),
  
  sidebarLayout(
    sidebarPanel(
      sliderInput("a", "Début de l'intervalle (a):", min = 0, max = 20, value = 0),
      sliderInput("b", "Fin de l'intervalle (b):", min = 1, max = 40, value = 20),
      sliderInput("n", "Nombre de subdivisions (n):", min = 10, max = 1000, value = 100),
      hr(),
      h4("Résultats:"),
      verbatimTextOutput("resultats"),
      br(),
      downloadButton("download_plot", "Télécharger le graphique"),
      downloadButton("download_data", "Télécharger les résultats")
    ),
    
    mainPanel(
      plotOutput("plot"),
      tableOutput("input_table")
    )
  )
)

# Logique serveur
server <- function(input, output) {
  
  # Calcul réactif
  resultat <- reactive({
    trapeze_composite(density_function, input$a, input$b, input$n)
  })
  
  erreur <- reactive({
    exact <- 1000 * (1 - cos(0.1 * input$b)) - 1000 * (1 - cos(0.1 * input$a)) + 200 * (input$b - input$a)
    abs(exact - resultat())
  })
  
  # Tableau des inputs
  output$input_table <- renderTable({
    data.frame(
      Paramètre = c("a", "b", "n"),
      Valeur = c(input$a, input$b, input$n)
    )
  }, caption = "Paramètres d'entrée", caption.placement = "top")
  
  # Affichage des résultats
  output$resultats <- renderPrint({
    cat("Valeur approximative:", round(resultat(), 4), "\n")
    cat("Erreur absolue:", round(erreur(), 4), "\n")
  })
  
  # Visualisation
  output$plot <- renderPlot({
    t <- seq(input$a, input$b, length.out = input$n)
    df <- data.frame(t = t, density = density_function(t))
    
    ggplot(df, aes(x = t, y = density)) +
      geom_line(color = "blue", linewidth = 1) +
      geom_area(fill = "lightgreen", alpha = 0.5) +
      labs(title = "Densité de véhicules avec Trapèzes Composite",
           x = "Temps (s)",
           y = "Densité (véhicules/km)") +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5, face = "bold"))
  })
  
  # Téléchargement du graphique
  output$download_plot <- downloadHandler(
    filename = function() {
      paste("plot-trafic-", Sys.Date(), ".png", sep = "")
    },
    content = function(file) {
      ggsave(file, plot = output$plot(), device = "png", width = 10, height = 6)
    }
  )
  
  # Téléchargement des données
  output$download_data <- downloadHandler(
    filename = function() {
      paste("resultats-trafic-", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      data <- data.frame(
        a = input$a,
        b = input$b,
        n = input$n,
        resultat = resultat(),
        erreur = erreur()
      )
      write.csv2(data, file, row.names = FALSE)
    }
  )
}

# Lancer l'application
shinyApp(ui = ui, server = server)