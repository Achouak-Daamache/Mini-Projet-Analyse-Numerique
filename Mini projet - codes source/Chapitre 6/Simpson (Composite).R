# simpson_composite_shiny.R
library(shiny)
library(ggplot2)
library(dplyr)

# Fonction à intégrer
density_function <- function(t) {
  return(100 * sin(0.1 * t) + 200)
}

# Méthode de Simpson composite
simpson_composite <- function(f, a, b, n) {
  validate(need(n %% 2 == 0, "n doit être pair!"))
  h <- (b - a) / n
  sum <- f(a) + f(b)
  for (i in 1:(n/2)) {
    sum <- sum + 4 * f(a + (2*i - 1)*h)
  }
  for (i in 1:(n/2 - 1)) {
    sum <- sum + 2 * f(a + 2*i*h)
  }
  return(h * sum / 3)
}

# Interface utilisateur
ui <- fluidPage(
  titlePanel("Optimisation du Trafic avec Simpson Composite"),
  
  sidebarLayout(
    sidebarPanel(
      sliderInput("a", "Début intervalle (a):", 0, 20, 0),
      sliderInput("b", "Fin intervalle (b):", 20, 40, 20),
      numericInput("n", "Subdivisions (n pair):", 100, min = 2, step = 2),
      actionButton("go", "Calculer", class = "btn-primary"),
      hr(),
      downloadButton("dl_plot", "Télécharger le graphe"),
      downloadButton("dl_data", "Télécharger les résultats")
    ),
    
    mainPanel(
      plotOutput("density_plot", height = "400px"),
      h4("Résultats numériques:"),
      verbatimTextOutput("results"),
      h4("Paramètres utilisés:"),
      tableOutput("params")
    )
  )
)

# Logique serveur
server <- function(input, output) {
  
  res <- eventReactive(input$go, {
    req(input$n %% 2 == 0)
    
    # Calculs
    approx <- simpson_composite(density_function, input$a, input$b, input$n)
    exact <- 100 * (-10)*(cos(0.1*input$b) - cos(0.1*input$a)) + 200*(input$b - input$a)
    error <- abs(exact - approx)
    
    list(
      approx = approx,
      exact = exact,
      error = error,
      params = data.frame(
        Paramètre = c("a", "b", "n"),
        Valeur = c(input$a, input$b, input$n)
      )
    )
  })
  
  # Visualisation
  output$density_plot <- renderPlot({
    df <- data.frame(
      t = seq(input$a, input$b, length.out = input$n),
      density = density_function(seq(input$a, input$b, length.out = input$n))
    )
    
    ggplot(df, aes(x = t, y = density)) +
      geom_area(fill = "lightpink", alpha = 0.5) +
      geom_line(color = "blue", linewidth = 1) +
      labs(title = "Densité de Trafic Temporelle",
           x = "Temps (secondes)",
           y = "Véhicules/km") +
      theme_minimal() +
      theme(plot.title = element_text(hjust = 0.5, face = "bold"))
  })
  
  # Affichage des résultats
  output$results <- renderPrint({
    cat("Intégrale approximée: ", round(res()$approx, 4), "\n")
    cat("Valeur exacte:        ", round(res()$exact, 4), "\n")
    cat("Erreur absolue:       ", round(res()$error, 6), "\n")
  })
  
  # Tableau des paramètres
  output$params <- renderTable({
    res()$params
  }, striped = TRUE)
  
  # Téléchargements
  output$dl_plot <- downloadHandler(
    filename = function() {
      paste("simpson-composite-", Sys.Date(), ".png", sep = "")
    },
    content = function(file) {
      ggsave(file, plot = output$density_plot(), device = "png", width = 10, height = 6)
    }
  )
  
  output$dl_data <- downloadHandler(
    filename = function() {
      paste("donnees-trafic-", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv2(
        data.frame(
          Méthode = "Simpson Composite",
          res()$params,
          Approximation = res()$approx,
          Erreur = res()$error
        ), 
        file, 
        row.names = FALSE
      )
    }
  )
}

# Lancer l'application
shinyApp(ui, server)