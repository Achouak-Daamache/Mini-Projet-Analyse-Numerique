library(shiny)
library(ggplot2)

resoudre_traffic <- function(methode, v, x0, x_final, rho0, N, p = NULL) {
  dx <- (x_final - x0) / N
  dt <- dx / v
  
  x <- seq(x0, x_final, length.out = N + 1)
  rho <- rho0 + 0.1 * sin(2 * pi * x / (x_final - x0))
  
  rho_suivant <- rho
  
  for (t in 1:N) {
    if (methode == "Euler Explicite") {
      rho_suivant <- rho - v * dt / dx * (rho - c(rho[-1], rho[1]))
    } else if (methode == "Taylor Ordre 2") {
      d_rho <- (c(rho[-1], rho[1]) - c(rho[N], rho[-N])) / (2 * dx)
      dd_rho <- (c(rho[-1], rho[1]) - 2 * rho + c(rho[N], rho[-N])) / (dx^2)
      rho_suivant <- rho - v * dt * d_rho + (v^2 * dt^2) / 2 * dd_rho
    } else if (methode == "Taylor Ordre p" && !is.null(p)) {
      derivees <- list()
      
      for (i in 1:p) {
        if (i == 1) {
          derivees[[i]] <- (c(rho[-1], rho[1]) - c(rho[N], rho[-N])) / (2 * dx)
        } else if (i == 2) {
          derivees[[i]] <- (c(rho[-1], rho[1]) - 2 * rho + c(rho[N], rho[-N])) / (dx^2) 
        } else {
          derivees[[i]] <- (c(rho[-1], rho[1]) - 2 * c(rho[-2], rho[2]) + c(rho[N], rho[-N])) / (dx^i)
        }
      }
      
      rho_suivant <- rho
      for (i in 1:p) {
        rho_suivant <- rho_suivant + (-v * dt)^i / factorial(i) * derivees[[i]]
      }
    } else if (methode == "Runge-Kutta Ordre 2") {
      k1 <- -v * (rho - c(rho[-1], rho[1])) / dx
      k2 <- -v * ((rho + dt / 2 * k1) - c(rho[-1], rho[1])) / dx
      rho_suivant <- rho + dt * k2
    } else if (methode == "Runge-Kutta Ordre 4") {
      k1 <- -v * (rho - c(rho[-1], rho[1])) / dx
      k2 <- -v * ((rho + dt / 2 * k1) - c(rho[-1], rho[1])) / dx
      k3 <- -v * ((rho + dt / 2 * k2) - c(rho[-1], rho[1])) / dx
      k4 <- -v * ((rho + dt * k3) - c(rho[-1], rho[1])) / dx
      rho_suivant <- rho + dt / 6 * (k1 + 2 * k2 + 2 * k3 + k4)
    }
    rho <- rho_suivant
  }
  
  data.frame(x = x, rho = rho)
}

calculer_erreur <- function(numerique, reference) {
  sqrt(mean((numerique - reference)^2))  
}

ui <- fluidPage(
  titlePanel("Densité de véhicules"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("methode", "Méthode numérique", 
                  choices = c("Euler Explicite", "Taylor Ordre 2", "Taylor Ordre p", 
                              "Runge-Kutta Ordre 2", "Runge-Kutta Ordre 4")),
      numericInput("v", "Vitesse moyenne (v)", value = 1),
      numericInput("x0", "Position initiale (x0)", value = 0),
      numericInput("x_final", "Position finale (x_final)", value = 10),
      numericInput("rho0", "Densité initiale (rho0)", value = 1),
      numericInput("N", "Nombre d'intervalles (N)", value = 50),
      conditionalPanel(
        condition = "input.methode == 'Taylor Ordre p'",
        numericInput("p", "Ordre de la méthode de Taylor (p)", value = 2, min = 1)
      ),
      actionButton("simuler", "Simuler")
    ),
    
    mainPanel(
      plotOutput("trafficPlot"),
      tableOutput("errorTable")
    )
  )
)

server <- function(input, output) {
  resultats <- reactive({
    req(input$simuler)
    
    numerique <- resoudre_traffic(input$methode, input$v, input$x0, input$x_final, input$rho0, input$N, input$p)
    
    reference <- resoudre_traffic("Runge-Kutta Ordre 4", input$v, input$x0, input$x_final, input$rho0, input$N * 10)
    reference <- approx(reference$x, reference$rho, xout = numerique$x)$y  
    
    erreur_par_point <- abs(numerique$rho - reference)
    
    list(numerique = numerique, reference = reference, erreur_par_point = erreur_par_point)
  })
  
  output$trafficPlot <- renderPlot({
    req(resultats())
    
    numerique <- resultats()$numerique
    reference <- resultats()$reference
    
    ggplot() +
      geom_line(data = numerique, aes(x = x, y = rho), color = "blue", linewidth = 1, linetype = "solid") +
      geom_line(aes(x = numerique$x, y = reference), color = "red", linewidth = 1, linetype = "dashed") +
      labs(x = "Position (x)", y = "Densité (rho)", title = "Évolution de la densité du trafic") +
      theme_minimal()
  })
  
  output$errorTable <- renderTable({
    req(resultats())
    
    data.frame(
      Position = resultats()$numerique$x,
      Numérique = resultats()$numerique$rho,
      Référence = resultats()$reference,
      Erreur = resultats()$erreur_par_point
    )
  })
}

shinyApp(ui = ui, server = server)
