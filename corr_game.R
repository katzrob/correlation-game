#Gra w zgadywanie korelacji

library(shiny)
library(mvtnorm)
library(ggplot2)

ui <- fluidPage(
  titlePanel("Zgadnij korelację!"),
  
  sidebarLayout(
    
    sidebarPanel(
      
      # przycisk rozpocznij gre
      actionButton(inputId = "start",
                   label = "Wgraj nową planszę"),
      
      actionButton(inputId = "sprawdz",
                   label = "Sprawdź wynik"),
      
      textInput(inputId = "guess",
                   label = "Wpisz korelację",
                   value = "0.")
      
    ),
    
    mainPanel(
      
      plotOutput(outputId = "plot"),
      #wyświetla plot na którym są kropki
      
      
      # wyświetla najwyższy uzyskany wynik
      textOutput(outputId = "najwyzszy_wynik"),
      
      # wyświetla wynik
      textOutput(outputId = "wynik"),
      
      #wyświetla życia
      textOutput(outputId = "zycie")
      
      
    )
  )
)




server <- function(input, output){
  
  cov <- reactiveValues(data = NULL)
  
  #aby nie można było ciągle klikać "sprawdz"
  sprawdzacz <- reactiveValues(czy = NULL) 
  
  #aby nie można było ciągle rozpoczynać nowych plansz bez sprawdzania
  rozpoczynacz <- reactiveValues(czy = NULL)
  
  maxscore <- reactiveValues(points = 0)
  
  score <- reactiveValues(points = 0)
  
  ktoryPlot <-reactiveValues(typ = 0)
  
  plot <- reactiveValues(punkty = NULL)
  
  life <- reactiveValues(serca = 3)
  
  nowaGra <- reactiveValues(czy = NULL)
  

  
  #Przycisk start
  observeEvent(input$start,{
    if (!is.null(rozpoczynacz$czy)) return()
    cov$data = round(runif(1), 2)
    rozpoczynacz$czy <- 1
    sprawdzacz$czy <- NULL
    ktoryPlot$typ = 0
    plot$punkty <- rmvnorm(n = 100, mean = c(0,0), 
                      sigma = matrix(c(1, cov$data, cov$data, 1), nrow = 2))
    
    #W przypadku zaczęcia nowej gry
    if (!is.null(nowaGra$czy)) {
      life$serca = 3
      score$points = 0
      nowaGra$czy = NULL
    }
  })
  
  #wyświetla najwyższy wynik
  output$najwyzszy_wynik <- renderText({
    
    if (score$points > maxscore$points) {
      maxscore$points <- score$points
    }
    paste("Najwyższy wynik to", maxscore$points)
  
  })
  

  #Wyświetla wynik
  output$wynik <- renderText({
    paste("Twój obecny wynik to", score$points)
  })
  
  
  
  #Wyświetla punkty życia
  output$zycie <- renderText({
    if (life$serca > 3){
      life$serca <- 3
    }
    if (life$serca > 0){
      paste("Ilość żyć: ", life$serca, "x ❤️")
    } else {
      wynik <- score$points
      
      nowaGra$czy = TRUE
      paste("Zacznij od nowa 💀")

    }
  })
  
  
  
  #Przycisk sprawdz
  observeEvent(input$sprawdz, {
    if (!is.null(sprawdzacz$czy)) return()
    if (is.null(cov$data)) return()
    
    rozpoczynacz$czy <- NULL
    
    if (input$guess < cov$data + 0.03 && input$guess > cov$data - 0.03){
      life$serca <- life$serca + 1
      score$points <- score$points + 2
    }
    
    if (input$guess < cov$data + 0.07 && input$guess > cov$data - 0.07) { 
      score$points <- score$points + 1
    } else {
      life$serca <- life$serca - 1
    }
    sprawdzacz$czy <- 1
    ktoryPlot$typ = 1
  })
  
  
  
  output$plot <- renderPlot({
    
    if (is.null(cov$data)) return()
    
    
    p <- as.data.frame(plot$punkty)
    
    if (ktoryPlot$typ == 0){
      ggplot(data = p, aes(x = V1, y = V2)) + 
        geom_point() + 
        labs(x = "", y = "") +
        ggtitle(label = "") +
        coord_cartesian(xlim = c(-2.5, 2.5), ylim = c(-2.5, 2.5)) 
      } else {
        ggplot(data = p, aes(x = V1, y = V2)) + 
        geom_point() + 
        labs(x = "", y = "") + 
        stat_ellipse() + 
        ggtitle(label = paste("Kowariancja =", cov$data)) +
        coord_cartesian(xlim = c(-2.5, 2.5), ylim = c(-2.5, 2.5))
    }
    
    
    
  })
  
  
  
}



shinyApp(ui = ui, server = server)




