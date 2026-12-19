library(shiny)

pliki_Stanislaw <- read.csv("pliki_Stanislaw.csv")
pliki_Matylda <- read.csv("pliki_Matylda.csv")
pliki_Ola <- read.csv("pliki_Ola.csv")
pliki_Ola$X. <- NULL
pliki_Oliwia <- read.csv("pliki_Oliwia.csv")

pliki <- rbind(pliki_Stanislaw, pliki_Matylda, pliki_Ola, pliki_Oliwia)

foldery <- unique(pliki$folder_glowny)
osoby <- unique(pliki$osoba)

ui <- fluidPage(
  
  titlePanel("Głębokość struktury folderów"),
  
  sidebarLayout(
    sidebarPanel(
      
      selectInput("folder",
                  "Wybierz folder główny:",
                  choices = c("Wszystkie", foldery)),
      
      h4("Interpretacja głębokości"),
      p("0 – pliki przechowywane luzem"),
      p("1 – pliki w podfolderze"),
      p("2 – pliki w podfolderze podfolderu itd.")
    ),
    
    mainPanel(
      plotOutput("distPlot", height = "500px"),
      h4("Podsumowanie danych"),
      tableOutput("podsumowanie")
    )
  )
)

server <- function(input, output) {
  
  dane <- reactive({
    
    df <- pliki
    
    if (input$folder != "Wszystkie")
      df <- df[df$folder_glowny == input$folder, ]
    
    split(df$glebokosc_folderu, factor(df$osoba, levels = osoby))
  })
  
  output$distPlot <- renderPlot({
    
    grupy <- dane()
    
    validate(need(sum(lengths(grupy)) > 0, "Brak danych."))
    
    maksimum <- max(unlist(grupy))
    przedzialy <- seq(-0.5, maksimum + 0.5, by = 1)
    kolory <- ifelse(0:maksimum == 0, "#C2185B", "#FF8FB1")
    
    par(mfrow = c(2, 2), mar = c(4, 4, 3, 1))
    
    for (osoba in osoby) {
      
      x <- grupy[[osoba]]
      
      if (length(x) == 0) {
        plot.new()
        title(main = osoba, col.main = "#880E4F")
        text(0.5, 0.5, "Brak danych")
        next
      }
      
      hist(x, breaks = przedzialy, freq = FALSE, col = kolory, border = "white", main = osoba, col.main = "#880E4F",
           xlab = "Głębokość folderu", ylab = "Procent plików (%)", ylim = c(0, 1),
           xaxt = "n", yaxt = "n", xaxs = "i", yaxs = "i", bty = "l")
      
      axis(1, at = 0:maksimum)
      axis(2, at = seq(0, 1, 0.2), labels = seq(0, 100, 20))
      
      abline(h = seq(0.2, 1, 0.2), col = "#F8BBD0", lty = 3)
    }
  })
  
  output$podsumowanie <- renderTable({
    
    grupy <- dane()
    
    do.call(rbind, lapply(osoby, function(osoba) {
      
      x <- grupy[[osoba]]
      
      data.frame(Osoba = osoba,
        Pliki = length(x),
        Luzem = sum(x == 0),
        "Luzem (%)" = if (length(x)) mean(x == 0) * 100 else NA,
        Mediana = median(x),
        "Maksymalna głębokość" = if (length(x)) max(x) else NA,
        check.names = FALSE
      )
    }))
    
  }, striped = TRUE, digits = 2, na = "—")
}

shinyApp(ui = ui, server = server)
