library(shiny)
library(plotly)

pliki_Stanislaw <- read.csv("pliki_Stanislaw_Windows.csv")
pliki_Matylda <- read.csv("pliki_Matylda_Windows.csv")
pliki_Ola <- read.csv("pliki_Ola_Mac.csv")
pliki_Oliwia <- read.csv("pliki_Oliwia_Windows.csv")


kolumny <- c("osoba", "folder_glowny", "glebokosc_folderu")
pliki <- rbind(pliki_Stanislaw[, kolumny], pliki_Matylda[, kolumny],
               pliki_Ola[, kolumny], pliki_Oliwia[, kolumny])
foldery <- unique(pliki$folder_glowny)

kolory <- c(
  "Matylda" = "#165BAA",
  "Ola" = "#A155B8",
  "Oliwia" = "#F765A3",
  "Stanislaw" = "#FFA4B6"
)
osoby <- names(kolory)

ui <- fluidPage(
  
  titlePanel("Głębokość struktury folderów"),
  sidebarLayout(
    sidebarPanel(
      
      radioButtons("folder", "Wybierz folder główny:", choices = c("Wszystkie", foldery)),
      radioButtons("typ", "Typ wykresu:", choices = c("Wykres pudełkowy" = "box", "Wykres gęstości (%)" = "density"), selected = "box"),
      
      h4("Interpretacja głębokości"),
      p("0 – pliki przechowywane luzem"),
      p("1 – pliki w podfolderze"),
      p("2 – pliki w podfolderze podfolderu itd.")
    ),
    
    mainPanel(
      
      plotlyOutput("distPlot", height = "480px"),
      h4("Podsumowanie danych"),
      tableOutput("podsumowanie")
    )
  )
)


server <- function(input, output) {
  
  dane <- reactive({
    df <- pliki
    if (input$folder != "Wszystkie") {
      df <- df[df$folder_glowny == input$folder, ]
    }
    
    split(df$glebokosc_folderu, factor(df$osoba, levels = osoby))
  })
  
  output$distPlot <- renderPlotly({
    
    grupy <- dane()
    validate(need(sum(lengths(grupy)) > 0, "Brak danych."))
    maksimum <- max(unlist(grupy))
    wykres <- plot_ly()
    
    if (input$typ == "density") {
      for (osoba in osoby) {
        
        x <- grupy[[osoba]]
        
        if (length(x) < 2) next
        
        d <- density(x, from = 0, to = maksimum, adjust = 1.2)
        kol <- unname(kolory[osoba])
        
        wykres <- wykres %>%
          add_trace(
            x = d$x,
            y = d$y * 100,
            type = "scatter",
            mode = "lines",
            name = osoba,
            line = list(color = kol, width = 2.5),
            fill = "tozeroy",
            fillcolor = paste0(kol, "26"),
            hovertemplate = paste0("<b>", osoba, "</b><br>", "Głębokość folderu: %{x}<br>",
                                   "Udział plików: %{y:.2f}%", "<extra></extra>")
          )
      }
      
      wykres <- wykres %>%
        layout(
          
          title = paste("Rozkład procentowy głębokości folderów -",
                        input$folder),
          
          xaxis = list(title = "Głębokość folderu", tickmode = "linear",
                       dtick = 1, showgrid = FALSE, range = c(0, maksimum)),
          
          yaxis = list(title = "Udział plików (%)", ticksuffix = "%", rangemode = "tozero",
                       showgrid = TRUE, gridcolor = "#EEEEEE"),
          
          legend = list(title = list(text = "Osoba")),
          
          plot_bgcolor = "white",
          paper_bgcolor = "white",
          hovermode = "closest"
        )
    }
    
    else {
      
      for (osoba in osoby) {
        x <- grupy[[osoba]]
        if (length(x) == 0) next
        
        kol <- unname(kolory[osoba])
        
        wykres <- wykres %>%
          add_boxplot(y = x, name = osoba, marker = list(color = kol),
                      line = list(color = kol), fillcolor = paste0(kol, "4D"), boxpoints = "outliers")
      }
      
      wykres <- wykres %>%
        layout(title = paste("Porównanie głębokości folderów –", input$folder),
               xaxis = list(title = "Osoba", showgrid = FALSE),
               
               yaxis = list(title = "Głębokość folderu", dtick = 1,
                            showgrid = TRUE, gridcolor = "#EEEEEE"),
               
               legend = list(title = list(text = "Osoba")),
               
               plot_bgcolor = "white",
               paper_bgcolor = "white"
        )
    }
    
    wykres
  })
  
  output$podsumowanie <- renderTable({
    
    grupy <- dane()
    
    do.call(rbind, lapply(osoby, function(osoba) {
      x <- grupy[[osoba]]
      
      data.frame(Osoba = osoba, Pliki = length(x), Luzem = sum(x == 0),
                 "Luzem (%)" = if (length(x)) mean(x == 0) * 100 else NA, Mediana = median(x),
                 "Maksymalna głębokość" = if (length(x)) max(x) else NA, check.names = FALSE)
    }))
    
  }, striped = TRUE, digits = 2, na = "-")
}

shinyApp(ui = ui, server = server)

