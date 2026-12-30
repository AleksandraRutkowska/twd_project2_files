library(shiny)
library(dplyr)
library(plotly)

pliki <- c(
  "pliki_Matylda_Windows.csv",
  "pliki_Ola_Mac.csv",
  "pliki_Oliwia_Windows.csv",
  "pliki_Stanislaw_Windows.csv"
)

df <- bind_rows(lapply(pliki, read.csv, stringsAsFactors = FALSE)) %>%
  mutate(
    zmodyfikowano = as.POSIXct(zmodyfikowano, tz = "UTC")
  )

daty_startu <- data.frame(
  osoba = c("Matylda", "Ola", "Oliwia", "Stanislaw"),
  data_startu = as.POSIXct(c(
    "2026-04-01",
    "2024-09-01",
    "2023-01-01",
    "2026-04-01"
  ), tz = "UTC"),
  stringsAsFactors = FALSE
)

kolory <- c(
  "Matylda" = "#165BAA",
  "Ola" = "#A155B8",
  "Oliwia" = "#F765A3",
  "Stanislaw" = "#FFA4B6"
)

ui <- fluidPage(
  titlePanel("Kiedy ostatnio modyfikowaliśmy pliki?"),
  
  sidebarLayout(
    sidebarPanel(
      radioButtons(
        inputId = "folder",
        label = "Wybierz folder główny:",
        choices = c("Wszystkie", "Downloads", "Desktop", "Documents"),
        selected = "Wszystkie"
      ),
      width = 3
    ),
    
    mainPanel(
      plotlyOutput("wykres_gestosci", height = "520px"),
      width = 9
    )
  )
)

server <- function(input, output, session) {
  
  dane_filtrowane <- reactive({
    sub <- if (input$folder == "Wszystkie") {
      df
    } else {
      df %>% filter(folder_glowny == input$folder)
    }
    
    teraz <- max(sub$zmodyfikowano, na.rm = TRUE)
    
    sub %>%
      left_join(daty_startu, by = "osoba") %>%
      mutate(
        czas_pct = as.numeric(difftime(zmodyfikowano, data_startu, units = "secs")) /
          as.numeric(difftime(teraz, data_startu, units = "secs")) * 100
      ) %>%
      filter(!is.na(czas_pct), czas_pct >= 0, czas_pct <= 100)
  })
  
  output$wykres_gestosci <- renderPlotly({
    sub <- dane_filtrowane()

    fig <- plot_ly()
    
    for (o in unique(sub$osoba)) {
      dane_os <- sub %>% filter(osoba == o)
      if (nrow(dane_os) < 7) next
      
      d <- density(dane_os$czas_pct, from = 0, to = 100, adjust = 1.2)
      kol <- unname(kolory[o])
      
      fig <- fig %>%
        add_trace(
          x = d$x,
          y = d$y * 100,
          type = "scatter",
          mode = "lines",
          name = o,
          line = list(color = kol, width = 2.5),
          fill = "tozeroy",
          fillcolor = paste0(kol, "26"),
          hovertemplate = paste0(
            "<b>", o, "</b><br>",
            "Procent czasu posiadania laptopa: %{x:.1f}%<br>",
            "Udział plików: %{y:.2f}% / 1% czasu",
            "<extra></extra>"
          )
        )
    }
    
    fig %>%
      layout(
        title = paste("Rozkład czasu ostatniej modyfikacji plików -", input$folder),
        xaxis = list(
          title = "Czas od zakupu laptopa (0% = start, 100% = teraz)",
          range = c(0, 100),
          ticksuffix = "%"
        ),
        yaxis = list(
          title = "Udział plików (% na 1% czasu)",
          ticksuffix = "%"
        ),
        legend = list(
          title = list(text = "Osoba<br><span style='font-size:11px; color:gray;'>(<7 plików = pominięto)</span>")
        )
      )
  })
}

shinyApp(ui = ui, server = server)