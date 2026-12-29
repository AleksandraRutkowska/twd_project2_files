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
    czy_duplikat = as.logical(czy_duplikat),
    czy_final = as.logical(czy_final),
    czy_screenshot = as.logical(czy_screenshot),
    rozszerzenie = tolower(rozszerzenie),
    kategoria_smieci = case_when(
      rozszerzenie %in% c(".exe", ".msi", ".dmg", ".pkg", ".iso") ~ "Instalatory i obrazy",
      rozszerzenie %in% c(".zip", ".rar", ".7z", ".tar", ".gz") ~ "Archiwa",
      rozszerzenie %in% c(".tmp", ".bak", ".crdownload", ".part", ".log", ".cache") ~ "Pliki tymczasowe",
      czy_duplikat == TRUE ~ "Duplikaty",
      TRUE ~ "Pozostałe"
    )
  )

kolory_kategorii <- c(
  "Instalatory i obrazy" = "#165BAA",
  "Archiwa" = "#A155B8",
  "Pliki tymczasowe" = "#F765A3",
  "Duplikaty" = "#FFA4B6"
)

ui <- fluidPage(
  titlePanel("Ile ważą nasze cyfrowe śmieci?"),
  
  sidebarLayout(
    sidebarPanel(
      radioButtons(
        inputId = "folder",
        label = "Wybierz folder główny:",
        choices = c("Wszystkie", "Downloads", "Desktop", "Documents"),
        selected = "Wszystkie"
      ),
      radioButtons(
        inputId = "rodzaj",
        label = "Pokaż jako:",
        choices = c(
          "Rozmiar (GB)" = "gb",
          "Udział w całym folderze (%)" = "pct",
          "Liczba plików" = "liczba"
        ),
        selected = "gb"
      ),
      width = 3
    ),
    
    mainPanel(
      plotlyOutput("wykres_smieci", height = "480px"),
      width = 9
    )
  )
)

server <- function(input, output, session) {
  
  dane_filtrowane <- reactive({
    if (input$folder == "Wszystkie") {
      df
    } else {
      df %>% filter(folder_glowny == input$folder)
    }
  })
  
  output$wykres_smieci <- renderPlotly({
    sub <- dane_filtrowane()
    
    pamiec_kazdego <- sub %>%
      group_by(osoba) %>%
      summarise(
        calkowity_mb = sum(rozmiar_mb, na.rm = TRUE),
        .groups = "drop"
      )
    
    podsumowanie <- sub %>%
      filter(kategoria_smieci != "Pozostałe") %>%
      group_by(osoba, kategoria_smieci) %>%
      summarise(
        mb = sum(rozmiar_mb, na.rm = TRUE),
        liczba = n(),
        .groups = "drop"
      ) %>%
      left_join(pamiec_kazdego, by = "osoba") %>%
      mutate(
        pct = ifelse(calkowity_mb > 0, (mb / calkowity_mb) * 100, 0),
        kategoria_smieci = factor(
          kategoria_smieci,
          levels = names(kolory_kategorii)
        )
      )
    
    if (input$rodzaj == "gb") {
      podsumowanie$wartosc <- podsumowanie$mb / 1024
      os_x_tytul <- "Łączny rozmiar (GB)"
      sufiks <- " GB"
      hover_tekst <- paste0(
        "<b>%{y}</b> — %{fullData.name}<br>",
        "Rozmiar: %{x:.2f} GB<br>",
        "Liczba plików: %{customdata}",
        "<extra></extra>"
      )
    } else if (input$rodzaj == "pct") {
      podsumowanie$wartosc <- podsumowanie$pct
      os_x_tytul <- "Udział w łącznym rozmiarze plików (%)"
      sufiks <- "%"
      hover_tekst <- paste0(
        "<b>%{y}</b> — %{fullData.name}<br>",
        "Udział: %{x:.2f}%<br>",
        "Liczba plików: %{customdata}",
        "<extra></extra>"
      )
    } else {
      podsumowanie$wartosc <- podsumowanie$liczba
      os_x_tytul <- "Liczba plików"
      sufiks <- ""
      hover_tekst <- paste0(
        "<b>%{y}</b> — %{fullData.name}<br>",
        "Liczba plików: %{x} szt.",
        "<extra></extra>"
      )
    }
    
    plot_ly(
      data = podsumowanie,
      x = ~wartosc,
      y = ~osoba,
      color = ~kategoria_smieci,
      colors = kolory_kategorii,
      type = "bar",
      orientation = "h",
      customdata = ~liczba,
      hovertemplate = hover_tekst
    ) %>%
      layout(
        barmode = "stack",
        title = paste("Cyfrowe śmieci według kategorii —", input$folder),
        xaxis = list(title = os_x_tytul, ticksuffix = sufiks),
        yaxis = list(title = "", categoryorder = "total ascending"),
        legend = list(title = list(text = "Kategoria"))
      )
  })
}

shinyApp(ui = ui, server = server)