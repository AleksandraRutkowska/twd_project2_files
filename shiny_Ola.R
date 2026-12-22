library(shiny)
library(dplyr)
library(ggplot2)
library(readr)

pliki <- c("pliki_Matylda_Windows.csv",
           "pliki_Ola_Mac.csv",
           "pliki_Oliwia_Windows.csv",
           "pliki_Stanislaw_Windows.csv") |>
  lapply(read_csv, show_col_types = FALSE) |>
  lapply(select, osoba, folder_glowny, rozszerzenie, rozmiar_mb) |>
  bind_rows()

dokumenty <- c(".pdf", ".doc", ".docx", ".ppt", ".pptx", ".xls", ".xlsx", ".txt", ".odt", ".csv", ".md")
obrazy    <- c(".jpg", ".jpeg", ".png", ".gif", ".webp", ".svg", ".heic", ".bmp")
kod       <- c(".py", ".pyi", ".pyc", ".js", ".html", ".css", ".json", ".r", ".rmd",
               ".ipynb", ".java", ".jar", ".cpp", ".h", ".cmake", ".rst")

pliki <- pliki |>
  mutate(typ = case_when(
    tolower(rozszerzenie) %in% dokumenty ~ "Dokumenty",
    tolower(rozszerzenie) %in% obrazy    ~ "Obrazy",
    tolower(rozszerzenie) %in% kod       ~ "Kod",
    TRUE                                 ~ "Inne"
  ))

ui <- fluidPage(
  titlePanel("Gdzie trzymamy pliki?"),
  sidebarLayout(
    sidebarPanel(
      radioButtons("typ", "Jakie pliki liczymy?",
                   choices = c("Wszystkie", "Dokumenty", "Obrazy", "Kod", "Inne")),
      radioButtons("miara", "Co porównujemy?",
                   choices = c("Liczba plików" = "n", "Rozmiar (MB)" = "mb"))
    ),
    mainPanel(plotOutput("wykres", height = "400px"))
  )
)

server <- function(input, output) {
  
  dane <- reactive({
    d <- pliki
    if (input$typ != "Wszystkie") d <- filter(d, typ == input$typ)
    d <- group_by(d, osoba, folder_glowny)
    if (input$miara == "n") {
      d <- summarise(d, wartosc = n(), .groups = "drop")
    } else {
      d <- summarise(d, wartosc = sum(rozmiar_mb), .groups = "drop")
    }
    d |> group_by(osoba) |> mutate(procent = wartosc / sum(wartosc) * 100)
  })
  
  output$wykres <- renderPlot({
    ggplot(dane(), aes(x = osoba, y = procent, fill = folder_glowny)) +
      geom_col() +
      coord_flip() +
      scale_fill_manual(values = c(Desktop = "#F8BBD0",
                                   Documents = "#E91E63",
                                   Downloads = "#6A0032")) +
      labs(x = NULL, y = "Udział w plikach danej osoby (%)", fill = "Folder") +
      theme_minimal(base_size = 16)
  })
}

shinyApp(ui, server)
