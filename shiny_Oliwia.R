library(shiny)
library(plotly)
library(dplyr)

pliki <- bind_rows(
  read.csv("pliki_Matylda_Windows.csv"),
  read.csv("pliki_Ola_Mac.csv"),   
  read.csv("pliki_Oliwia_Windows (1).csv"),
  read.csv("pliki_Stanislaw_Windows.csv")
)

#kategorie
dokumenty_i_arkusze <- c(".pdf", ".doc", ".docx", ".odt", ".rtf", ".txt", ".md",
                         ".tex", ".latex", ".ppt", ".pptx", ".key", ".pages",
                         ".epub", ".mobi", ".one", ".onetoc2",
                         ".xls", ".xlsx", ".csv", ".numbers", ".db", ".sqlite",
                         ".shp", ".shx", ".dbf", ".prj", ".cpg", ".fit")

zdjecia_i_grafiki <- c(".jpg", ".jpeg", ".png", ".gif", ".bmp", ".svg", ".heic", ".webp",
                       ".tif", ".tiff", ".psd")

filmy_i_muzyka <- c(".mp4", ".mov", ".avi", ".mkv", ".webm", ".mp3", ".wav",
                    ".m4a", ".flac", ".ogg", ".aiff", ".au")

archiwa <- c(".zip", ".rar", ".7z", ".tar", ".gz", ".tgz", ".bz2", ".xz", ".whl")

instalatory_programow <- c(".exe", ".msi", ".dmg", ".pkg", ".iso", ".apk")

kod_i_skrypty <- c(".py", ".pyi", ".pyx", ".ipynb", ".r", ".rmd", ".qmd", ".rproj",
                   ".java", ".js", ".ts", ".c", ".cpp", ".h", ".hpp", ".m", ".jl",
                   ".lua", ".sql", ".html", ".htm", ".css", ".scss", ".json", ".xml",
                   ".yml", ".yaml", ".toml", ".sh", ".bat", ".ps1", ".rst",
                   ".cmake", ".ejs", ".in", ".iml", ".map", ".code-snippets", ".dectest")

pliki_systemowe_i_biblioteki <- c(".dll", ".so", ".dylib", ".lib", ".jar", ".class", ".pyc",
                                  ".pyd", ".jmod", ".pak", ".resources", ".node", ".wasm",
                                  ".bin", ".dat", ".sys", ".pdb", ".ini", ".cfg", ".conf",
                                  ".config", ".properties", ".plist", ".strings", ".nib",
                                  ".ttf", ".otf", ".woff", ".woff2", ".eot", ".ico", ".icns",
                                  ".lnk", ".url", ".log", ".tmp", ".bak", ".bcmap", ".policy",
                                  ".javase", ".bpf", ".rsetag")

pliki_gier <- c(".tmx", ".tbin", ".xnb", ".sav", ".wld", ".twld", ".plr",
                ".tplr", ".tmod", ".tmap", ".stormreplay", ".rofl", ".sstg",
                ".nbt", ".gladiussave", ".gm2", ".vdf")

pliki <- pliki %>%
  mutate(rozszerzenie = ifelse(rozszerzenie == "brak" | grepl("^\\.[0-9]+$", rozszerzenie),
                               "(bez rozszerzenia)",
                               rozszerzenie)) %>%
  mutate(kategoria = case_when(
    rozszerzenie %in% dokumenty_i_arkusze          ~ "Dokumenty i arkusze",
    rozszerzenie %in% zdjecia_i_grafiki            ~ "Zdjęcia i grafiki",
    rozszerzenie %in% filmy_i_muzyka               ~ "Filmy i muzyka",
    rozszerzenie %in% archiwa                      ~ "Archiwa (.zip, .rar…)",
    rozszerzenie %in% instalatory_programow        ~ "Instalatory programów",
    rozszerzenie %in% kod_i_skrypty                ~ "Kod i skrypty",
    rozszerzenie %in% pliki_systemowe_i_biblioteki ~ "Pliki systemowe i biblioteki",
    rozszerzenie %in% pliki_gier                   ~ "Pliki gier",
    TRUE                                           ~ "Inne"   
  ))

kolory_osob <- c("Matylda"   = "#165BAA",
                 "Ola"       = "#A155B8",
                 "Oliwia"    = "#F765A3",
                 "Stanislaw" = "#FFA4B6")



ui <- fluidPage(
  titlePanel("Najpopularniejsze typy plików"),

  sidebarLayout(
    sidebarPanel(
      checkboxGroupInput(inputId = "osoby",
                         label = "Wybierz osoby do porównania:",
                         choices = unique(pliki$osoba),
                         selected = unique(pliki$osoba)),

      radioButtons(inputId = "miara",
                   label = "Licz według:",
                   choices = c("Liczby plików" = "liczba",
                               "Zajmowanego miejsca (MB)" = "rozmiar")),

      radioButtons(inputId = "poziom",
                   label = "Pokaż:",
                   choices = c("Pojedyncze rozszerzenia" = "rozszerzenie",
                               "Kategorie plików" = "kategoria")),

      sliderInput(inputId = "top",
                  label = "Ile najpopularniejszych rozszerzeń pokazać?",
                  min = 5,
                  max = 20,
                  value = 10,
                  step = 1),

      checkboxInput(inputId = "bez_systemowych",
                    label = "Pomiń pliki systemowe i biblioteki (.dll, .pyc, .jar…)",
                    value = FALSE)
    ),

    mainPanel(
      plotlyOutput("bar_plot", height = "550px"),
      textOutput("tekst")
    )
  )
)


server <- function(input, output) {

  
  filtered_data <- reactive({
    dane <- pliki %>%
      filter(osoba %in% input$osoby)

    if (input$bez_systemowych) {
      dane <- dane %>% filter(kategoria != "Pliki systemowe i biblioteki")
    }

    dane
  })


  ### Wykres słupkowy ###
  output$bar_plot <- renderPlotly({
    req(input$osoby)

    dane <- filtered_data() %>%
      group_by(osoba, typ = .data[[input$poziom]]) %>%
      summarise(liczba = n(),
                rozmiar = sum(rozmiar_mb)) %>%
      # procent liczymy w obrębie każdej osoby, bo każdy ma inną liczbę plików
      mutate(procent = round(.data[[input$miara]] / sum(.data[[input$miara]]) * 100, 1))

    # dla rozszerzeń zostawiamy tylko TOP najpopularniejszych
    if (input$poziom == "rozszerzenie") {
      top_typy <- dane %>%
        group_by(typ) %>%
        summarise(razem = sum(procent)) %>%
        slice_max(razem, n = input$top)

      dane <- dane %>% filter(typ %in% top_typy$typ)
    }

    plot_ly(dane,
            x = ~procent,
            y = ~typ,
            color = ~osoba,
            colors = kolory_osob,
            alpha = 0.6,
            type = "bar",
            orientation = "h") %>%
      layout(barmode = "group",
             title = "Jakie typy plików mamy najczęściej?",
             xaxis = list(title = "% plików (lub miejsca) danej osoby"),
             yaxis = list(title = "", categoryorder = "total ascending"))   
  })


  
  output$tekst <- renderText({
    paste("Wybrane osoby mają łącznie", nrow(filtered_data()), "plików,",
          "które zajmują", round(sum(filtered_data()$rozmiar_mb) / 1024, 1), "GB.")
  })
}


shinyApp(ui = ui, server = server)
