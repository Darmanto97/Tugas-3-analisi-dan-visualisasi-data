# === Aplikasi Shiny Visualisasi Data Cuaca ===
library(shiny)
library(ggplot2)
library(DT)

# Load dataset (pastikan weather.csv ada di folder yang sama dengan app.R)
weather <- read.csv("Tugas 3 - weather.csv", skip = 1,
                    sep = ";", header = TRUE, stringsAsFactors = FALSE)


weather <- weather[rowSums(is.na(weather)) != ncol(weather), ]  # hapus baris kosong
str(weather)


# UI
ui <- fluidPage(
  titlePanel("Visualisasi Data Cuaca"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("xvar", "Pilih Variabel X:", choices = names(weather)),
      selectInput("yvar", "Pilih Variabel Y:", choices = names(weather)),
      radioButtons("plotType", "Jenis Plot:",
                   choices = c("Scatter Plot" = "scatter",
                               "Line Plot" = "line",
                               "Bar Plot" = "bar",
                               "Tabel Data" = "table"))
    ),
    
    mainPanel(
      uiOutput("outputUI")
    )
  )
)

# Server
server <- function(input, output) {
  
  # Dinamis UI: jika pilih tabel, tampilkan tabel; jika pilih plot, tampilkan plot
  output$outputUI <- renderUI({
    if (input$plotType == "table") {
      DTOutput("dataTable")
    } else {
      plotOutput("plot")
    }
  })
  
  # Render Plot
  output$plot <- renderPlot({
    if (input$plotType == "scatter") {
      ggplot(weather, aes_string(x = input$xvar, y = input$yvar)) +
        geom_point(color = "blue") +
        theme_minimal()
    } else if (input$plotType == "line") {
      ggplot(weather, aes_string(x = input$xvar, y = input$yvar)) +
        geom_line(color = "green") +
        theme_minimal()
    } else if (input$plotType == "bar") {
      ggplot(weather, aes_string(x = input$xvar)) +
        geom_bar(fill = "orange") +
        theme_minimal()
    }
  })
  
  # Render Tabel
  output$dataTable <- renderDT({
    datatable(weather)
  })
}

# Jalankan Aplikasi
shinyApp(ui = ui, server = server)