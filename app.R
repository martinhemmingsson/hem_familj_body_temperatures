library(shiny)
library(DBI)
library(RPostgres)
library(ggplot2)
library(here)

ui <- fluidPage(
  titlePanel("Temperaturloggning"),
  
  sliderInput("temp", "Temperatur (°C):",
              min = 36.5, max = 40.0, value = 37.0, step = 0.1),
  
  checkboxInput("efterhand", "Registrera i efterhand", value = FALSE),
  conditionalPanel(
    condition = "input.efterhand == true",
    dateInput("datum", "Datum:", value = Sys.Date()),
    selectInput("timme", "Timme:", choices = sprintf("%02d", 0:23)),
    selectInput("minut", "Minut:", choices = sprintf("%02d", 0:59))
  ),
  
  actionButton("save", "Spara"),
  textOutput("status"),
  
  plotOutput("tempPlot")
)

server <- function(input, output, session) {
  
  # Databasanslutning - egen funktion så vi slipper upprepa koden
  get_con <- function() {
    dbConnect(
      RPostgres::Postgres(),
      host = Sys.getenv("SUPABASE_HOST"),
      port = 5432,
      dbname = "postgres",
      user = Sys.getenv("SUPABASE_USER"),
      password = Sys.getenv("SUPABASE_PASSWORD")
    )
  }
  
  # Räknare som ökar varje gång vi sparat - triggar om-inläsning av data
  refresh <- reactiveVal(0)
  
  observeEvent(input$save, {
    con <- get_con()
    
    if (input$efterhand) {
      tidpunkt <- as.POSIXct(
        paste(input$datum, input$timme, input$minut, "00"),
        format = "%Y-%m-%d %H %M %S",
        tz = "Europe/Stockholm"
      )
      dbExecute(con,
        "INSERT INTO temperatures (temperature, created_at) VALUES ($1, $2)",
        params = list(input$temp, tidpunkt)
      )
    } else {
      dbExecute(con,
        "INSERT INTO temperatures (temperature) VALUES ($1)",
        params = list(input$temp)
      )
    }
    
    dbDisconnect(con)
    output$status <- renderText("Sparat!")
    
    refresh(refresh() + 1)  # triggar reaktiv omläsning nedan
  })
  
  # Läser in data på nytt varje gång refresh() ändras - inklusive vid start (värde 0)
  temp_data <- reactive({
    refresh()  # skapar beroendet
    
    con <- get_con()
    df <- dbGetQuery(con,
      "SELECT id, temperature, period, created_at AT TIME ZONE 'Europe/Stockholm' AS tid
       FROM temperatures
       ORDER BY created_at"
    )
    dbDisconnect(con)
    df
  })
  
  output$tempPlot <- renderPlot({
    df <- temp_data()
    
    ggplot(df, aes(x = tid, y = temperature)) +
      geom_line() +
      geom_point() +
      labs(x = "Tid", y = "Temperatur (°C)") +
      theme_minimal()
  })
}

shinyApp(ui, server)
