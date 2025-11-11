library(shiny)
library(shinydashboard)
library(ggplot2)
library(plotly)
library(DT)


set.seed(123)

weather_data <- data.frame(
  humidity = runif(200, 40, 100),
  windspeed = runif(200, 0, 20),
  rainfall = runif(200, 0, 50)
)

weather_data$temp <- 40 -
  0.15 * weather_data$humidity -
  0.2  * weather_data$windspeed -
  0.05 * weather_data$rainfall +
  rnorm(200, 0, 1.5)

model <- lm(temp ~ humidity + windspeed + rainfall, data = weather_data)

ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(title = "Weather Prediction Dashboard"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Predict Temperature", tabName = "predict", icon = icon("thermometer-half")),
      menuItem("Dataset", tabName = "dataset", icon = icon("table")),
      menuItem("Visualizations", tabName = "visuals", icon = icon("chart-line")),
      menuItem("About", tabName = "about", icon = icon("info-circle"))
    )
  ),
  
  dashboardBody(
    tabItems(
      
    
      tabItem(
        tabName = "predict",
        h2("Predict Weather Conditions"),
        fluidRow(
          box(
            title = "Input Parameters", status = "primary", solidHeader = TRUE, width = 4,
            sliderInput("humidity", "Humidity (%)", min = 40, max = 100, value = 70),
            sliderInput("windspeed", "Wind Speed (km/h)", min = 0, max = 20, value = 10),
            sliderInput("rainfall", "Rainfall (mm)", min = 0, max = 50, value = 20),
            actionButton("predictBtn", "Predict Temperature", class = "btn btn-success btn-block")
          ),
          
          valueBoxOutput("pred_temp", width = 4),
          box(
            title = "Effect of Humidity", status = "info", solidHeader = TRUE, width = 8,
            plotOutput("effectPlot", height = 300)
          )
        )
      ),
      
   
      tabItem(
        tabName = "dataset",
        h2("Weather Training Data"),
        box(
          title = "Sample Weather Dataset", status = "primary", solidHeader = TRUE, width = 12,
          DTOutput("data_table")
        )
      ),
      
    
      tabItem(
        tabName = "visuals",
        h2("Weather Visualizations"),
        fluidRow(
          box(
            title = "Temperature vs Humidity", status = "info", solidHeader = TRUE, width = 6,
            plotlyOutput("temp_humidity_plot", height = 300)
          ),
          box(
            title = "Temperature vs Rainfall", status = "warning", solidHeader = TRUE, width = 6,
            plotlyOutput("temp_rain_plot", height = 300)
          )
        )
      ),
      
   
      tabItem(
        tabName = "about",
        h2("About This Application"),
        box(
          title = "Weather Prediction System", status = "primary", solidHeader = TRUE, width = 12,
          h4("Features:"),
          tags$ul(
            tags$li("Offline temperature prediction using regression model"),
            tags$li("Interactive dashboard built with R Shiny"),
            tags$li("Colorful plots and real-time visual feedback"),
            tags$li("Completely self-contained — no API keys needed!")
          ),
          h4("Technology Stack:"),
          tags$ul(
            tags$li("R Programming Language"),
            tags$li("Shiny & shinydashboard for UI"),
            tags$li("ggplot2 and plotly for charts"),
            tags$li("DT for data tables")
          ),
          hr(),
          p(tags$em("Developed with ❤️ using R Shiny"))
        )
      )
    )
  )
)


server <- function(input, output) {
  

  observeEvent(input$predictBtn, {
    pred <- predict(model,
                    newdata = data.frame(
                      humidity = input$humidity,
                      windspeed = input$windspeed,
                      rainfall = input$rainfall
                    )
    )
    
    output$pred_temp <- renderValueBox({
      valueBox(
        paste0(round(pred, 1), "°C"),
        subtitle = "Predicted Temperature",
        icon = icon("temperature-high"),
        color = ifelse(pred > 30, "red", ifelse(pred > 20, "yellow", "aqua"))
      )
    })
    
    output$effectPlot <- renderPlot({
      df <- data.frame(Humidity = seq(40, 100, 2))
      df$PredictedTemp <- predict(model,
                                  newdata = data.frame(
                                    humidity = df$Humidity,
                                    windspeed = input$windspeed,
                                    rainfall = input$rainfall
                                  )
      )
      ggplot(df, aes(Humidity, PredictedTemp)) +
        geom_line(color = "#3498DB", linewidth = 1.5) +
        labs(x = "Humidity (%)", y = "Temperature (°C)") +
        theme_minimal(base_size = 14)
    })
  })
  
  
  output$data_table <- renderDT({
    datatable(weather_data, options = list(pageLength = 8))
  })
  

  output$temp_humidity_plot <- renderPlotly({
    p <- ggplot(weather_data, aes(x = humidity, y = temp, color = rainfall)) +
      geom_point(size = 3, alpha = 0.8) +
      scale_color_gradient(low = "lightblue", high = "darkblue") +
      labs(x = "Humidity (%)", y = "Temperature (°C)", color = "Rainfall (mm)") +
      theme_minimal(base_size = 14)
    ggplotly(p)
  })
  
  output$temp_rain_plot <- renderPlotly({
    p <- ggplot(weather_data, aes(x = rainfall, y = temp, color = humidity)) +
      geom_point(size = 3, alpha = 0.8) +
      scale_color_gradient(low = "orange", high = "darkred") +
      labs(x = "Rainfall (mm)", y = "Temperature (°C)", color = "Humidity (%)") +
      theme_minimal(base_size = 14)
    ggplotly(p)
  })
}


shinyApp(ui = ui, server = server)
