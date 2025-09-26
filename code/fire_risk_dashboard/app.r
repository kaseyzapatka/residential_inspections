# app.R
library(shiny)
library(DT)   # for interactive tables
library(ggplot2)
library(leaflet)
library(dplyr)
library(sf)
library(qs)

# Load your data
risk_data <- qread("fire_risk_scores.qs")

# Convert to sf object for mapping (assumes you have geometry or coords)
# If you have geometry already, this should work as-is. 
# If not, you may need to create geometry with st_as_sf(coords = c("lon", "lat")).
risk_map <- risk_data |> 
  st_as_sf() |> 
  st_transform(crs = 4326)

ui <- fluidPage(
  titlePanel("San Francisco Fire Department Parcel Risk Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      sliderInput("riskRange", "Select Risk Score Range:",
                  min = min(risk_data$risk_score, na.rm = TRUE),
                  max = max(risk_data$risk_score, na.rm = TRUE),
                  value = range(risk_data$risk_score, na.rm = TRUE)),
      selectInput("neighborhood", "Neighborhood:",
                  choices = c("All", sort(unique(risk_data$neighborhood))))
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Table", DTOutput("table")),
        tabPanel("Plot", plotOutput("plot")),
        tabPanel("Map", leafletOutput("map", height = 600))
      )
    )
  )
)

server <- function(input, output, session) {
  
  filtered_data <- reactive({
    d <- risk_data |> 
      filter(risk_score >= input$riskRange[1],
             risk_score <= input$riskRange[2])
    if (input$neighborhood != "All") {
      d <- d |> filter(neighborhood == input$neighborhood)
    }
    d
  })
  
  filtered_map <- reactive({
    risk_map |> 
      filter(risk_score >= input$riskRange[1],
             risk_score <= input$riskRange[2],
             if (input$neighborhood != "All") neighborhood == input$neighborhood else TRUE)
  })
  
  output$table <- renderDT({
    datatable(filtered_data(), options = list(pageLength = 100))
  })
  
  output$plot <- renderPlot({
    ggplot(filtered_data(), aes(x = risk_score)) +
      geom_histogram(bins = 30, fill = "steelblue") +
      labs(title = "Risk Score Distribution")
  })
  
  output$map <- renderLeaflet({
    pal <- colorNumeric(
      palette = "Reds", 
      domain = filtered_map()$risk_score, 
      na.color = "grey90"
    )
    
    leaflet(filtered_map()) %>%
      addProviderTiles("CartoDB.Positron") %>%
      addPolygons(
        fillColor = ~pal(risk_score),
        weight = 0.3,
        color = "grey90",
        fillOpacity = 0.7,
        popup = ~paste0(
          "<strong>BL: </strong>", bl,
          "<br><strong>Risk Score: </strong>", round(risk_score, 2)
        )
      ) %>%
      addLegend(
        pal = pal,
        values = ~risk_score,
        title = "Risk Score",
        opacity = 0.7
      )
  })
}

shinyApp(ui, server)

