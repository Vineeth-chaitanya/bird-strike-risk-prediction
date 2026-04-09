#lets clear the memory
rm(list = ls())


# Load Libraries ----------------------------------------------------------


library(here)
library(shiny)
library(leaflet)
library(dplyr)
library(sf)
library(tigris)
library(ggplot2)
library(readr)
library(plotly)

# load the data -----------------------------------------------------------

df <- read_csv(here("data", "raw_data", "Strike_data.csv"))

# data preparation --------------------------------------------------------

# lets get rid of airports outside USA.

df <- df %>% 
  filter(!is.na(FAAREGION) | FAAREGION != "FGN")

# lets get the yearly data
yearly_data <- df %>% 
  group_by(STATE, INCIDENT_YEAR) %>% 
  summarise(strikes = n(), .groups = "drop")

state.summary <- df %>% 
  group_by(STATE) %>% 
  summarise(strikes = n(), .groups = "drop")


#  lets get US state shapes
states_sf <- tigris::states(cb = TRUE, resolution = "20m") %>% 
  st_transform(4326)

# lets merge data with map
states_data <- states_sf %>% 
  left_join(state.summary, by = c("STUSPS" = "STATE"))


# data viz ----------------------------------------------------------------

# lets create a color scale
pal <- colorNumeric(
  palette = "Reds",
  domain = states_data$strikes,
  na.color = "#f0f0f0"
)


# leaflet map
leaflet(states_data,
        options = leafletOptions(
          minZoom = 4,
          maxBounds = list(
            c(-125, 24),
            c(-66, 50)
          )
        )) %>% 
  addTiles() %>% 
  addPolygons(
    fillColor = ~pal(strikes),
    weight = 1,
    color = "white",
    fillOpacity = 0.7,
    
    layerId = ~NAME,
    
    label = ~paste0(
      NAME, ": ", strikes, " strikes"
    ),
    
    highlightOptions = highlightOptions(
      weight = 2,
      color = "#666",
      fillOpacity = 0.9,
      bringToFront = TRUE
    )
  ) %>% 
  addLegend(
    pal = pal,
    values = ~strikes,
    title = HTML("Number of Strikes"),
    position = "bottomright"
  )

# Lets wrap into a Shiny App ----------------------------------------------

ui <- fluidPage(
  tags$style("
             #map {height: 100vh !important;}
             "),
  
  leafletOutput("map"),
  
  absolutePanel(
    top = 80,
    right = 20,
    width = 600,
    draggable = TRUE,
    
    style = "background: rgba(255,255,255,0.95);
    padding: 15px;
    border-radius: 10px;
    box-shadow: 0 4px 12px rgba(0,0,0,0.2);",
    
    h4("Trend over the years"),
    plotlyOutput("trendPlot", height = "300px", width = "100%")
  )
)


server <- function(input, output, session) {
  
  selected_state <- reactive({
    click <- input$map_shape_click
    if (is.null(click)) return(NULL)
    click$id
  })
  
  output$map <- renderLeaflet({
    leaflet(states_data) %>%
      addTiles() %>%
      addPolygons(
        fillColor = ~pal(strikes),
        weight = 1,
        color = "white",
        fillOpacity = 0.7,
        layerId = ~STUSPS,
        
        label = ~lapply(paste0(
          NAME, ": <strong>", strikes, "</strong> strikes"
        ), HTML),
        
        highlightOptions = highlightOptions(
          weight = 2,
          color = "#666",
          fillOpacity = 0.9,
          bringToFront = TRUE
        )
      ) %>%
      addLegend(
        pal = pal,
        values = ~strikes,
        title = HTML("<strong>Number of Strikes</strong>")
      )
  })
  
  output$trendPlot <- renderPlotly({
    
    click <- input$map_shape_click
    
    if (is.null(click)) {
      return(
        plotly::plotly_empty() %>%
          layout(title = "Click a state to see trends")
      )
    }
    
    state_clicked <- click$id
    
    data <- yearly_data %>% 
      filter(STATE == state_clicked)
    
    if (nrow(data) == 0) {
      return(
        plotly::plotly_empty() %>%
          layout(title = paste("No data for", state_clicked))
      )
    }
    
    p <- ggplot(data, aes(
      x = INCIDENT_YEAR, 
      y = strikes,
      group = 1,   
      text = paste0(
        "Year: ", INCIDENT_YEAR,
        "<br>Strikes: ", strikes
      )
    )) +
      geom_line(linewidth = 0.9, color = "#b22222") +
      geom_point(size = 2, alpha = 0) +
      
      labs(
        title = paste("Bird Strikes in", state_clicked),
        x = "Year",
        y = "Strikes"
      ) +
      theme_minimal(base_size = 14) +
      theme(
        plot.title = element_text(size = 18, face = "bold"),
        axis.title = element_text(size = 13),
        axis.text = element_text(size = 11),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank()
      )
    
    ggplotly(p, tooltip = "text") %>%
      layout(
        title = list(x = 0.5),
        hoverlabel = list(bgcolor = "white"),
        margin = list(t = 60),
        hovermode = "x unified",
        plot_bgcolor = "white",
        paper_bgcolor = "white"
      )
  })
}


# Run the App -------------------------------------------------------------


shinyApp(ui, server)
