# ==========================================
# Optimized Travel Map - Robust City Start
# ==========================================

library(shiny)
library(leaflet)
library(dplyr)
library(TSP)
library(geosphere)
library(magrittr)

# ------------------------------------------
# CONFIGURATION: Set your starting city here!
# ------------------------------------------
STARTING_CITY <- "Taubaté"  

# Plane icon configuration
plane_icon <- makeIcon(
  iconUrl = "image.png",
  iconWidth = 35,
  iconHeight = 35
)

# 1. Read raw data
df <- read.csv2("tsp.csv", stringsAsFactors = FALSE)
df$Longitude <- as.numeric(as.character(df$Longitude))
df$Latitude <- as.numeric(as.character(df$Latitude))

if (!(STARTING_CITY %in% df$City)) {
  stop(paste("Error: The city", STARTING_CITY, "was not found in your CSV file!"))
}

# 2. Calculate optimized TSP Route
geo_matrix <- distm(df[, c("Longitude", "Latitude")], fun = distGeo)
geo_matrix_km <- geo_matrix / 1000
rownames(geo_matrix_km) <- df$City
colnames(geo_matrix_km) <- df$City

tsp_prob <- TSP(as.dist(geo_matrix_km))
tour <- solve_TSP(tsp_prob, method = "two_opt")

# 3. Extract the default optimal sequence as a data frame
optimal_order <- as.integer(tour)
ordered_cities <- df[optimal_order, ]

# 4. FIX: Robustly rotate the data frame to start at your chosen city
start_pos <- which(ordered_cities$City == STARTING_CITY)
n_cities <- nrow(ordered_cities)

# Rearrange indices to start from start_pos to the end, then wrap around to the beginning
rotated_indices <- c(start_pos:n_cities, 1:(start_pos - 1))
# If it happens to be 1 already, keep it as is
if(start_pos == 1) rotated_indices <- 1:n_cities

ordered_cities <- ordered_cities[rotated_indices, ]

# 5. Form the complete loop (plane returns to the specific starting city)
trip <- rbind(ordered_cities, ordered_cities[1, ])
trip <- trip %>% mutate(Stop = row_number())

# 6. Generate Smooth Interpolated Frame-by-Frame Routes
STEPS_PER_ROUTE <- 25 
animated_frames <- list()
frame_counter <- 1

for (i in 1:(nrow(trip) - 1)) {
  start_node <- trip[i, ]
  end_node   <- trip[i + 1, ]
  
  lats <- seq(start_node$Latitude, end_node$Latitude, length.out = STEPS_PER_ROUTE)
  lons <- seq(start_node$Longitude, end_node$Longitude, length.out = STEPS_PER_ROUTE)
  
  for (j in 1:STEPS_PER_ROUTE) {
    animated_frames[[frame_counter]] <- tibble(
      Frame = frame_counter,
      Route_Num = i,
      Latitude = lats[j],
      Longitude = lons[j],
      City_From = start_node$City,
      City_To = end_node$City,
      Is_New_Route = (j == 1) 
    )
    frame_counter <- frame_counter + 1
  }
}

frames_df <- bind_rows(animated_frames)

# ==========================================
# User Interface (Shiny UI)
# ==========================================
ui <- fluidPage(
  titlePanel(paste("Optimal TSP Route Starting from", STARTING_CITY)),
  
  fluidRow(
    column(2, actionButton("play", "▶ Play", class = "btn-success")),
    column(2, actionButton("pause", "⏸ Pause", class = "btn-warning")),
    column(2, actionButton("reset", "↺ Reset", class = "btn-danger"))
  ),
  
  br(),
  h4(textOutput("status")),
  leafletOutput("map", height = "750px")
)

# ==========================================
# Server Logic
# ==========================================
server <- function(input, output, session) {
  
  frame_index <- reactiveVal(1)
  playing     <- reactiveVal(FALSE)
  status_text <- reactiveVal("Ready to start")
  
  output$status <- renderText({ status_text() })
  
  output$map <- renderLeaflet({
    leaflet() %>%
      addTiles() %>%
      addCircleMarkers(
        data = trip[-nrow(trip), ], 
        lng = ~Longitude,
        lat = ~Latitude,
        radius = 6,
        color = "#007bc2",
        fillOpacity = 0.8,
        popup = ~paste0(
          "<b>Visit Order:</b> ", Stop, "<br>",
          "<b>City:</b> ", City, " - ", State
        )
      ) %>%
      addMarkers(
        lng = trip$Longitude[1],
        lat = trip$Latitude[1],
        icon = plane_icon,
        layerId = "plane"
      ) %>%
      setView(lng = -48, lat = -18, zoom = 5)
  })
  
  observeEvent(input$play, { playing(TRUE) })
  observeEvent(input$pause, { playing(FALSE) })
  
  observeEvent(input$reset, {
    playing(FALSE)
    frame_index(1)
    status_text("Ready to start")
    
    leafletProxy("map") %>%
      clearShapes() %>%
      removeMarker("plane") %>%
      addMarkers(
        lng = trip$Longitude[1],
        lat = trip$Latitude[1],
        icon = plane_icon,
        layerId = "plane"
      )
  })
  
  observe({
    if (playing()) {
      invalidateLater(40, session) 
      
      current_frame <- isolate(frame_index())
      
      if (current_frame <= nrow(frames_df)) {
        row <- frames_df[current_frame, ]
        proxy <- leafletProxy("map")
        
        if (row$Is_New_Route) {
          start_stop <- trip[row$Route_Num, ]
          end_stop   <- trip[row$Route_Num + 1, ]
          
          proxy %>% addPolylines(
            lng = c(start_stop$Longitude, end_stop$Longitude),
            lat = c(start_stop$Latitude, end_stop$Latitude),
            color = "#2ca25f", 
            weight = 3, 
            opacity = 0.8
          )
        }
        
        proxy %>%
          removeMarker("plane") %>%
          addMarkers(
            lng = row$Longitude,
            lat = row$Latitude,
            icon = plane_icon,
            layerId = "plane"
          )
        
        status_text(paste0("Route: ", row$City_From, " → ", row$City_To))
        frame_index(current_frame + 1)
      } else {
        playing(FALSE)
        status_text(paste0("Tour completed! Total length: ", round(tour_length(tour), 2), " km"))
      }
    }
  })
}

shinyApp(ui = ui, server = server)