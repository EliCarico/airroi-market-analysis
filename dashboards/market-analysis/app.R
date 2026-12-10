library(shiny)
library(tidyverse)
library(spdep)
library(leaflet)

# ==============================================================================
# 1. DATA LOADING (Runs once when app launches)
# ==============================================================================
# Look for the data next to app.R (how it is deployed on Posit Connect Cloud),
# otherwise fall back to the repo's data/ folder.
data_path <- if (file.exists("All_Listings_Data.csv")) "All_Listings_Data.csv" else "../../data/All_Listings_Data.csv"
Listings_All <- read_csv(data_path)

# ==============================================================================
# 2. USER INTERFACE (UI)
# ==============================================================================
ui <- fluidPage(
  titlePanel("AirROI Market Spatial Analysis Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3, 
      selectInput(
        "Input_Market", "Select Market:", 
        choices = c("Select a Market..." = "", 
                    'Asheville', 'Carolina_Beach', 'Charlotte', 'Durham', 
                    'Gatlinburg', 'Myrtle_Beach', 'Pigeon_Forge', 
                    'Raleigh', 'Williamsburg', 'Wilmington'),
        selected = ""
      ),
      
      hr(),
      h4("Property Filters"),
      sliderInput("Input_Bedrooms", "Bedrooms (Min - Max):", 
                  min = 1, max = 16, value = c(1, 16), step = 1),
      
      sliderInput("Input_Bath", "Baths (Min - Max):", 
                  min = 1, max = 16, value = c(1, 16), step = 0.5),
      
      hr(),
      h4("Neighbor Metric Filters"),
      sliderInput("Input_Neighbor_Val", "Neighbor Avg Value ($):", 
                  min = 0, max = 800, value = c(0, 800), step = 50),
      
      sliderInput("Input_Neighbor_Dist", "Avg Distance to Neighbors (mi):", 
                  min = 0, max = 2, value = c(0, 2), step = 0.2),
      
      hr(),
      actionButton(
        inputId = "reset_btn", 
        label = "Reset All Filters", 
        icon = icon("rotate-left"),
        class = "btn-default",
        style = "width: 100%; background-color: #f8f9fa; color: #495057; border: 1px solid #ced4da; font-weight: 600; margin-top: 5px;"
      )
    ),
    
    mainPanel(
      width = 9, 
      uiOutput("warning_msg"),
      leafletOutput("market_map", height = "690px", width = "100%")
    )
  )
)

# ==============================================================================
# 3. SERVER LOGIC
# ==============================================================================
server <- function(input, output, session) {
  
  # --- Reset Button Logic (Updated to match UI defaults) ---
  observeEvent(input$reset_btn, {
    updateSelectInput(session, "Input_Market", selected = "")
    updateSliderInput(session, "Input_Bedrooms", value = c(1, 16))
    updateSliderInput(session, "Input_Bath", value = c(1, 16))
    updateSliderInput(session, "Input_Neighbor_Val", value = c(0, 800))
    updateSliderInput(session, "Input_Neighbor_Dist", value = c(0, 2))
  })
  
  # Reactive data processing pipeline
  spatial_data <- reactive({
    req(Listings_All)
    
    if (input$Input_Market == "") {
      return("awaiting_input")
    }
    
    # Pre-KNN Filtering
    filtered_df <- Listings_All %>%
      filter(
        exact_location == TRUE,
        market == input$Input_Market,
        bedrooms >= input$Input_Bedrooms[1] & bedrooms <= input$Input_Bedrooms[2],
        baths >= input$Input_Bath[1] & baths <= input$Input_Bath[2],
        !is.na(ttm_avg_rate)
      )
    
    if (nrow(filtered_df) == 0) return(NULL)
    
    # Adjust duplicate coordinates (+0.0001 lat per duplicate)
    filtered_df <- filtered_df %>%
      group_by(longitude, latitude) %>%
      mutate(
        dup_index = row_number() - 1,
        latitude = latitude + (dup_index * 0.0001)
      ) %>%
      ungroup() %>%
      select(-dup_index)
    
    coords <- cbind(filtered_df$longitude, filtered_df$latitude)
    
    if (nrow(coords) > 5) {
      knn_5 <- knearneigh(coords, k = 5, longlat = TRUE)
      nb <- knn2nb(knn_5) 
      listw_5 <- nb2listw(nb, style = "W") 
      
      filtered_df$neighbor_avg_val <- round(lag.listw(listw_5, filtered_df$ttm_avg_rate), 2)
      
      neighbor_distances <- nbdists(nb, coords, longlat = TRUE)
      filtered_df$avg_dist_to_neighbors_mi <- round(sapply(neighbor_distances, mean) * 0.621371, 2)
      filtered_df$min_dist_to_neighbors_mi <- round(sapply(neighbor_distances, min) * 0.621371, 2)
      filtered_df$max_dist_to_neighbors_mi <- round(sapply(neighbor_distances, max) * 0.621371, 2)
      
      # Capture full market value range BEFORE applying the slider filter
      full_market_range <- range(filtered_df$neighbor_avg_val, na.rm = TRUE)
      
      # Post-KNN Filtering based on sliders
      filtered_df <- filtered_df %>% 
        filter(
          neighbor_avg_val >= input$Input_Neighbor_Val[1] & neighbor_avg_val <= input$Input_Neighbor_Val[2],
          avg_dist_to_neighbors_mi >= input$Input_Neighbor_Dist[1] & avg_dist_to_neighbors_mi <= input$Input_Neighbor_Dist[2]
        ) %>%
        arrange(desc(neighbor_avg_val))
      
      if (nrow(filtered_df) == 0) return(NULL)
      
      # Store baseline market range as an attribute
      attr(filtered_df, "full_market_range") <- full_market_range
      
      return(filtered_df)
    } else {
      return("insufficient_points")
    }
  })
  
  # User notification banners
  output$warning_msg <- renderUI({
    res <- spatial_data()
    
    if (identical(res, "awaiting_input")) {
      h4("Please select a market to generate the map.", 
         style = "color: #31708f; font-weight: normal; margin-bottom: 20px; background-color: #d9edf7; padding: 12px; border-radius: 4px; border: 1px solid #bce8f1;")
    } else if (is.null(res)) {
      h4("No records found matching these criteria.", 
         style = "color: #d7191c; font-weight: bold; margin-bottom: 20px; background-color: #fbebeb; padding: 10px; border-radius: 4px;")
    } else if (identical(res, "insufficient_points")) {
      h4("Insufficient data to perform calculation (requires at least 6 points).", 
         style = "color: #d87a00; font-weight: bold; margin-bottom: 20px; background-color: #fff4e6; padding: 10px; border-radius: 4px;")
    } else {
      NULL
    }
  })
  
  # 1. RENDER BASE MAP ONCE
  output$market_map <- renderLeaflet({
    leaflet() %>% 
      addTiles(options = tileOptions(maxNativeZoom = 18, maxZoom = 21)) %>% 
      setView(lng = -98.5795, lat = 39.8283, zoom = 4)
  })
  
  # 2. UPDATE DATA LAYERS DYNAMICALLY USING LEAFLET PROXY
  observe({
    data <- spatial_data()
    
    proxy <- leafletProxy("market_map") %>% 
      clearShapes() %>% 
      clearMarkers() %>% 
      clearControls()
    
    # Reset map view to national default if no market is selected
    if (identical(data, "awaiting_input")) {
      proxy %>% setView(lng = -98.5795, lat = 39.8283, zoom = 4)
      return()
    }
    
    if (is.null(data) || identical(data, "insufficient_points")) {
      return()
    }
    
    # Retrieve baseline market range BEFORE post-filtering was applied
    market_range <- attr(data, "full_market_range")
    if (is.null(market_range)) market_range <- range(data$neighbor_avg_val, na.rm = TRUE)
    
    # Generate clean, whole-number breaks across the baseline market scale
    custom_bins <- pretty(market_range, n = 5)
    
    pal <- colorBin(
      palette = c("#2c7bb6", "#abd9e9", "#ffffbf", "#fdae61", "#d7191c"), 
      domain = market_range, 
      bins = custom_bins
    )
    
    # Envelope calculation for circle boundaries
    lat_rad <- data$latitude * (pi / 180)
    lat_deltas <- data$avg_dist_to_neighbors_mi / 69.0
    lng_deltas <- data$avg_dist_to_neighbors_mi / (69.0 * cos(lat_rad))
    
    bound_lat_min <- min(data$latitude - lat_deltas, na.rm = TRUE)
    bound_lat_max <- max(data$latitude + lat_deltas, na.rm = TRUE)
    bound_lng_min <- min(data$longitude - lng_deltas, na.rm = TRUE)
    bound_lng_max <- max(data$longitude + lng_deltas, na.rm = TRUE)
    
    proxy %>%
      fitBounds(
        lng1 = bound_lng_min,
        lat1 = bound_lat_min,
        lng2 = bound_lng_max,
        lat2 = bound_lat_max,
        options = list(maxZoom = 18, padding = c(10, 10))
      ) %>%
      addCircles(
        data = data,
        lng = ~longitude, lat = ~latitude,
        radius = ~ avg_dist_to_neighbors_mi * 1609.34,
        color = "#222222", weight = 1.5,                 
        fillColor = ~pal(neighbor_avg_val),
        fillOpacity = 0.75,          
        popup = ~paste0("<strong>Neighbor Avg Value:</strong> $", neighbor_avg_val, "<br>",
                        "<strong>Avg Distance:</strong> ", avg_dist_to_neighbors_mi, " miles")
      ) %>% 
      addCircleMarkers(
        data = data,
        lng = ~longitude, lat = ~latitude,
        radius = 5, color = "#ffffff", weight = 1,
        fillColor = "black", fillOpacity = 1,
        popup = ~paste0("<strong>ttm_avg_rate:</strong> $", ttm_avg_rate, "<br>",
                        "<strong>Bedrooms:</strong> ", bedrooms, "<br>",
                        "<strong>Bathrooms:</strong> ", baths)
      ) %>%
      addLegend(
        pal = pal, 
        values = market_range, 
        title = "Neighbor Avg Val", 
        position = "bottomright",
        labFormat = labelFormat(prefix = "$", digits = 0, big.mark = ",")
      )
  })
}

# ==============================================================================
# 4. EXECUTION
# ==============================================================================
shinyApp(ui, server)