library(shiny)
library(tidyverse)
library(scales)
library(DT)

# ==============================================================================
# 1. DATA LOADING & PREPROCESSING (Runs once on app launch)
# ==============================================================================
# Look for the data next to app.R (how it is deployed on Posit Connect Cloud),
# otherwise fall back to the repo's data/ folder.
data_path <- if (file.exists("All_Listings_Data.csv")) "All_Listings_Data.csv" else "../../data/All_Listings_Data.csv"
Listings_Raw <- read_csv(data_path)

# Extract and expand amenity strings into dummy columns (0/1)
amenities_pivot <- Listings_Raw %>% 
  select(listing_id, amenities) %>% 
  separate_longer_delim(amenities, delim = ",") %>% 
  mutate(
    amenities = str_squish(amenities),
    amenities = str_replace_all(amenities, " ", "_")
  ) %>% 
  mutate(has_amenity = 1) %>% 
  pivot_wider(
    id_cols = c(listing_id),
    names_from = amenities,
    values_from = has_amenity,
    values_fill = 0,
    values_fn = max
  )

# Extract column names for amenities analysis
amenities_cols <- setdiff(names(amenities_pivot), "listing_id")

# Merge pivoted amenities back with full listing dataset
amenities_full <- inner_join(Listings_Raw, amenities_pivot, by = "listing_id") %>% 
  select(-amenities)

# Extract column names for boolean attributes
bool_cols <- names(amenities_full)[sapply(amenities_full, is.logical)]

# Clean up temporary memory
rm(Listings_Raw, amenities_pivot)

# ==============================================================================
# 2. USER INTERFACE (UI)
# ==============================================================================
ui <- fluidPage(
  titlePanel("AirROI Amenities & Attributes Impact Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3, 
      selectInput(
        "Input_Market", "Select Market:", 
        choices = c("Select a Market..." = "", 
                    "All Markets" = "ALL",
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
      h4("Saturation Filter"),
      sliderInput("Input_Saturation", "Saturation Range (%):", 
                  min = 0, max = 100, value = c(0, 100), step = 2.5, post = "%"),
      
      hr(),
      # --- Reset Button ---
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
      
      tabsetPanel(
        type = "tabs",
        tabPanel(
          "Amenity Rate Impact", 
          br(),
          h4("Amenity Rate Difference With Saturation"),
          DTOutput("amenities_table")
        ),
        tabPanel(
          "Attribute Rate Impact", 
          br(),
          h4("Attribute Rate Difference With Saturation"),
          DTOutput("bool_table")
        )
      )
    )
  )
)

# ==============================================================================
# 3. SERVER LOGIC
# ==============================================================================
server <- function(input, output, session) {
  
  # --- Reset Button Logic ---
  observeEvent(input$reset_btn, {
    updateSelectInput(session, "Input_Market", selected = "")
    updateSliderInput(session, "Input_Bedrooms", value = c(1, 16))
    updateSliderInput(session, "Input_Bath", value = c(1, 16))
    updateSliderInput(session, "Input_Saturation", value = c(0, 100))
  })
  
  # ----------------------------------------------------------------------------
  # A. Reactive Base Data Filter
  # ----------------------------------------------------------------------------
  filtered_base <- reactive({
    req(input$Input_Market != "")
    
    df <- amenities_full %>%
      filter(
        bedrooms >= input$Input_Bedrooms[1] & bedrooms <= input$Input_Bedrooms[2],
        baths >= input$Input_Bath[1] & baths <= input$Input_Bath[2],
        !is.na(ttm_avg_rate)
      )
    
    # Filter by market only if "All Markets" is not selected
    if (input$Input_Market != "ALL") {
      df <- df %>% filter(market == input$Input_Market)
    }
    
    df
  })
  
  # Banner notifications
  output$warning_msg <- renderUI({
    if (input$Input_Market == "") {
      h4("Please select a market (or 'All Markets') to generate the tables.", 
         style = "color: #31708f; font-weight: normal; margin-bottom: 20px; background-color: #d9edf7; padding: 12px; border-radius: 4px; border: 1px solid #bce8f1;")
    } else if (nrow(filtered_base()) == 0) {
      h4("No records found matching these criteria.", 
         style = "color: #d7191c; font-weight: bold; margin-bottom: 20px; background-color: #fbebeb; padding: 10px; border-radius: 4px;")
    } else {
      NULL
    }
  })
  
  # ----------------------------------------------------------------------------
  # B. Amenities Data Frame Calculation & Output
  # ----------------------------------------------------------------------------
  result_df_amenities <- reactive({
    df <- filtered_base()
    if (nrow(df) == 0) return(NULL)
    
    res <- map_dfr(amenities_cols, function(v) {
      if (!v %in% names(df)) return(NULL)
      vals <- df[[v]]
      rates <- df$ttm_avg_rate
      
      cnt_with <- sum(vals == 1, na.rm = TRUE)
      cnt_without <- sum(vals == 0, na.rm = TRUE)
      
      if ((cnt_with + cnt_without) == 0) return(NULL)
      
      tibble(
        Amenity = v,
        Avg_rate_without = mean(rates[vals == 0], na.rm = TRUE),
        Count_without = cnt_without,
        Avg_rate_with = mean(rates[vals == 1], na.rm = TRUE),
        Count_with = cnt_with
      )
    })
    
    if (is.null(res) || nrow(res) == 0) return(NULL)
    
    res %>% 
      mutate(
        Rate_diff = Avg_rate_with - Avg_rate_without,
        Count = Count_without + Count_with,
        Sat_pct = (Count_with / Count) * 100,
        Saturation = percent((Count_with / Count), accuracy = 0.1),
        across(where(is.numeric), ~ round(.x, 1))
      ) %>% 
      filter(
        Sat_pct >= input$Input_Saturation[1] & Sat_pct <= input$Input_Saturation[2]
      ) %>%
      drop_na(Rate_diff) %>% 
      arrange(desc(Rate_diff)) %>% 
      select(Amenity, Saturation, Count, Rate_diff, Avg_rate_with, Avg_rate_without)
  })
  
  output$amenities_table <- renderDT({
    req(result_df_amenities())
    datatable(
      result_df_amenities(),
      options = list(pageLength = 10, autoWidth = TRUE),
      rownames = FALSE
    )
  })
  
  # ----------------------------------------------------------------------------
  # C. Boolean Attributes Data Frame Calculation & Output
  # ----------------------------------------------------------------------------
  result_df_bool <- reactive({
    df <- filtered_base()
    if (nrow(df) == 0) return(NULL)
    
    res <- map_dfr(bool_cols, function(v) {
      if (!v %in% names(df)) return(NULL)
      vals <- df[[v]]
      rates <- df$ttm_avg_rate
      
      cnt_with <- sum(vals == TRUE | vals == 1, na.rm = TRUE)
      cnt_without <- sum(vals == FALSE | vals == 0, na.rm = TRUE)
      
      if ((cnt_with + cnt_without) == 0) return(NULL)
      
      tibble(
        Attribute = v,
        Avg_rate_without = mean(rates[vals == FALSE | vals == 0], na.rm = TRUE),
        Count_without = cnt_without,
        Avg_rate_with = mean(rates[vals == TRUE | vals == 1], na.rm = TRUE),
        Count_with = cnt_with
      )
    })
    
    if (is.null(res) || nrow(res) == 0) return(NULL)
    
    res %>% 
      mutate(
        Rate_diff = Avg_rate_with - Avg_rate_without,
        Count = Count_without + Count_with,
        Sat_pct = (Count_with / Count) * 100,
        Saturation = percent((Count_with / Count), accuracy = 0.1),
        across(where(is.numeric), ~ round(.x, 1))
      ) %>% 
      filter(
        Sat_pct >= input$Input_Saturation[1] & Sat_pct <= input$Input_Saturation[2]
      ) %>%
      drop_na(Rate_diff) %>% 
      arrange(desc(Rate_diff)) %>% 
      select(Attribute, Saturation, Count, Rate_diff, Avg_rate_with, Avg_rate_without)
  })
  
  output$bool_table <- renderDT({
    req(result_df_bool())
    datatable(
      result_df_bool(),
      options = list(pageLength = 10, autoWidth = TRUE),
      rownames = FALSE
    )
  })
}

# ==============================================================================
# 4. EXECUTION
# ==============================================================================
shinyApp(ui, server)