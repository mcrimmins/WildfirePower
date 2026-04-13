# ==============================================================================
# Application: Wildfire Explorer: WFIGS + NASA FIRMS Analytics
# Author:      Mike Crimmins/Gemini-Pro
# Date:        04/13/26
# Version:     1.0
#
# Description: 
#   An interactive R Shiny dashboard that merges WFIGS (Wildland Fire 
#   Incident Management System) interagency fire perimeters with near real-time 
#   satellite hotspot data from NASA FIRMS. Allows users to explore historical
#   and active fires, view spatial footprints, and analyze Fire Radiative 
#   Power (FRP) over time.
#
# Data Sources:
#   - Base Polygons: WFIGS Simplified GeoPackage
#   - https://data-nifc.opendata.arcgis.com/datasets/nifc::wfigs-interagency-fire-perimeters/about
#   - Active Hotspots: NASA FIRMS API (VIIRS SNPP NRT/SP)
#
# Setup Instructions:
#   - This app requires a NASA FIRMS API key to fetch satellite data.
#   - The key MUST be stored in a project-level .Renviron file in the format:
#     FIRMS_MAP_KEY=your_api_key_here
# ==============================================================================


library(shiny)
library(sf)
library(leaflet)
library(dplyr)
library(readr)
library(httr)
library(plotly)

# --- GLOBAL CONFIG & DATA ---
FIRMS_MAP_KEY <- Sys.getenv("FIRMS_MAP_KEY")

gpkg_path <- "./data/WFIGS_simplified.gpkg" 
fires_poly <- st_read(gpkg_path, quiet = TRUE)
fires_poly <- st_transform(fires_poly, 4326)

if("poly_IncidentName" %in% names(fires_poly)) {
  fires_poly <- fires_poly %>% rename(IncidentName = poly_IncidentName)
}
if("poly_GISAcres" %in% names(fires_poly)) {
  fires_poly <- fires_poly %>% rename(GISAcres = poly_GISAcres)
}

if(!("FireYear" %in% names(fires_poly))) {
  fires_poly$FireYear <- as.numeric(format(as.Date(fires_poly$attr_FireDiscoveryDateTime), "%Y"))
}

# --- ADD UNIQUE IDs & LABELS ---
fires_poly <- fires_poly %>%
  mutate(
    AppUID = paste0("fire_ID_", row_number()), # Creates a strict, unique ID for every polygon
    DropdownLabel = paste0(IncidentName, " (", formatC(round(GISAcres, 0), format="d", big.mark=","), " ac)")
  )

available_years <- sort(unique(fires_poly$FireYear[!is.na(fires_poly$FireYear)]), decreasing = TRUE)

# --- UI ---
ui <- fluidPage(
  titlePanel("Wildfire Explorer: WFIGS + NASA FIRMS Analytics"),
  
  sidebarLayout(
    sidebarPanel(
      helpText("1. Filter by Year to speed up map loading."),
      selectInput("fire_year", "Select Fire Year:", choices = available_years, selected = available_years[1]),
      
      helpText("2. Select a Fire Perimeter (or click one on the map!)."),
      selectizeInput("fire_name", "Select Fire:", choices = NULL, options = list(placeholder = 'Type a fire name')),
      
      helpText("3. Date range (Auto-populates from WFIGS discovery & containment dates)."),
      dateInput("start_date", "Start Date:", value = Sys.Date() - 30),
      dateInput("end_date", "End Date (Containment):", value = Sys.Date()),
      
      actionButton("fetch_btn", "Fetch FIRMS Data", class = "btn-primary", width = "100%"),
      
      hr(),
      radioButtons("color_by", "FIRMS Point Color:", 
                   choices = c("Days Since Discovery" = "days", "FRP (Intensity)" = "frp"),
                   inline = TRUE),
      
      hr(),
      strong("Status:"),
      textOutput("status_msg"),
      
      # --- NEW DATA SOURCES SECTION ---
      hr(),
      tags$div(
        style = "font-size: 0.85em; color: #666;",
        tags$b("Data Sources:"),
        tags$ul(style = "padding-left: 15px; margin-top: 5px;",
                tags$li(tags$b("WFIGS:"), " Interagency wildland fire perimeters and incident attributes."),
                tags$li(tags$b("NASA FIRMS:"), " Near real-time thermal anomalies (VIIRS sensor) and Fire Radiative Power (FRP).")
        )
      )
    ),
    
    mainPanel(
      leafletOutput("fire_map", height = "500px"),
      br(),
      plotlyOutput("frp_plot", height = "450px")
    )
  )
)

# --- SERVER ---
server <- function(input, output, session) {
  
  status <- reactiveVal("Ready.")
  output$status_msg <- renderText({ status() })
  
  firms_data_reactive <- reactiveVal(NULL)
  
  # --- 1. INITIALIZE EMPTY MAP ---
  output$fire_map <- renderLeaflet({
    leaflet() %>%
      addProviderTiles(providers$Esri.WorldTopoMap, group = "Terrain") %>%
      addProviderTiles(providers$Esri.WorldImagery, group = "Satellite") %>%
      addLayersControl(
        baseGroups = c("Terrain", "Satellite"),
        options = layersControlOptions(collapsed = FALSE)
      ) %>%
      setView(lng = -98, lat = 39, zoom = 4)
  })
  
  # --- 2. UPDATE DATA BASED ON YEAR FILTER ---
  # --- 2. UPDATE DATA BASED ON YEAR FILTER ---
  observeEvent(input$fire_year, {
    req(input$fire_year)
    
    load_msg <- showNotification("Loading perimeters for the selected year. Please wait...", 
                                 duration = NULL, type = "message", closeButton = FALSE)
    on.exit(removeNotification(load_msg), add = TRUE)
    
    year_data <- fires_poly %>% 
      filter(FireYear == as.numeric(input$fire_year)) %>%
      arrange(desc(GISAcres)) # Sort by size so biggest fires are at the top of the list
    
    # Create a named vector: User sees DropdownLabel, App uses AppUID
    year_choices <- setNames(year_data$AppUID, year_data$DropdownLabel)
    
    updateSelectizeInput(session, "fire_name", choices = year_choices)
    
    leafletProxy("fire_map") %>%
      clearGroup("national_fires") %>%
      clearGroup("highlight") %>% 
      clearMarkers() %>% 
      addPolygons(
        data = year_data,
        group = "national_fires",
        fillColor = "#ff7f00", 
        color = "#cc4400",
        weight = 1,
        fillOpacity = 0.4,
        layerId = ~AppUID, # CRITICAL UPDATE: Map clicks now return the AppUID!
        label = ~DropdownLabel
      )
  })
  
  # --- 3. CAPTURE MAP CLICKS ---
  observeEvent(input$fire_map_shape_click, {
    click <- input$fire_map_shape_click
    req(click$id)
    
    # BUG FIX: Removed server = TRUE
    updateSelectizeInput(session, "fire_name", selected = click$id)
  })
  
  # --- 4. AUTO-ZOOM & HIGHLIGHT ---
  observeEvent(input$fire_name, {
    req(input$fire_name)
    
    firms_data_reactive(NULL)
    leafletProxy("fire_map") %>% removeControl("fire_legend") %>% clearMarkers()
    
    # Search by our strict Unique ID instead of name. (slice(1) is no longer needed since it's perfectly unique!)
    selected <- fires_poly %>% filter(AppUID == input$fire_name)
    if(nrow(selected) == 0) return()
    
    # Update side panel dates
    if("attr_FireDiscoveryDateTime" %in% names(selected)) {
      raw_start <- selected$attr_FireDiscoveryDateTime
      if(!is.na(raw_start) && length(raw_start) > 0) {
        fire_start <- as.Date(raw_start)
        updateDateInput(session, "start_date", value = fire_start)
        
        if("attr_ContainmentDateTime" %in% names(selected) && !is.na(selected$attr_ContainmentDateTime)) {
          fire_end <- as.Date(selected$attr_ContainmentDateTime)
          updateDateInput(session, "end_date", value = fire_end)
        } else {
          updateDateInput(session, "end_date", value = min(fire_start + 14, Sys.Date()))
        }
      }
    }
    
    # --- BUILD DYNAMIC HTML POPUP ---
    popup_html <- paste0(
      "<div style='font-family: Arial, sans-serif; font-size: 13px;'>",
      "<b style='font-size: 15px; color: #cc4400;'>", selected$IncidentName, "</b><br>",
      "<hr style='margin: 5px 0;'>",
      "<b>Acres:</b> ", formatC(round(selected$GISAcres, 0), format="d", big.mark=","), "<br>"
    )
    
    if ("attr_IncidentTypeCategory" %in% names(selected)) {
      inc_type <- ifelse(!is.na(selected$attr_IncidentTypeCategory), selected$attr_IncidentTypeCategory, "Unknown")
      popup_html <- paste0(popup_html, "<b>Type:</b> ", inc_type, "<br>")
    }
    
    if ("attr_FireCause" %in% names(selected)) {
      cause <- ifelse(!is.na(selected$attr_FireCause), selected$attr_FireCause, "Unknown")
      popup_html <- paste0(popup_html, "<b>Cause:</b> ", cause, "<br>")
    }
    
    if ("attr_FireDiscoveryDateTime" %in% names(selected)) {
      disc_date <- ifelse(!is.na(selected$attr_FireDiscoveryDateTime), as.character(as.Date(selected$attr_FireDiscoveryDateTime)), "Unknown")
      popup_html <- paste0(popup_html, "<b>Discovered:</b> ", disc_date, "<br>")
    }
    
    if ("attr_ContainmentDateTime" %in% names(selected)) {
      cont_date <- ifelse(!is.na(selected$attr_ContainmentDateTime), as.character(as.Date(selected$attr_ContainmentDateTime)), "Not Contained")
      popup_html <- paste0(popup_html, "<b>Contained:</b> ", cont_date, "<br>")
    }
    
    popup_html <- paste0(popup_html, "</div>")
    # --------------------------------
    
    bbox <- st_bbox(selected)
    
    leafletProxy("fire_map") %>%
      clearGroup("highlight") %>% 
      addPolygons(
        data = selected, 
        group = "highlight",
        color = "#00FFFF", 
        fillColor = "#00FFFF", 
        fillOpacity = 0.1, 
        weight = 4,
        popup = popup_html # Inject our custom HTML string here!
      ) %>%
      fitBounds(lng1 = bbox[["xmin"]], lat1 = bbox[["ymin"]], 
                lng2 = bbox[["xmax"]], lat2 = bbox[["ymax"]])
  })
  
  # --- 5. FETCH FIRMS DATA ---
  observeEvent(input$fetch_btn, {
    req(input$fire_name)
    firms_data_reactive(NULL)
    leafletProxy("fire_map") %>% clearMarkers() %>% removeControl("fire_legend")
    
    if (FIRMS_MAP_KEY == "") {
      status("Error: FIRMS_MAP_KEY is missing from your .Renviron file.")
      return()
    }
    
    selected <- fires_poly %>% filter(AppUID == input$fire_name)
    if(nrow(selected) == 0) return()
    
    bbox <- st_bbox(selected)
    nasa_bbox <- paste(
      round(bbox["xmin"] - 0.05, 4), round(bbox["ymin"] - 0.05, 4), 
      round(bbox["xmax"] + 0.05, 4), round(bbox["ymax"] + 0.05, 4), sep = ","
    )
    
    current_date <- input$start_date
    final_end_date <- input$end_date
    all_chunks <- list()
    
    if(final_end_date < current_date) {
      status("Error: End date must be after start date.")
      return()
    }
    if(as.numeric(final_end_date - current_date) > 90) {
      status("Warning: Date range capped at 90 days to prevent API bans.")
      final_end_date <- current_date + 90
    }
    
    status("Fetching chunks from NASA FIRMS...")
    
    withProgress(message = 'Downloading data...', value = 0, {
      total_days <- as.numeric(final_end_date - current_date) + 1
      days_processed <- 0
      
      while(current_date <= final_end_date) {
        chunk_days <- min(5, as.numeric(final_end_date - current_date) + 1)
        days_old <- as.numeric(Sys.Date() - current_date)
        source_sensor <- if(days_old > 60) "VIIRS_SNPP_SP" else "VIIRS_SNPP_NRT"
        
        firms_url <- paste0(
          "https://firms.modaps.eosdis.nasa.gov/api/area/csv/",
          FIRMS_MAP_KEY, "/", source_sensor, "/", 
          nasa_bbox, "/", chunk_days, "/", current_date
        )
        
        tryCatch({
          response <- httr::GET(firms_url)
          if (httr::status_code(response) == 200) {
            csv_text <- httr::content(response, as = "text", encoding = "UTF-8")
            chunk_data <- suppressMessages(read_csv(csv_text))
            if (!("error" %in% names(chunk_data)) && nrow(chunk_data) > 0) {
              all_chunks[[as.character(current_date)]] <- chunk_data
            }
          }
        }, error = function(e) {})
        
        current_date <- current_date + chunk_days
        days_processed <- days_processed + chunk_days
        incProgress(chunk_days / total_days, detail = paste("Processed up to", current_date))
      }
    })
    
    if (length(all_chunks) == 0) {
      status("No hotspots found in this entire date range.")
      return()
    }
    
    firms_data <- dplyr::bind_rows(all_chunks)
    firms_data <- firms_data %>% distinct(latitude, longitude, acq_date, acq_time, .keep_all = TRUE)
    
    firms_data$days_since_start <- as.numeric(as.Date(firms_data$acq_date) - min(as.Date(firms_data$acq_date)))
    firms_data_reactive(firms_data)
    status(paste("Success! Loaded", nrow(firms_data), "total hotspots across the date range."))
  })
  
  # --- 6. DYNAMIC MAP POINTS ---
  observe({
    req(firms_data_reactive(), input$color_by)
    df <- firms_data_reactive()
    firms_sf <- st_as_sf(df, coords = c("longitude", "latitude"), crs = 4326)
    
    if (input$color_by == "days") {
      pal <- colorNumeric(palette = "YlOrRd", domain = df$days_since_start)
      plot_val <- df$days_since_start
      legend_title <- "Days Since Discovery"
    } else {
      pal <- colorNumeric(palette = "YlOrRd", domain = df$frp)
      plot_val <- df$frp
      legend_title <- "FRP (MW)"
    }
    
    leafletProxy("fire_map") %>%
      clearMarkers() %>%
      removeControl("fire_legend") %>%
      addCircleMarkers(
        data = firms_sf,
        radius = 4, 
        color = ~pal(plot_val),
        stroke = TRUE, weight = 1, fillOpacity = 0.8,
        popup = ~paste("<b>Date:</b>", acq_date, "<br><b>Time:</b>", acq_time, 
                       "<br><b>FRP:</b>", frp, "MW")
      ) %>%
      addLegend("bottomright", pal = pal, values = plot_val,
                title = legend_title, opacity = 1, layerId = "fire_legend")
  })
  
  # --- 7. INTERACTIVE PLOTLY SUBPLOT ---
  output$frp_plot <- renderPlotly({
    req(firms_data_reactive())
    df <- firms_data_reactive()
    df$acq_date <- as.Date(df$acq_date)
    
    daily_counts <- df %>%
      group_by(acq_date) %>%
      summarize(detections = n(), .groups = 'drop')
    
    p1 <- plot_ly(daily_counts, x = ~acq_date, y = ~detections, type = 'bar', 
                  name = 'Daily Count', marker = list(color = '#ffaa00'),
                  hovertemplate = "Date: %{x}<br>Detections: %{y}<extra></extra>") %>%
      layout(yaxis = list(title = "Total Detections"))
    
    p2 <- plot_ly(df, x = ~acq_date, y = ~frp, type = 'box', 
                  name = 'FRP', marker = list(color = '#cc0000', size = 3),
                  line = list(color = '#880000')) %>%
      layout(yaxis = list(title = "FRP (MW)"))
    
    subplot(p1, p2, nrows = 2, shareX = TRUE, titleY = TRUE) %>%
      layout(
        title = "Daily Fire Detections & Radiative Power",
        xaxis = list(title = "Acquisition Date"),
        showlegend = FALSE,
        hovermode = "closest" 
      )
  })
}

shinyApp(ui = ui, server = server)