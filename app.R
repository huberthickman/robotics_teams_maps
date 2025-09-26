# app.R
# install.packages(c("shiny","readxl","dplyr","stringr","leaflet","htmltools","tidygeocoder","DT"))

library(shiny)
library(readxl)
library(dplyr)
library(stringr)
library(leaflet)
library(htmltools)
library(tidygeocoder)
library(DT)

# ---------- Hard-coded inputs ----------
FILE_PATH  <- "RE-V5RC-25-9933-Teams-2025-09-26.xls"  # change if needed
SHEET_NAME <- NULL   # NULL = use first sheet; or set to "Sheet1"
USE_LATLON <- FALSE  # TRUE if your sheet already has Lat/Lon columns
LAT_COL    <- "Latitude"   # only used when USE_LATLON=TRUE
LON_COL    <- "Longitude"  # only used when USE_LATLON=TRUE
# Optional: persist geocodes between runs (writes an RDS next to the app)
GEO_CACHE_FILE <- "geocode_cache.rds"

`%||%` <- function(a, b) if (is.null(a) || is.na(a)) b else a

# ---------- Helpers ----------
find_col <- function(cols, patterns) {
  lc <- tolower(cols)
  for (p in patterns) {
    hit <- which(stringr::str_detect(lc, p))
    if (length(hit)) return(cols[hit[1]])
  }
  NA_character_
}

read_sheet <- function(path, sheet = NULL) {
  if (is.null(sheet)) {
    sheet <- excel_sheets(path = path)[1]
  }
  suppressWarnings(read_excel(path, sheet = sheet))
}

load_geo_cache <- function() {
  if (file.exists(GEO_CACHE_FILE)) {
    tryCatch(readRDS(GEO_CACHE_FILE), error = function(e) tibble(location_std=character(), lat=numeric(), lon=numeric()))
  } else tibble(location_std=character(), lat=numeric(), lon=numeric())
}

save_geo_cache <- function(cache_tbl) {
  tryCatch(saveRDS(cache_tbl, GEO_CACHE_FILE), error = function(e) invisible(NULL))
}

# ---------- UI ----------
ui <- fluidPage(
  tags$head(tags$style(HTML("
    .leaflet-container { min-height: 75vh; }
    .small-note { color:#666; font-size: 12px; }
  "))),
  titlePanel("Robotics Teams @ Meet — USA Map"),
  fluidRow(
    column(
      4,
      strong("Source file:"), span(FILE_PATH),
      br(), span("Sheet: ", SHEET_NAME %||% "(first sheet)"),
      br(), br(),
      actionButton("regeo", "Re-geocode All Locations"),
      tags$p(class = "small-note",
             "Expected columns (case-insensitive): Team Name, Organization, Location.",
             br(), "Multiple teams at the same location are combined into one marker; hover shows them all.")
    ),
    column(
      8,
      leafletOutput("map", height = "75vh"),
      br(),
      tabsetPanel(
        tabPanel("Preview", DTOutput("preview_dt")),
        tabPanel("Matched Columns", verbatimTextOutput("col_info"))
      )
    )
  )
)

# ---------- Server ----------
server <- function(input, output, session) {
  # Read once at startup
  raw_df <- reactive({
    validate(need(file.exists(FILE_PATH), paste0("File not found: ", FILE_PATH)))
    read_sheet(FILE_PATH, SHEET_NAME)
  })
  
  # Detect key columns
  key_cols <- reactive({
    df <- raw_df()
    cols <- colnames(df)
    team_col <- find_col(cols, c("^team\\s*name$", "team.?name", "^team$", "team.?number|team\\s*#"))
    org_col  <- find_col(cols, c("^organization$", "org(anization)?", "school|club|sponsor"))
    loc_col  <- find_col(cols, c("^location$", "city|town|place|address|site|venue"))
    list(team = team_col, org = org_col, loc = loc_col)
  })
  
  output$col_info <- renderText({
    cols <- key_cols()
    paste0(
      "Detected columns:\n",
      "- Team: ", cols$team %||% "<not found>", "\n",
      "- Organization: ", cols$org %||% "<not found>", "\n",
      "- Location: ", cols$loc %||% "<not found>", "\n",
      if (USE_LATLON) paste0("- Latitude: ", LAT_COL, "\n- Longitude: ", LON_COL, "\n") else ""
    )
  })
  
  output$preview_dt <- renderDT({
    datatable(head(raw_df(), 15), options = list(pageLength = 15, scrollX = TRUE))
  })
  
  # Persistent geocode cache
  geo_cache <- reactiveVal(load_geo_cache())
  
  observeEvent(input$regeo, {
    # Clear cache and recompute via map_data() dependency
    geo_cache(tibble(location_std=character(), lat=numeric(), lon=numeric()))
    save_geo_cache(geo_cache())
    showNotification("Cleared geocode cache. Rebuilding after data prep…", type = "message")
  })
  
  # Prepare map data
  map_data <- reactive({
    df <- raw_df()
    cols <- key_cols()
    validate(
      need(!is.na(cols$team), "Couldn't find a 'Team Name' column."),
      need(!is.na(cols$org),  "Couldn't find an 'Organization' column."),
      need(!is.na(cols$loc),  "Couldn't find a 'Location' column.")
    )
    
    w <- df %>%
      mutate(
        .team = as.character(.data[[cols$team]]),
        .org  = as.character(.data[[cols$org]]),
        .loc  = as.character(.data[[cols$loc]])
      ) %>%
      mutate(across(c(.team, .org, .loc), ~str_squish(.))) %>%
      filter(!is.na(.team), !is.na(.org), !is.na(.loc), .team != "", .org != "", .loc != "")
    
    if (USE_LATLON && LAT_COL %in% names(df) && LON_COL %in% names(df)) {
      w <- w %>%
        mutate(lat = suppressWarnings(as.numeric(df[[LAT_COL]])),
               lon = suppressWarnings(as.numeric(df[[LON_COL]]))) %>%
        filter(!is.na(lat), !is.na(lon))
    } else {
      # Bias to U.S. by appending ', USA' if not already present
      w <- w %>% mutate(location_std = ifelse(str_detect(.loc, "(?i)\\bUSA|United States\\b"), .loc, paste0(.loc, ", USA")))
      
      cache <- geo_cache()
      
      # Which locations need geocoding?
      to_geo <- w %>% distinct(location_std)
      if (nrow(cache) > 0) {
        to_geo <- to_geo %>% anti_join(cache, by = "location_std")
      }
      
      if (nrow(to_geo) > 0) {
        showNotification(paste("Geocoding", nrow(to_geo), "unique locations…"), type = "message", duration = 5)
        geo_new <- to_geo %>%
          geocode(address = location_std, method = "arcgis", lat = lat, long = lon, timeout = 10)
        
        # Fallback to OSM when ArcGIS misses
        if (any(is.na(geo_new$lat))) {
          miss <- geo_new %>% filter(is.na(lat)) %>% select(location_std)
          if (nrow(miss) > 0) {
            geo_fix <- miss %>% geocode(address = location_std, method = "osm", lat = lat, long = lon, timeout = 15)
            geo_new <- geo_new %>% rows_update(geo_fix, by = "location_std")
          }
        }
        
        cache <- bind_rows(cache, geo_new %>% select(location_std, lat, lon)) %>%
          distinct(location_std, .keep_all = TRUE)
        geo_cache(cache)
        save_geo_cache(cache)
      }
      
      w <- w %>%
        left_join(geo_cache(), by = "location_std") %>%
        filter(!is.na(lat), !is.na(lon))
    }
    
    # Aggregate teams at identical coordinates
    w %>%
      group_by(lat, lon, .loc) %>%
      summarise(
        team_count = n(),
        team_list = paste0("• ", .team, " (", .org, ")", collapse = "<br>"),
        .groups = "drop"
      ) %>%
      mutate(
        label_html = paste0(
          "<div style='font-size:12px'>",
          "<b>", htmlEscape(.loc), "</b><br/>",
          ifelse(team_count > 1,
                 paste0(team_count, " teams here:<br/>", team_list),
                 team_list),
          "</div>"
        )
      )
  })
  
  output$map <- renderLeaflet({
    leaflet(options = leafletOptions(worldCopyJump = FALSE)) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      setView(lng = -98.5795, lat = 39.8283, zoom = 4)
  })
  
  observeEvent(map_data(), {
    md <- map_data()
    req(nrow(md) > 0)
    pal <- colorFactor("Set1", domain = md$team_count)
    
    leafletProxy("map") %>%
      clearMarkers() %>%
      clearMarkerClusters() %>%
      addCircleMarkers(
        data = md,
        lng = ~lon, lat = ~lat,
        radius = ~pmin(16, 6 + 2 * log1p(team_count)),
        stroke = TRUE, weight = 1, fillOpacity = 0.7,
        color = "#444", fillColor = ~pal(team_count),
        label = ~lapply(label_html, HTML),   # hover
        popup = ~lapply(label_html, HTML),   # click (same content)
        clusterOptions = markerClusterOptions(
          spiderfyOnEveryZoom = TRUE,
          showCoverageOnHover = FALSE,
          removeOutsideVisibleBounds = TRUE
        )
      ) %>%
      fitBounds(lng1 = min(md$lon) - 0.5, lat1 = min(md$lat) - 0.5,
                lng2 = max(md$lon) + 0.5, lat2 = max(md$lat) + 0.5)
  })
}

shinyApp(ui, server)
