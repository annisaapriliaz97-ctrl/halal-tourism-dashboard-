# R/mod_map.R
# Interactive Leaflet Map Tab UI and Server - Dynamic Filter Integration

map_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(
      class = "mb-3",
      uiOutput(ns("map_header"))
    ),
    
    # Quick Zoom Bar & Info Note
    div(
      class = "d-flex justify-content-between align-items-center flex-wrap gap-2 mb-2",
      div(
        class = "map-zoom-bar",
        actionButton(ns("zoom_all"), "Zoom: All", class = "btn-zoom active"),
        actionButton(ns("zoom_jp"), "Japan", class = "btn-zoom"),
        actionButton(ns("zoom_fr"), "France", class = "btn-zoom"),
        actionButton(ns("zoom_kr"), "South Korea", class = "btn-zoom"),
        actionButton(ns("zoom_th"), "Thailand", class = "btn-zoom")
      ),
      div(
        uiOutput(ns("map_marker_count_badge"))
      )
    ),
    
    # Map Card
    div(
      class = "card p-0",
      div(
        style = "position: relative; height: 680px; width: 100%;",
        leaflet::leafletOutput(ns("leaflet_map"), height = "100%", width = "100%"),
        uiOutput(ns("map_empty_overlay"))
      )
    ),
    
    # Performance & Thinning Note
    div(
      class = "chart-caption mt-2",
      uiOutput(ns("map_thinning_note"))
    )
  )
}

map_server <- function(id, selected_lang, filtered_data, selected_country, selected_category) {
  moduleServer(id, function(input, output, session) {
    lang <- reactive({ selected_lang() })
    
    output$map_header <- renderUI({
      cntry <- selected_country()
      catg <- selected_category()
      
      div(
        h3(class = "m-0", style = "font-family: var(--font-heading); color: var(--dark-navy); font-weight: 700;",
           tr("map_title", lang())),
        p(class = "text-muted m-0 mt-1",
          sprintf("Displaying geographic clusters for %s | %s",
                  ifelse(cntry == "All", "All Countries", cntry),
                  ifelse(catg == "All", "All Categories", catg)))
      )
    })
    
    output$map_marker_count_badge <- renderUI({
      pts <- map_points()
      span(class = "badge bg-light text-muted border",
           icon("map-marker-alt"), sprintf(" %s Point Markers Rendered", format(nrow(pts), big.mark = ",")))
    })
    
    output$map_thinning_note <- renderUI({
      tr("map_sample_note", lang())
    })
    
    # Extract map points from filtered_data()
    # (keeps all mosques, restaurants, Asian destinations, and the stratified 12,000 France sample)
    map_points <- reactive({
      df <- filtered_data()
      if (nrow(df) == 0) return(df)
      df[df$is_map_point, ]
    })
    
    # Empty overlay if 0 points
    output$map_empty_overlay <- renderUI({
      pts <- map_points()
      if (nrow(pts) == 0) {
        div(
          style = "position: absolute; top: 35%; left: 15%; right: 15%; z-index: 1000; background: rgba(255,255,255,0.95); border: 2px dashed #5798D7; border-radius: 12px; padding: 2rem; text-align: center; box-shadow: 0 4px 20px rgba(0,0,0,0.15);",
          h4(class = "text-danger m-0 mb-2", icon("search-minus"), " No Points Found"),
          p(class = "text-muted m-0", "No map markers match the selected combination of Country and Category. Please adjust your filter selections above.")
        )
      } else {
        NULL
      }
    })
    
    # Render Base Leaflet Map
    output$leaflet_map <- leaflet::renderLeaflet({
      leaflet::leaflet(options = leaflet::leafletOptions(preferCanvas = TRUE)) %>%
        leaflet::addProviderTiles(
          leaflet::providers$CartoDB.Positron,
          group = "CartoDB Light (Default)"
        ) %>%
        leaflet::addTiles(
          group = "OpenStreetMap"
        ) %>%
        leaflet.extras::addFullscreenControl(position = "topleft") %>%
        leaflet::addScaleBar(position = "bottomleft") %>%
        leaflet::addLayersControl(
          baseGroups = c("CartoDB Light (Default)", "OpenStreetMap"),
          options = leaflet::layersControlOptions(collapsed = TRUE)
        ) %>%
        leaflet::setView(lng = 50, lat = 30, zoom = 3)
    })
    
    # Observe filtered data and update markers
    observe({
      pts <- map_points()
      
      proxy <- tryCatch(
        leaflet::leafletProxy("leaflet_map", session),
        error = function(e) NULL
      )
      if (is.null(proxy) || is.null(proxy$session)) return()
      
      proxy %>%
        leaflet::clearMarkerClusters() %>%
        leaflet::clearMarkers()
      
      if (nrow(pts) == 0) return()
      
      # Auto-center map on filtered country if specific country selected
      cntry <- selected_country()
      if (cntry == "Japan") {
        proxy %>% leaflet::setView(lng = 138.25, lat = 36.20, zoom = 6)
      } else if (cntry == "France") {
        proxy %>% leaflet::setView(lng = 2.21, lat = 46.60, zoom = 6)
      } else if (cntry == "South Korea") {
        proxy %>% leaflet::setView(lng = 127.76, lat = 35.90, zoom = 7)
      } else if (cntry == "Thailand") {
        proxy %>% leaflet::setView(lng = 100.99, lat = 13.73, zoom = 6)
      }
      
      # Popup builder
      make_popup <- function(p) {
        cat_class <- if (p$category == "Mosque") "mosque" else if (p$category == "Halal restaurant") "restaurant" else "destination"
        
        body_rows <- paste0(
          "<div class='map-popup-row'><span class='map-popup-label'>Category:</span><span class='map-popup-val'>", p$category, "</span></div>",
          if (!is.na(p$subtype) && p$subtype != "") paste0("<div class='map-popup-row'><span class='map-popup-label'>Subtype:</span><span class='map-popup-val'>", htmltools::htmlEscape(p$subtype), "</span></div>") else "",
          if (!is.na(p$province_or_region) && p$province_or_region != "") paste0("<div class='map-popup-row'><span class='map-popup-label'>Location:</span><span class='map-popup-val'>", htmltools::htmlEscape(p$province_or_region), ", ", p$country, "</span></div>") else paste0("<div class='map-popup-row'><span class='map-popup-label'>Country:</span><span class='map-popup-val'>", p$country, "</span></div>"),
          "<div class='map-popup-row'><span class='map-popup-label'>Coordinates:</span><span class='map-popup-val'>", sprintf("%.4f, %.4f", p$latitude, p$longitude), "</span></div>",
          if (!is.na(p$coord_accuracy)) paste0("<div class='map-popup-row'><span class='map-popup-label'>Coord Accuracy:</span><span class='map-popup-val'>", htmltools::htmlEscape(p$coord_accuracy), "</span></div>") else "",
          if (!is.na(p$halal_status)) paste0("<div class='map-popup-row'><span class='map-popup-label'>Halal Status:</span><span class='map-popup-val'>", htmltools::htmlEscape(p$halal_status), "</span></div>") else "",
          if (!is.na(p$dist_mosque_km)) paste0("<div class='map-popup-row'><span class='map-popup-label'>Nearest Mosque:</span><span class='map-popup-val'>", sprintf("%.2f km", p$dist_mosque_km), "</span></div>") else "",
          if (!is.na(p$dist_halal_km)) paste0("<div class='map-popup-row'><span class='map-popup-label'>Nearest Halal Food:</span><span class='map-popup-val'>", sprintf("%.2f km", p$dist_halal_km), "</span></div>") else "",
          "<div class='map-popup-row'><span class='map-popup-label'>Source Table:</span><span class='map-popup-val text-muted'>", p$source_table, "</span></div>"
        )
        
        paste0(
          "<div class='map-popup-content-wrapper'>",
          "<div class='map-popup-header ", cat_class, "'>", htmltools::htmlEscape(p$name), "</div>",
          "<div class='map-popup-body'>", body_rows, "</div>",
          "</div>"
        )
      }
      
      cols <- ifelse(pts$category == "Mosque", "#8F9930",
                     ifelse(pts$category == "Halal restaurant", "#3B7BBF", "#183B63"))
      
      popups <- sapply(1:nrow(pts), function(i) make_popup(pts[i, ]))
      
      proxy %>%
        leaflet::addCircleMarkers(
          data = pts,
          lng = ~longitude,
          lat = ~latitude,
          radius = 5,
          color = cols,
          stroke = TRUE,
          weight = 1,
          opacity = 0.8,
          fillColor = cols,
          fillOpacity = 0.6,
          popup = popups,
          clusterOptions = leaflet::markerClusterOptions(
            maxClusterRadius = 40,
            spiderfyOnMaxZoom = TRUE,
            showCoverageOnHover = FALSE
          )
        )
    })
    
    # Quick Zoom Observers
    observeEvent(input$zoom_all, {
      leaflet::leafletProxy("leaflet_map") %>% leaflet::setView(lng = 50, lat = 30, zoom = 3)
    })
    observeEvent(input$zoom_jp, {
      leaflet::leafletProxy("leaflet_map") %>% leaflet::setView(lng = 138.25, lat = 36.20, zoom = 6)
    })
    observeEvent(input$zoom_fr, {
      leaflet::leafletProxy("leaflet_map") %>% leaflet::setView(lng = 2.21, lat = 46.60, zoom = 6)
    })
    observeEvent(input$zoom_kr, {
      leaflet::leafletProxy("leaflet_map") %>% leaflet::setView(lng = 127.76, lat = 35.90, zoom = 7)
    })
    observeEvent(input$zoom_th, {
      leaflet::leafletProxy("leaflet_map") %>% leaflet::setView(lng = 100.99, lat = 13.73, zoom = 6)
    })
  })
}
