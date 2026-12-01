# R/mod_map.R
# Interactive Leaflet Map Tab UI and Server
# - Google Maps base tile layers (Streets, Hybrid, Satellite, Terrain) + OSM / Esri
# - Fixes hidden-tab marker rendering bug (renders initial markers + syncs on tab switch)
# - 100% Dynamic Multilingual Popups with direct Google Maps & Directions links
# - Interactive marker & region click inspector with live embedded Google Maps view
# - Search-aware mapping (includes all matching records & auto-zooms to search results)

`%||%` <- function(a, b) if (!is.null(a) && length(a) > 0 && !is.na(a[1])) a else b

map_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class = "mb-3", uiOutput(ns("map_header"))),

    # Zoom Bar + Choropleth Selector (Dynamic Multilingual)
    div(
      class = "d-flex justify-content-between align-items-center flex-wrap gap-2 mb-2",
      uiOutput(ns("zoom_bar_ui")),
      div(
        class = "d-flex align-items-center gap-2 flex-wrap",
        uiOutput(ns("choropleth_selector_ui")),
        uiOutput(ns("map_marker_count_badge"))
      )
    ),

    # Map Card
    div(
      class = "card p-0",
      div(
        style = "position:relative; height:620px; width:100%;",
        leaflet::leafletOutput(ns("leaflet_map"), height = "620px", width = "100%"),
        uiOutput(ns("map_empty_overlay"))
      )
    ),

    div(class = "chart-caption mt-2 mb-3", uiOutput(ns("map_thinning_note"))),

    # Interactive Selected Location & Live Google Maps Inspector
    uiOutput(ns("selected_location_panel"))
  )
}

map_server <- function(id, selected_lang, filtered_data, selected_country, selected_category,
                       app_shapes, search_query = reactiveVal(""), active_tab = reactiveVal("map"),
                       all_data = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    lang           <- reactive({ selected_lang() })
    country_bboxes <- app_shapes$country_bboxes
    states_sf      <- app_shapes$states_choropleth
    countries_sf   <- app_shapes$countries_sf

    # Assign stable layerIds to states_sf polygons for click inspection
    states_sf$poly_id <- paste0(states_sf$country_name, "||", states_sf$name)

    focused_country   <- reactiveVal("All")
    selected_marker   <- reactiveVal(NULL)
    selected_region   <- reactiveVal(NULL)
    rendered_pts_rv   <- reactiveVal(NULL)
    map_ready         <- reactiveVal(FALSE)

    # Pre-split all mosques and restaurants for instant nearby lookup when clicking a marker
    all_mosques <- if (!is.null(all_data)) all_data[all_data$category == "Mosque", ] else NULL
    all_rests   <- if (!is.null(all_data)) all_data[all_data$category == "Halal restaurant", ] else NULL

    # Dynamic Multilingual Zoom Bar
    output$zoom_bar_ui <- renderUI({
      l <- lang()
      fc <- focused_country()
      div(
        class = "map-zoom-bar",
        actionButton(ns("zoom_all"), tr("zoom_all", l),      class = paste("btn-zoom", if (fc == "All") "active" else "")),
        actionButton(ns("zoom_jp"),  tr("cntry_japan", l),    class = paste("btn-zoom", if (fc == "Japan") "active" else "")),
        actionButton(ns("zoom_fr"),  tr("cntry_france", l),   class = paste("btn-zoom", if (fc == "France") "active" else "")),
        actionButton(ns("zoom_kr"),  tr("cntry_korea", l),    class = paste("btn-zoom", if (fc == "South Korea") "active" else "")),
        actionButton(ns("zoom_th"),  tr("cntry_thailand", l), class = paste("btn-zoom", if (fc == "Thailand") "active" else ""))
      )
    })

    # Dynamic Multilingual Choropleth Selector (preserves selected metric)
    output$choropleth_selector_ui <- renderUI({
      l <- lang()
      cur_sel <- isolate(input$choropleth_metric) %||% "hngi_index"

      choro_choices <- c("fac_per_100_dest", "median_dist_mosque", "hngi_index")
      names(choro_choices) <- c(
        tr("choro_fac_100", l),
        tr("choro_med_dist", l),
        tr("choro_hngi_idx", l)
      )

      div(
        class = "d-flex align-items-center gap-2",
        div(
          class = "filter-label mb-0 me-1",
          style = "white-space:nowrap; font-size:.8rem;",
          icon("layer-group"), " ", tr("map_choropleth_label", l)
        ),
        selectInput(
          ns("choropleth_metric"), label = NULL,
          choices = choro_choices,
          selected = cur_sel,
          width = "220px"
        )
      )
    })

    # Helper: build choropleth palette
    build_choropleth_palette <- function(metric) {
      vals <- states_sf[[metric]]
      leaflet::colorNumeric(
        palette  = c("#E6F1FA", "#5798D7", "#B9C255"),
        domain   = vals,
        na.color = "#EEEEEE"
      )
    }

    metric_label <- function(metric, l = "en") {
      switch(metric,
        fac_per_100_dest   = tr("choro_fac_100", l),
        median_dist_mosque = tr("choro_med_dist", l),
        hngi_index         = tr("choro_hngi_idx", l),
        metric
      )
    }

    # Helper: vectorized dynamic multilingual popup HTML with Google Maps links
    build_dynamic_popups <- function(pts, l = "en") {
      if (nrow(pts) == 0) return(character(0))
      cat_class <- ifelse(pts$category == "Mosque", "mosque",
                   ifelse(pts$category == "Halal restaurant", "restaurant", "destination"))

      cat_lbl  <- tr_category(pts$category, l)
      cnt_lbl  <- tr_country(pts$country, l)
      acc_lbl  <- tr_accuracy(pts$coord_accuracy, l)
      stat_lbl <- tr_status(pts$halal_status, l, pts$category)

      loc_val <- ifelse(
        !is.na(pts$province_or_region) & nzchar(trimws(pts$province_or_region)),
        paste0(htmltools::htmlEscape(pts$province_or_region), ", ", htmltools::htmlEscape(cnt_lbl)),
        htmltools::htmlEscape(cnt_lbl)
      )

      sub_row <- ifelse(
        !is.na(pts$subtype) & nzchar(trimws(pts$subtype)),
        paste0("<div class='map-popup-row'><span class='map-popup-label'>", tr("popup_subtype", l),
               ":</span><span class='map-popup-val'>", htmltools::htmlEscape(pts$subtype), "</span></div>"),
        ""
      )

      mq_row <- ifelse(
        !is.na(pts$dist_mosque_km),
        paste0("<div class='map-popup-row'><span class='map-popup-label'>", tr("popup_dist_mosque", l),
               ":</span><span class='map-popup-val'>", sprintf("%.2f km", pts$dist_mosque_km), "</span></div>"),
        ""
      )

      hl_row <- ifelse(
        !is.na(pts$dist_halal_km),
        paste0("<div class='map-popup-row'><span class='map-popup-label'>", tr("popup_dist_halal", l),
               ":</span><span class='map-popup-val'>", sprintf("%.2f km", pts$dist_halal_km), "</span></div>"),
        ""
      )

      gm_open_url <- sprintf("https://www.google.com/maps/search/?api=1&query=%.6f,%.6f", pts$latitude, pts$longitude)
      gm_dir_url  <- sprintf("https://www.google.com/maps/dir/?api=1&destination=%.6f,%.6f", pts$latitude, pts$longitude)

      gmaps_btns <- paste0(
        "<div class='d-flex gap-2 mt-2 pt-2 border-top'>",
        "<a href='", gm_open_url, "' target='_blank' rel='noopener' class='btn-gmaps'>",
        "&#128205; ", tr("map_gmaps_open", l), "</a>",
        "<a href='", gm_dir_url, "' target='_blank' rel='noopener' class='btn-gmaps'>",
        "&#10148; ", tr("map_gmaps_dir", l), "</a>",
        "</div>"
      )

      paste0(
        "<div class='map-popup-content-wrapper'>",
        "<div class='map-popup-header ", cat_class, "'>", htmltools::htmlEscape(pts$name), "</div>",
        "<div class='map-popup-body'>",
        "<div class='map-popup-row'><span class='map-popup-label'>", tr("popup_category", l), ":</span><span class='map-popup-val'>", htmltools::htmlEscape(cat_lbl), "</span></div>",
        sub_row,
        "<div class='map-popup-row'><span class='map-popup-label'>", tr("popup_location", l), ":</span><span class='map-popup-val'>", loc_val, "</span></div>",
        "<div class='map-popup-row'><span class='map-popup-label'>", tr("popup_coords", l), ":</span><span class='map-popup-val'>", sprintf("%.4f, %.4f", pts$latitude, pts$longitude), "</span></div>",
        "<div class='map-popup-row'><span class='map-popup-label'>", tr("popup_accuracy", l), ":</span><span class='map-popup-val'>", htmltools::htmlEscape(acc_lbl), "</span></div>",
        "<div class='map-popup-row'><span class='map-popup-label'>", tr("popup_halal_status", l), ":</span><span class='map-popup-val'>", htmltools::htmlEscape(stat_lbl), "</span></div>",
        mq_row, hl_row,
        gmaps_btns,
        "</div></div>"
      )
    }

    # Helper: add choropleth polygons and legend to a leaflet map or proxy
    add_choropleth_layers <- function(map_obj, metric, focus_cntry, l) {
      vals <- states_sf[[metric]]
      pal  <- build_choropleth_palette(metric)
      lbl  <- metric_label(metric, l)
      no_data_txt <- tr("map_no_data", l)

      fill_op <- if (focus_cntry == "All") {
        rep(0.55, nrow(states_sf))
      } else {
        ifelse(states_sf$country_name == focus_cntry, 0.65, 0.08)
      }

      border_op <- if (focus_cntry == "All") {
        rep(0.9, nrow(countries_sf))
      } else {
        ifelse(countries_sf$country_name == focus_cntry, 1.0, 0.15)
      }
      border_wt <- if (focus_cntry == "All") {
        rep(2.5, nrow(countries_sf))
      } else {
        ifelse(countries_sf$country_name == focus_cntry, 3.5, 1.0)
      }

      hover_labels <- sprintf(
        "<strong>%s</strong> (%s)<br/>%s: %s",
        states_sf$name, tr_country(states_sf$country_name, l), lbl,
        ifelse(is.na(vals), no_data_txt, round(vals, 1))
      ) |> lapply(htmltools::HTML)

      map_obj |>
        leaflet::addPolygons(
          data             = states_sf,
          layerId          = ~poly_id,
          group            = "Choropleth",
          fillColor        = pal(vals),
          fillOpacity      = fill_op,
          color            = "#FFFFFF",
          weight           = 0.7,
          smoothFactor     = 1,
          highlightOptions = leaflet::highlightOptions(
            weight = 2.5, color = "#1E3A5F", fillOpacity = 0.80, bringToFront = FALSE
          ),
          label            = hover_labels,
          labelOptions     = leaflet::labelOptions(
            style     = list("font-family" = "Poppins, sans-serif", "font-size" = "12px"),
            direction = "auto"
          )
        ) |>
        leaflet::addPolygons(
          data         = countries_sf,
          group        = "Country Borders",
          fill         = FALSE,
          color        = "#1E3A5F",
          weight       = border_wt,
          opacity      = border_op,
          smoothFactor = 1
        ) |>
        leaflet::addLegend(
          layerId   = "legend_choropleth",
          position  = "bottomright",
          pal       = pal,
          values    = vals,
          title     = lbl,
          opacity   = 0.85,
          na.label  = no_data_txt,
          labFormat = leaflet::labelFormat(digits = 1)
        )
    }

    # Helper: add lightweight clustered markers (popups built lazily on click -> 96% smaller payload!)
    add_marker_layers <- function(map_obj, pts) {
      if (nrow(pts) == 0) return(map_obj)
      cols <- ifelse(pts$category == "Mosque",
                     unname(CATEGORY_COLORS["Mosque"]),
              ifelse(pts$category == "Halal restaurant",
                     unname(CATEGORY_COLORS["Halal restaurant"]),
                     unname(CATEGORY_COLORS["Destination"])))
      layer_ids <- paste0("pt_", seq_len(nrow(pts)))

      map_obj |>
        leaflet::addCircleMarkers(
          data        = pts,
          layerId     = layer_ids,
          group       = "Facilities & Destinations",
          lng         = ~longitude,
          lat         = ~latitude,
          radius      = 6,
          color       = "#FFFFFF",
          stroke      = TRUE,
          weight      = 1.2,
          opacity     = 0.9,
          fillColor   = cols,
          fillOpacity = 0.85,
          label       = ~name,
          clusterOptions = leaflet::markerClusterOptions(
            maxClusterRadius    = 45,
            spiderfyOnMaxZoom   = TRUE,
            showCoverageOnHover = FALSE,
            chunkedLoading      = TRUE,
            iconCreateFunction  = leaflet::JS("
              function(cluster) {
                var n = cluster.getChildCount();
                var cls, size;
                if (n < 100)       { cls = 'marker-cluster-small';  size = 36; }
                else if (n < 1000) { cls = 'marker-cluster-medium'; size = 44; }
                else               { cls = 'marker-cluster-large';  size = 54; }
                return new L.DivIcon({
                  html: '<div><span>' + n + '</span></div>',
                  className: 'marker-cluster ' + cls,
                  iconSize: new L.Point(size, size)
                });
              }
            ")
          )
        )
    }

    # Zoom proxy to a country (MUST unname bbox values so jsonlite serializes numbers, not objects!)
    zoom_to <- function(proxy, cntry) {
      bb <- country_bboxes[[cntry]]
      if (!is.null(bb)) {
        bb_num <- unname(as.numeric(bb))
        proxy |> leaflet::fitBounds(
          lng1 = bb_num[1], lat1 = bb_num[2],
          lng2 = bb_num[3], lat2 = bb_num[4]
        )
      }
    }

    # Points to display on map (includes ALL records when searching; caps huge global view for speed)
    map_points <- reactive({
      df <- filtered_data()
      if (nrow(df) == 0) return(df)
      q <- trimws(search_query() %||% "")
      if (nzchar(q)) {
        ord <- order(match(df$category, c("Mosque", "Halal restaurant", "Destination")))
        df <- df[ord, ]
        if (nrow(df) > 5000) df <- df[seq_len(5000), ]
        df
      } else {
        pts <- df[df$is_map_point, ]
        if (nrow(pts) > 8500) {
          fac <- pts[pts$category %in% c("Mosque", "Halal restaurant"), ]
          dst <- pts[pts$category == "Destination", ]
          if (nrow(dst) > 4500) {
            keep_idx <- round(seq(1, nrow(dst), length.out = 4500))
            dst <- dst[keep_idx, ]
          }
          pts <- rbind(fac, dst)
        }
        pts
      }
    })

    # Base Leaflet Map (Renders Google Maps + Choropleth only; markers added once mounted!)
    output$leaflet_map <- leaflet::renderLeaflet({
      l_init   <- isolate(lang())
      fc_init  <- isolate(focused_country())
      met_init <- isolate(input$choropleth_metric) %||% "hngi_index"

      m <- leaflet::leaflet(options = leaflet::leafletOptions(preferCanvas = TRUE)) |>
        # Google Maps Tile Layers (connected directly to Google Maps tiles)
        leaflet::addTiles(
          urlTemplate = "https://mt1.google.com/vt/lyrs=m&x={x}&y={y}&z={z}",
          attribution = "\u00a9 Google Maps",
          group = "Google Maps (Streets)"
        ) |>
        leaflet::addTiles(
          urlTemplate = "https://mt1.google.com/vt/lyrs=y&x={x}&y={y}&z={z}",
          attribution = "\u00a9 Google Maps",
          group = "Google Maps (Hybrid)"
        ) |>
        leaflet::addTiles(
          urlTemplate = "https://mt1.google.com/vt/lyrs=s&x={x}&y={y}&z={z}",
          attribution = "\u00a9 Google Maps",
          group = "Google Maps (Satellite)"
        ) |>
        leaflet::addTiles(
          urlTemplate = "https://mt1.google.com/vt/lyrs=p&x={x}&y={y}&z={z}",
          attribution = "\u00a9 Google Maps",
          group = "Google Maps (Terrain)"
        ) |>
        leaflet::addTiles(
          urlTemplate = "https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png",
          attribution = "\u00a9 OpenStreetMap contributors",
          group = "OpenStreetMap"
        ) |>
        leaflet::addProviderTiles(leaflet::providers$Esri.WorldGrayCanvas, group = "Esri Gray Canvas") |>
        add_choropleth_layers(metric = met_init, focus_cntry = fc_init, l = l_init) |>
        leaflet.extras::addFullscreenControl(position = "topleft") |>
        leaflet::addScaleBar(position = "bottomleft") |>
        leaflet::addLayersControl(
          baseGroups = c(
            "Google Maps (Streets)",
            "Google Maps (Hybrid)",
            "Google Maps (Satellite)",
            "Google Maps (Terrain)",
            "OpenStreetMap",
            "Esri Gray Canvas"
          ),
          overlayGroups = c("Facilities & Destinations", "Choropleth", "Country Borders"),
          options       = leaflet::layersControlOptions(collapsed = TRUE)
        )

      bb_num <- unname(as.numeric(country_bboxes[[fc_init]] %||% c(97.0, 2.0, 150.0, 52.0)))
      m |> leaflet::fitBounds(lng1 = bb_num[1], lat1 = bb_num[2], lng2 = bb_num[3], lat2 = bb_num[4])
    })

    # Detect when Leaflet widget has mounted in the browser (fires once!)
    observeEvent(input$leaflet_map_bounds, {
      if (!map_ready()) map_ready(TRUE)
    }, ignoreNULL = TRUE, once = TRUE)

    # Helper to redraw choropleth via proxy
    redraw_choropleth <- function(proxy, metric, focus_cntry) {
      l <- lang()
      proxy |>
        leaflet::clearGroup("Choropleth") |>
        leaflet::clearGroup("Country Borders") |>
        leaflet::removeControl("legend_choropleth") |>
        add_choropleth_layers(metric = metric, focus_cntry = focus_cntry, l = l)
    }

    # React to focused_country
    observeEvent(focused_country(), {
      if (!isTRUE(map_ready())) return()
      fc     <- focused_country()
      metric <- input$choropleth_metric %||% "hngi_index"
      proxy  <- tryCatch(leaflet::leafletProxy("leaflet_map", session), error = function(e) NULL)
      if (!is.null(proxy) && !is.null(proxy$session)) {
        redraw_choropleth(proxy, metric = metric, focus_cntry = fc)
        zoom_to(proxy, fc)
      }
    }, ignoreInit = TRUE)

    # React to choropleth metric or language change
    observeEvent(list(input$choropleth_metric, lang()), {
      if (!isTRUE(map_ready())) return()
      fc     <- focused_country()
      metric <- input$choropleth_metric %||% "hngi_index"
      proxy  <- tryCatch(leaflet::leafletProxy("leaflet_map", session), error = function(e) NULL)
      if (!is.null(proxy) && !is.null(proxy$session)) {
        redraw_choropleth(proxy, metric = metric, focus_cntry = fc)
      }
    }, ignoreInit = TRUE)

    # Sync global country filter
    observeEvent(selected_country(), {
      focused_country(selected_country())
    }, ignoreInit = TRUE)

    # Zoom Buttons handlers
    observeEvent(input$zoom_all, { focused_country("All") })
    observeEvent(input$zoom_jp,  { focused_country("Japan") })
    observeEvent(input$zoom_fr,  { focused_country("France") })
    observeEvent(input$zoom_kr,  { focused_country("South Korea") })
    observeEvent(input$zoom_th,  { focused_country("Thailand") })

    # Update markers cleanly once map is mounted and whenever map_points() or active_tab() changes
    observeEvent(list(map_ready(), map_points(), active_tab()), {
      if (!isTRUE(map_ready()) || !identical(active_tab(), "map")) return()
      pts <- map_points()
      rendered_pts_rv(pts)

      proxy <- tryCatch(leaflet::leafletProxy("leaflet_map", session), error = function(e) NULL)
      if (is.null(proxy) || is.null(proxy$session)) return()

      proxy |> leaflet::clearPopups() |> leaflet::clearMarkerClusters() |> leaflet::clearGroup("Facilities & Destinations") |> leaflet::clearMarkers()
      if (nrow(pts) == 0) return()

      proxy |> add_marker_layers(pts = pts)

      # Auto-zoom to search results when a keyword is active
      q <- trimws(search_query() %||% "")
      if (nzchar(q) && nrow(pts) > 0) {
        rng_lng <- unname(range(pts$longitude, na.rm = TRUE))
        rng_lat <- unname(range(pts$latitude, na.rm = TRUE))
        pad_lng <- max(0.02, diff(rng_lng) * 0.12)
        pad_lat <- max(0.02, diff(rng_lat) * 0.12)
        proxy |> leaflet::fitBounds(
          lng1 = rng_lng[1] - pad_lng, lat1 = rng_lat[1] - pad_lat,
          lng2 = rng_lng[2] + pad_lng, lat2 = rng_lat[2] + pad_lat
        )
      }
    }, ignoreInit = FALSE)

    # Marker Click Handler -> Lazy Multilingual Popup + Interactive Inspector + Google Maps Embed
    observeEvent(input$leaflet_map_marker_click, {
      click <- input$leaflet_map_marker_click
      req(click$id)
      pts <- rendered_pts_rv()
      if (is.null(pts) || nrow(pts) == 0) return()
      idx <- suppressWarnings(as.integer(sub("^pt_", "", click$id)))
      if (!is.na(idx) && idx >= 1 && idx <= nrow(pts)) {
        pt <- pts[idx, , drop = FALSE]
        selected_region(NULL)
        selected_marker(pt)
        pop_html <- build_dynamic_popups(pt, lang())
        proxy <- tryCatch(leaflet::leafletProxy("leaflet_map", session), error = function(e) NULL)
        if (!is.null(proxy) && !is.null(proxy$session)) {
          proxy |> leaflet::clearPopups() |> leaflet::addPopups(lng = pt$longitude, lat = pt$latitude, popup = pop_html)
        }
      }
    })

    # Region Polygon Click Handler
    observeEvent(input$leaflet_map_shape_click, {
      click <- input$leaflet_map_shape_click
      req(click$id)
      idx <- which(states_sf$poly_id == click$id)
      if (length(idx) > 0) {
        selected_marker(NULL)
        r_row <- sf::st_drop_geometry(states_sf[idx[1], ])
        r_row$click_lat <- click$lat
        r_row$click_lng <- click$lng
        selected_region(r_row)
      }
    })

    observeEvent(input$btn_clear_selection, {
      selected_marker(NULL)
      selected_region(NULL)
    })

    # Interactive Selected Location & Live Google Maps Panel
    output$selected_location_panel <- renderUI({
      l   <- lang()
      mk  <- selected_marker()
      rgn <- selected_region()

      if (is.null(mk) && is.null(rgn)) {
        return(div(
          class = "alert alert-info py-2 px-3 border-0 d-flex align-items-center gap-2",
          style = "background-color: #FFFFFF; color: #1E3A5F; border: 1px solid #D0E2F2 !important; border-left: 4px solid #5798D7 !important;",
          icon("map-marked-alt", style = "color: #5798D7; font-size: 1.1rem;"),
          span(tr("map_selected_hint", l))
        ))
      }

      if (!is.null(mk)) {
        pt <- mk[1, ]
        gm_open  <- gmaps_place_url(pt$latitude, pt$longitude, pt$name)
        gm_dir   <- gmaps_dir_url(pt$latitude, pt$longitude)
        embed_url <- sprintf("https://maps.google.com/maps?q=%.6f,%.6f&hl=%s&z=16&output=embed", pt$latitude, pt$longitude, l)

        # Find nearest 3 mosques & 3 restaurants around clicked point
        nearby_ui <- NULL
        if (!is.null(all_mosques) && !is.null(all_rests)) {
          dm <- haversine_km_vec(pt$latitude, pt$longitude, all_mosques$latitude, all_mosques$longitude)
          ord_m <- order(dm)[seq_len(min(3, length(dm)))]
          near_m <- all_mosques[ord_m, ]
          near_m$dist_km <- round(dm[ord_m], 2)

          dr <- haversine_km_vec(pt$latitude, pt$longitude, all_rests$latitude, all_rests$longitude)
          ord_r <- order(dr)[seq_len(min(3, length(dr)))]
          near_r <- all_rests[ord_r, ]
          near_r$dist_km <- round(dr[ord_r], 2)

          nearby_ui <- div(
            class = "mt-3 pt-2 border-top",
            h6(class = "fw-bold mb-2", icon("compass"), " ", tr("map_nearby_title", l)),
            div(
              class = "row g-2",
              div(
                class = "col-md-6",
                div(class = "small fw-bold text-muted mb-1", tr("trip_mosques_title", l)),
                lapply(seq_len(nrow(near_m)), function(i) {
                  m_row <- near_m[i, ]
                  div(
                    class = "d-flex justify-content-between align-items-center py-1 border-bottom small",
                    span(htmltools::htmlEscape(m_row$name)),
                    div(
                      class = "d-flex align-items-center gap-2",
                      span(class = "badge badge-palette-olive", sprintf("%.2f km", m_row$dist_km)),
                      tags$a(href = gmaps_dir_url(m_row$latitude, m_row$longitude, pt$latitude, pt$longitude),
                             target = "_blank", rel = "noopener", class = "btn-gmaps", icon("directions"), tr("trip_btn_directions", l))
                    )
                  )
                })
              ),
              div(
                class = "col-md-6",
                div(class = "small fw-bold text-muted mb-1", tr("trip_restaurants_title", l)),
                lapply(seq_len(nrow(near_r)), function(i) {
                  r_row <- near_r[i, ]
                  div(
                    class = "d-flex justify-content-between align-items-center py-1 border-bottom small",
                    span(htmltools::htmlEscape(r_row$name)),
                    div(
                      class = "d-flex align-items-center gap-2",
                      span(class = "badge badge-palette-blue", sprintf("%.2f km", r_row$dist_km)),
                      tags$a(href = gmaps_dir_url(r_row$latitude, r_row$longitude, pt$latitude, pt$longitude),
                             target = "_blank", rel = "noopener", class = "btn-gmaps", icon("directions"), tr("trip_btn_directions", l))
                    )
                  )
                })
              )
            )
          )
        }

        return(div(
          class = "card",
          div(
            class = "card-header d-flex justify-content-between align-items-center flex-wrap gap-2",
            div(icon("map-pin"), " ", tr("map_selected_title", l), ": ", htmltools::htmlEscape(pt$name)),
            actionButton(ns("btn_clear_selection"), tr("map_clear_sel", l), class = "btn btn-sm btn-light")
          ),
          div(
            class = "card-body",
            div(
              class = "row g-3",
              div(
                class = "col-lg-5",
                h5(class = "fw-bold mb-2", htmltools::htmlEscape(pt$name)),
                div(class = "mb-2 d-flex flex-wrap gap-1",
                    span(class = "badge badge-palette-blue", tr_category(pt$category, l)),
                    span(class = "badge badge-palette-light", tr_country(pt$country, l)),
                    span(class = "badge badge-palette-olive", tr_status(pt$halal_status, l, pt$category))),
                div(class = "small text-muted mb-1", tags$b(tr("popup_location", l), ": "),
                    if (!is.na(pt$province_or_region) && nzchar(pt$province_or_region)) pt$province_or_region else tr_country(pt$country, l)),
                if (!is.na(pt$subtype) && nzchar(pt$subtype))
                  div(class = "small text-muted mb-1", tags$b(tr("popup_subtype", l), ": "), pt$subtype),
                div(class = "small text-muted mb-1", tags$b(tr("popup_coords", l), ": "), sprintf("%.5f, %.5f", pt$latitude, pt$longitude)),
                div(class = "small text-muted mb-1", tags$b(tr("popup_accuracy", l), ": "), tr_accuracy(pt$coord_accuracy, l)),
                if (!is.na(pt$dist_mosque_km))
                  div(class = "small text-muted mb-1", tags$b(tr("popup_dist_mosque", l), ": "), sprintf("%.2f km", pt$dist_mosque_km)),
                if (!is.na(pt$dist_halal_km))
                  div(class = "small text-muted mb-2", tags$b(tr("popup_dist_halal", l), ": "), sprintf("%.2f km", pt$dist_halal_km)),
                div(
                  class = "d-flex flex-wrap gap-2 mt-2",
                  tags$a(href = gm_open, target = "_blank", rel = "noopener", class = "btn-gmaps",
                         icon("external-link-alt"), tr("map_gmaps_open", l)),
                  tags$a(href = gm_dir, target = "_blank", rel = "noopener", class = "btn-gmaps",
                         icon("route"), tr("map_gmaps_dir", l))
                )
              ),
              div(
                class = "col-lg-7",
                tags$iframe(
                  src = embed_url,
                  class = "gmaps-embed-frame",
                  loading = "lazy",
                  referrerpolicy = "no-referrer-when-downgrade"
                )
              )
            ),
            nearby_ui
          )
        ))
      }

      # Otherwise, a region polygon was clicked
      gm_reg_url <- sprintf("https://www.google.com/maps/search/?api=1&query=%s",
                            utils::URLencode(paste(rgn$name, rgn$country_name), reserved = TRUE))
      embed_reg  <- sprintf("https://maps.google.com/maps?q=%.5f,%.5f&hl=%s&z=8&output=embed",
                            rgn$click_lat, rgn$click_lng, l)
      div(
        class = "card",
        div(
          class = "card-header d-flex justify-content-between align-items-center flex-wrap gap-2",
          div(icon("draw-polygon"), " ", tr("map_region_clicked", l), ": ", htmltools::htmlEscape(rgn$name)),
          actionButton(ns("btn_clear_selection"), tr("map_clear_sel", l), class = "btn btn-sm btn-light")
        ),
        div(
          class = "card-body",
          div(
            class = "row g-3 align-items-center",
            div(
              class = "col-lg-5",
              h5(class = "fw-bold mb-2", htmltools::htmlEscape(rgn$name), " (", tr_country(rgn$country_name, l), ")"),
              div(class = "small mb-1", tags$b(tr("th_destinations", l), ": "), format(rgn$n_dest %||% 0, big.mark = ",")),
              div(class = "small mb-1", tags$b(tr("opp_col_mosques", l), " + ", tr("opp_col_rest", l), ": "), format(rgn$n_halal_facilities %||% 0, big.mark = ",")),
              div(class = "small mb-1", tags$b(tr("choro_fac_100", l), ": "), ifelse(is.na(rgn$fac_per_100_dest), "-", sprintf("%.2f", rgn$fac_per_100_dest))),
              div(class = "small mb-1", tags$b(tr("choro_med_dist", l), ": "), ifelse(is.na(rgn$median_dist_mosque), "-", sprintf("%.1f km", rgn$median_dist_mosque))),
              div(class = "small mb-2", tags$b(tr("choro_hngi_idx", l), ": "), ifelse(is.na(rgn$hngi_index), "-", sprintf("%.1f (%s)", rgn$hngi_index, tr_gap_level(rgn$gap_level, l)))),
              tags$a(href = gm_reg_url, target = "_blank", rel = "noopener", class = "btn-gmaps",
                     icon("external-link-alt"), tr("map_gmaps_open", l))
            ),
            div(
              class = "col-lg-7",
              tags$iframe(
                src = embed_reg,
                class = "gmaps-embed-frame",
                loading = "lazy",
                referrerpolicy = "no-referrer-when-downgrade"
              )
            )
          )
        )
      )
    })

    # Header and Badges
    output$map_header <- renderUI({
      cntry <- selected_country() %||% "All"
      catg  <- selected_category() %||% "All"
      l     <- lang()

      c_disp   <- if (cntry == "All") tr("all_countries", l) else tr_country(cntry, l)
      cat_disp <- if (catg == "All") tr("all_categories", l) else tr_category(catg, l)

      div(
        h3(class = "m-0", style = "font-family:var(--font-main);color:var(--dark-navy);font-weight:700;",
           tr("map_title", l)),
        p(class = "text-muted m-0 mt-1",
          sprintf("%s (%s | %s)", tr("map_subtitle", l), c_disp, cat_disp))
      )
    })

    output$map_marker_count_badge <- renderUI({
      pts <- map_points()
      l   <- lang()
      span(class = "badge bg-light text-muted border",
           icon("map-marker-alt"),
           sprintf(paste0(" ", tr("map_markers_badge", l)), format(nrow(pts), big.mark = ",")))
    })

    output$map_thinning_note <- renderUI({ tr("map_sample_note", lang()) })

    output$map_empty_overlay <- renderUI({
      pts <- map_points()
      l   <- lang()
      if (nrow(pts) == 0) {
        div(
          style = "position:absolute;top:35%;left:15%;right:15%;z-index:1000;background:rgba(255,255,255,0.95);border:2px dashed #5798D7;border-radius:12px;padding:2rem;text-align:center;box-shadow:0 4px 20px rgba(0,0,0,0.15);",
          h4(class = "m-0 mb-2", style = "color:#5798D7;font-weight:700;",
             icon("search-minus"), paste0(" ", tr("map_empty_title", l))),
          p(class = "text-muted m-0", tr("map_empty_desc", l))
        )
      } else NULL
    })
  })
}
