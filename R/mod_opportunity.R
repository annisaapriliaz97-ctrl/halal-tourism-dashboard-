# R/mod_opportunity.R
# Feature 1 (Replaces BMC): Opportunity Finder (B2B / Investment Intelligence)
# Computes regional investment opportunity scores from Info Gap data and the
# gap ratio between tourism destinations, mosques, and halal restaurants.

prepare_opportunity_sf <- function(app_shapes, all_data) {
  states <- app_shapes$states_choropleth
  if (is.null(states) || nrow(states) == 0) return(states)

  # Suppress spherical geometry warnings during fast planar join
  old_s2 <- sf::sf_use_s2()
  suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(old_s2)), add = TRUE)

  fac_df <- all_data[all_data$category %in% c("Mosque", "Halal restaurant") &
                     !is.na(all_data$latitude) & !is.na(all_data$longitude), ]
  fac_sf <- sf::st_as_sf(fac_df, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)

  joined_list <- list()
  for (cntry in unique(states$country_name)) {
    pts_c  <- fac_sf[fac_sf$country == cntry, ]
    rgns_c <- states[states$country_name == cntry, ]
    if (nrow(pts_c) == 0 || nrow(rgns_c) == 0) next

    rgns_c <- sf::st_transform(rgns_c, sf::st_crs(pts_c))
    rgns_sel <- rgns_c[, "name"]
    names(rgns_sel)[names(rgns_sel) == "name"] <- "region_name"

    jf <- suppressWarnings(suppressMessages(sf::st_join(pts_c, rgns_sel, join = sf::st_intersects, left = TRUE)))
    # Keep first match if overlapping border polygons
    jf <- jf[!duplicated(seq_len(nrow(jf))), ]
    unmatched <- which(is.na(jf$region_name))
    if (length(unmatched) > 0) {
      near_idx <- suppressWarnings(suppressMessages(sf::st_nearest_feature(pts_c[unmatched, ], rgns_c)))
      jf$region_name[unmatched] <- rgns_c$name[near_idx]
    }
    jf_df <- sf::st_drop_geometry(jf)
    joined_list[[cntry]] <- jf_df[, c("country", "category", "halal_status", "region_name"), drop = FALSE]
  }

  fac_joined <- dplyr::bind_rows(joined_list)
  if (nrow(fac_joined) > 0) {
    reg_fac <- fac_joined %>%
      dplyr::group_by(country, region_name) %>%
      dplyr::summarise(
        n_mosques = sum(category == "Mosque"),
        n_restaurants = sum(category == "Halal restaurant"),
        n_certified_rest = sum(category == "Halal restaurant" & grepl("Certified|KMF", halal_status, ignore.case = TRUE)),
        .groups = "drop"
      )
  } else {
    reg_fac <- data.frame(
      country = character(0), region_name = character(0),
      n_mosques = integer(0), n_restaurants = integer(0), n_certified_rest = integer(0)
    )
  }

  # Merge counts into states sf
  states_df <- sf::st_drop_geometry(states)
  states_df$.orig_row <- seq_len(nrow(states_df))
  merged <- dplyr::left_join(
    states_df,
    reg_fac,
    by = c("country_name" = "country", "name" = "region_name")
  )
  merged <- merged[order(merged$.orig_row), ]

  states$n_dest_clean <- ifelse(is.na(merged$n_dest), 0L, as.integer(merged$n_dest))
  states$n_mosques <- ifelse(is.na(merged$n_mosques), 0L, as.integer(merged$n_mosques))
  states$n_restaurants <- ifelse(is.na(merged$n_restaurants), 0L, as.integer(merged$n_restaurants))
  states$n_certified_rest <- ifelse(is.na(merged$n_certified_rest), 0L, as.integer(merged$n_certified_rest))
  states$n_facilities_total <- states$n_mosques + states$n_restaurants

  states$info_gap_pct <- ifelse(
    states$n_restaurants > 0,
    round(100 * (1 - states$n_certified_rest / states$n_restaurants), 1),
    100.0
  )
  states$dist_gap_clean <- ifelse(is.na(states$farther_2km_pct), 100.0, states$farther_2km_pct)
  states$density_deficit_clean <- ifelse(
    states$n_dest_clean > 0,
    pmax(0, pmin(100, 100 - (100 * states$n_facilities_total / states$n_dest_clean) * 5)),
    0
  )
  states$hngi_full <- ifelse(
    states$n_dest_clean > 0,
    round(0.40 * states$dist_gap_clean + 0.35 * states$density_deficit_clean + 0.25 * states$info_gap_pct, 1),
    0
  )
  states$dest_per_fac <- ifelse(
    states$n_dest_clean > 0,
    round(states$n_dest_clean / pmax(states$n_facilities_total, 1), 1),
    0
  )

  max_log_dest <- max(log1p(states$n_dest_clean), na.rm = TRUE)
  states$demand_score <- if (max_log_dest > 0) round(100 * log1p(states$n_dest_clean) / max_log_dest, 1) else 0
  states$rest_gap_score <- ifelse(
    states$n_dest_clean > 0,
    round(100 * pmax(0, 1 - (100 * states$n_restaurants / states$n_dest_clean) / 10), 1),
    0
  )

  # Compute centroids for Google Maps links
  cents <- suppressWarnings(suppressMessages(sf::st_centroid(sf::st_geometry(states))))
  coords <- sf::st_coordinates(cents)
  states$cent_lng <- coords[, 1]
  states$cent_lat <- coords[, 2]
  states$poly_id <- paste0(states$country_name, "||", states$name)
  states
}

opportunity_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class = "mb-3", uiOutput(ns("opp_header"))),

    # Distinct B2B Investor Banner
    div(
      class = "d-flex align-items-center gap-2 mb-3 flex-wrap",
      span(
        class = "badge",
        style = "background: linear-gradient(135deg, #2A68A6, #1E3A5F); color: white; font-size: 0.85rem; padding: 7px 14px; border-radius: 20px; box-shadow: 0 2px 8px rgba(30,58,95,0.25);",
        icon("briefcase"), " ", textOutput(ns("opp_badge_type_txt"), inline = TRUE)
      ),
      span(
        class = "badge bg-white text-muted border py-2 px-3",
        style = "font-size: 0.82rem;",
        textOutput(ns("opp_badge_note_txt"), inline = TRUE)
      )
    ),

    # Controls Card
    div(
      class = "filter-card mb-3",
      uiOutput(ns("opp_controls_ui"))
    ),

    # 4 Opportunity KPI Cards
    uiOutput(ns("opp_kpis_ui")),

    # Row: Opportunity Choropleth Map + Demand vs Supply Gap Matrix
    div(
      class = "row g-4 mt-1",
      div(
        class = "col-lg-6",
        div(
          class = "card h-100",
          div(class = "card-header", uiOutput(ns("opp_map_title_ui"))),
          div(
            class = "card-body",
            leaflet::leafletOutput(ns("opp_map"), height = "410px"),
            div(class = "chart-caption mt-2", uiOutput(ns("opp_map_caption_ui")))
          )
        )
      ),
      div(
        class = "col-lg-6",
        div(
          class = "card h-100",
          div(class = "card-header", uiOutput(ns("opp_scatter_title_ui"))),
          div(
            class = "card-body",
            plotly::plotlyOutput(ns("opp_scatter"), height = "410px"),
            div(class = "chart-caption mt-2", uiOutput(ns("opp_scatter_caption_ui")))
          )
        )
      )
    ),

    # Ranking Table
    div(
      class = "card mt-4",
      div(class = "card-header d-flex justify-content-between align-items-center flex-wrap gap-2",
          uiOutput(ns("opp_table_title_ui")),
          uiOutput(ns("opp_table_count_badge"))
      ),
      div(
        class = "card-body",
        div(class = "chart-caption mt-0 mb-3", uiOutput(ns("opp_table_caption_ui"))),
        DT::dataTableOutput(ns("opp_table_dt"))
      )
    )
  )
}

opportunity_server <- function(id, selected_lang, selected_country, app_shapes, all_data, active_tab = reactiveVal("opportunity")) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    lang <- reactive({ selected_lang() })

    # Compute regional gap & Info Gap enrichment once lazily
    opp_base_sf <- reactive({
      prepare_opportunity_sf(app_shapes, all_data)
    })

    output$opp_badge_type_txt <- renderText({ tr("opp_badge_type", lang()) })
    output$opp_badge_note_txt <- renderText({ tr("opp_badge_note", lang()) })

    output$opp_header <- renderUI({
      l <- lang()
      cntry <- selected_country() %||% "All"
      c_disp <- if (cntry == "All") tr("all_countries", l) else tr_country(cntry, l)
      div(
        h3(class = "m-0", style = "font-family: var(--font-main); color: var(--dark-navy); font-weight: 700;",
           tr("opp_title", l)),
        p(class = "text-muted m-0 mt-1", sprintf("%s (%s)", tr("opp_subtitle", l), c_disp))
      )
    })

    output$opp_controls_ui <- renderUI({
      l <- lang()
      cur_focus <- isolate(input$opp_focus) %||% "balanced"
      cur_min   <- isolate(input$opp_min_dest) %||% 10
      cur_tier  <- isolate(input$opp_tier) %||% "All"

      focus_choices <- c("balanced", "dining", "mosque")
      names(focus_choices) <- c(tr("opp_focus_balanced", l), tr("opp_focus_dining", l), tr("opp_focus_mosque", l))

      tier_choices <- c("All", "Prime", "High", "Moderate", "Saturated")
      names(tier_choices) <- c(
        tr("opp_tier_all", l), tr("opp_tier_prime", l),
        tr("opp_tier_high", l), tr("opp_tier_moderate", l), tr("opp_tier_saturated", l)
      )

      div(
        class = "row g-3 align-items-center",
        div(
          class = "col-12 col-md-5",
          div(class = "filter-label", tr("opp_focus_label", l)),
          selectInput(ns("opp_focus"), label = NULL, choices = focus_choices, selected = cur_focus, width = "100%")
        ),
        div(
          class = "col-12 col-md-4",
          div(class = "filter-label", tr("opp_tier_label", l)),
          selectInput(ns("opp_tier"), label = NULL, choices = tier_choices, selected = cur_tier, width = "100%")
        ),
        div(
          class = "col-12 col-md-3",
          div(class = "filter-label", tr("opp_min_dest_label", l)),
          sliderInput(ns("opp_min_dest"), label = NULL, min = 0, max = 200, value = cur_min, step = 5, width = "100%")
        )
      )
    })

    # Dynamic Opportunity Score computation
    scored_sf <- reactive({
      sf_obj <- opp_base_sf()
      focus  <- input$opp_focus %||% "balanced"
      cntry  <- selected_country() %||% "All"
      min_d  <- input$opp_min_dest %||% 10
      tier_f <- input$opp_tier %||% "All"

      if (cntry != "All") {
        sf_obj <- sf_obj[sf_obj$country_name == cntry, ]
      }
      sf_obj <- sf_obj[sf_obj$n_dest_clean >= min_d, ]
      if (nrow(sf_obj) == 0) return(sf_obj)

      score <- if (focus == "dining") {
        0.35 * sf_obj$demand_score + 0.35 * sf_obj$rest_gap_score + 0.30 * sf_obj$info_gap_pct
      } else if (focus == "mosque") {
        0.35 * sf_obj$demand_score + 0.45 * sf_obj$dist_gap_clean + 0.20 * sf_obj$density_deficit_clean
      } else {
        0.35 * sf_obj$demand_score + 0.25 * sf_obj$dist_gap_clean + 0.25 * sf_obj$density_deficit_clean + 0.15 * sf_obj$info_gap_pct
      }
      sf_obj$opp_score <- ifelse(sf_obj$n_dest_clean > 0, round(score, 1), 0)

      sf_obj$tier_code <- ifelse(
        sf_obj$opp_score >= 75, "Prime",
        ifelse(sf_obj$opp_score >= 60, "High",
               ifelse(sf_obj$opp_score >= 40, "Moderate", "Saturated"))
      )

      sf_obj$strategy_key <- ifelse(
        sf_obj$n_mosques == 0 & sf_obj$n_restaurants == 0 & sf_obj$n_dest_clean >= 20, "opp_strat_prayer_hub",
        ifelse(sf_obj$n_restaurants == 0 & sf_obj$n_dest_clean >= 20, "opp_strat_dining",
               ifelse(sf_obj$info_gap_pct >= 75 & sf_obj$n_restaurants > 0, "opp_strat_cert",
                      ifelse(sf_obj$hngi_full >= 70, "opp_strat_infra", "opp_strat_expand")))
      )

      if (tier_f != "All") {
        sf_obj <- sf_obj[sf_obj$tier_code == tier_f, ]
      }
      sf_obj[order(-sf_obj$opp_score, -sf_obj$n_dest_clean), ]
    })

    tier_label <- function(codes, l) {
      vapply(codes, function(cd) {
        switch(cd,
          Prime = tr("opp_tier_prime", l),
          High = tr("opp_tier_high", l),
          Moderate = tr("opp_tier_moderate", l),
          Saturated = tr("opp_tier_saturated", l),
          cd
        )
      }, character(1), USE.NAMES = FALSE)
    }

    # KPI Cards
    output$opp_kpis_ui <- renderUI({
      df <- sf::st_drop_geometry(scored_sf())
      l  <- lang()
      if (nrow(df) == 0) {
        return(div(class = "alert alert-warning text-center", tr("empty_filter_msg", l)))
      }

      top_row <- df[1, ]
      peak_ratio_row <- df[which.max(df$dest_per_fac), ]
      n_prime <- sum(df$tier_code == "Prime")
      avg_hngi <- round(mean(df$hngi_full, na.rm = TRUE), 1)

      div(
        class = "row g-3",
        div(
          class = "col-12 col-sm-6 col-xl-3",
          div(
            class = "value-box h-100",
            div(class = "vb-title", tr("opp_kpi_top_region", l)),
            div(class = "vb-value", sprintf("%.1f", top_row$opp_score)),
            div(class = "vb-subtext", sprintf("%s (%s)", top_row$name, tr_country(top_row$country_name, l)))
          )
        ),
        div(
          class = "col-12 col-sm-6 col-xl-3",
          div(
            class = "value-box h-100",
            div(class = "vb-title", tr("opp_kpi_gap_ratio", l)),
            div(class = "vb-value", sprintf("%s : 1", format(peak_ratio_row$dest_per_fac, big.mark = ","))),
            div(class = "vb-subtext", sprintf("%s (%d dest / %d fac)", peak_ratio_row$name, peak_ratio_row$n_dest_clean, peak_ratio_row$n_facilities_total))
          )
        ),
        div(
          class = "col-12 col-sm-6 col-xl-3",
          div(
            class = "value-box h-100",
            div(class = "vb-title", tr("opp_kpi_prime_count", l)),
            div(class = "vb-value", format(n_prime, big.mark = ",")),
            div(class = "vb-subtext", sprintf("%s / %d %s", format(n_prime, big.mark = ","), nrow(df), tr("lbl_provinces", l)))
          )
        ),
        div(
          class = "col-12 col-sm-6 col-xl-3",
          div(
            class = "value-box h-100",
            div(class = "vb-title", tr("opp_kpi_avg_hngi", l)),
            div(class = "vb-value", sprintf("%.1f", avg_hngi)),
            div(class = "vb-subtext", tr("choro_hngi_idx", l))
          )
        )
      )
    })

    output$opp_map_title_ui    <- renderUI({ h5(class = "m-0", tr("opp_map_title", lang())) })
    output$opp_map_caption_ui  <- renderUI({ tr("opp_map_caption", lang()) })
    output$opp_scatter_title_ui   <- renderUI({ h5(class = "m-0", tr("opp_scatter_title", lang())) })
    output$opp_scatter_caption_ui <- renderUI({ tr("opp_scatter_caption", lang()) })
    output$opp_table_title_ui     <- renderUI({ h5(class = "m-0", tr("opp_table_title", lang())) })
    output$opp_table_caption_ui   <- renderUI({ tr("opp_table_caption", lang()) })
    output$opp_table_count_badge  <- renderUI({
      span(class = "badge bg-light text-dark border", paste(nrow(scored_sf()), tr("lbl_provinces", lang())))
    })

    # Interactive Opportunity Map (Google Maps base + scored regions)
    output$opp_map <- leaflet::renderLeaflet({
      sf_obj <- scored_sf()
      l <- lang()
      if (nrow(sf_obj) == 0) {
        return(leaflet::leaflet() |> leaflet::addTiles(urlTemplate = "https://mt1.google.com/vt/lyrs=m&x={x}&y={y}&z={z}"))
      }

      pal <- leaflet::colorNumeric(
        palette = c("#E6F1FA", "#5798D7", "#B9C255"),
        domain = c(0, 100),
        na.color = "#EEEEEE"
      )

      popups <- sprintf(
        "<div class='map-popup-content-wrapper'><div class='map-popup-header restaurant'>%s (%s)</div><div class='map-popup-body'>
          <div class='map-popup-row'><span class='map-popup-label'>%s:</span><span class='map-popup-val'><b>%.1f / 100</b></span></div>
          <div class='map-popup-row'><span class='map-popup-label'>%s:</span><span class='map-popup-val'>%s</span></div>
          <div class='map-popup-row'><span class='map-popup-label'>%s:</span><span class='map-popup-val'>%d | %d</span></div>
          <div class='map-popup-row'><span class='map-popup-label'>%s:</span><span class='map-popup-val'>%.1f : 1</span></div>
          <div class='map-popup-row'><span class='map-popup-label'>%s:</span><span class='map-popup-val'>%.1f%%</span></div>
          <div class='map-popup-row'><span class='map-popup-label'>HNGI:</span><span class='map-popup-val'>%.1f</span></div>
          <div class='mt-2 pt-1 border-top'><a href='%s' target='_blank' rel='noopener' class='btn-gmaps'>&#128205; %s</a></div>
        </div></div>",
        htmltools::htmlEscape(sf_obj$name),
        htmltools::htmlEscape(tr_country(sf_obj$country_name, l)),
        tr("opp_col_score", l), sf_obj$opp_score,
        tr("opp_col_dest", l), format(sf_obj$n_dest_clean, big.mark = ","),
        paste(tr("opp_col_mosques", l), "/", tr("opp_col_rest", l)), sf_obj$n_mosques, sf_obj$n_restaurants,
        tr("opp_col_ratio", l), sf_obj$dest_per_fac,
        tr("opp_col_infogap", l), sf_obj$info_gap_pct,
        sf_obj$hngi_full,
        gmaps_place_url(sf_obj$cent_lat, sf_obj$cent_lng, paste(sf_obj$name, sf_obj$country_name)),
        tr("map_gmaps_open", l)
      )

      labels <- sprintf("<strong>%s</strong>: %.1f", sf_obj$name, sf_obj$opp_score) |> lapply(htmltools::HTML)
      bb <- as.numeric(sf::st_bbox(sf_obj))

      leaflet::leaflet(options = leaflet::leafletOptions(preferCanvas = TRUE)) |>
        leaflet::addTiles(
          urlTemplate = "https://mt1.google.com/vt/lyrs=m&x={x}&y={y}&z={z}",
          attribution = "\u00a9 Google Maps"
        ) |>
        leaflet::addPolygons(
          data = sf_obj,
          fillColor = ~pal(opp_score),
          fillOpacity = 0.72,
          color = "#FFFFFF",
          weight = 0.8,
          highlightOptions = leaflet::highlightOptions(weight = 2.5, color = "#1E3A5F", fillOpacity = 0.9),
          label = labels,
          popup = popups
        ) |>
        leaflet::addLegend(
          position = "bottomright",
          pal = pal,
          values = c(0, 100),
          title = tr("opp_col_score", l),
          opacity = 0.85
        ) |>
        leaflet::fitBounds(lng1 = bb[1], lat1 = bb[2], lng2 = bb[3], lat2 = bb[4])
    })

    # Demand vs Supply Gap Matrix Scatter Plot
    output$opp_scatter <- plotly::renderPlotly({
      df <- sf::st_drop_geometry(scored_sf())
      l  <- lang()
      if (nrow(df) == 0) return(plotly::plot_ly())

      df$country_disp <- tr_country(df$country_name, l)
      cntry_cols_disp <- setNames(unname(COUNTRY_COLORS), tr_country(names(COUNTRY_COLORS), l))

      p <- plotly::plot_ly(
        data = df,
        x = ~n_facilities_total,
        y = ~n_dest_clean,
        color = ~country_disp,
        colors = cntry_cols_disp,
        size = ~pmax(opp_score, 10),
        sizes = c(8, 28),
        type = "scatter",
        mode = "markers",
        marker = list(opacity = 0.8, line = list(color = "#FFFFFF", width = 1)),
        text = ~sprintf(
          "<b>%s</b> (%s)<br>%s: %.1f<br>%s: %s<br>%s: %d (%d / %d)<br>HNGI: %.1f",
          name, country_disp, tr("opp_col_score", l), opp_score,
          tr("opp_col_dest", l), format(n_dest_clean, big.mark = ","),
          tr("opp_axis_fac", l), n_facilities_total, n_mosques, n_restaurants, hngi_full
        ),
        hoverinfo = "text"
      ) %>%
        plotly::layout(
          xaxis = list(title = tr("opp_axis_fac", l)),
          yaxis = list(title = tr("opp_axis_dest", l), type = "log"),
          legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.18)
        )

      apply_plotly_theme(p)
    })

    # Ranking Table
    output$opp_table_dt <- DT::renderDataTable({
      df <- sf::st_drop_geometry(scored_sf())
      l  <- lang()
      if (nrow(df) == 0) {
        return(DT::datatable(data.frame(Message = tr("empty_filter_msg", l)), options = list(dom = "t"), rownames = FALSE))
      }

      tier_badges <- vapply(seq_len(nrow(df)), function(i) {
        cd <- df$tier_code[i]
        cls <- switch(cd,
          Prime = "badge-opp-prime",
          High = "badge-opp-high",
          Moderate = "badge-opp-moderate",
          "badge-opp-saturated"
        )
        sprintf("<span class='badge %s'>%s</span>", cls, tier_label(cd, l))
      }, character(1))

      strat_labels <- vapply(df$strategy_key, function(k) tr(k, l), character(1))
      gmaps_links  <- sprintf(
        "<a href='%s' target='_blank' rel='noopener' class='btn-gmaps'>&#128205; %s</a>",
        gmaps_place_url(df$cent_lat, df$cent_lng, paste(df$name, df$country_name)),
        tr("map_gmaps_open", l)
      )

      disp <- data.frame(
        Region   = htmltools::htmlEscape(df$name),
        Country  = tr_country(df$country_name, l),
        Dest     = df$n_dest_clean,
        Mosques  = df$n_mosques,
        Rest     = df$n_restaurants,
        Ratio    = sprintf("%.1f : 1", df$dest_per_fac),
        InfoGap  = sprintf("%.1f%%", df$info_gap_pct),
        HNGI     = df$hngi_full,
        Score    = df$opp_score,
        Tier     = tier_badges,
        Strategy = strat_labels,
        Maps     = gmaps_links,
        stringsAsFactors = FALSE
      )

      colnames(disp) <- c(
        tr("opp_col_region", l),
        tr("opp_col_country", l),
        tr("opp_col_dest", l),
        tr("opp_col_mosques", l),
        tr("opp_col_rest", l),
        tr("opp_col_ratio", l),
        tr("opp_col_infogap", l),
        tr("opp_col_hngi", l),
        tr("opp_col_score", l),
        tr("opp_col_tier", l),
        tr("opp_col_strategy", l),
        tr("search_col_gmaps", l)
      )

      DT::datatable(
        disp,
        escape = FALSE,
        rownames = FALSE,
        class = "table table-hover table-striped table-sm",
        options = list(
          pageLength = 12,
          lengthMenu = c(12, 25, 50, 100),
          order = list(list(8, "desc")),
          dom = "ftip"
        )
      )
    })
  })
}
