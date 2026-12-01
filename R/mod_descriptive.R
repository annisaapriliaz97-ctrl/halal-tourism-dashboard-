# R/mod_descriptive.R
# Descriptive Visualizations Tab UI and Server - Dynamic Multilingual Integration
# Point 1: 100% Comprehensive Translations
# Point 4: Explicit Distinction for Descriptive Visualizations

descriptive_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(
      class = "mb-3",
      uiOutput(ns("desc_header"))
    ),
    
    # Point 4: Visual Distinction Banner (Descriptive)
    div(
      class = "d-flex align-items-center gap-2 mb-3 flex-wrap",
      span(
        class = "badge",
        style = "background: linear-gradient(135deg, #5798D7, #2A68A6); color: white; font-size: 0.85rem; padding: 7px 14px; border-radius: 20px; box-shadow: 0 2px 8px rgba(87,152,215,0.3);",
        icon("chart-bar"), " ", textOutput(ns("desc_type_badge_text"), inline = TRUE)
      ),
      span(
        class = "badge bg-white text-muted border py-2 px-3",
        style = "font-size: 0.82rem;",
        textOutput(ns("desc_type_note_text"), inline = TRUE)
      )
    ),
    
    # Empty State Notice (if filter yields 0 records)
    uiOutput(ns("empty_state_alert")),
    
    # Dynamic Charts Container
    div(
      id = ns("charts_container"),
      
      # Row 1: Facility Counts & Density per 100 Destinations
      div(
        class = "row g-4",
        div(
          class = "col-lg-7",
          div(
            class = "card h-100",
            div(class = "card-header d-flex justify-content-between align-items-center",
                uiOutput(ns("title_chart1")),
                span(class = "badge badge-palette-blue", textOutput(ns("desc_badge_c1"), inline = TRUE))
            ),
            div(
              class = "card-body",
              plotly::plotlyOutput(ns("plot_fac_counts"), height = "360px"),
              div(class = "chart-caption", uiOutput(ns("caption_chart1")))
            )
          )
        ),
        div(
          class = "col-lg-5",
          div(
            class = "card h-100",
            div(class = "card-header d-flex justify-content-between align-items-center",
                uiOutput(ns("title_chart2")),
                span(class = "badge badge-palette-blue", textOutput(ns("desc_badge_c2"), inline = TRUE))
            ),
            div(
              class = "card-body",
              plotly::plotlyOutput(ns("plot_per_100"), height = "360px"),
              div(class = "chart-caption", uiOutput(ns("caption_chart2")))
            )
          )
        )
      ),
      
      # Row 2: Distance Boxplot & ECDF
      div(
        class = "row g-4 mt-1",
        div(
          class = "col-lg-6",
          div(
            class = "card h-100",
            div(class = "card-header d-flex justify-content-between align-items-center",
                uiOutput(ns("title_chart3")),
                span(class = "badge badge-palette-blue", textOutput(ns("desc_badge_c3"), inline = TRUE))
            ),
            div(
              class = "card-body",
              plotly::plotlyOutput(ns("plot_dist_box"), height = "360px"),
              div(class = "chart-caption", uiOutput(ns("caption_chart3")))
            )
          )
        ),
        div(
          class = "col-lg-6",
          div(
            class = "card h-100",
            div(class = "card-header d-flex justify-content-between align-items-center",
                uiOutput(ns("title_chart4")),
                span(class = "badge badge-palette-blue", textOutput(ns("desc_badge_c4"), inline = TRUE))
            ),
            div(
              class = "card-body",
              plotly::plotlyOutput(ns("plot_dist_ecdf"), height = "360px"),
              div(class = "chart-caption", uiOutput(ns("caption_chart4")))
            )
          )
        )
      ),
      
      # Row 3: Regional Ranking & Deprivation Thresholds
      div(
        class = "row g-4 mt-1",
        div(
          class = "col-lg-7",
          div(
            class = "card h-100",
            div(class = "card-header d-flex justify-content-between align-items-center",
                uiOutput(ns("title_chart5")),
                span(class = "badge badge-palette-blue", textOutput(ns("desc_badge_c5"), inline = TRUE))
            ),
            div(
              class = "card-body",
              plotly::plotlyOutput(ns("plot_thai_ranking"), height = "380px"),
              div(class = "chart-caption", uiOutput(ns("caption_chart5")))
            )
          )
        ),
        div(
          class = "col-lg-5",
          div(
            class = "card h-100",
            div(class = "card-header d-flex justify-content-between align-items-center",
                uiOutput(ns("title_chart6")),
                span(class = "badge badge-palette-blue", textOutput(ns("desc_badge_c6"), inline = TRUE))
            ),
            div(
              class = "card-body",
              plotly::plotlyOutput(ns("plot_thresholds"), height = "380px"),
              div(class = "chart-caption", uiOutput(ns("caption_chart6")))
            )
          )
        )
      )
    )
  )
}

descriptive_server <- function(id, selected_lang, filtered_data, all_data, selected_country, selected_category, app_aggregates) {
  moduleServer(id, function(input, output, session) {
    lang <- reactive({ selected_lang() })
    
    # Point 4: Visual Distinction Badges
    output$desc_type_badge_text <- renderText({ tr("desc_type_badge", lang()) })
    output$desc_type_note_text  <- renderText({ tr("desc_type_note", lang()) })
    output$desc_badge_c1 <- renderText({ tr("desc_card_badge", lang()) })
    output$desc_badge_c2 <- renderText({ tr("desc_card_badge", lang()) })
    output$desc_badge_c3 <- renderText({ tr("desc_card_badge", lang()) })
    output$desc_badge_c4 <- renderText({ tr("desc_card_badge", lang()) })
    output$desc_badge_c5 <- renderText({ tr("desc_card_badge", lang()) })
    output$desc_badge_c6 <- renderText({ tr("desc_card_badge", lang()) })
    
    output$desc_header <- renderUI({
      cntry <- selected_country()
      catg  <- selected_category()
      l     <- lang()
      div(
        h3(class = "m-0", style = "font-family: var(--font-main); color: var(--dark-navy); font-weight: 700;",
           tr("desc_title", l)),
        p(class = "text-muted m-0 mt-1",
          sprintf("%s (%s | %s)",
                  tr("ov_subtitle", l),
                  ifelse(is.null(cntry) || cntry == "All", tr("all_countries", l), tr_country(cntry, l)),
                  ifelse(is.null(catg) || catg == "All", tr("all_categories", l), tr_category(catg, l))))
      )
    })
    
    output$empty_state_alert <- renderUI({
      df <- filtered_data()
      l  <- lang()
      if (nrow(df) == 0) {
        div(
          class = "alert alert-warning text-center p-4 my-3",
          icon("search-minus"),
          tags$b(paste0(" ", tr("empty_filter_msg", l))),
          p(class = "m-0 mt-1 small text-muted", tr("empty_filter_tip", l))
        )
      } else {
        NULL
      }
    })
    
    # Chart Titles & Captions
    output$title_chart1 <- renderUI({ h5(class = "m-0", tr("chart_fac_per_country_title", lang())) })
    output$caption_chart1 <- renderUI({
      cntry <- selected_country()
      l <- lang()
      if (is.null(cntry) || cntry == "All") tr("chart_fac_per_country_takeaway", l)
      else sprintf(tr("kf_filtered_breakdown_fmt", l), tr_country(cntry, l))
    })
    
    output$title_chart2 <- renderUI({ h5(class = "m-0", tr("chart_per_100_title", lang())) })
    output$caption_chart2 <- renderUI({ tr("chart_per_100_takeaway", lang()) })
    
    output$title_chart3 <- renderUI({ h5(class = "m-0", tr("chart_distance_box_title", lang())) })
    output$caption_chart3 <- renderUI({ tr("chart_distance_box_takeaway", lang()) })
    
    output$title_chart4 <- renderUI({ h5(class = "m-0", tr("chart_distance_ecdf_title", lang())) })
    output$caption_chart4 <- renderUI({ tr("chart_distance_ecdf_takeaway", lang()) })
    
    output$title_chart5 <- renderUI({
      cntry <- selected_country()
      l     <- lang()
      h5(class = "m-0",
         if (is.null(cntry) || cntry == "Thailand" || cntry == "All") tr("chart_thai_prov_title", l)
         else paste0(tr_country(cntry, l), ": ", tr("kf_filtered_toplocs_title", l)))
    })
    output$caption_chart5 <- renderUI({
      cntry <- selected_country()
      l <- lang()
      if (is.null(cntry) || cntry == "Thailand" || cntry == "All") tr("chart_thai_prov_takeaway", l)
      else sprintf(tr("kf_filtered_subregs_fmt", l), tr_country(cntry, l))
    })
    
    output$title_chart6 <- renderUI({ h5(class = "m-0", tr("chart_thresholds_title", lang())) })
    output$caption_chart6 <- renderUI({ tr("chart_thresholds_takeaway", lang()) })
    
    # 1. Facility Counts by Country and Category (Grouped Bars)
    output$plot_fac_counts <- plotly::renderPlotly({
      df <- filtered_data()
      l  <- lang()
      if (nrow(df) == 0) return(plotly::plot_ly())
      
      summary_df <- df %>%
        filter(category %in% c("Mosque", "Halal restaurant")) %>%
        group_by(country, category) %>%
        summarise(count = n(), .groups = "drop")
      
      if (nrow(summary_df) == 0) return(plotly::plot_ly())
      summary_df$country_disp <- tr_country(summary_df$country, l)
      summary_df$category_disp <- tr_category(summary_df$category, l)
      cat_cols_disp <- setNames(unname(CATEGORY_COLORS[c("Mosque", "Halal restaurant")]),
                                tr_category(c("Mosque", "Halal restaurant"), l))
      
      p <- plotly::plot_ly(
        data = summary_df,
        x = ~country_disp,
        y = ~count,
        color = ~category_disp,
        colors = cat_cols_disp,
        type = "bar"
      ) %>%
        plotly::layout(
          barmode = "group",
          yaxis = list(title = tr("axis_fac_count_log", l), type = "log"),
          xaxis = list(title = ""),
          legend = list(orientation = "h", x = 0.1, y = 1.15)
        )
      
      apply_plotly_theme(p)
    })
    
    # 2. Halal Facilities per 100 Destinations (Bar Chart)
    output$plot_per_100 <- plotly::renderPlotly({
      df <- filtered_data()
      tot_df <- all_data
      cntry <- selected_country()
      l <- lang()
      
      countries_eval <- if (is.null(cntry) || cntry == "All") levels(tot_df$country) else cntry
      
      per_100_data <- data.frame(
        country = countries_eval,
        country_disp = tr_country(countries_eval, l),
        stringsAsFactors = FALSE
      )
      
      per_100_data$facilities_per_100 <- sapply(countries_eval, function(c_name) {
        c_sub <- df[df$country == c_name, ]
        tot_c <- tot_df[tot_df$country == c_name, ]
        n_fac <- sum(c_sub$category %in% c("Mosque", "Halal restaurant"))
        n_dest <- sum(tot_c$category == "Destination")
        if (n_dest > 0) round(100 * n_fac / n_dest, 2) else 0
      })
      
      p <- plotly::plot_ly(
        data = per_100_data,
        x = ~reorder(country_disp, facilities_per_100),
        y = ~facilities_per_100,
        type = "bar",
        marker = list(
          color = BRAND_COLORS$primary,
          line = list(color = BRAND_COLORS$blue_dark, width = 1)
        )
      ) %>%
        plotly::layout(
          yaxis = list(title = tr("axis_fac_per_100_sights", l)),
          xaxis = list(title = "")
        )
      
      apply_plotly_theme(p)
    })
    
    # 3. Distance Boxplot (Log Scale)
    output$plot_dist_box <- plotly::renderPlotly({
      df <- filtered_data()
      l  <- lang()
      dest_df <- df[df$category == "Destination" & !is.na(df$dist_mosque_km), ]
      
      if (nrow(dest_df) == 0) {
        tot_df <- all_data
        cntry <- selected_country()
        dest_df <- if (is.null(cntry) || cntry == "All") tot_df[tot_df$category == "Destination", ] else tot_df[tot_df$country == cntry & tot_df$category == "Destination", ]
      }
      
      if (nrow(dest_df) == 0) return(plotly::plot_ly())
      dest_df$country_disp <- tr_country(dest_df$country, l)
      cntry_cols_disp <- setNames(unname(COUNTRY_COLORS), tr_country(names(COUNTRY_COLORS), l))
      
      p <- plotly::plot_ly(
        data = dest_df,
        x = ~country_disp,
        y = ~dist_mosque_km,
        color = ~country_disp,
        colors = cntry_cols_disp,
        type = "box",
        boxpoints = FALSE
      ) %>%
        plotly::layout(
          yaxis = list(title = tr("axis_dist_mosque_km_log", l), type = "log"),
          xaxis = list(title = ""),
          showlegend = FALSE
        )
      
      apply_plotly_theme(p)
    })
    
    # 4. ECDF of Distance to Nearest Mosque
    output$plot_dist_ecdf <- plotly::renderPlotly({
      df <- filtered_data()
      l  <- lang()
      dest_df <- df[df$category == "Destination" & !is.na(df$dist_mosque_km), ]
      
      if (nrow(dest_df) == 0) {
        p_data <- app_aggregates$ecdf_df %>% filter(facility == "Mosque")
      } else {
        cntries <- unique(as.character(dest_df$country))
        p_data <- app_aggregates$ecdf_df %>%
          filter(facility == "Mosque", country %in% cntries)
      }
      
      if (nrow(p_data) == 0) return(plotly::plot_ly())
      p_data$country_disp <- tr_country(p_data$country, l)
      cntry_cols_disp <- setNames(unname(COUNTRY_COLORS), tr_country(names(COUNTRY_COLORS), l))
      
      p <- plotly::plot_ly(
        data = p_data,
        x = ~distance_km,
        y = ~percentile,
        color = ~country_disp,
        colors = cntry_cols_disp,
        type = "scatter",
        mode = "lines",
        line = list(width = 2.5)
      ) %>%
        plotly::layout(
          xaxis = list(title = tr("axis_dist_to_mosque_km", l), range = c(0, 50)),
          yaxis = list(title = tr("axis_cum_pct_dest", l), range = c(0, 102)),
          legend = list(orientation = "h", x = 0.1, y = 1.15)
        )
      
      apply_plotly_theme(p)
    })
    
    # 5. Regional Facilities Ranking
    output$plot_thai_ranking <- plotly::renderPlotly({
      cntry <- selected_country()
      df <- filtered_data()
      tot_df <- all_data
      
      if (is.null(cntry) || cntry == "Thailand" || cntry == "All") {
        thai_data <- app_aggregates$thailand_province_ranking %>% head(15)
        p <- plotly::plot_ly(
          data = thai_data,
          y = ~reorder(province, halal_facilities),
          x = ~halal_facilities,
          type = "bar",
          orientation = "h",
          marker = list(
            color = BRAND_COLORS$secondary,
            line = list(color = BRAND_COLORS$olive_dark, width = 1)
          )
        ) %>%
          plotly::layout(
            xaxis = list(title = tr("axis_halal_fac_thai", lang())),
            yaxis = list(title = "", categoryorder = "array", categoryarray = thai_data$province)
          )
      } else {
        loc_df <- df[!is.na(df$province_or_region) & df$province_or_region != "", ]
        if (nrow(loc_df) == 0) loc_df <- tot_df[tot_df$country == cntry & !is.na(tot_df$province_or_region), ]
        
        top_locs <- loc_df %>%
          count(province_or_region, name = "count") %>%
          top_n(15, count) %>%
          arrange(count)
        
        p <- plotly::plot_ly(data = top_locs, y = ~province_or_region, x = ~count, type = "bar", orientation = "h",
                             marker = list(color = BRAND_COLORS$blue_dark)) %>%
          plotly::layout(
            xaxis = list(title = sprintf(tr("kf_facilities_in_fmt", lang()), tr_country(cntry, lang()))),
            yaxis = list(title = "", categoryorder = "array", categoryarray = top_locs$province_or_region)
          )
      }
      
      apply_plotly_theme(p)
    })
    
    # 6. Share of Destinations Farther than Thresholds
    output$plot_thresholds <- plotly::renderPlotly({
      df <- filtered_data()
      tot_df <- all_data
      dest_df <- df[df$category == "Destination" & !is.na(df$dist_mosque_km), ]
      if (nrow(dest_df) == 0) {
        cntry <- selected_country()
        dest_df <- if (is.null(cntry) || cntry == "All") tot_df[tot_df$category == "Destination", ] else tot_df[tot_df$country == cntry & tot_df$category == "Destination", ]
      }
      
      if (nrow(dest_df) == 0) return(plotly::plot_ly())
      
      threshold_summary <- dest_df %>%
        group_by(country) %>%
        summarise(
          farther_1km_pct = round(100 * mean(dist_mosque_km > 1), 1),
          farther_2km_pct = round(100 * mean(dist_mosque_km > 2), 1),
          farther_5km_pct = round(100 * mean(dist_mosque_km > 5), 1),
          farther_10km_pct = round(100 * mean(dist_mosque_km > 10), 1),
          .groups = "drop"
        )
      threshold_summary$country_disp <- tr_country(threshold_summary$country, lang())
      
      p <- plotly::plot_ly(data = threshold_summary, x = ~country_disp) %>%
        plotly::add_bars(y = ~farther_1km_pct, name = tr("plot_threshold_1km", lang()), marker = list(color = BRAND_COLORS$blue_pale)) %>%
        plotly::add_bars(y = ~farther_2km_pct, name = tr("plot_threshold_2km", lang()), marker = list(color = BRAND_COLORS$blue_light)) %>%
        plotly::add_bars(y = ~farther_5km_pct, name = tr("plot_threshold_5km", lang()), marker = list(color = BRAND_COLORS$primary)) %>%
        plotly::add_bars(y = ~farther_10km_pct, name = tr("plot_threshold_10km", lang()), marker = list(color = BRAND_COLORS$blue_dark)) %>%
        plotly::layout(
          barmode = "group",
          yaxis = list(title = tr("axis_pct_dest_beyond", lang()), range = c(0, 105)),
          xaxis = list(title = "")
        )
      
      apply_plotly_theme(p)
    })
  })
}
