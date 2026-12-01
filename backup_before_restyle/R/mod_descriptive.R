# R/mod_descriptive.R
# Descriptive Visualizations Tab UI and Server - Dynamic Filter Integration

descriptive_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(
      class = "mb-3",
      uiOutput(ns("desc_header"))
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
            div(class = "card-header", uiOutput(ns("title_chart1"))),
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
            div(class = "card-header", uiOutput(ns("title_chart2"))),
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
                span(class = "badge bg-light text-dark border", "Dynamic Filtered")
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
            div(class = "card-header", uiOutput(ns("title_chart4"))),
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
            div(class = "card-header", uiOutput(ns("title_chart5"))),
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
            div(class = "card-header", uiOutput(ns("title_chart6"))),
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
    
    output$desc_header <- renderUI({
      cntry <- selected_country()
      catg <- selected_category()
      div(
        h3(class = "m-0", style = "font-family: var(--font-heading); color: var(--dark-navy); font-weight: 700;",
           tr("desc_title", lang())),
        p(class = "text-muted m-0 mt-1",
          sprintf("Empirical benchmarking of spatial accessibility and supply-demand ratios (%s | %s)",
                  ifelse(cntry == "All", "All Countries", cntry),
                  ifelse(catg == "All", "All Categories", catg)))
      )
    })
    
    output$empty_state_alert <- renderUI({
      df <- filtered_data()
      if (nrow(df) == 0) {
        div(
          class = "alert alert-warning text-center p-4 my-3",
          icon("search-minus"),
          tags$b(" No data matches the selected filter combination."),
          p(class = "m-0 mt-1 small text-muted", "Descriptive charts require at least one matching record.")
        )
      } else {
        NULL
      }
    })
    
    # Chart Titles & Captions
    output$title_chart1 <- renderUI({ h5(class = "m-0", tr("chart_fac_per_country_title", lang())) })
    output$caption_chart1 <- renderUI({
      cntry <- selected_country()
      if (cntry == "All") tr("chart_fac_per_country_takeaway", lang())
      else sprintf("Displaying verified facility breakdown for %s under active filter criteria.", cntry)
    })
    
    output$title_chart2 <- renderUI({ h5(class = "m-0", tr("chart_per_100_title", lang())) })
    output$caption_chart2 <- renderUI({ tr("chart_per_100_takeaway", lang()) })
    
    output$title_chart3 <- renderUI({ h5(class = "m-0", tr("chart_distance_box_title", lang())) })
    output$caption_chart3 <- renderUI({ tr("chart_distance_box_takeaway", lang()) })
    
    output$title_chart4 <- renderUI({ h5(class = "m-0", tr("chart_distance_ecdf_title", lang())) })
    output$caption_chart4 <- renderUI({ tr("chart_distance_ecdf_takeaway", lang()) })
    
    output$title_chart5 <- renderUI({
      cntry <- selected_country()
      h5(class = "m-0",
         if (cntry == "Thailand" || cntry == "All") tr("chart_thai_prov_title", lang())
         else sprintf("%s: Top Regional / City Locations", cntry))
    })
    output$caption_chart5 <- renderUI({
      cntry <- selected_country()
      if (cntry == "Thailand" || cntry == "All") tr("chart_thai_prov_takeaway", lang())
      else sprintf("Distribution of available amenities across sub-regions of %s.", cntry)
    })
    
    output$title_chart6 <- renderUI({ h5(class = "m-0", tr("chart_thresholds_title", lang())) })
    output$caption_chart6 <- renderUI({ tr("chart_thresholds_takeaway", lang()) })
    
    # 1. Facility Counts by Country and Category (Grouped Bars)
    output$plot_fac_counts <- plotly::renderPlotly({
      df <- filtered_data()
      if (nrow(df) == 0) return(plotly::plot_ly())
      
      summary_df <- df %>%
        group_by(country) %>%
        summarise(
          n_mosques = sum(category == "Mosque"),
          n_restaurants = sum(category == "Halal restaurant"),
          n_destinations = sum(category == "Destination"),
          .groups = "drop"
        )
      
      p <- plotly::plot_ly(data = summary_df, x = ~country)
      
      catg <- selected_category()
      if (catg == "All" || catg == "Mosque") {
        p <- p %>% plotly::add_bars(y = ~n_mosques, name = "Mosques", marker = list(color = "#8F9930"))
      }
      if (catg == "All" || catg == "Halal restaurant") {
        p <- p %>% plotly::add_bars(y = ~n_restaurants, name = "Halal Dining", marker = list(color = "#3B7BBF"))
      }
      if (catg == "Destination") {
        p <- p %>% plotly::add_bars(y = ~n_destinations, name = "Destinations", marker = list(color = "#183B63"))
      }
      
      p <- p %>% plotly::layout(
        barmode = "group",
        yaxis = list(title = "Number of Verified Facilities in Selection"),
        xaxis = list(title = "")
      )
      
      apply_plotly_theme(p)
    })
    
    # 2. Facilities per 100 Destinations
    output$plot_per_100 <- plotly::renderPlotly({
      df <- filtered_data()
      tot_df <- all_data
      if (nrow(df) == 0) return(plotly::plot_ly())
      
      summary_df <- df %>%
        group_by(country) %>%
        summarise(
          n_halal = sum(category %in% c("Mosque", "Halal restaurant")),
          n_dest = sum(category == "Destination"),
          .groups = "drop"
        )
      
      # Use total destinations if category filter filtered out destinations
      if (all(summary_df$n_dest == 0)) {
        tot_dests <- tot_df %>%
          filter(category == "Destination") %>%
          count(country, name = "n_dest")
        summary_df <- summary_df %>%
          select(-n_dest) %>%
          left_join(tot_dests, by = "country")
      }
      
      summary_df$density <- ifelse(summary_df$n_dest > 0, round(100 * summary_df$n_halal / summary_df$n_dest, 2), 0)
      cols <- c("Japan" = "#C9683E", "France" = "#2E68A6", "South Korea" = "#7F8E24", "Thailand" = "#4499E0")
      
      p <- plotly::plot_ly(
        data = summary_df,
        x = ~country,
        y = ~density,
        type = "bar",
        marker = list(color = cols[as.character(summary_df$country)]),
        text = ~paste0(density, " / 100"),
        textposition = "outside"
      ) %>%
        plotly::layout(
          yaxis = list(title = "Halal Facilities per 100 Destinations"),
          xaxis = list(title = "")
        )
      
      apply_plotly_theme(p)
    })
    
    # 3. Distance Boxplot (Dynamic from filtered data)
    output$plot_dist_box <- plotly::renderPlotly({
      df <- filtered_data()
      tot_df <- all_data
      dest_df <- df[df$category == "Destination" & !is.na(df$dist_mosque_km), ]
      
      # If category filter excluded destinations, fallback to destinations for the selected country
      if (nrow(dest_df) == 0) {
        cntry <- selected_country()
        dest_df <- if (cntry == "All") tot_df[tot_df$category == "Destination", ] else tot_df[tot_df$country == cntry & tot_df$category == "Destination", ]
      }
      
      if (nrow(dest_df) == 0) return(plotly::plot_ly())
      
      p <- plotly::plot_ly(
        data = dest_df,
        x = ~country,
        y = ~pmax(0.05, dist_mosque_km),
        type = "box",
        marker = list(color = "#2E68A6", size = 3),
        line = list(color = "#132E4F"),
        fillcolor = "rgba(87, 152, 215, 0.4)",
        boxpoints = FALSE
      ) %>%
        plotly::layout(
          yaxis = list(title = "Distance to Nearest Mosque (km, log scale)", type = "log"),
          xaxis = list(title = "")
        )
      
      apply_plotly_theme(p)
    })
    
    # 4. ECDF Curve of Distances (Dynamic)
    output$plot_dist_ecdf <- plotly::renderPlotly({
      df <- filtered_data()
      tot_df <- all_data
      dest_df <- df[df$category == "Destination" & !is.na(df$dist_mosque_km), ]
      if (nrow(dest_df) == 0) {
        cntry <- selected_country()
        dest_df <- if (cntry == "All") tot_df[tot_df$category == "Destination", ] else tot_df[tot_df$country == cntry & tot_df$category == "Destination", ]
      }
      
      if (nrow(dest_df) == 0) return(plotly::plot_ly())
      
      cols <- c("Japan" = "#C9683E", "France" = "#2E68A6", "South Korea" = "#7F8E24", "Thailand" = "#4499E0")
      probs <- seq(0.01, 0.99, by = 0.01)
      
      p <- plotly::plot_ly()
      for (cntry in unique(as.character(dest_df$country))) {
        sub_d <- dest_df[dest_df$country == cntry, ]
        if (nrow(sub_d) < 5) next
        quants <- quantile(sub_d$dist_mosque_km, probs = probs, na.rm = TRUE)
        ecdf_curve <- data.frame(
          distance_km = as.numeric(quants),
          percentile = probs * 100
        )
        
        p <- p %>% plotly::add_lines(
          data = ecdf_curve,
          x = ~distance_km,
          y = ~percentile,
          name = cntry,
          line = list(color = cols[cntry], width = 2.5),
          hovertemplate = paste0("<b>", cntry, "</b><br>Distance: %{x:.1f} km<br>Cumulative: %{y:.0f}%<extra></extra>")
        )
      }
      
      p <- p %>% plotly::layout(
        xaxis = list(title = "Distance to Nearest Mosque (km)", range = c(0, 100)),
        yaxis = list(title = "Cumulative % of Destinations", range = c(0, 100))
      )
      
      apply_plotly_theme(p)
    })
    
    # 5. Thailand Province Ranking (or regional ranking for selected country)
    output$plot_thai_ranking <- plotly::renderPlotly({
      cntry <- selected_country()
      df <- filtered_data()
      tot_df <- all_data
      
      if (cntry == "Thailand" || cntry == "All") {
        ranking_df <- head(app_aggregates$thailand_province_ranking, 15)
        ranking_df <- ranking_df[order(ranking_df$halal_facilities), ]
        
        p <- plotly::plot_ly(data = ranking_df, y = ~province) %>%
          plotly::add_bars(x = ~n_masjid, name = "Mosques", marker = list(color = "#8F9930"), orientation = "h") %>%
          plotly::add_bars(x = ~n_restoran, name = "Restaurants", marker = list(color = "#3B7BBF"), orientation = "h") %>%
          plotly::layout(
            barmode = "stack",
            xaxis = list(title = "Halal Facilities (Thailand Provinces)"),
            yaxis = list(title = "", categoryorder = "array", categoryarray = ranking_df$province),
            legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.15)
          )
      } else {
        # Top locations/cities for selected country
        loc_df <- df[!is.na(df$province_or_region) & df$province_or_region != "", ]
        if (nrow(loc_df) == 0) loc_df <- tot_df[tot_df$country == cntry & !is.na(tot_df$province_or_region), ]
        
        top_locs <- loc_df %>%
          count(province_or_region, name = "count") %>%
          top_n(15, count) %>%
          arrange(count)
        
        p <- plotly::plot_ly(data = top_locs, y = ~province_or_region, x = ~count, type = "bar", orientation = "h",
                             marker = list(color = "#2E68A6")) %>%
          plotly::layout(
            xaxis = list(title = sprintf("Facilities in %s", cntry)),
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
        dest_df <- if (cntry == "All") tot_df[tot_df$category == "Destination", ] else tot_df[tot_df$country == cntry & tot_df$category == "Destination", ]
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
      
      p <- plotly::plot_ly(data = threshold_summary, x = ~country) %>%
        plotly::add_bars(y = ~farther_1km_pct, name = "> 1 km", marker = list(color = "#AFCDE8")) %>%
        plotly::add_bars(y = ~farther_2km_pct, name = "> 2 km", marker = list(color = "#5798D7")) %>%
        plotly::add_bars(y = ~farther_5km_pct, name = "> 5 km", marker = list(color = "#2E68A6")) %>%
        plotly::add_bars(y = ~farther_10km_pct, name = "> 10 km", marker = list(color = "#132E4F")) %>%
        plotly::layout(
          barmode = "group",
          yaxis = list(title = "% Destinations Beyond Threshold", range = c(0, 105)),
          xaxis = list(title = "")
        )
      
      apply_plotly_theme(p)
    })
  })
}
