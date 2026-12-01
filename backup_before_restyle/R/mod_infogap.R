# R/mod_infogap.R
# Halal Information Gap & Verification Deficits Tab UI and Server - Dynamic Filter Integration

infogap_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(
      class = "mb-3",
      uiOutput(ns("info_header"))
    ),
    
    # Empty State Alert
    uiOutput(ns("empty_state_alert")),
    
    # HNGI Scorecards
    uiOutput(ns("hngi_cards_ui")),
    
    # Row 1: Halal Status Certification Deficit & Coordinate Accuracy
    div(
      class = "row g-4 mt-1",
      div(
        class = "col-lg-6",
        div(
          class = "card h-100",
          div(class = "card-header", uiOutput(ns("title_chart_status"))),
          div(
            class = "card-body",
            plotly::plotlyOutput(ns("plot_halal_status"), height = "350px"),
            div(class = "chart-caption", uiOutput(ns("caption_chart_status")))
          )
        )
      ),
      div(
        class = "col-lg-6",
        div(
          class = "card h-100",
          div(class = "card-header", uiOutput(ns("title_chart_accuracy"))),
          div(
            class = "card-body",
            plotly::plotlyOutput(ns("plot_coord_accuracy"), height = "350px"),
            div(class = "chart-caption", uiOutput(ns("caption_chart_accuracy")))
          )
        )
      )
    ),
    
    # Row 2: Distance Deprivation & HNGI Composite Table
    div(
      class = "row g-4 mt-1",
      div(
        class = "col-lg-5",
        div(
          class = "card h-100",
          div(class = "card-header", uiOutput(ns("title_chart_deprivation"))),
          div(
            class = "card-body",
            plotly::plotlyOutput(ns("plot_deprivation"), height = "350px"),
            div(class = "chart-caption", uiOutput(ns("caption_chart_deprivation")))
          )
        )
      ),
      div(
        class = "col-lg-7",
        div(
          class = "card h-100",
          div(class = "card-header d-flex justify-content-between align-items-center",
              uiOutput(ns("title_hngi_table")),
              span(class = "badge bg-light text-dark border", "Live Filtered Metric")
          ),
          div(
            class = "card-body p-0",
            div(class = "table-responsive", uiOutput(ns("hngi_table_ui"))),
            div(class = "chart-caption m-3", uiOutput(ns("caption_hngi_table")))
          )
        )
      )
    )
  )
}

infogap_server <- function(id, selected_lang, filtered_data, all_data, selected_country, selected_category, app_aggregates) {
  moduleServer(id, function(input, output, session) {
    lang <- reactive({ selected_lang() })
    
    output$info_header <- renderUI({
      cntry <- selected_country()
      catg <- selected_category()
      div(
        h3(class = "m-0", style = "font-family: var(--font-heading); color: var(--dark-navy); font-weight: 700;",
           tr("info_title", lang())),
        p(class = "text-muted m-0 mt-1",
          sprintf("Quantifying verification deficits and navigation frictions (%s | %s)",
                  ifelse(cntry == "All", "All Countries", cntry),
                  ifelse(catg == "All", "All Categories", catg)))
      )
    })
    
    output$empty_state_alert <- renderUI({
      df <- filtered_data()
      if (nrow(df) == 0) {
        div(
          class = "alert alert-warning text-center p-4 my-3",
          icon("exclamation-circle"),
          tags$b(" No data available for the active filter selection.")
        )
      } else {
        NULL
      }
    })
    
    output$title_chart_status <- renderUI({ h5(class = "m-0", tr("chart_halal_status_title", lang())) })
    output$caption_chart_status <- renderUI({ tr("chart_halal_status_takeaway", lang()) })
    
    output$title_chart_accuracy <- renderUI({ h5(class = "m-0", tr("chart_coord_acc_title", lang())) })
    output$caption_chart_accuracy <- renderUI({ tr("chart_coord_acc_takeaway", lang()) })
    
    output$title_chart_deprivation <- renderUI({ h5(class = "m-0", tr("chart_distance_gap_title", lang())) })
    output$caption_chart_deprivation <- renderUI({ tr("chart_distance_gap_takeaway", lang()) })
    
    output$title_hngi_table <- renderUI({ h5(class = "m-0", tr("hngi_table_title", lang())) })
    output$caption_hngi_table <- renderUI({ tr("hngi_table_takeaway", lang()) })
    
    # HNGI Visual Cards (Filtered)
    output$hngi_cards_ui <- renderUI({
      df <- filtered_data()
      tot_df <- all_data
      if (nrow(df) == 0) return(NULL)
      
      cntry <- selected_country()
      countries_show <- if (cntry == "All") levels(tot_df$country) else cntry
      
      hngi_base <- app_aggregates$hngi_table
      sub_hngi <- hngi_base[hngi_base$country %in% countries_show, ]
      
      col_width <- if (length(countries_show) == 1) "col-12 col-md-6" else "col-6 col-md-3"
      
      div(
        class = "row g-3",
        lapply(1:nrow(sub_hngi), function(i) {
          row <- sub_hngi[i, ]
          b_color <- if (row$gap_level == "Critical Gap") "#D4704B"
                     else if (row$gap_level == "Substantial Gap") "#5798D7"
                     else if (row$gap_level == "Moderate Gap") "#B9C255"
                     else "#2E68A6"
          
          div(
            class = col_width,
            div(
              class = "card p-3 h-100",
              style = paste0("border-top: 4px solid ", b_color, " !important;"),
              div(class = "d-flex justify-content-between align-items-center mb-1",
                  tags$b(class = "text-muted small", row$country),
                  span(class = "badge bg-light text-dark border", row$gap_level)
              ),
              div(class = "h2 m-0", style = "font-family: var(--font-heading); font-weight: 800; color: var(--dark-navy);",
                  sprintf("%.1f", row$hngi_index)),
              div(class = "small text-muted mt-2",
                  sprintf("Distance: %.0f | Deficit: %.0f | Uncert: %.0f",
                          row$dist_gap_score, row$density_deficit_score, row$info_gap_score))
            )
          )
        })
      )
    })
    
    # 1. Halal Verification Status (Bar Chart)
    output$plot_halal_status <- plotly::renderPlotly({
      df <- filtered_data()
      tot_df <- all_data
      rest_df <- df[df$category == "Halal restaurant", ]
      if (nrow(rest_df) == 0) {
        cntry <- selected_country()
        rest_df <- if (cntry == "All") tot_df[tot_df$category == "Halal restaurant", ] else tot_df[tot_df$country == cntry & tot_df$category == "Halal restaurant", ]
      }
      
      if (nrow(rest_df) == 0) return(plotly::plot_ly())
      
      cert_df <- rest_df %>%
        group_by(country) %>%
        summarise(
          certified_n = sum(grepl("Certified|KMF", halal_status, ignore.case = TRUE)),
          self_or_claimed_n = sum(grepl("claimed|friendly|self", halal_status, ignore.case = TRUE)),
          pork_beef_free_only_n = sum(grepl("Free", halal_status, ignore.case = TRUE)),
          unspecified_n = sum(is.na(halal_status) | halal_status == ""),
          .groups = "drop"
        )
      
      p <- plotly::plot_ly(data = cert_df, x = ~country) %>%
        plotly::add_bars(y = ~certified_n, name = "Third-Party Certified", marker = list(color = "#8F9930")) %>%
        plotly::add_bars(y = ~self_or_claimed_n, name = "Self-Claimed / Friendly", marker = list(color = "#5798D7")) %>%
        plotly::add_bars(y = ~pork_beef_free_only_n, name = "Pork/Beef-Free Only", marker = list(color = "#D4704B"))
      
      if (any(cert_df$unspecified_n > 0)) {
        p <- p %>% plotly::add_bars(y = ~unspecified_n, name = "Unspecified", marker = list(color = "#A0B0C0"))
      }
      
      p <- p %>% plotly::layout(
        barmode = "stack",
        yaxis = list(title = "Halal Dining Venues in Selection"),
        xaxis = list(title = ""),
        legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.15)
      )
      
      apply_plotly_theme(p)
    })
    
    # 2. Coordinate Accuracy Distribution
    output$plot_coord_accuracy <- plotly::renderPlotly({
      df <- filtered_data()
      if (nrow(df) == 0) return(plotly::plot_ly())
      
      acc_df <- df %>%
        mutate(coord_accuracy = ifelse(is.na(coord_accuracy) | coord_accuracy == "", "Unspecified", coord_accuracy)) %>%
        group_by(country, coord_accuracy) %>%
        summarise(count = n(), .groups = "drop")
      
      p <- plotly::plot_ly(
        data = acc_df,
        x = ~country,
        y = ~count,
        color = ~coord_accuracy,
        colors = c("#8F9930", "#D4704B", "#2E68A6", "#5798D7", "#A0B0C0"),
        type = "bar"
      ) %>%
        plotly::layout(
          barmode = "stack",
          yaxis = list(title = "Point Records", type = "log"),
          xaxis = list(title = ""),
          legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.2)
        )
      
      apply_plotly_theme(p)
    })
    
    # 3. Distance Deprivation Beyond 2 km
    output$plot_deprivation <- plotly::renderPlotly({
      df <- filtered_data()
      tot_df <- all_data
      dest_df <- df[df$category == "Destination" & !is.na(df$dist_mosque_km), ]
      if (nrow(dest_df) == 0) {
        cntry <- selected_country()
        dest_df <- if (cntry == "All") tot_df[tot_df$category == "Destination", ] else tot_df[tot_df$country == cntry & tot_df$category == "Destination", ]
      }
      
      if (nrow(dest_df) == 0) return(plotly::plot_ly())
      
      dep_df <- dest_df %>%
        group_by(country) %>%
        summarise(farther_2km_pct = round(100 * mean(dist_mosque_km > 2), 1), .groups = "drop")
      
      cols <- c("Japan" = "#C9683E", "France" = "#2E68A6", "South Korea" = "#7F8E24", "Thailand" = "#4499E0")
      
      p <- plotly::plot_ly(
        data = dep_df,
        x = ~country,
        y = ~farther_2km_pct,
        type = "bar",
        marker = list(color = cols[as.character(dep_df$country)]),
        text = ~paste0(farther_2km_pct, "%"),
        textposition = "outside"
      ) %>%
        plotly::layout(
          yaxis = list(title = "% Attractions > 2 km from Mosque", range = c(0, 110)),
          xaxis = list(title = "")
        )
      
      apply_plotly_theme(p)
    })
    
    # 4. HNGI Composite Table (Filtered)
    output$hngi_table_ui <- renderUI({
      df <- filtered_data()
      tot_df <- all_data
      if (nrow(df) == 0) return(div(class = "p-3 text-muted", "No HNGI records."))
      
      cntry <- selected_country()
      countries_show <- if (cntry == "All") levels(tot_df$country) else cntry
      
      hngi_base <- app_aggregates$hngi_table
      sub_hngi <- hngi_base[hngi_base$country %in% countries_show, ]
      
      tags$table(
        class = "table table-hover table-striped mb-0",
        tags$thead(
          tags$tr(
            tags$th(tr("dq_col_country", lang())),
            tags$th(class = "text-end", "Distance Gap (40%)"),
            tags$th(class = "text-end", "Density Deficit (35%)"),
            tags$th(class = "text-end", "Info Gap (25%)"),
            tags$th(class = "text-end", tags$b("HNGI Composite")),
            tags$th(class = "text-center", "Classification")
          )
        ),
        tags$tbody(
          lapply(1:nrow(sub_hngi), function(i) {
            row <- sub_hngi[i, ]
            badge_class <- if (row$gap_level == "Critical Gap") "bg-danger"
                           else if (row$gap_level == "Substantial Gap") "bg-warning text-dark"
                           else if (row$gap_level == "Moderate Gap") "bg-info text-dark"
                           else "bg-success"
            tags$tr(
              tags$td(tags$b(row$country)),
              tags$td(class = "text-end", sprintf("%.1f%%", row$dist_gap_score)),
              tags$td(class = "text-end", sprintf("%.1f", row$density_deficit_score)),
              tags$td(class = "text-end", sprintf("%.1f%%", row$info_gap_score)),
              tags$td(class = "text-end", tags$b(style = "font-size: 1.05rem;", sprintf("%.1f", row$hngi_index))),
              tags$td(class = "text-center", span(class = paste("badge", badge_class), row$gap_level))
            )
          })
        )
      )
    })
  })
}
