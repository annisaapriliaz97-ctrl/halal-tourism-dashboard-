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
              uiOutput(ns("badge_hngi_live"), inline = TRUE)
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
    
    output$badge_hngi_live <- renderUI({
      span(class = "badge bg-light text-dark border", tr("info_badge_live", lang()))
    })
    
    output$info_header <- renderUI({
      cntry <- selected_country()
      catg <- selected_category()
      cntry_str <- if (cntry == "All") tr("all_countries", lang()) else tr_country(cntry, lang())
      catg_str <- if (catg == "All") tr("all_categories", lang()) else if (catg == "Mosque") tr("cat_mosque", lang()) else if (catg == "Halal restaurant") tr("cat_restaurant", lang()) else tr("cat_destination", lang())
      div(
        h3(class = "m-0", style = "font-family: var(--font-main); color: var(--dark-navy); font-weight: 700;",
           tr("info_title", lang())),
        p(class = "text-muted m-0 mt-1",
          sprintf("%s (%s | %s)",
                  tr("info_subtitle", lang()),
                  cntry_str,
                  catg_str))
      )
    })
    
    output$empty_state_alert <- renderUI({
      df <- filtered_data()
      if (nrow(df) == 0) {
        div(
          class = "alert alert-warning text-center p-4 my-3",
          icon("exclamation-circle"),
          tags$b(paste0(" ", tr("empty_filter_msg", lang())))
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
          b_color <- if (row$gap_level == "Critical Gap") BRAND_COLORS$blue_dark
                     else if (row$gap_level == "Substantial Gap") BRAND_COLORS$primary
                     else if (row$gap_level == "Moderate Gap") BRAND_COLORS$secondary
                     else BRAND_COLORS$blue_light
          
          div(
            class = col_width,
            div(
              class = "card p-3 h-100",
              style = paste0("border-top: 4px solid ", b_color, " !important;"),
              div(class = "d-flex justify-content-between align-items-center mb-1",
                  tags$b(class = "text-muted small", tr_country(row$country, lang())),
                  span(class = "badge badge-palette-light", tr_gap_level(row$gap_level, lang()))
              ),
              div(class = "h2 m-0", style = "font-family: var(--font-main); font-weight: 800; color: var(--dark-navy);",
                  sprintf("%.1f", row$hngi_index)),
              div(class = "small text-muted mt-2",
                  sprintf("%s: %.0f | %s: %.0f | %s: %.0f",
                          tr("info_dist_label", lang()), row$dist_gap_score,
                          tr("info_deficit_label", lang()), row$density_deficit_score,
                          tr("info_uncert_label", lang()), row$info_gap_score))
            )
          )
        })
      )
    })
    
    # 1. Halal Verification Status (Bar Chart)
    output$plot_halal_status <- plotly::renderPlotly({
      df <- filtered_data()
      tot_df <- all_data
      l <- lang()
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
      cert_df$country_disp <- tr_country(cert_df$country, l)
      
      p <- plotly::plot_ly(data = cert_df, x = ~country_disp) %>%
        plotly::add_bars(y = ~certified_n, name = tr("cert_third_party", l), marker = list(color = unname(CATEGORY_COLORS["Mosque"]))) %>%
        plotly::add_bars(y = ~self_or_claimed_n, name = tr("cert_self_claimed", l), marker = list(color = BRAND_COLORS$primary)) %>%
        plotly::add_bars(y = ~pork_beef_free_only_n, name = tr("cert_pork_beef_free", l), marker = list(color = BRAND_COLORS$olive_light))
      
      if (any(cert_df$unspecified_n > 0)) {
        p <- p %>% plotly::add_bars(y = ~unspecified_n, name = tr("cert_unspecified", l), marker = list(color = BRAND_COLORS$blue_pale))
      }
      
      p <- p %>% plotly::layout(
        barmode = "stack",
        yaxis = list(title = tr("axis_halal_dining_sel", l)),
        xaxis = list(title = ""),
        legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.15)
      )
      
      apply_plotly_theme(p)
    })
    
    # 2. Coordinate Accuracy Distribution
    output$plot_coord_accuracy <- plotly::renderPlotly({
      df <- filtered_data()
      l  <- lang()
      if (nrow(df) == 0) return(plotly::plot_ly())
      
      acc_df <- df %>%
        mutate(coord_accuracy = ifelse(is.na(coord_accuracy) | coord_accuracy == "", "Unspecified", coord_accuracy)) %>%
        group_by(country, coord_accuracy) %>%
        summarise(count = n(), .groups = "drop")
      acc_df$country_disp <- tr_country(acc_df$country, l)
      acc_df$acc_disp <- tr_accuracy(acc_df$coord_accuracy, l)
      
      p <- plotly::plot_ly(
        data = acc_df,
        x = ~country_disp,
        y = ~count,
        color = ~acc_disp,
        colors = c(BRAND_COLORS$olive_dark, BRAND_COLORS$secondary, BRAND_COLORS$blue_light, BRAND_COLORS$primary, BRAND_COLORS$blue_dark),
        type = "bar"
      ) %>%
        plotly::layout(
          barmode = "stack",
          yaxis = list(title = tr("axis_point_records", l), type = "log"),
          xaxis = list(title = ""),
          legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.2)
        )
      
      apply_plotly_theme(p)
    })
    
    # 3. Distance Deprivation Beyond 2 km
    output$plot_deprivation <- plotly::renderPlotly({
      df <- filtered_data()
      tot_df <- all_data
      l <- lang()
      dest_df <- df[df$category == "Destination" & !is.na(df$dist_mosque_km), ]
      if (nrow(dest_df) == 0) {
        cntry <- selected_country()
        dest_df <- if (cntry == "All") tot_df[tot_df$category == "Destination", ] else tot_df[tot_df$country == cntry & tot_df$category == "Destination", ]
      }
      
      if (nrow(dest_df) == 0) return(plotly::plot_ly())
      
      dep_df <- dest_df %>%
        group_by(country) %>%
        summarise(farther_2km_pct = round(100 * mean(dist_mosque_km > 2), 1), .groups = "drop")
      dep_df$country_disp <- tr_country(dep_df$country, l)
      
      cols <- COUNTRY_COLORS
      
      p <- plotly::plot_ly(
        data = dep_df,
        x = ~country_disp,
        y = ~farther_2km_pct,
        type = "bar",
        marker = list(color = cols[as.character(dep_df$country)]),
        text = ~paste0(farther_2km_pct, "%"),
        textposition = "outside"
      ) %>%
        plotly::layout(
          yaxis = list(title = tr("axis_pct_attractions_2km", l), range = c(0, 110)),
          xaxis = list(title = "")
        )
      
      apply_plotly_theme(p)
    })
    
    # 4. HNGI Composite Table (Filtered)
    output$hngi_table_ui <- renderUI({
      df <- filtered_data()
      tot_df <- all_data
      l <- lang()
      if (nrow(df) == 0) return(div(class = "p-3 text-muted", tr("info_no_hngi", l)))
      
      cntry <- selected_country()
      countries_show <- if (cntry == "All") levels(tot_df$country) else cntry
      
      hngi_base <- app_aggregates$hngi_table
      sub_hngi <- hngi_base[hngi_base$country %in% countries_show, ]
      
      tags$table(
        class = "table table-hover table-striped mb-0",
        tags$thead(
          tags$tr(
            tags$th(tr("dq_col_country", lang())),
            tags$th(class = "text-end", tr("info_th_dist_gap", lang())),
            tags$th(class = "text-end", tr("info_th_density_deficit", lang())),
            tags$th(class = "text-end", tr("info_th_info_gap", lang())),
            tags$th(class = "text-end", tags$b(tr("info_th_hngi_comp", lang()))),
            tags$th(class = "text-center", tr("info_th_class", lang()))
          )
        ),
        tags$tbody(
          lapply(1:nrow(sub_hngi), function(i) {
            row <- sub_hngi[i, ]
            badge_class <- if (row$gap_level == "Critical Gap") "badge-gap-critical"
                           else if (row$gap_level == "Substantial Gap") "badge-gap-substantial"
                           else if (row$gap_level == "Moderate Gap") "badge-gap-moderate"
                           else "badge-gap-low"
            tags$tr(
              tags$td(tags$b(tr_country(row$country, lang()))),
              tags$td(class = "text-end", sprintf("%.1f%%", row$dist_gap_score)),
              tags$td(class = "text-end", sprintf("%.1f", row$density_deficit_score)),
              tags$td(class = "text-end", sprintf("%.1f%%", row$info_gap_score)),
              tags$td(class = "text-end", tags$b(style = "font-size: 1.05rem;", sprintf("%.1f", row$hngi_index))),
              tags$td(class = "text-center", span(class = paste("badge", badge_class), tr_gap_level(row$gap_level, lang())))
            )
          })
        )
      )
    })
  })
}
