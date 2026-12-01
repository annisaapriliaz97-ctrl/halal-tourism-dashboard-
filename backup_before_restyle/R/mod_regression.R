# R/mod_regression.R
# Econometric & Spatial Regression Modeling Tab UI and Server - Dynamic Filter Integration

regression_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(
      class = "mb-3",
      uiOutput(ns("reg_header"))
    ),
    
    # Active Filter Context Banner
    uiOutput(ns("filter_context_alert")),
    
    # Model 1 Card
    div(
      class = "card mb-4",
      div(class = "card-header d-flex justify-content-between align-items-center",
          uiOutput(ns("m1_title_ui")),
          span(class = "badge bg-primary", "N = 107,948 Destinations")
      ),
      div(
        class = "card-body",
        div(class = "math-equation-box", uiOutput(ns("m1_equation"))),
        div(
          class = "row g-4",
          div(
            class = "col-lg-7",
            h6(tags$b("Estimated Coefficients & Robust HC1 Standard Errors:")),
            div(class = "table-responsive", uiOutput(ns("m1_table_ui"))),
            div(
              class = "mt-3",
              span(class = "regression-metric-pill", "R-squared: ", tags$b("0.0475")),
              span(class = "regression-metric-pill", "Adj R-squared: ", tags$b("0.0475")),
              span(class = "regression-metric-pill", "F-Statistic: ", tags$b("1,794 (p < 0.001)")),
              span(class = "regression-metric-pill", "Residual SE: ", tags$b("0.9948"))
            )
          ),
          div(
            class = "col-lg-5",
            h6(tags$b("Predicted Geometric Mean Mosque Distance:")),
            plotly::plotlyOutput(ns("m1_plot"), height = "280px")
          )
        ),
        div(class = "chart-caption mt-3", uiOutput(ns("m1_interp_ui"))),
        div(
          class = "small text-muted mt-2",
          tags$i("Limitation: Japan serves as reference baseline. Results reflect cross-country directory coverage in OpenStreetMap and public bodies; destination types across countries vary in local naming and are modeled via country fixed effects.")
        )
      )
    ),
    
    # Model 2 Card
    div(
      class = "card mb-4",
      div(class = "card-header d-flex justify-content-between align-items-center",
          uiOutput(ns("m2_title_ui")),
          span(class = "badge bg-success", "R-squared = 51.8% | N = 107,948")
      ),
      div(
        class = "card-body",
        div(class = "math-equation-box", uiOutput(ns("m2_equation"))),
        div(
          class = "row g-4",
          div(
            class = "col-lg-7",
            h6(tags$b("Estimated Coefficients & Robust HC1 Standard Errors:")),
            div(class = "table-responsive", uiOutput(ns("m2_table_ui"))),
            div(
              class = "mt-3",
              span(class = "regression-metric-pill", "R-squared: ", tags$b("0.5179")),
              span(class = "regression-metric-pill", "Spatial Elasticity: ", tags$b("+0.729 (t = 217.5)")),
              span(class = "regression-metric-pill", "F-Statistic: ", tags$b("28,990 (p < 0.001)")),
              span(class = "regression-metric-pill", "Residual SE: ", tags$b("0.7965"))
            )
          ),
          div(
            class = "col-lg-5",
            h6(tags$b("Spatial Co-location Curves (Distance to Food vs Mosque):")),
            plotly::plotlyOutput(ns("m2_plot"), height = "280px")
          )
        ),
        div(class = "chart-caption mt-3", uiOutput(ns("m2_interp_ui"))),
        div(
          class = "small text-muted mt-2",
          tags$i("Limitation: Spatial clustering highlights the joint availability of amenities in metropolitan centers, meaning remote sightseeing destinations face severe simultaneous deprivation of both food and prayer facilities.")
        )
      )
    ),
    
    # Model 3 Card
    div(
      class = "card mb-4",
      div(class = "card-header d-flex justify-content-between align-items-center",
          uiOutput(ns("m3_title_ui")),
          span(class = "badge bg-warning text-dark", "Count Model: 79 Thailand Provinces")
      ),
      div(
        class = "card-body",
        div(class = "math-equation-box", uiOutput(ns("m3_equation"))),
        div(
          class = "row g-4",
          div(
            class = "col-lg-7",
            h6(tags$b("Negative Binomial Model (Overdispersion Corrected, MASS::glm.nb):")),
            div(class = "table-responsive", uiOutput(ns("m3_table_ui"))),
            div(
              class = "mt-3",
              span(class = "regression-metric-pill", "Poisson Dispersion Ratio: ", tags$b("116.03 (Extreme Overdispersion)")),
              span(class = "regression-metric-pill", "NB Theta: ", tags$b("0.1856 (SE = 0.034)")),
              span(class = "regression-metric-pill", "Destinations p-value: ", tags$b("0.951 (Not Significant)"))
            )
          ),
          div(
            class = "col-lg-5",
            h6(tags$b("Observed Provinces & Negative Binomial Fit Line:")),
            plotly::plotlyOutput(ns("m3_plot"), height = "280px")
          )
        ),
        div(class = "chart-caption mt-3", uiOutput(ns("m3_interp_ui"))),
        div(
          class = "small text-muted mt-2",
          tags$i("Limitation: Thailand destination data catalogs national parks and forest preserves. Halal infrastructure is driven by residential Muslim demographics in the South and urban commerce in Bangkok, rather than provincial eco-tourism destinations.")
        )
      )
    )
  )
}

regression_server <- function(id, selected_lang, filtered_data, selected_country, selected_category, app_models) {
  moduleServer(id, function(input, output, session) {
    lang <- reactive({ selected_lang() })
    
    output$reg_header <- renderUI({
      cntry <- selected_country()
      catg <- selected_category()
      div(
        h3(class = "m-0", style = "font-family: var(--font-heading); color: var(--dark-navy); font-weight: 700;",
           tr("reg_title", lang())),
        p(class = "text-muted m-0 mt-1",
          sprintf("Econometric modeling & spatial elasticity (%s | %s)",
                  ifelse(cntry == "All", "All Countries", cntry),
                  ifelse(catg == "All", "All Categories", catg)))
      )
    })
    
    output$filter_context_alert <- renderUI({
      cntry <- selected_country()
      if (cntry != "All") {
        div(
          class = "alert alert-info py-2 px-3 mb-3 border-0",
          style = "background-color: #EBF4FC; color: #132E4F; border-left: 4px solid #5798D7 !important;",
          icon("filter"),
          tags$b(sprintf(" Active Filter Focus: %s. ", cntry)),
          sprintf("The regression outputs and interpretation below highlight the econometric parameters and fitted margins for %s.", cntry)
        )
      } else {
        NULL
      }
    })
    
    # Model 1
    output$m1_title_ui <- renderUI({ h5(class = "m-0", tr("m1_title", lang())) })
    output$m1_equation <- renderUI({
      withMathJax(helpText("$$\\ln(1 + \\text{Dist}_{\\text{Mosque}}) = 3.60 - 0.93 \\cdot \\text{France} - 1.51 \\cdot \\text{South Korea} - 1.35 \\cdot \\text{Thailand}$$"))
    })
    
    output$m1_table_ui <- renderUI({
      df <- app_models$model1$coefficients
      cntry <- selected_country()
      df$p_formatted <- ifelse(df$p_value < 0.001, "< 0.001 ***", sprintf("%.4f", df$p_value))
      
      tags$table(
        class = "table table-sm table-hover table-striped mb-0",
        tags$thead(
          tags$tr(
            tags$th(tr("col_variable", lang())),
            tags$th(class = "text-end", tr("col_estimate", lang())),
            tags$th(class = "text-end", tr("col_std_error_hc", lang())),
            tags$th(class = "text-end", tr("col_t_val", lang())),
            tags$th(class = "text-end", tr("col_p_val", lang())),
            tags$th(class = "text-end", tr("col_pct_change", lang()))
          )
        ),
        tags$tbody(
          lapply(1:nrow(df), function(i) {
            row <- df[i, ]
            is_active <- (cntry == "Japan" && row$term == "(Intercept)") ||
                         (cntry != "All" && grepl(cntry, row$term, ignore.case = TRUE))
            row_style <- if (is_active) "background-color: #EBF4FC; font-weight: 700;" else ""
            
            tags$tr(
              style = row_style,
              tags$td(
                if (is_active) span(class = "badge bg-primary me-1", "Focus") else NULL,
                tags$code(row$term)
              ),
              tags$td(class = "text-end", sprintf("%.4f", row$estimate)),
              tags$td(class = "text-end", sprintf("%.4f", row$std_error_hc)),
              tags$td(class = "text-end", sprintf("%.2f", row$t_value)),
              tags$td(class = "text-end", row$p_formatted),
              tags$td(class = "text-end", tags$b(ifelse(row$term == "(Intercept)", "-", paste0(row$pct_change, "%"))))
            )
          })
        )
      )
    })
    
    output$m1_plot <- plotly::renderPlotly({
      pdata <- app_models$model1$plot_data
      cntry <- selected_country()
      cols <- c("Japan" = "#C9683E", "France" = "#2E68A6", "South Korea" = "#7F8E24", "Thailand" = "#4499E0")
      
      # If specific country selected, highlight that bar
      opacity_vec <- if (cntry == "All") rep(1.0, nrow(pdata)) else ifelse(pdata$country == cntry, 1.0, 0.3)
      
      p <- plotly::plot_ly(
        data = pdata,
        x = ~country,
        y = ~geom_dist_km,
        type = "bar",
        marker = list(color = cols[pdata$country], opacity = opacity_vec),
        text = ~paste0(sprintf("%.1f", geom_dist_km), " km"),
        textposition = "outside"
      ) %>%
        plotly::layout(
          yaxis = list(title = "Estimated Geometric Mean Distance (km)"),
          xaxis = list(title = "")
        )
      
      apply_plotly_theme(p)
    })
    
    output$m1_interp_ui <- renderUI({
      cntry <- selected_country()
      if (cntry == "Japan") {
        tagList(
          p(class = "m-0 mb-1", tags$b("Baseline Reference (Japan): "), app_models$model1$interpretation$baseline),
          p(class = "m-0 text-muted", "Japan exhibits the longest distance to mosques among all studied destinations.")
        )
      } else if (cntry == "France") {
        tagList(
          p(class = "m-0 mb-1", tags$b("France Effect: "), app_models$model1$interpretation$france),
          p(class = "m-0 text-muted", "Controlled for spatial scale, mainland France destinations are 60.7% closer to mosques than Japan.")
        )
      } else if (cntry == "South Korea") {
        tagList(
          p(class = "m-0 mb-1", tags$b("South Korea Effect: "), app_models$model1$interpretation$korea),
          p(class = "m-0 text-muted", "South Korea exhibits the shortest baseline distance to mosques (-77.9% compared to Japan).")
        )
      } else if (cntry == "Thailand") {
        tagList(
          p(class = "m-0 mb-1", tags$b("Thailand Effect: "), app_models$model1$interpretation$thailand),
          p(class = "m-0 text-muted", "Thailand displays a 74.2% lower distance metric, though subject to provincial centroid aggregation.")
        )
      } else {
        tagList(
          p(class = "m-0 mb-1", tags$b("Baseline (Japan): "), app_models$model1$interpretation$baseline),
          p(class = "m-0 mb-1", tags$b("Country Comparisons: "), app_models$model1$interpretation$france, " ", app_models$model1$interpretation$korea, " ", app_models$model1$interpretation$thailand)
        )
      }
    })
    
    # Model 2
    output$m2_title_ui <- renderUI({ h5(class = "m-0", tr("m2_title", lang())) })
    output$m2_equation <- renderUI({
      withMathJax(helpText("$$\\ln(1 + \\text{Dist}_{\\text{Halal}}) = 1.87 + 0.729 \\cdot \\ln(1 + \\text{Dist}_{\\text{Mosque}}) - 1.04 \\cdot \\text{France} - 0.66 \\cdot \\text{Korea} - 1.18 \\cdot \\text{Thailand}$$"))
    })
    
    output$m2_table_ui <- renderUI({
      df <- app_models$model2$coefficients
      cntry <- selected_country()
      df$p_formatted <- ifelse(df$p_value < 0.001, "< 0.001 ***", sprintf("%.4f", df$p_value))
      
      tags$table(
        class = "table table-sm table-hover table-striped mb-0",
        tags$thead(
          tags$tr(
            tags$th(tr("col_variable", lang())),
            tags$th(class = "text-end", tr("col_estimate", lang())),
            tags$th(class = "text-end", tr("col_std_error_hc", lang())),
            tags$th(class = "text-end", tr("col_t_val", lang())),
            tags$th(class = "text-end", tr("col_p_val", lang())),
            tags$th(class = "text-end", tr("col_pct_change", lang()))
          )
        ),
        tags$tbody(
          lapply(1:nrow(df), function(i) {
            row <- df[i, ]
            is_active <- (cntry == "Japan" && row$term == "(Intercept)") ||
                         (cntry != "All" && grepl(cntry, row$term, ignore.case = TRUE))
            row_style <- if (is_active) "background-color: #EBF4FC; font-weight: 700;" else ""
            
            tags$tr(
              style = row_style,
              tags$td(
                if (is_active) span(class = "badge bg-success me-1", "Focus") else NULL,
                tags$code(row$term)
              ),
              tags$td(class = "text-end", sprintf("%.4f", row$estimate)),
              tags$td(class = "text-end", sprintf("%.4f", row$std_error_hc)),
              tags$td(class = "text-end", sprintf("%.2f", row$t_value)),
              tags$td(class = "text-end", row$p_formatted),
              tags$td(class = "text-end", tags$b(ifelse(grepl("Intercept|dist", row$term), "-", paste0(row$pct_change, "%"))))
            )
          })
        )
      )
    })
    
    output$m2_plot <- plotly::renderPlotly({
      curves <- app_models$model2$plot_curves
      cntry <- selected_country()
      cols <- c("Japan" = "#C9683E", "France" = "#2E68A6", "South Korea" = "#7F8E24", "Thailand" = "#4499E0")
      
      p <- plotly::plot_ly()
      for (c_name in unique(curves$country)) {
        sub_c <- curves[curves$country == c_name, ]
        is_focused <- (cntry == "All" || cntry == c_name)
        line_width <- if (is_focused) 3.0 else 1.0
        line_color <- if (is_focused) cols[c_name] else "rgba(150,150,150,0.3)"
        
        p <- p %>% plotly::add_lines(
          data = sub_c,
          x = ~dist_mosque_km,
          y = ~pred_halal_km,
          name = c_name,
          line = list(color = line_color, width = line_width)
        )
      }
      
      p <- p %>% plotly::layout(
        xaxis = list(title = "Distance to Mosque (km)", range = c(0, 100)),
        yaxis = list(title = "Predicted Distance to Halal Food (km)", range = c(0, 150))
      )
      
      apply_plotly_theme(p)
    })
    
    output$m2_interp_ui <- renderUI({
      tagList(
        p(class = "m-0 mb-1", tags$b("Spatial Elasticity: "), app_models$model2$interpretation$elasticity),
        p(class = "m-0 mb-1", tags$b("Explanatory Power: "), app_models$model2$interpretation$r_squared)
      )
    })
    
    # Model 3
    output$m3_title_ui <- renderUI({ h5(class = "m-0", tr("m3_title", lang())) })
    output$m3_equation <- renderUI({
      withMathJax(helpText("$$\\ln(\\mathbb{E}[\\text{Halal Facilities}]) = 2.152 - 0.0035 \\cdot \\text{Destinations} \\quad (\\theta = 0.186)$$"))
    })
    
    output$m3_table_ui <- renderUI({
      df <- app_models$model3$coefficients
      df$p_formatted <- ifelse(df$p_value < 0.001, "< 0.001 ***", sprintf("%.4f", df$p_value))
      
      tags$table(
        class = "table table-sm table-hover table-striped mb-0",
        tags$thead(
          tags$tr(
            tags$th(tr("col_variable", lang())),
            tags$th(class = "text-end", tr("col_estimate", lang())),
            tags$th(class = "text-end", tr("col_std_error_ols", lang())),
            tags$th(class = "text-end", "z-value"),
            tags$th(class = "text-end", tr("col_p_val", lang())),
            tags$th(class = "text-end", "Incidence Rate Ratio (IRR)")
          )
        ),
        tags$tbody(
          lapply(1:nrow(df), function(i) {
            row <- df[i, ]
            tags$tr(
              tags$td(tags$code(row$term)),
              tags$td(class = "text-end", sprintf("%.4f", row$estimate)),
              tags$td(class = "text-end", sprintf("%.4f", row$std_error)),
              tags$td(class = "text-end", sprintf("%.2f", row$z_value)),
              tags$td(class = "text-end", row$p_formatted),
              tags$td(class = "text-end", tags$b(sprintf("%.4f", row$irr)))
            )
          })
        )
      )
    })
    
    output$m3_plot <- plotly::renderPlotly({
      pts <- app_models$model3$plot_points
      crv <- app_models$model3$plot_curve
      
      p <- plotly::plot_ly() %>%
        plotly::add_markers(
          data = pts,
          x = ~n_destinasi,
          y = ~halal_facilities,
          text = ~paste0("<b>", province, "</b><br>Destinations: ", n_destinasi, "<br>Halal Facilities: ", halal_facilities),
          hoverinfo = "text",
          marker = list(color = "#4499E0", size = 8, opacity = 0.7),
          name = "Provinces"
        ) %>%
        plotly::add_lines(
          data = crv,
          x = ~n_destinasi,
          y = ~pred_facilities,
          line = list(color = "#132E4F", width = 2),
          name = "NegBin Fit"
        ) %>%
        plotly::layout(
          xaxis = list(title = "Tourism Destinations in Province"),
          yaxis = list(title = "Halal Facilities (Mosques + Restaurants)", range = c(0, 100))
        )
      
      apply_plotly_theme(p)
    })
    
    output$m3_interp_ui <- renderUI({
      tagList(
        p(class = "m-0 mb-1", tags$b("Overdispersion Finding: "), app_models$model3$interpretation$overdispersion),
        p(class = "m-0 mb-1", tags$b("Substantive Meaning: "), app_models$model3$interpretation$practical_meaning)
      )
    })
  })
}
