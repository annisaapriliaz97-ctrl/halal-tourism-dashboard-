# R/mod_regression.R
# Econometric & Spatial Regression Modeling Tab UI and Server - Dynamic Multilingual Integration
# Point 1: 100% Comprehensive Translations
# Point 4: Explicit Distinction for Econometric Regression Models

regression_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(
      class = "mb-3",
      uiOutput(ns("reg_header"))
    ),
    
    # Point 4: Visual Distinction Banner (Regression)
    div(
      class = "d-flex align-items-center gap-2 mb-3 flex-wrap",
      span(
        class = "badge",
        style = "background: linear-gradient(135deg, #B9C255, #8E972C); color: white; font-size: 0.85rem; padding: 7px 14px; border-radius: 20px; box-shadow: 0 2px 8px rgba(185,194,85,0.3);",
        icon("chart-line"), " ", textOutput(ns("reg_type_badge_text"), inline = TRUE)
      ),
      span(
        class = "badge bg-white text-muted border py-2 px-3",
        style = "font-size: 0.82rem;",
        textOutput(ns("reg_type_note_text"), inline = TRUE)
      )
    ),
    
    # Active Filter Context Banner
    uiOutput(ns("filter_context_alert")),
    
    # Model 1 Card
    div(
      class = "card mb-4",
      div(class = "card-header d-flex justify-content-between align-items-center flex-wrap gap-2",
          uiOutput(ns("m1_title_ui")),
          div(
            class = "d-flex align-items-center gap-2",
            span(class = "badge badge-palette-olive", textOutput(ns("reg_badge_m1"), inline = TRUE)),
            span(class = "badge bg-primary", textOutput(ns("reg_m1_n_badge_text"), inline = TRUE))
          )
      ),
      div(
        class = "card-body",
        div(class = "math-equation-box", uiOutput(ns("m1_equation"))),
        div(
          class = "row g-4",
          div(
            class = "col-lg-7",
            h6(tags$b(textOutput(ns("reg_coeff_header_text"), inline = TRUE))),
            div(class = "table-responsive", uiOutput(ns("m1_table_ui"))),
            uiOutput(ns("m1_pills_ui"))
          ),
          div(
            class = "col-lg-5",
            h6(tags$b(textOutput(ns("reg_m1_plot_title_txt"), inline = TRUE))),
            plotly::plotlyOutput(ns("m1_plot"), height = "280px")
          )
        ),
        div(class = "chart-caption mt-3", uiOutput(ns("m1_interp_ui"))),
        div(
          class = "small text-muted mt-2",
          tags$i(textOutput(ns("reg_m1_limitation_txt"), inline = TRUE))
        )
      )
    ),
    
    # Model 2 Card
    div(
      class = "card mb-4",
      div(class = "card-header d-flex justify-content-between align-items-center flex-wrap gap-2",
          uiOutput(ns("m2_title_ui")),
          div(
            class = "d-flex align-items-center gap-2",
            span(class = "badge badge-palette-olive", textOutput(ns("reg_badge_m2"), inline = TRUE)),
            span(class = "badge bg-success", textOutput(ns("reg_m2_badge_txt"), inline = TRUE))
          )
      ),
      div(
        class = "card-body",
        div(class = "math-equation-box", uiOutput(ns("m2_equation"))),
        div(
          class = "row g-4",
          div(
            class = "col-lg-7",
            h6(tags$b(textOutput(ns("reg_coeff_header_txt"), inline = TRUE))),
            div(class = "table-responsive", uiOutput(ns("m2_table_ui"))),
            uiOutput(ns("m2_pills_ui"))
          ),
          div(
            class = "col-lg-5",
            h6(tags$b(textOutput(ns("reg_m2_plot_title_txt"), inline = TRUE))),
            plotly::plotlyOutput(ns("m2_plot"), height = "280px")
          )
        ),
        div(class = "chart-caption mt-3", uiOutput(ns("m2_interp_ui"))),
        div(
          class = "small text-muted mt-2",
          tags$i(textOutput(ns("reg_m2_limitation_txt"), inline = TRUE))
        )
      )
    ),
    
    # Model 3 Card
    div(
      class = "card mb-4",
      div(class = "card-header d-flex justify-content-between align-items-center flex-wrap gap-2",
          uiOutput(ns("m3_title_ui")),
          div(
            class = "d-flex align-items-center gap-2",
            span(class = "badge badge-palette-olive", textOutput(ns("reg_badge_m3"), inline = TRUE)),
            span(class = "badge badge-palette-olive", textOutput(ns("reg_m3_badge_txt"), inline = TRUE))
          )
      ),
      div(
        class = "card-body",
        div(class = "math-equation-box", uiOutput(ns("m3_equation"))),
        div(
          class = "row g-4",
          div(
            class = "col-lg-7",
            h6(tags$b(textOutput(ns("reg_m3_header_txt"), inline = TRUE))),
            div(class = "table-responsive", uiOutput(ns("m3_table_ui"))),
            uiOutput(ns("m3_pills_ui"))
          ),
          div(
            class = "col-lg-5",
            h6(tags$b(textOutput(ns("reg_m3_plot_title_txt"), inline = TRUE))),
            plotly::plotlyOutput(ns("m3_plot"), height = "280px")
          )
        ),
        div(class = "chart-caption mt-3", uiOutput(ns("m3_interp_ui"))),
        div(
          class = "small text-muted mt-2",
          tags$i(textOutput(ns("reg_m3_limitation_txt"), inline = TRUE))
        )
      )
    )
  )
}

regression_server <- function(id, selected_lang, filtered_data, selected_country, selected_category, app_models) {
  moduleServer(id, function(input, output, session) {
    lang <- reactive({ selected_lang() })

  # Auto-generated UI text outputs
  output$reg_m1_plot_title_txt  <- renderText({ tr("reg_m1_plot_title", lang()) })
  output$reg_m1_limitation_txt  <- renderText({ tr("reg_m1_limitation", lang()) })
  output$reg_m2_badge_txt       <- renderText({ tr("reg_m2_badge", lang()) })
  output$reg_m2_plot_title_txt  <- renderText({ tr("reg_m2_plot_title", lang()) })
  output$reg_m2_limitation_txt  <- renderText({ tr("reg_m2_limitation", lang()) })
  output$reg_m3_badge_txt       <- renderText({ tr("reg_m3_badge", lang()) })
  output$reg_m3_header_txt      <- renderText({ tr("reg_m3_header", lang()) })
  output$reg_m3_plot_title_txt  <- renderText({ tr("reg_m3_plot_title", lang()) })
  output$reg_m3_limitation_txt  <- renderText({ tr("reg_m3_limitation", lang()) })
  output$reg_coeff_header_txt   <- renderText({ tr("reg_coeff_header", lang()) })

  output$m1_pills_ui <- renderUI({
    l <- lang()
    div(
      class = "mt-3",
      span(class = "regression-metric-pill", tr("reg_pill_r2", l), " ", tags$b("0.0475")),
      span(class = "regression-metric-pill", tr("reg_pill_adj_r2", l), " ", tags$b("0.0475")),
      span(class = "regression-metric-pill", tr("reg_pill_fstat", l), " ", tags$b("1,794 (p < 0.001)")),
      span(class = "regression-metric-pill", tr("reg_pill_rse", l), " ", tags$b("0.9948"))
    )
  })
  output$m2_pills_ui <- renderUI({
    l <- lang()
    div(
      class = "mt-3",
      span(class = "regression-metric-pill", tr("reg_pill_r2", l), " ", tags$b("0.5179")),
      span(class = "regression-metric-pill", tr("reg_pill_elast", l), " ", tags$b("+0.729 (t = 217.5)")),
      span(class = "regression-metric-pill", tr("reg_pill_fstat", l), " ", tags$b("28,990 (p < 0.001)")),
      span(class = "regression-metric-pill", tr("reg_pill_rse", l), " ", tags$b("0.7965"))
    )
  })
  output$m3_pills_ui <- renderUI({
    l <- lang()
    div(
      class = "mt-3",
      span(class = "regression-metric-pill", tr("reg_pill_disp", l), " ", tags$b("116.03")),
      span(class = "regression-metric-pill", tr("reg_pill_theta", l), " ", tags$b("0.1856 (SE = 0.034)")),
      span(class = "regression-metric-pill", tr("reg_pill_dest_p", l), " ", tags$b("0.951"))
    )
  })
    
    # Point 4: Visual Distinction Badges
    output$reg_type_badge_text <- renderText({ tr("reg_type_badge", lang()) })
    output$reg_type_note_text  <- renderText({ tr("reg_type_note", lang()) })
    output$reg_badge_m1 <- renderText({ tr("reg_card_badge", lang()) })
    output$reg_badge_m2 <- renderText({ tr("reg_card_badge", lang()) })
    output$reg_badge_m3 <- renderText({ tr("reg_card_badge", lang()) })
    output$reg_m1_n_badge_text   <- renderText({ tr("reg_m1_n_badge", lang()) })
    output$reg_coeff_header_text <- renderText({ tr("reg_coeff_header", lang()) })
    output$reg_header <- renderUI({
      cntry <- selected_country()
      catg  <- selected_category()
      l     <- lang()
      div(
        h3(class = "m-0", style = "font-family: var(--font-main); color: var(--dark-navy); font-weight: 700;",
           tr("reg_title", l)),
        p(class = "text-muted m-0 mt-1",
          sprintf("%s (%s | %s)",
                  tr("reg_subtitle", l),
                  ifelse(is.null(cntry) || cntry == "All", tr("all_countries", l), tr_country(cntry, l)),
                  ifelse(is.null(catg) || catg == "All", tr("all_categories", l), tr_category(catg, l))))
      )
    })
    
    output$filter_context_alert <- renderUI({
      cntry <- selected_country()
      l     <- lang()
      if (!is.null(cntry) && cntry != "All") {
        div(
          class = "alert alert-info py-2 px-3 mb-3 border-0",
          style = "background-color: #EBF4FC; color: #1E3A5F; border-left: 4px solid #5798D7 !important;",
          icon("filter"),
          tags$b(paste0(" ", tr("reg_active_focus_lbl", l), tr_country(cntry, l), ". ")),
          sprintf(tr("reg_active_focus_desc", l), tr_country(cntry, l))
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
      df    <- app_models$model1$coefficients
      cntry <- selected_country()
      l     <- lang()
      df$p_formatted <- ifelse(df$p_value < 0.001, "< 0.001 ***", sprintf("%.4f", df$p_value))
      
      tags$table(
        class = "table table-sm table-hover table-striped mb-0",
        tags$thead(
          tags$tr(
            tags$th(tr("col_variable", l)),
            tags$th(class = "text-end", tr("col_estimate", l)),
            tags$th(class = "text-end", tr("col_std_error_hc", l)),
            tags$th(class = "text-end", tr("col_t_val", l)),
            tags$th(class = "text-end", tr("col_p_val", l)),
            tags$th(class = "text-end", tr("col_pct_change", l))
          )
        ),
        tags$tbody(
          lapply(1:nrow(df), function(i) {
            row <- df[i, ]
            is_active <- (!is.null(cntry) && cntry == "Japan" && row$term == "(Intercept)") ||
                         (!is.null(cntry) && cntry != "All" && grepl(cntry, row$term, ignore.case = TRUE))
            row_style <- if (is_active) "background-color: #EBF4FC; font-weight: 700;" else ""
            
            tags$tr(
              style = row_style,
              tags$td(
                if (is_active) span(class = "badge badge-palette-blue me-1", tr("reg_focus_badge", l)) else NULL,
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
      l     <- lang()
      cols  <- COUNTRY_COLORS
      pdata$country_disp <- tr_country(pdata$country, l)
      
      opacity_vec <- if (is.null(cntry) || cntry == "All") rep(1.0, nrow(pdata)) else ifelse(pdata$country == cntry, 1.0, 0.3)
      
      p <- plotly::plot_ly(
        data = pdata,
        x = ~country_disp,
        y = ~geom_dist_km,
        type = "bar",
        marker = list(color = cols[pdata$country], opacity = opacity_vec),
        text = ~paste0(sprintf("%.1f", geom_dist_km), " km"),
        textposition = "outside"
      ) %>%
        plotly::layout(
          yaxis = list(title = tr("axis_geom_mean_dist", l)),
          xaxis = list(title = "")
        )
      
      apply_plotly_theme(p)
    })
    
    output$m1_interp_ui <- renderUI({
      cntry <- selected_country()
      l     <- lang()
      if (!is.null(cntry) && cntry == "Japan") {
        p(class = "m-0", tr("reg_m1_interp_jp", l))
      } else if (!is.null(cntry) && cntry == "France") {
        p(class = "m-0", tr("reg_m1_interp_fr", l))
      } else if (!is.null(cntry) && cntry == "South Korea") {
        p(class = "m-0", tr("reg_m1_interp_kr", l))
      } else if (!is.null(cntry) && cntry == "Thailand") {
        p(class = "m-0", tr("reg_m1_interp_th", l))
      } else {
        tagList(
          p(class = "m-0 mb-1", tr("reg_m1_interp_all_base", l)),
          p(class = "m-0", tr("reg_m1_interp_all_comp", l))
        )
      }
    })
    
    # Model 2
    output$m2_title_ui <- renderUI({ h5(class = "m-0", tr("m2_title", lang())) })
    output$m2_equation <- renderUI({
      withMathJax(helpText("$$\\ln(1 + \\text{Dist}_{\\text{Halal}}) = 1.87 + 0.729 \\cdot \\ln(1 + \\text{Dist}_{\\text{Mosque}}) - 1.04 \\cdot \\text{France} - 0.66 \\cdot \\text{Korea} - 1.18 \\cdot \\text{Thailand}$$"))
    })
    
    output$m2_table_ui <- renderUI({
      df    <- app_models$model2$coefficients
      cntry <- selected_country()
      l     <- lang()
      df$p_formatted <- ifelse(df$p_value < 0.001, "< 0.001 ***", sprintf("%.4f", df$p_value))
      
      tags$table(
        class = "table table-sm table-hover table-striped mb-0",
        tags$thead(
          tags$tr(
            tags$th(tr("col_variable", l)),
            tags$th(class = "text-end", tr("col_estimate", l)),
            tags$th(class = "text-end", tr("col_std_error_hc", l)),
            tags$th(class = "text-end", tr("col_t_val", l)),
            tags$th(class = "text-end", tr("col_p_val", l)),
            tags$th(class = "text-end", tr("col_pct_change", l))
          )
        ),
        tags$tbody(
          lapply(1:nrow(df), function(i) {
            row <- df[i, ]
            is_active <- (!is.null(cntry) && cntry == "Japan" && row$term == "(Intercept)") ||
                         (!is.null(cntry) && cntry != "All" && grepl(cntry, row$term, ignore.case = TRUE))
            row_style <- if (is_active) "background-color: #EBF4FC; font-weight: 700;" else ""
            
            tags$tr(
              style = row_style,
              tags$td(
                if (is_active) span(class = "badge badge-palette-olive me-1", tr("reg_focus_badge", l)) else NULL,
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
      cntry  <- selected_country()
      l      <- lang()
      cols   <- COUNTRY_COLORS
      
      p <- plotly::plot_ly()
      for (c_name in unique(curves$country)) {
        sub_c <- curves[curves$country == c_name, ]
        is_focused <- (is.null(cntry) || cntry == "All" || cntry == c_name)
        line_width <- if (is_focused) 3.0 else 1.0
        line_color <- if (is_focused) cols[c_name] else "rgba(150,150,150,0.3)"
        
        p <- p %>% plotly::add_lines(
          data = sub_c,
          x = ~dist_mosque_km,
          y = ~pred_halal_km,
          name = tr_country(c_name, l),
          line = list(color = line_color, width = line_width)
        )
      }
      
      p <- p %>% plotly::layout(
        xaxis = list(title = tr("axis_dist_to_mosque_km", l), range = c(0, 100)),
        yaxis = list(title = tr("axis_pred_dist_halal", l), range = c(0, 150))
      )
      
      apply_plotly_theme(p)
    })
    
    output$m2_interp_ui <- renderUI({
      l <- lang()
      tagList(
        p(class = "m-0 mb-1", tr("reg_m2_interp_1", l)),
        p(class = "m-0 mb-1", tr("reg_m2_interp_2", l))
      )
    })
    
    # Model 3
    output$m3_title_ui <- renderUI({ h5(class = "m-0", tr("m3_title", lang())) })
    output$m3_equation <- renderUI({
      withMathJax(helpText("$$\\ln(\\mathbb{E}[\\text{Halal Facilities}]) = 2.152 - 0.0035 \\cdot \\text{Destinations} \\quad (\\theta = 0.186)$$"))
    })
    
    output$m3_table_ui <- renderUI({
      df <- app_models$model3$coefficients
      l  <- lang()
      df$p_formatted <- ifelse(df$p_value < 0.001, "< 0.001 ***", sprintf("%.4f", df$p_value))
      
      tags$table(
        class = "table table-sm table-hover table-striped mb-0",
        tags$thead(
          tags$tr(
            tags$th(tr("col_variable", l)),
            tags$th(class = "text-end", tr("col_estimate", l)),
            tags$th(class = "text-end", tr("col_std_error_ols", l)),
            tags$th(class = "text-end", tr("col_z_val", l)),
            tags$th(class = "text-end", tr("col_p_val", l)),
            tags$th(class = "text-end", tr("col_irr", l))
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
      l   <- lang()
      
      p <- plotly::plot_ly() %>%
        plotly::add_markers(
          data = pts,
          x = ~n_destinasi,
          y = ~halal_facilities,
          text = ~paste0("<b>", province, "</b><br>", tr("th_destinations", l), ": ", n_destinasi, "<br>", tr("axis_halal_fac_thai", l), ": ", halal_facilities),
          hoverinfo = "text",
          marker = list(color = BRAND_COLORS$primary, size = 8, opacity = 0.75),
          name = tr("lbl_provinces", l)
        ) %>%
        plotly::add_lines(
          data = crv,
          x = ~n_destinasi,
          y = ~pred_facilities,
          line = list(color = BRAND_COLORS$blue_dark, width = 2.5),
          name = tr("lbl_negbin_fit", l)
        ) %>%
        plotly::layout(
          xaxis = list(title = tr("axis_tour_dest_prov", l)),
          yaxis = list(title = tr("axis_halal_fac_thai", l), range = c(0, 100))
        )
      
      apply_plotly_theme(p)
    })
    
    output$m3_interp_ui <- renderUI({
      l <- lang()
      tagList(
        p(class = "m-0 mb-1", tr("reg_m3_interp_1", l)),
        p(class = "m-0 mb-1", tr("reg_m3_interp_2", l))
      )
    })
  })
}
