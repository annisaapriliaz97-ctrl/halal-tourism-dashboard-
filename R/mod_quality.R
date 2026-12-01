# R/mod_quality.R
# Data Quality Audit & Pipeline Verification Tab UI and Server - Dynamic Multilingual Integration
# Point 1: 100% Comprehensive Translations

quality_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(
      class = "mb-3",
      uiOutput(ns("quality_header"))
    ),
    
    # Audit Metric Highlights (Filtered)
    uiOutput(ns("quality_metrics_ui")),
    
    # Ingestion Chart & Audit Table
    div(
      class = "row g-4",
      div(
        class = "col-lg-12",
        div(
          class = "card",
          div(class = "card-header", uiOutput(ns("title_chart_dq"))),
          div(
            class = "card-body",
            plotly::plotlyOutput(ns("plot_dq_retention"), height = "360px"),
            div(class = "chart-caption", uiOutput(ns("caption_chart_dq")))
          )
        )
      )
    ),
    
    div(
      class = "card mt-4",
      div(class = "card-header d-flex justify-content-between align-items-center flex-wrap gap-2",
          uiOutput(ns("title_table_dq")),
          uiOutput(ns("refresh_date_badge"))
      ),
      div(
        class = "card-body p-0",
        DT::dataTableOutput(ns("table_dq_dt"))
      )
    ),

    # Spatial Match & Unmatched Regions section
    div(
      class = "row g-4 mt-1",
      div(
        class = "col-lg-6",
        div(
          class = "card",
          div(class = "card-header", uiOutput(ns("spatial_title_ui"))),
          div(class = "card-body p-0",
              DT::dataTableOutput(ns("table_spatial_match")))
        )
      ),
      div(
        class = "col-lg-6",
        div(
          class = "card",
          div(class = "card-header", uiOutput(ns("unmatched_title_ui"))),
          div(class = "card-body p-0",
              DT::dataTableOutput(ns("table_unmatched_regions")))
        )
      )
    )
  )
}

quality_server <- function(id, selected_lang, filtered_data, selected_country, selected_category, app_quality, app_shapes = NULL) {
  moduleServer(id, function(input, output, session) {
    lang <- reactive({ selected_lang() })
    
    # Filter the quality audit log based on selected country and category
    filtered_quality <- reactive({
      q <- app_quality
      cntry <- selected_country()
      if (!is.null(cntry) && cntry != "All") {
        q <- q[q$country == cntry, ]
      }
      catg <- selected_category()
      if (!is.null(catg) && catg != "All") {
        q <- q[q$category == catg, ]
      }
      q
    })
    
    output$quality_header <- renderUI({
      cntry <- selected_country()
      catg  <- selected_category()
      l     <- lang()
      div(
        h3(class = "m-0", style = "font-family: var(--font-main); color: var(--dark-navy); font-weight: 700;",
           tr("dq_title", l)),
        p(class = "text-muted m-0 mt-1",
          sprintf("%s (%s | %s)",
                  tr("dq_subtitle", l),
                  ifelse(is.null(cntry) || cntry == "All", tr("all_countries", l), tr_country(cntry, l)),
                  ifelse(is.null(catg) || catg == "All", tr("all_categories", l), tr_category(catg, l))))
      )
    })
    
    output$refresh_date_badge <- renderUI({
      span(class = "badge bg-light text-dark border", tr("dq_refresh_date", lang()))
    })
    
    output$title_chart_dq <- renderUI({ h5(class = "m-0", tr("dq_chart_title", lang())) })
    output$caption_chart_dq <- renderUI({ tr("dq_chart_takeaway", lang()) })
    output$title_table_dq <- renderUI({ h5(class = "m-0", tr("dq_table_title", lang())) })
    
    output$spatial_title_ui <- renderUI({
      tagList(icon("map-marked-alt"), " ", tr("dq_spatial_title", lang()))
    })
    output$unmatched_title_ui <- renderUI({
      tagList(icon("exclamation-triangle"), " ", tr("dq_unmatched_title", lang()))
    })
    
    # Audit Metric Highlights Recomputed Dynamically
    output$quality_metrics_ui <- renderUI({
      q <- filtered_quality()
      l <- lang()
      
      n_raw  <- sum(q$n_original)
      n_dup  <- sum(q$drop_exact_duplicate)
      n_bbox <- sum(q$drop_outside_bbox)
      n_kept <- sum(q$n_kept)
      
      div(
        class = "row g-3 mb-4",
        div(
          class = "col-6 col-md-3",
          div(
            class = "card p-3 border-0 shadow-sm",
            style = "background: #FFFFFF; border-left: 4px solid #5798D7 !important;",
            div(class = "small text-muted font-weight-bold", tr("dq_raw_ingested", l)),
            div(class = "h3 mb-0 font-weight-bold", style = "color: #5798D7;", format(n_raw, big.mark = ",")),
            div(class = "small text-muted mt-1", tr("dq_subtext_raw", l))
          )
        ),
        div(
          class = "col-6 col-md-3",
          div(
            class = "card p-3 border-0 shadow-sm",
            style = "background: #FFFFFF; border-left: 4px solid #B9C255 !important;",
            div(class = "small text-muted font-weight-bold", tr("dq_dropped_dup", l)),
            div(class = "h3 mb-0 font-weight-bold", style = "color: #B9C255;", format(n_dup, big.mark = ",")),
            div(class = "small text-muted mt-1", tr("dq_subtext_dup", l))
          )
        ),
        div(
          class = "col-6 col-md-3",
          div(
            class = "card p-3 border-0 shadow-sm",
            style = "background: #FFFFFF; border-left: 4px solid #4580BF !important;",
            div(class = "small text-muted font-weight-bold", tr("dq_dropped_bbox", l)),
            div(class = "h3 mb-0 font-weight-bold", style = "color: #4580BF;", format(n_bbox, big.mark = ",")),
            div(class = "small text-muted mt-1", tr("dq_subtext_bbox", l))
          )
        ),
        div(
          class = "col-6 col-md-3",
          div(
            class = "card p-3 border-0 shadow-sm",
            style = "background: #FFFFFF; border-left: 4px solid #1E3A5F !important;",
            div(class = "small text-muted font-weight-bold", tr("dq_validated_kept", l)),
            div(class = "h3 mb-0 font-weight-bold", style = "color: #1E3A5F;", format(n_kept, big.mark = ",")),
            div(class = "small text-muted mt-1", sprintf("%.1f%% %s", 100 * n_kept / pmax(n_raw, 1), tr("dq_subtext_retention", l)))
          )
        )
      )
    })
    
    # Retention Plotly Chart (Filtered)
    output$plot_dq_retention <- plotly::renderPlotly({
      df <- filtered_quality()
      l  <- lang()
      if (nrow(df) == 0) return(plotly::plot_ly())
      
      p <- plotly::plot_ly(data = df, x = ~source_table) %>%
        plotly::add_bars(y = ~n_kept, name = tr("dq_trace_kept", l), marker = list(color = BRAND_COLORS$olive_dark)) %>%
        plotly::add_bars(y = ~drop_exact_duplicate, name = tr("dq_trace_dup", l), marker = list(color = BRAND_COLORS$blue_light)) %>%
        plotly::add_bars(y = ~drop_outside_bbox, name = tr("dq_trace_bbox", l), marker = list(color = BRAND_COLORS$blue_dark)) %>%
        plotly::layout(
          barmode = "stack",
          yaxis = list(title = tr("axis_raw_rows_log", l), type = "log"),
          xaxis = list(title = "", tickangle = -35),
          legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.3)
        )
      
      apply_plotly_theme(p)
    })
    
    # Interactive DT Table (Filtered, Multilingual Column Headers)
    output$table_dq_dt <- DT::renderDataTable({
      df <- filtered_quality()
      l  <- lang()
      if (nrow(df) == 0) {
        return(DT::datatable(data.frame(Message = tr("empty_filter_msg", l))))
      }
      
      display_df <- data.frame(
        "Source Table"   = df$source_table,
        "Country"        = tr_country(df$country, l),
        "Category"       = tr_category(df$category, l),
        "Raw Ingested"   = format(df$n_original, big.mark = ","),
        "Dropped Dup"    = format(df$drop_exact_duplicate, big.mark = ","),
        "Dropped BBox"   = format(df$drop_outside_bbox, big.mark = ","),
        "Validated Kept" = format(df$n_kept, big.mark = ","),
        "% Retained"     = sprintf("%.1f%%", df$pct_kept),
        "Audit Notes"    = df$drop_reasons_detail,
        check.names      = FALSE,
        stringsAsFactors = FALSE
      )
      
      colnames(display_df) <- c(
        tr("dq_col_table", l),
        tr("dq_col_country", l),
        tr("dq_col_category", l),
        tr("dq_raw_ingested", l),
        tr("dq_dropped_dup", l),
        tr("dq_dropped_bbox", l),
        tr("dq_validated_kept", l),
        tr("dq_pct_retained", l),
        tr("dq_audit_notes", l)
      )
      
      DT::datatable(
        display_df,
        options = list(
          pageLength = 12,
          dom = "t",
          ordering = FALSE
        ),
        rownames = FALSE,
        class = "table table-hover table-striped"
      )
    })

    # Spatial match summary table
    output$table_spatial_match <- DT::renderDataTable({
      l <- lang()
      if (is.null(app_shapes)) return(DT::datatable(data.frame(Message = tr("dq_no_shape", l))))
      sm <- app_shapes$spatial_match_summary
      sm$pct_matched <- 100 - sm$pct_unmatched
      
      display_sm <- data.frame(
        "Country"                     = tr_country(sm$country, l),
        "Unmatched (before fallback)" = format(sm$n_unmatched_before_fallback, big.mark = ","),
        "% Unmatched"                 = sprintf("%.1f%%", sm$pct_unmatched),
        "% Matched (polygon)"         = sprintf("%.1f%%", sm$pct_matched),
        "Fallback Used"               = tr("dq_val_centroid_fb", l),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      
      colnames(display_sm) <- c(
        tr("dq_col_country", l),
        tr("dq_col_unmatched_bf", l),
        tr("dq_col_pct_unmatched", l),
        tr("dq_col_pct_matched", l),
        tr("dq_col_fallback", l)
      )
      
      DT::datatable(display_sm, options = list(dom = "t", ordering = FALSE),
                    rownames = FALSE, class = "table table-hover table-sm")
    })

    # Unmatched regions table
    output$table_unmatched_regions <- DT::renderDataTable({
      l <- lang()
      if (is.null(app_shapes)) return(DT::datatable(data.frame(Message = tr("dq_no_shape", l))))
      ur <- app_shapes$unmatched_regions
      cntry <- selected_country()
      if (!is.null(cntry) && cntry != "All") ur <- ur[ur$country == cntry, ]
      
      if (nrow(ur) == 0) {
        DT::datatable(data.frame(Message = tr("dq_all_matched_msg", l)),
                      options = list(dom = "t"), rownames = FALSE)
      } else {
        ur$country <- tr_country(ur$country, l)
        DT::datatable(
          ur,
          options = list(dom = "tp", pageLength = 15, ordering = TRUE),
          rownames = FALSE,
          class = "table table-hover table-sm",
          colnames = c(tr("dq_col_country", l), tr("dq_col_unmatched_region", l))
        )
      }
    })
  })
}
