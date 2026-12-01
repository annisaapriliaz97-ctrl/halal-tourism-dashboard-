# R/mod_quality.R
# Data Quality Audit & Pipeline Verification Tab UI and Server - Dynamic Filter Integration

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
      div(class = "card-header d-flex justify-content-between align-items-center",
          uiOutput(ns("title_table_dq")),
          span(class = "badge bg-light text-dark border", tr("dq_refresh_date", "en"))
      ),
      div(
        class = "card-body p-0",
        DT::dataTableOutput(ns("table_dq_dt"))
      )
    )
  )
}

quality_server <- function(id, selected_lang, filtered_data, selected_country, selected_category, app_quality) {
  moduleServer(id, function(input, output, session) {
    lang <- reactive({ selected_lang() })
    
    # Filter the quality audit log based on selected country and category
    filtered_quality <- reactive({
      q <- app_quality
      cntry <- selected_country()
      if (cntry != "All") {
        q <- q[q$country == cntry, ]
      }
      catg <- selected_category()
      if (catg != "All") {
        q <- q[q$category == catg, ]
      }
      q
    })
    
    output$quality_header <- renderUI({
      cntry <- selected_country()
      catg <- selected_category()
      div(
        h3(class = "m-0", style = "font-family: var(--font-heading); color: var(--dark-navy); font-weight: 700;",
           tr("dq_title", lang())),
        p(class = "text-muted m-0 mt-1",
          sprintf("Data ingestion auditing and retention metrics (%s | %s)",
                  ifelse(cntry == "All", "All Countries", cntry),
                  ifelse(catg == "All", "All Categories", catg)))
      )
    })
    
    # Audit Metric Highlights Recomputed Dynamically
    output$quality_metrics_ui <- renderUI({
      q <- filtered_quality()
      
      n_raw <- sum(q$n_original)
      n_dup <- sum(q$drop_exact_duplicate)
      n_bbox <- sum(q$drop_outside_bbox)
      n_kept <- sum(q$n_kept)
      
      div(
        class = "row g-3 mb-4",
        div(
          class = "col-6 col-md-3",
          div(
            class = "card p-3 h-100",
            div(class = "text-muted small", "Ingested Rows"),
            div(class = "h3 m-0", style = "font-family: var(--font-heading); font-weight: 800; color: var(--dark-navy);",
                format(n_raw, big.mark = ",")),
            div(class = "small text-muted mt-1", sprintf("Across %d source tables", nrow(q)))
          )
        ),
        div(
          class = "col-6 col-md-3",
          div(
            class = "card p-3 h-100",
            div(class = "text-muted small", "Exact Duplicates Dropped"),
            div(class = "h3 m-0 text-warning", style = "font-family: var(--font-heading); font-weight: 800;",
                format(n_dup, big.mark = ",")),
            div(class = "small text-muted mt-1", "Duplicate unique identifiers")
          )
        ),
        div(
          class = "col-6 col-md-3",
          div(
            class = "card p-3 h-100",
            div(class = "text-muted small", "Overseas / BBox Dropped"),
            div(class = "h3 m-0 text-danger", style = "font-family: var(--font-heading); font-weight: 800;",
                format(n_bbox, big.mark = ",")),
            div(class = "small text-muted mt-1", "Outside mainland bounding box")
          )
        ),
        div(
          class = "col-6 col-md-3",
          div(
            class = "card p-3 h-100",
            div(class = "text-muted small", "Validated Kept Records"),
            div(class = "h3 m-0 text-success", style = "font-family: var(--font-heading); font-weight: 800;",
                format(n_kept, big.mark = ",")),
            div(class = "small text-muted mt-1", sprintf("Retention rate: %.1f%%", ifelse(n_raw > 0, 100 * n_kept / n_raw, 0)))
          )
        )
      )
    })
    
    output$title_chart_dq <- renderUI({ h5(class = "m-0", tr("dq_chart_title", lang())) })
    output$caption_chart_dq <- renderUI({ tr("dq_chart_takeaway", lang()) })
    output$title_table_dq <- renderUI({ h5(class = "m-0", tr("dq_table_title", lang())) })
    
    # Retention Plotly Chart (Filtered)
    output$plot_dq_retention <- plotly::renderPlotly({
      df <- filtered_quality()
      if (nrow(df) == 0) return(plotly::plot_ly())
      
      p <- plotly::plot_ly(data = df, x = ~source_table) %>%
        plotly::add_bars(y = ~n_kept, name = "Validated Kept", marker = list(color = "#8F9930")) %>%
        plotly::add_bars(y = ~drop_exact_duplicate, name = "Dropped Duplicates", marker = list(color = "#D4704B")) %>%
        plotly::add_bars(y = ~drop_outside_bbox, name = "Dropped Out-of-BBox (Overseas)", marker = list(color = "#3B7BBF")) %>%
        plotly::layout(
          barmode = "stack",
          yaxis = list(title = "Number of Raw Rows", type = "log"),
          xaxis = list(title = "", tickangle = -35),
          legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.3)
        )
      
      apply_plotly_theme(p)
    })
    
    # Interactive DT Table (Filtered)
    output$table_dq_dt <- DT::renderDataTable({
      df <- filtered_quality()
      if (nrow(df) == 0) {
        return(DT::datatable(data.frame(Message = "No audit records match the current filter selection.")))
      }
      
      display_df <- data.frame(
        "Source Table" = df$source_table,
        "Country" = df$country,
        "Category" = df$category,
        "Raw Ingested" = format(df$n_original, big.mark = ","),
        "Dropped Dup" = format(df$drop_exact_duplicate, big.mark = ","),
        "Dropped BBox" = format(df$drop_outside_bbox, big.mark = ","),
        "Validated Kept" = format(df$n_kept, big.mark = ","),
        "% Retained" = sprintf("%.1f%%", df$pct_kept),
        "Audit Notes" = df$drop_reasons_detail,
        check.names = FALSE,
        stringsAsFactors = FALSE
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
  })
}
