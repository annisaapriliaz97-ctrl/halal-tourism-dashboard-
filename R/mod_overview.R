# R/mod_overview.R
# Overview Tab UI and Server - Modern Bento Layout + Full Multilingual & Search Integration

`%||%` <- function(a, b) if (!is.null(a) && length(a) > 0 && !is.na(a[1])) a else b

overview_ui <- function(id) {
  ns <- NS(id)
  tagList(
    # Bento Row 1: Hero Banner (Left) + Radial HNGI Progress Card (Right)
    div(
      class = "row g-4 align-items-stretch",
      div(class = "col-lg-7 col-xl-8", uiOutput(ns("hero_banner_ui"))),
      div(class = "col-lg-5 col-xl-4", uiOutput(ns("progress_bento_ui")))
    ),

    # Bento Row 2: 4 Pastel KPI Snapshot Tiles (Left) + 2x2 Quick Actions Grid (Right)
    div(
      class = "row g-4 mt-1 align-items-stretch",
      div(
        class = "col-lg-7 col-xl-8 d-flex flex-column",
        div(
          class = "d-flex justify-content-between align-items-center mb-2",
          uiOutput(ns("snapshot_title_ui")),
          uiOutput(ns("filter_context_badge"))
        ),
        uiOutput(ns("value_boxes_ui"), container = div, class = "flex-grow-1")
      ),
      div(
        class = "col-lg-5 col-xl-4 d-flex flex-column",
        div(
          class = "d-flex justify-content-between align-items-center mb-2",
          uiOutput(ns("quick_actions_title_ui")),
          actionLink(ns("qa_see_all"), textOutput(ns("lbl_see_all_qa"), inline = TRUE), class = "small text-decoration-none fw-bold")
        ),
        uiOutput(ns("quick_actions_ui"), container = div, class = "flex-grow-1 d-flex flex-column")
      )
    ),

    # Bento Row 3: Key Empirical Findings Cards (Left) + Country HNGI Timeline & Quote (Right)
    div(
      class = "row g-4 mt-1 align-items-stretch",
      div(
        class = "col-lg-7 col-xl-8 d-flex flex-column",
        div(
          class = "d-flex justify-content-between align-items-center mb-2",
          uiOutput(ns("key_findings_title_ui")),
          actionLink(ns("kf_see_all"), textOutput(ns("lbl_see_all_kf"), inline = TRUE), class = "small text-decoration-none fw-bold")
        ),
        uiOutput(ns("key_findings_content"), container = div, class = "flex-grow-1")
      ),
      div(
        class = "col-lg-5 col-xl-4 d-flex flex-column",
        div(
          class = "d-flex justify-content-between align-items-center mb-2",
          uiOutput(ns("timeline_title_ui")),
          actionLink(ns("tl_view_all"), textOutput(ns("lbl_view_all_tl"), inline = TRUE), class = "small text-decoration-none fw-bold")
        ),
        uiOutput(ns("timeline_bento_ui"), container = div, class = "flex-grow-1 d-flex flex-column")
      )
    ),

    # Country Summary Comparison Table
    div(
      class = "card mt-4",
      div(class = "card-header d-flex justify-content-between align-items-center",
          uiOutput(ns("table_title_ui")),
          uiOutput(ns("benchmark_badge_ui"))
      ),
      div(
        class = "card-body p-0",
        div(class = "table-responsive", uiOutput(ns("overview_table_ui")))
      )
    ),

    # Muslim-Friendly Facility Recommendations Table
    div(
      class = "card mt-4",
      div(
        class = "card-header d-flex justify-content-between align-items-center flex-wrap gap-2",
        div(
          class = "d-flex align-items-center gap-2",
          tags$span(style = "color: #FFFFFF; font-size: 1.1rem;", icon("clipboard-check")),
          uiOutput(ns("rec_table_title_ui"))
        ),
        uiOutput(ns("rec_table_badge_ui"))
      ),
      div(
        class = "card-body",
        div(class = "text-muted mb-3", style = "font-size: 0.92rem;", uiOutput(ns("rec_table_desc_ui"))),
        DT::dataTableOutput(ns("table_recommendations_dt"))
      )
    )
  )
}

overview_server <- function(id, selected_lang, filtered_data, all_data, selected_country,
                            selected_category, app_aggregates, search_query = reactiveVal(""),
                            parent_session = NULL) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    lang <- reactive({ selected_lang() })
    b_stats <- app_aggregates$baseline_stats

    nav_jump <- function(target) {
      if (!is.null(parent_session)) {
        bslib::nav_select("main_nav", target, session = parent_session)
      }
    }

    # Navigation triggers
    observeEvent(input$hero_goto_map,  { nav_jump("map") })
    observeEvent(input$hero_goto_trip, { nav_jump("trip") })
    observeEvent(input$goto_infogap,   { nav_jump("infogap") })
    observeEvent(input$tl_view_all,    { nav_jump("infogap") })
    observeEvent(input$kf_see_all,     { nav_jump("descriptive") })
    observeEvent(input$qa_see_all,     { nav_jump("opportunity") })
    observeEvent(input$qa_map,         { nav_jump("map") })
    observeEvent(input$qa_opp,         { nav_jump("opportunity") })
    observeEvent(input$qa_trip,        { nav_jump("trip") })
    observeEvent(input$qa_reg,         { nav_jump("regression") })

    output$lbl_see_all_qa  <- renderText({ tr("ov_see_all", lang()) })
    output$lbl_see_all_kf  <- renderText({ tr("ov_see_all", lang()) })
    output$lbl_view_all_tl <- renderText({ tr("ov_view_details", lang()) })

    output$snapshot_title_ui <- renderUI({
      h5(class = "m-0 fw-bold", tr("ov_snapshot_title", lang()))
    })
    output$quick_actions_title_ui <- renderUI({
      h5(class = "m-0 fw-bold", tr("ov_quick_actions", lang()))
    })
    output$timeline_title_ui <- renderUI({
      h5(class = "m-0 fw-bold", tr("ov_timeline_title", lang()))
    })

    # Keep header_banner output for backwards compatibility with tests
    output$header_banner <- renderUI({
      div(h4(tr("ov_title", lang())))
    })

    # Bento Hero Banner
    output$hero_banner_ui <- renderUI({
      df    <- filtered_data()
      cntry <- selected_country() %||% "All"
      l     <- lang()

      dest_sub <- df[df$category == "Destination" & !is.na(df$dist_mosque_km), ]
      pct_far <- if (nrow(dest_sub) > 0) 100 * mean(dest_sub$dist_mosque_km > 2) else b_stats$pct_far_2km

      headline <- if (cntry == "All") {
        sprintf(tr("ov_hero_headline_all", l), pct_far)
      } else {
        sprintf(tr("ov_hero_headline_cntry", l), pct_far, tr_country(cntry, l))
      }

      div(
        class = "hero-bento-card h-100 d-flex flex-column justify-content-between",
        # Subtle decorative compass watermark on right
        tags$div(
          style = "position:absolute; right:18px; bottom:10px; opacity:0.12; font-size:6.5rem; color:#1E3A5F; pointer-events:none;",
          icon("compass")
        ),
        div(
          div(class = "hero-bento-eyebrow", tr("ov_hero_eyebrow", l)),
          div(class = "hero-bento-title", headline),
          p(class = "text-muted mb-3", style = "max-width: 90%; font-size: 0.92rem;", tr("ov_subtitle", l))
        ),
        div(
          class = "d-flex flex-wrap gap-2",
          actionButton(ns("hero_goto_map"), tagList(icon("map-marked-alt"), " ", tr("ov_hero_cta_map", l)),
                       class = "btn btn-primary rounded-pill px-3"),
          actionButton(ns("hero_goto_trip"), tagList(icon("route"), " ", tr("ov_hero_cta_trip", l)),
                       class = "btn btn-light rounded-pill px-3 border fw-semibold", style = "color: #1E3A5F;")
        )
      )
    })

    # Bento Radial HNGI Progress Ring Card
    output$progress_bento_ui <- renderUI({
      cntry <- selected_country() %||% "All"
      l     <- lang()
      hngi_tbl <- app_aggregates$hngi_table

      if (cntry == "All") {
        score_val <- round(mean(hngi_tbl$hngi_index), 1)
        gap_lbl <- tr("hngi_badge_substantial", l)
      } else {
        row <- hngi_tbl[hngi_tbl$country == cntry, ]
        score_val <- if (nrow(row) > 0) row$hngi_index[1] else 50
        gap_lbl <- if (nrow(row) > 0) tr_gap_level(row$gap_level[1], l) else ""
      }

      r <- 42L
      circ <- 2 * pi * r
      dash_offset <- circ * (1 - pmin(100, pmax(0, score_val)) / 100)

      svg_ring <- htmltools::HTML(sprintf(
        '<svg width="108" height="108" viewBox="0 0 108 108">
           <defs>
             <linearGradient id="hngiGrad" x1="0%%" y1="0%%" x2="100%%" y2="100%%">
               <stop offset="0%%" stop-color="#5798D7"/>
               <stop offset="100%%" stop-color="#B9C255"/>
             </linearGradient>
           </defs>
           <circle cx="54" cy="54" r="%d" fill="none" stroke="#E6F1FA" stroke-width="11"/>
           <circle cx="54" cy="54" r="%d" fill="none" stroke="url(#hngiGrad)" stroke-width="11"
                   stroke-linecap="round" stroke-dasharray="%.2f" stroke-dashoffset="%.2f"
                   transform="rotate(-90 54 54)"/>
           <text x="54" y="59" text-anchor="middle" font-size="20" font-weight="800" fill="#1E3A5F">%.1f</text>
         </svg>',
        r, r, circ, dash_offset, score_val
      ))

      div(
        class = "bento-card h-100 d-flex flex-column justify-content-between",
        style = "background: linear-gradient(180deg, #FFFFFF 0%, #F5FAFD 100%);",
        div(
          class = "d-flex justify-content-between align-items-center mb-2",
          h5(class = "m-0 fw-bold", tr("ov_progress_title", l)),
          actionLink(ns("goto_infogap"), tr("ov_view_details", l), class = "small text-decoration-none fw-bold")
        ),
        div(
          class = "d-flex align-items-center gap-3 my-1",
          div(style = "flex-shrink:0;", svg_ring),
          div(
            span(class = "badge badge-palette-blue mb-1", gap_lbl),
            p(class = "small text-muted m-0", tr("ov_progress_sub", l))
          )
        )
      )
    })

    output$filter_context_badge <- renderUI({
      cntry <- selected_country()
      catg  <- selected_category()
      q     <- trimws(search_query() %||% "")
      l     <- lang()
      badge_text <- if ((is.null(cntry) || cntry == "All") && (is.null(catg) || catg == "All") && !nzchar(q)) {
        tr("ov_badge_emp_all", l)
      } else {
        paste(ifelse(is.null(cntry) || cntry == "All", tr("all_countries", l), tr_country(cntry, l)), "|",
              ifelse(is.null(catg) || catg == "All", tr("all_categories", l), tr_category(catg, l)),
              if (nzchar(q)) paste0(" | \"", q, "\"") else "")
      }
      span(class = "badge badge-palette-light", badge_text)
    })

    output$benchmark_badge_ui <- renderUI({
      span(class = "badge bg-light text-dark border", tr("ov_badge_benchmark", lang()))
    })

    # 4 Pastel Bento KPI Cards (Dynamic to Country, Category & Search)
    output$value_boxes_ui <- renderUI({
      df    <- filtered_data()
      l     <- lang()
      cntry <- selected_country() %||% "All"
      catg  <- selected_category() %||% "All"
      q     <- trimws(search_query() %||% "")

      if (nrow(df) == 0) {
        return(div(
          class = "alert alert-warning text-center p-4 my-2",
          icon("exclamation-triangle"),
          tags$b(paste0(" ", tr("empty_filter_msg", l))),
          p(class = "m-0 mt-1 small text-muted", tr("empty_filter_tip", l))
        ))
      }

      tot_mosque      <- b_stats$tot_mosque
      tot_halal       <- b_stats$tot_halal
      tot_dest        <- b_stats$tot_dest
      tot_med_dist_m  <- b_stats$med_dist_m
      tot_pct_far_2km <- b_stats$pct_far_2km

      is_all <- (cntry == "All" && catg == "All" && !nzchar(q))

      if (is_all) {
        n_mosque    <- tot_mosque
        n_halal     <- tot_halal
        n_dest      <- tot_dest
        med_dist_m  <- tot_med_dist_m
        pct_far_2km <- tot_pct_far_2km
      } else {
        n_mosque <- sum(df$category == "Mosque")
        n_halal  <- sum(df$category == "Halal restaurant")
        n_dest   <- sum(df$category == "Destination")
        dest_sub <- df[df$category == "Destination" & !is.na(df$dist_mosque_km), ]
        if (nrow(dest_sub) > 0) {
          med_dist_m  <- median(dest_sub$dist_mosque_km)
          pct_far_2km <- 100 * mean(dest_sub$dist_mosque_km > 2)
        } else {
          med_dist_m  <- NA_real_
          pct_far_2km <- NA_real_
        }
      }

      pct_m <- round(100 * n_mosque / pmax(tot_mosque, 1), 1)
      pct_r <- round(100 * n_halal / pmax(tot_halal, 1), 1)
      pct_d <- round(100 * n_dest / pmax(tot_dest, 1), 1)
      pct_within_2km <- if (!is.na(pct_far_2km)) round(100 - pct_far_2km, 1) else 0

      div(
        class = "row g-3",
        # Tile 1: Mosques
        div(
          class = "col-6 col-md-3",
          div(
            class = "kpi-pastel-tile kpi-tile-olive",
            div(class = "kpi-icon-circle", style = "background:#E5EBC0; color:#5F6714;", icon("mosque")),
            div(class = "kpi-tile-val", format(n_mosque, big.mark = ",")),
            div(class = "kpi-tile-lbl", tr("vb_mosques", l)),
            div(
              class = "d-flex align-items-center gap-2 mt-2",
              div(class = "kpi-progress-track", div(class = "kpi-progress-fill", style = sprintf("width:%s%%; background:#7B851C;", pct_m))),
              span(class = "small fw-bold text-muted", sprintf("%.0f%%", pct_m))
            )
          )
        ),
        # Tile 2: Halal Dining
        div(
          class = "col-6 col-md-3",
          div(
            class = "kpi-pastel-tile kpi-tile-blue",
            div(class = "kpi-icon-circle", style = "background:#D3E7FA; color:#2A68A6;", icon("utensils")),
            div(class = "kpi-tile-val", format(n_halal, big.mark = ",")),
            div(class = "kpi-tile-lbl", tr("vb_restaurants", l)),
            div(
              class = "d-flex align-items-center gap-2 mt-2",
              div(class = "kpi-progress-track", div(class = "kpi-progress-fill", style = sprintf("width:%s%%; background:#5798D7;", pct_r))),
              span(class = "small fw-bold text-muted", sprintf("%.0f%%", pct_r))
            )
          )
        ),
        # Tile 3: Destinations
        div(
          class = "col-6 col-md-3",
          div(
            class = "kpi-pastel-tile kpi-tile-ice",
            div(class = "kpi-icon-circle", style = "background:#DCEBFA; color:#1E3A5F;", icon("map-pin")),
            div(class = "kpi-tile-val", format(n_dest, big.mark = ",")),
            div(class = "kpi-tile-lbl", tr("vb_destinations", l)),
            div(
              class = "d-flex align-items-center gap-2 mt-2",
              div(class = "kpi-progress-track", div(class = "kpi-progress-fill", style = sprintf("width:%s%%; background:#2A68A6;", pct_d))),
              span(class = "small fw-bold text-muted", sprintf("%.0f%%", pct_d))
            )
          )
        ),
        # Tile 4: Nearest Mosque Proximity
        div(
          class = "col-6 col-md-3",
          div(
            class = "kpi-pastel-tile kpi-tile-slate",
            div(class = "kpi-icon-circle", style = "background:#DCEAF7; color:#2A68A6;", icon("compass")),
            div(class = "kpi-tile-val", if (!is.na(med_dist_m)) sprintf("%.1f km", med_dist_m) else "N/A"),
            div(class = "kpi-tile-lbl", tr("vb_nearest_mosque_title", l)),
            div(
              class = "d-flex align-items-center gap-2 mt-2",
              div(class = "kpi-progress-track", div(class = "kpi-progress-fill", style = sprintf("width:%s%%; background:#5798D7;", pct_within_2km))),
              span(class = "small fw-bold text-muted", if (!is.na(pct_far_2km)) sprintf("%.0f%% ≤2km", pct_within_2km) else "-")
            )
          )
        )
      )
    })

    # 2x2 Quick Actions Grid
    output$quick_actions_ui <- renderUI({
      l <- lang()
      div(
        class = "bento-card flex-grow-1 d-flex align-items-center",
        div(
          class = "row g-2 w-100",
          div(
            class = "col-6",
            actionButton(
              ns("qa_map"),
              tagList(div(class = "kpi-icon-circle m-0", style = "background:#DCEBFA; color:#2A68A6; width:30px; height:30px;", icon("map-marked-alt")),
                      span(tr("tab_map", l))),
              class = "quick-action-tile kpi-tile-blue"
            )
          ),
          div(
            class = "col-6",
            actionButton(
              ns("qa_opp"),
              tagList(div(class = "kpi-icon-circle m-0", style = "background:#E5EBC0; color:#5F6714; width:30px; height:30px;", icon("briefcase")),
                      span(tr("tab_opportunity", l))),
              class = "quick-action-tile kpi-tile-olive"
            )
          ),
          div(
            class = "col-6",
            actionButton(
              ns("qa_trip"),
              tagList(div(class = "kpi-icon-circle m-0", style = "background:#DCEBFA; color:#1E3A5F; width:30px; height:30px;", icon("route")),
                      span(tr("tab_trip", l))),
              class = "quick-action-tile kpi-tile-ice"
            )
          ),
          div(
            class = "col-6",
            actionButton(
              ns("qa_reg"),
              tagList(div(class = "kpi-icon-circle m-0", style = "background:#E5EBC0; color:#7B851C; width:30px; height:30px;", icon("chart-line")),
                      span(tr("tab_regression", l))),
              class = "quick-action-tile kpi-tile-slate"
            )
          )
        )
      )
    })

    output$key_findings_title_ui <- renderUI({
      cntry <- selected_country()
      l <- lang()
      h5(class = "m-0 fw-bold", paste0(tr("key_findings_title", l), if (!is.null(cntry) && cntry != "All") paste0(" (", tr_country(cntry, l), ")") else ""))
    })

    # Horizontal Bento Finding Cards
    output$key_findings_content <- renderUI({
      df     <- filtered_data()
      tot_df <- all_data
      cntry  <- selected_country() %||% "All"
      l      <- lang()

      if (nrow(df) == 0) {
        return(div(class = "bento-card text-muted", tr("kf_empty_msg", l)))
      }

      if (cntry == "All") {
        div(
          class = "row g-3",
          div(
            class = "col-md-4",
            div(
              class = "finding-mini-card",
              style = "border-top: 4px solid #7B851C;",
              span(class = "badge badge-palette-olive-dark mb-2", tr("cntry_japan", l)),
              div(class = "small fw-semibold", tr("kf_japan", l))
            )
          ),
          div(
            class = "col-md-4",
            div(
              class = "finding-mini-card",
              style = "border-top: 4px solid #5798D7;",
              span(class = "badge badge-palette-blue mb-2", tr("kf_colocation_badge", l)),
              div(class = "small fw-semibold", tr("kf_colocation", l))
            )
          ),
          div(
            class = "col-md-4",
            div(
              class = "finding-mini-card",
              style = "border-top: 4px solid #2A68A6;",
              span(class = "badge badge-palette-olive mb-2", tr("cntry_korea", l)),
              div(class = "small fw-semibold", tr("kf_korea", l))
            )
          )
        )
      } else {
        d_cntry  <- tot_df[tot_df$country == cntry, ]
        d_dest   <- d_cntry[d_cntry$category == "Destination", ]
        d_mosque <- d_cntry[d_cntry$category == "Mosque", ]
        d_rest   <- d_cntry[d_cntry$category == "Halal restaurant", ]

        med_m     <- if (nrow(d_dest) > 0) median(d_dest$dist_mosque_km, na.rm = TRUE) else NA
        pct_2km_m <- if (nrow(d_dest) > 0) mean(d_dest$dist_mosque_km > 2, na.rm = TRUE) * 100 else NA
        med_r     <- if (nrow(d_dest) > 0) median(d_dest$dist_halal_km, na.rm = TRUE) else NA
        pct_2km_r <- if (nrow(d_dest) > 0) mean(d_dest$dist_halal_km > 2, na.rm = TRUE) * 100 else NA
        n_cert    <- sum(grepl("Certified|KMF", d_rest$halal_status, ignore.case = TRUE))
        pct_cert  <- if (nrow(d_rest) > 0) 100 * n_cert / nrow(d_rest) else 0

        div(
          class = "row g-3",
          div(
            class = "col-md-4",
            div(
              class = "finding-mini-card",
              style = "border-top: 4px solid #5798D7;",
              span(class = "badge badge-palette-blue mb-2", tr("kf_prayer_access", l)),
              div(class = "small fw-semibold", sprintf(tr("kf_filtered_prayer_fmt", l), tr_country(cntry, l), med_m, pct_2km_m))
            )
          ),
          div(
            class = "col-md-4",
            div(
              class = "finding-mini-card",
              style = "border-top: 4px solid #B9C255;",
              span(class = "badge badge-palette-olive mb-2", tr("kf_halal_dining", l)),
              div(class = "small fw-semibold", sprintf(tr("kf_filtered_dining_fmt", l), med_r, pct_2km_r, tr_country(cntry, l), nrow(d_rest), nrow(d_dest)))
            )
          ),
          div(
            class = "col-md-4",
            div(
              class = "finding-mini-card",
              style = "border-top: 4px solid #2A68A6;",
              span(class = "badge badge-palette-blue-dark mb-2", tr("kf_verification", l)),
              div(class = "small fw-semibold",
                  if (cntry == "South Korea") sprintf(tr("kf_filtered_cert_sk_fmt", l), pct_cert, n_cert, nrow(d_rest))
                  else if (cntry == "Japan") sprintf(tr("kf_filtered_cert_jp_fmt", l), n_cert, nrow(d_rest), pct_cert, nrow(d_rest) - n_cert)
                  else if (cntry == "France") tr("kf_filtered_cert_fr", l)
                  else sprintf(tr("kf_filtered_cert_th_fmt", l), nrow(d_rest)))
            )
          )
        )
      }
    })

    # Right Bento Timeline & Quote Box
    output$timeline_bento_ui <- renderUI({
      l <- lang()
      hngi_tbl <- app_aggregates$hngi_table
      hngi_tbl <- hngi_tbl[order(-hngi_tbl$hngi_index), ]

      div(
        class = "bento-card flex-grow-1",
        div(
          class = "row g-3 align-items-stretch",
          div(
            class = "col-7",
            lapply(seq_len(nrow(hngi_tbl)), function(i) {
              row <- hngi_tbl[i, ]
              dot_col <- unname(COUNTRY_COLORS[as.character(row$country)]) %||% "#5798D7"
              div(
                class = "timeline-dot-row",
                div(
                  class = "d-flex align-items-center gap-2",
                  span(class = "timeline-dot", style = paste0("background:", dot_col, ";")),
                  tags$b(tr_country(row$country, l))
                ),
                span(class = "badge badge-palette-light", sprintf("%.1f", row$hngi_index))
              )
            })
          ),
          div(
            class = "col-5",
            div(
              class = "quote-pastel-box",
              div(style = "font-size:1.25rem; color:#5798D7; line-height:1;", icon("quote-left")),
              div(class = "mt-1 fw-semibold", tr("ov_quote_text", l))
            )
          )
        )
      )
    })

    output$table_title_ui <- renderUI({
      cntry <- selected_country()
      l     <- lang()
      h5(class = "m-0", if (is.null(cntry) || cntry == "All") tr("ov_table_title_all", l) else paste0(tr("ov_table_title_cntry", l), tr_country(cntry, l)))
    })

    # Comparative Benchmark Table
    output$overview_table_ui <- renderUI({
      df     <- filtered_data()
      tot_df <- all_data
      cntry  <- selected_country() %||% "All"
      l      <- lang()

      if (nrow(df) == 0) {
        return(div(class = "p-3 text-muted", tr("empty_filter_msg", l)))
      }

      countries_show <- if (cntry == "All") levels(tot_df$country) else cntry

      rows_list <- lapply(countries_show, function(c_name) {
        c_sub     <- df[df$country == c_name, ]
        tot_c_sub <- tot_df[tot_df$country == c_name, ]

        n_m <- sum(c_sub$category == "Mosque")
        n_r <- sum(c_sub$category == "Halal restaurant")
        n_d <- sum(c_sub$category == "Destination")

        tot_d <- sum(tot_c_sub$category == "Destination")
        fac_per_100 <- if (tot_d > 0) round(100 * (n_m + n_r) / tot_d, 2) else NA_real_

        dest_c <- tot_c_sub[tot_c_sub$category == "Destination" & !is.na(tot_c_sub$dist_mosque_km), ]
        pct_2km <- if (nrow(dest_c) > 0) 100 * mean(dest_c$dist_mosque_km > 2) else 50
        density_deficit <- max(0, min(100, 100 - (fac_per_100 * 5)))
        rest_c <- tot_c_sub[tot_c_sub$category == "Halal restaurant", ]
        cert_share <- if (nrow(rest_c) > 0) 100 * sum(grepl("Certified|KMF", rest_c$halal_status, ignore.case = TRUE)) / nrow(rest_c) else 0
        info_gap <- 100 - cert_share
        hngi <- round(0.40 * pct_2km + 0.35 * density_deficit + 0.25 * info_gap, 1)

        gap_level_key <- if (hngi >= 75) "hngi_badge_critical"
                         else if (hngi >= 50) "hngi_badge_substantial"
                         else if (hngi >= 30) "hngi_badge_moderate"
                         else "hngi_badge_low"
        gap_level_text <- tr(gap_level_key, l)

        badge_class <- if (hngi >= 75) "badge-gap-critical"
                       else if (hngi >= 50) "badge-gap-substantial"
                       else if (hngi >= 30) "badge-gap-moderate"
                       else "badge-gap-low"

        tags$tr(
          tags$td(tags$b(tr_country(c_name, l))),
          tags$td(class = "text-end", format(n_m, big.mark = ",")),
          tags$td(class = "text-end", format(n_r, big.mark = ",")),
          tags$td(class = "text-end", format(n_d, big.mark = ",")),
          tags$td(class = "text-end", if (!is.na(fac_per_100)) sprintf("%.2f", fac_per_100) else "-"),
          tags$td(class = "text-end", tags$b(sprintf("%.1f", hngi))),
          tags$td(class = "text-center", span(class = paste("badge", badge_class), gap_level_text))
        )
      })

      tags$table(
        class = "table table-hover table-striped mb-0",
        tags$thead(
          class = "table-light",
          tags$tr(
            tags$th(tr("th_country", l)),
            tags$th(class = "text-end", tr("th_mosques", l)),
            tags$th(class = "text-end", tr("th_restaurants", l)),
            tags$th(class = "text-end", tr("th_destinations", l)),
            tags$th(class = "text-end", tr("th_halal_per_100", l)),
            tags$th(class = "text-end", tr("th_hngi_score", l)),
            tags$th(class = "text-center", tr("th_gap_status", l))
          )
        ),
        tags$tbody(rows_list)
      )
    })

    output$rec_table_title_ui <- renderUI({
      h5(class = "m-0 text-white", tr("rec_table_title", lang()))
    })
    output$rec_table_badge_ui <- renderUI({
      span(class = "badge bg-white text-dark", style = "font-size: 0.78rem; padding: 5px 10px;",
           icon("check-circle", style = "color:#7B851C;"), " ", tr("rec_badge_live", lang()))
    })
    output$rec_table_desc_ui <- renderUI({
      tr("rec_table_subtitle", lang())
    })

    # Recommendations Table
    output$table_recommendations_dt <- DT::renderDataTable({
      df <- filtered_data()
      l  <- lang()
      q  <- trimws(search_query() %||% "")

      if (nzchar(q)) {
        fac_df <- df[df$category %in% c("Mosque", "Halal restaurant"), ]
        if (nrow(fac_df) == 0) fac_df <- df
      } else {
        fac_df <- df[df$category %in% c("Mosque", "Halal restaurant"), ]
        if (nrow(fac_df) == 0) {
          cntry <- selected_country() %||% "All"
          if (cntry != "All") {
            fac_df <- all_data[all_data$country == cntry & all_data$category %in% c("Mosque", "Halal restaurant"), ]
          } else {
            fac_df <- all_data[all_data$category %in% c("Mosque", "Halal restaurant"), ]
          }
        }
      }

      if (nrow(fac_df) == 0) {
        empty_df <- data.frame(Message = tr("rec_empty_msg", l), stringsAsFactors = FALSE)
        colnames(empty_df) <- tr("rec_col_name", l)
        return(DT::datatable(empty_df, options = list(dom = "t"), rownames = FALSE))
      }

      is_cert <- grepl("Certified|KMF|Muslim-Friendly|halal", fac_df$halal_status, ignore.case = TRUE) | (fac_df$category == "Mosque")
      fac_df <- fac_df[order(!is_cert, fac_df$country, fac_df$category), ]
      if (nrow(fac_df) > 500) fac_df <- fac_df[seq_len(500), ]

      cat_badge <- ifelse(
        fac_df$category == "Mosque",
        paste0("<span class='badge badge-palette-olive'>", tr("cat_mosque", l), "</span>"),
        ifelse(
          fac_df$category == "Halal restaurant",
          paste0("<span class='badge badge-palette-blue'>", tr("cat_restaurant", l), "</span>"),
          paste0("<span class='badge badge-palette-navy'>", tr("cat_destination", l), "</span>")
        )
      )

      display_df <- data.frame(
        Name     = htmltools::htmlEscape(fac_df$name),
        Category = cat_badge,
        Country  = tr_country(fac_df$country, l),
        Region   = ifelse(is.na(fac_df$province_or_region) | !nzchar(fac_df$province_or_region), "-", htmltools::htmlEscape(fac_df$province_or_region)),
        Halal    = tr_status(fac_df$halal_status, l, fac_df$category),
        Subtype  = ifelse(is.na(fac_df$subtype) | !nzchar(fac_df$subtype), "-", htmltools::htmlEscape(fac_df$subtype)),
        Accuracy = tr_accuracy(fac_df$coord_accuracy, l),
        Maps     = sprintf(
          "<a href='%s' target='_blank' rel='noopener' class='btn-gmaps'>&#128205; %s</a>",
          gmaps_place_url(fac_df$latitude, fac_df$longitude, fac_df$name),
          tr("map_gmaps_open", l)
        ),
        stringsAsFactors = FALSE
      )

      colnames(display_df) <- c(
        tr("rec_col_name", l),
        tr("rec_col_category", l),
        tr("rec_col_country", l),
        tr("rec_col_region", l),
        tr("rec_col_status", l),
        tr("rec_col_subtype", l),
        tr("rec_col_accuracy", l),
        tr("search_col_gmaps", l)
      )

      DT::datatable(
        display_df,
        escape = FALSE,
        rownames = FALSE,
        class = "table table-hover table-striped table-sm",
        options = list(
          pageLength = 10,
          lengthMenu = c(10, 25, 50, 100),
          autoWidth = FALSE,
          dom = "ftip",
          language = list(
            search = paste0(tr("filter_search", l), ": "),
            zeroRecords = tr("rec_empty_msg", l),
            paginate = list(previous = "\u2039", `next` = "\u203a")
          )
        )
      )
    })
  })
}
