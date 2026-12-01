# R/mod_overview.R
# Overview Tab UI and Server - Dynamic Filter Integration

overview_ui <- function(id) {
  ns <- NS(id)
  tagList(
    # Header Banner
    div(
      class = "mb-4",
      uiOutput(ns("header_banner"))
    ),
    
    # Value Boxes
    uiOutput(ns("value_boxes_ui")),
    
    # 2-Column Content: Key Findings & Guide
    div(
      class = "row g-4 mt-1",
      div(
        class = "col-lg-7",
        div(
          class = "card h-100",
          div(class = "card-header d-flex align-items-center justify-content-between",
              uiOutput(ns("key_findings_title_ui")),
              uiOutput(ns("filter_context_badge"))
          ),
          div(
            class = "card-body",
            uiOutput(ns("key_findings_content"))
          )
        )
      ),
      div(
        class = "col-lg-5",
        div(
          class = "card h-100",
          div(class = "card-header", uiOutput(ns("guide_title_ui"))),
          div(
            class = "card-body",
            uiOutput(ns("guide_content"))
          )
        )
      )
    ),
    
    # Country Summary Comparison Table
    div(
      class = "card mt-4",
      div(class = "card-header d-flex justify-content-between align-items-center",
          uiOutput(ns("table_title_ui")),
          span(class = "badge bg-light text-dark border", "Live Filtered Benchmark")
      ),
      div(
        class = "card-body p-0",
        div(class = "table-responsive", uiOutput(ns("overview_table_ui")))
      )
    )
  )
}

overview_server <- function(id, selected_lang, filtered_data, all_data, selected_country, selected_category) {
  moduleServer(id, function(input, output, session) {
    lang <- reactive({ selected_lang() })
    
    output$header_banner <- renderUI({
      cntry <- selected_country()
      catg <- selected_category()
      
      subtitle_text <- if (cntry == "All" && catg == "All") {
        tr("ov_subtitle", lang())
      } else {
        paste0("Active Filter: ", ifelse(cntry == "All", "All Countries", cntry), " | ",
               ifelse(catg == "All", "All Categories", catg))
      }
      
      div(
        h2(class = "m-0", style = "font-family: var(--font-heading); color: var(--dark-navy); font-weight: 800;",
           tr("ov_title", lang())),
        p(class = "text-muted m-0 mt-1", style = "font-size: 1rem;", subtitle_text)
      )
    })
    
    output$filter_context_badge <- renderUI({
      cntry <- selected_country()
      catg <- selected_category()
      badge_text <- if (cntry == "All" && catg == "All") "Empirically Validated (All)" else paste(cntry, "|", catg)
      span(class = "badge bg-primary", badge_text)
    })
    
    # Value Boxes Reacting to Filtered Data
    output$value_boxes_ui <- renderUI({
      df <- filtered_data()
      tot_df <- all_data
      
      # Handle Empty Filter State
      if (nrow(df) == 0) {
        return(div(
          class = "alert alert-warning text-center p-4 my-3",
          icon("exclamation-triangle"),
          tags$b(" No records found matching the current filter criteria."),
          p(class = "m-0 mt-1 small text-muted", "Try resetting Country Selection or Facility Category to 'All'.")
        ))
      }
      
      # Counts in selection
      n_mosque <- sum(df$category == "Mosque")
      n_halal  <- sum(df$category == "Halal restaurant")
      n_dest   <- sum(df$category == "Destination")
      
      # All-country baseline totals
      tot_mosque <- sum(tot_df$category == "Mosque")
      tot_halal  <- sum(tot_df$category == "Halal restaurant")
      tot_dest   <- sum(tot_df$category == "Destination")
      
      # Distances for destinations in selection
      dest_sub <- df[df$category == "Destination" & !is.na(df$dist_mosque_km), ]
      tot_dest_sub <- tot_df[tot_df$category == "Destination" & !is.na(tot_df$dist_mosque_km), ]
      
      # Distance metrics to nearest mosque
      if (nrow(dest_sub) > 0) {
        med_dist_m <- median(dest_sub$dist_mosque_km)
        pct_far_1km <- 100 * mean(dest_sub$dist_mosque_km > 1)
        pct_far_2km <- 100 * mean(dest_sub$dist_mosque_km > 2)
      } else {
        med_dist_m <- NA_real_
        pct_far_1km <- NA_real_
        pct_far_2km <- NA_real_
      }
      
      # Baseline distance metrics (All countries)
      tot_med_dist_m <- median(tot_dest_sub$dist_mosque_km)
      tot_pct_far_2km <- 100 * mean(tot_dest_sub$dist_mosque_km > 2)
      
      # Distance metrics to nearest halal restaurant
      dest_sub_r <- df[df$category == "Destination" & !is.na(df$dist_halal_km), ]
      tot_dest_sub_r <- tot_df[tot_df$category == "Destination" & !is.na(tot_df$dist_halal_km), ]
      if (nrow(dest_sub_r) > 0) {
        med_dist_r <- median(dest_sub_r$dist_halal_km)
        pct_far_2km_r <- 100 * mean(dest_sub_r$dist_halal_km > 2)
      } else {
        med_dist_r <- NA_real_
        pct_far_2km_r <- NA_real_
      }
      tot_med_dist_r <- median(tot_dest_sub_r$dist_halal_km)
      
      div(
        class = "row g-3",
        # Box 1: Mosques
        div(
          class = "col-12 col-sm-6 col-xl-3",
          div(
            class = "value-box value-box-mosque h-100",
            div(class = "vb-title", tr("vb_mosques", lang())),
            div(class = "vb-value", format(n_mosque, big.mark = ",")),
            div(class = "vb-subtext",
                sprintf("Selected: %s | All-Country Total: %s (%.1f%%)",
                        format(n_mosque, big.mark = ","),
                        format(tot_mosque, big.mark = ","),
                        100 * n_mosque / tot_mosque))
          )
        ),
        # Box 2: Halal Dining
        div(
          class = "col-12 col-sm-6 col-xl-3",
          div(
            class = "value-box value-box-restaurant h-100",
            div(class = "vb-title", tr("vb_restaurants", lang())),
            div(class = "vb-value", format(n_halal, big.mark = ",")),
            div(class = "vb-subtext",
                sprintf("Selected: %s | All-Country Total: %s (%.1f%%)",
                        format(n_halal, big.mark = ","),
                        format(tot_halal, big.mark = ","),
                        100 * n_halal / tot_halal))
          )
        ),
        # Box 3: Destinations
        div(
          class = "col-12 col-sm-6 col-xl-3",
          div(
            class = "value-box value-box-destination h-100",
            div(class = "vb-title", tr("vb_destinations", lang())),
            div(class = "vb-value", format(n_dest, big.mark = ",")),
            div(class = "vb-subtext",
                sprintf("Selected: %s | All-Country Total: %s (%.1f%%)",
                        format(n_dest, big.mark = ","),
                        format(tot_dest, big.mark = ","),
                        100 * n_dest / tot_dest))
          )
        ),
        # Box 4: Mosque Proximity (Median distance + % > 1km and > 2km)
        div(
          class = "col-12 col-sm-6 col-xl-3",
          div(
            class = "value-box value-box-country h-100",
            div(class = "vb-title", "Nearest Mosque Proximity"),
            div(class = "vb-value", if (!is.na(med_dist_m)) sprintf("%.1f km", med_dist_m) else "N/A"),
            div(class = "vb-subtext",
                if (!is.na(med_dist_m)) {
                  sprintf(">1km: %.1f%% | >2km: %.1f%% (All: %.1f km, %.1f%%)",
                          pct_far_1km, pct_far_2km, tot_med_dist_m, tot_pct_far_2km)
                } else {
                  "No destination records in current selection"
                })
          )
        )
      )
    })
    
    output$key_findings_title_ui <- renderUI({
      cntry <- selected_country()
      h5(class = "m-0", paste0(tr("key_findings_title", lang()), if (cntry != "All") paste0(" (", cntry, ")") else ""))
    })
    
    # Key Findings Reacting Dynamically to Selection
    output$key_findings_content <- renderUI({
      df <- filtered_data()
      tot_df <- all_data
      cntry <- selected_country()
      catg <- selected_category()
      l <- lang()
      
      if (nrow(df) == 0) {
        return(div(class = "text-muted", "No findings available for empty selection."))
      }
      
      # Check if "All" countries selected
      if (cntry == "All") {
        tagList(
          div(
            class = "d-flex gap-3 mb-3 pb-3 border-bottom",
            div(span(class = "badge rounded-pill bg-danger px-2 py-1", "Japan")),
            div(tags$b(tr("kf_japan", l)))
          ),
          div(
            class = "d-flex gap-3 mb-3 pb-3 border-bottom",
            div(span(class = "badge rounded-pill bg-primary px-2 py-1", "Co-location")),
            div(tags$b(tr("kf_colocation", l)))
          ),
          div(
            class = "d-flex gap-3 mb-3 pb-3 border-bottom",
            div(span(class = "badge rounded-pill bg-success px-2 py-1", "Korea")),
            div(tags$b(tr("kf_korea", l)))
          ),
          div(
            class = "d-flex gap-3",
            div(span(class = "badge rounded-pill bg-info px-2 py-1 text-dark", "Thailand")),
            div(tags$b(tr("kf_thailand", l)))
          )
        )
      } else {
        # Compute specific empirical findings for the selected country
        d_cntry <- tot_df[tot_df$country == cntry, ]
        d_dest <- d_cntry[d_cntry$category == "Destination", ]
        d_mosque <- d_cntry[d_cntry$category == "Mosque", ]
        d_rest <- d_cntry[d_cntry$category == "Halal restaurant", ]
        
        med_m <- if (nrow(d_dest) > 0) median(d_dest$dist_mosque_km, na.rm = TRUE) else NA
        pct_2km_m <- if (nrow(d_dest) > 0) mean(d_dest$dist_mosque_km > 2, na.rm = TRUE) * 100 else NA
        med_r <- if (nrow(d_dest) > 0) median(d_dest$dist_halal_km, na.rm = TRUE) else NA
        pct_2km_r <- if (nrow(d_dest) > 0) mean(d_dest$dist_halal_km > 2, na.rm = TRUE) * 100 else NA
        
        ratio_100 <- if (nrow(d_dest) > 0) 100 * (nrow(d_mosque) + nrow(d_rest)) / nrow(d_dest) else NA
        n_cert <- sum(grepl("Certified|KMF", d_rest$halal_status, ignore.case = TRUE))
        pct_cert <- if (nrow(d_rest) > 0) 100 * n_cert / nrow(d_rest) else 0
        
        tagList(
          div(
            class = "d-flex gap-3 mb-3 pb-3 border-bottom",
            div(span(class = "badge rounded-pill bg-primary px-2 py-1", "Prayer Access")),
            div(
              tags$b(sprintf(
                "Median distance from destinations to nearest mosque in %s is %.1f km; %.1f%% of attractions have no prayer space within 2 km walking radius.",
                cntry, med_m, pct_2km_m
              ))
            )
          ),
          div(
            class = "d-flex gap-3 mb-3 pb-3 border-bottom",
            div(span(class = "badge rounded-pill bg-success px-2 py-1", "Halal Dining")),
            div(
              tags$b(sprintf(
                "Median distance to verified halal food is %.1f km (%.1f%% of destinations exceed 2 km). %s hosts %d dining options serving %d destinations.",
                med_r, pct_2km_r, cntry, nrow(d_rest), nrow(d_dest)
              ))
            )
          ),
          div(
            class = "d-flex gap-3 mb-3 pb-3 border-bottom",
            div(span(class = "badge rounded-pill bg-warning text-dark px-2 py-1", "Verification")),
            div(
              tags$b(if (cntry == "South Korea") {
                sprintf("Certification Deficit: Only %.1f%% (%d of %d) of listed restaurants hold official KMF certification, while 88%% are merely unverified pork/beef-free.", pct_cert, n_cert, nrow(d_rest))
              } else if (cntry == "Japan") {
                sprintf("Certification Breakdown: %d of %d (%.1f%%) listed restaurants hold halal certification, while %d are Muslim-Friendly.", n_cert, nrow(d_rest), pct_cert, nrow(d_rest) - n_cert)
              } else if (cntry == "France") {
                "Open Data Verification Deficit: 100% of halal dining venues in open directory records are labeled as 'halal_claimed' without external third-party audit tags."
              } else {
                sprintf("Guide Representation: %d venues listed in public halal guides; 20 reported in academic research studies.", nrow(d_rest))
              })
            )
          ),
          div(
            class = "d-flex gap-3",
            div(span(class = "badge rounded-pill bg-info text-dark px-2 py-1", "Spatial Density")),
            div(
              tags$b(sprintf(
                "Infrastructure Density: %s provides %.2f halal facilities (mosques + restaurants) per 100 destinations (All-country baseline: %.2f).",
                cntry, ratio_100, 100 * (1784 + 2359) / 107948
              ))
            )
          )
        )
      }
    })
    
    output$guide_title_ui <- renderUI({
      h5(class = "m-0", tr("how_to_use_title", lang()))
    })
    
    output$guide_content <- renderUI({
      tagList(
        p(class = "text-muted", tr("how_to_use_desc", lang())),
        div(
          class = "list-group list-group-flush",
          div(class = "list-group-item px-0 py-2",
              tags$b("1. Global Filters: "), "Use Country Selection and Facility Category above to filter all metrics, map markers, charts, and audit tables simultaneously."),
          div(class = "list-group-item px-0 py-2",
              tags$b("2. Interactive Map: "), "Inspect clustered point markers and click any location to read full GPS coordinates, halal status, and exact distance to prayer spaces."),
          div(class = "list-group-item px-0 py-2",
              tags$b("3. Econometric Models: "), "Review precomputed OLS and Negative Binomial regressions measuring spatial co-location and facility deprivation."),
          div(class = "list-group-item px-0 py-2",
              tags$b("4. Business Model Canvas: "), "Click the 'Business Model Canvas' button in the navbar to explore the commercialization framework.")
        )
      )
    })
    
    output$table_title_ui <- renderUI({
      cntry <- selected_country()
      h5(class = "m-0", if (cntry == "All") "Comparative Benchmark Summary (All Countries)" else paste0("Empirical Benchmark Summary: ", cntry))
    })
    
    # Comparative Table Filtered by Selection
    output$overview_table_ui <- renderUI({
      df <- filtered_data()
      tot_df <- all_data
      cntry <- selected_country()
      catg <- selected_category()
      
      if (nrow(df) == 0) {
        return(div(class = "p-3 text-muted", "No table data for current filter."))
      }
      
      # Determine countries to show in table
      countries_show <- if (cntry == "All") levels(tot_df$country) else cntry
      
      rows_list <- lapply(countries_show, function(c_name) {
        c_sub <- df[df$country == c_name, ]
        tot_c_sub <- tot_df[tot_df$country == c_name, ]
        
        n_m <- sum(c_sub$category == "Mosque")
        n_r <- sum(c_sub$category == "Halal restaurant")
        n_d <- sum(c_sub$category == "Destination")
        
        tot_d <- sum(tot_c_sub$category == "Destination")
        fac_per_100 <- if (tot_d > 0) round(100 * (n_m + n_r) / tot_d, 2) else NA_real_
        
        # HNGI
        dest_c <- tot_c_sub[tot_c_sub$category == "Destination" & !is.na(tot_c_sub$dist_mosque_km), ]
        pct_2km <- if (nrow(dest_c) > 0) 100 * mean(dest_c$dist_mosque_km > 2) else 50
        density_deficit <- max(0, min(100, 100 - (fac_per_100 * 5)))
        rest_c <- tot_c_sub[tot_c_sub$category == "Halal restaurant", ]
        cert_share <- if (nrow(rest_c) > 0) 100 * sum(grepl("Certified|KMF", rest_c$halal_status, ignore.case = TRUE)) / nrow(rest_c) else 0
        info_gap <- 100 - cert_share
        hngi <- round(0.40 * pct_2km + 0.35 * density_deficit + 0.25 * info_gap, 1)
        gap_level <- if (hngi >= 75) "Critical Gap" else if (hngi >= 50) "Substantial Gap" else if (hngi >= 30) "Moderate Gap" else "Low Gap"
        
        badge_class <- if (gap_level == "Critical Gap") "bg-danger"
                       else if (gap_level == "Substantial Gap") "bg-warning text-dark"
                       else if (gap_level == "Moderate Gap") "bg-info text-dark"
                       else "bg-success"
        
        tags$tr(
          tags$td(tags$b(c_name)),
          tags$td(class = "text-end", format(n_m, big.mark = ",")),
          tags$td(class = "text-end", format(n_r, big.mark = ",")),
          tags$td(class = "text-end", format(n_d, big.mark = ",")),
          tags$td(class = "text-end", if (!is.na(fac_per_100)) sprintf("%.2f", fac_per_100) else "-"),
          tags$td(class = "text-end", tags$b(sprintf("%.1f", hngi))),
          tags$td(class = "text-center", span(class = paste("badge", badge_class), gap_level))
        )
      })
      
      tags$table(
        class = "table table-hover table-striped mb-0",
        tags$thead(
          class = "table-light",
          tags$tr(
            tags$th(tr("dq_col_country", lang())),
            tags$th(class = "text-end", tr("vb_mosques", lang())),
            tags$th(class = "text-end", tr("vb_restaurants", lang())),
            tags$th(class = "text-end", tr("vb_destinations", lang())),
            tags$th(class = "text-end", "Halal per 100 Dest"),
            tags$th(class = "text-end", "HNGI Score"),
            tags$th(class = "text-center", "Gap Status")
          )
        ),
        tags$tbody(rows_list)
      )
    })
  })
}
