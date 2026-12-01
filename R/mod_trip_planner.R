# R/mod_trip_planner.R
# Feature 2 (Replaces BMC): Trip Planner (B2C / Muslim Traveler Proximity Navigator)
# Traveler selects a destination -> dashboard computes and displays the nearest
# mosques and halal restaurants with exact Haversine distances and Google Maps routes.

trip_planner_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class = "mb-3", uiOutput(ns("trip_header"))),

    # Distinct B2C Traveler Banner
    div(
      class = "d-flex align-items-center gap-2 mb-3 flex-wrap",
      span(
        class = "badge",
        style = "background: linear-gradient(135deg, #7B851C, #B9C255); color: white; font-size: 0.85rem; padding: 7px 14px; border-radius: 20px; box-shadow: 0 2px 8px rgba(123,133,28,0.25);",
        icon("route"), " ", textOutput(ns("trip_badge_type_txt"), inline = TRUE)
      ),
      span(
        class = "badge bg-white text-muted border py-2 px-3",
        style = "font-size: 0.82rem;",
        textOutput(ns("trip_badge_note_txt"), inline = TRUE)
      )
    ),

    # Destination Selector Card
    div(
      class = "filter-card mb-3",
      div(
        class = "row g-3 align-items-end",
        div(
          class = "col-12 col-md-3",
          div(class = "filter-label", textOutput(ns("lbl_trip_country"), inline = TRUE)),
          selectInput(
            ns("trip_country"),
            label = NULL,
            choices = c("Japan" = "Japan", "France" = "France", "South Korea" = "South Korea", "Thailand" = "Thailand"),
            selected = "Japan",
            width = "100%"
          )
        ),
        div(
          class = "col-12 col-md-3",
          div(class = "filter-label", textOutput(ns("lbl_trip_region"), inline = TRUE)),
          selectInput(
            ns("trip_region"),
            label = NULL,
            choices = c("All" = "All"),
            selected = "All",
            width = "100%"
          )
        ),
        div(
          class = "col-12 col-md-4",
          div(class = "filter-label", textOutput(ns("lbl_trip_dest"), inline = TRUE)),
          selectizeInput(
            ns("trip_dest"),
            label = NULL,
            choices = NULL,
            options = list(placeholder = "Type destination name to search...", maxOptions = 50),
            width = "100%"
          )
        ),
        div(
          class = "col-12 col-md-2",
          div(class = "filter-label", textOutput(ns("lbl_trip_max"), inline = TRUE)),
          selectInput(
            ns("trip_max_n"),
            label = NULL,
            choices = c("5" = 5, "10" = 10, "15" = 15, "20" = 20),
            selected = 10,
            width = "100%"
          )
        )
      ),
      div(
        class = "d-flex justify-content-between align-items-center flex-wrap gap-2 mt-3 pt-2 border-top",
        uiOutput(ns("quick_picks_ui")),
        checkboxInput(ns("trip_cert_only"), label = textOutput(ns("lbl_trip_cert"), inline = TRUE), value = FALSE)
      )
    ),

    # Selected Destination Card
    uiOutput(ns("selected_dest_card_ui")),

    # Interactive Proximity Map (Google Maps)
    div(
      class = "card mt-3",
      div(class = "card-header", uiOutput(ns("trip_map_title_ui"))),
      div(
        class = "card-body",
        leaflet::leafletOutput(ns("trip_map"), height = "430px"),
        div(class = "chart-caption mt-2", uiOutput(ns("trip_map_caption_ui")))
      )
    ),

    # Nearest Mosques & Nearest Halal Restaurants Side-by-Side
    div(
      class = "row g-4 mt-1",
      div(
        class = "col-lg-6",
        div(
          class = "card h-100",
          div(class = "card-header d-flex justify-content-between align-items-center",
              uiOutput(ns("trip_mosques_title_ui")),
              span(class = "badge badge-palette-olive", icon("mosque"))
          ),
          div(
            class = "card-body p-2",
            DT::dataTableOutput(ns("trip_mosques_dt"))
          )
        )
      ),
      div(
        class = "col-lg-6",
        div(
          class = "card h-100",
          div(class = "card-header d-flex justify-content-between align-items-center",
              uiOutput(ns("trip_restaurants_title_ui")),
              span(class = "badge badge-palette-blue", icon("utensils"))
          ),
          div(
            class = "card-body p-2",
            DT::dataTableOutput(ns("trip_restaurants_dt"))
          )
        )
      )
    )
  )
}

trip_planner_server <- function(id, selected_lang, selected_country, all_data, active_tab = reactiveVal("trip")) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    lang <- reactive({ selected_lang() })

    # Pre-split dataset once for instant queries (defer label creation to filtered country)
    dest_df <- all_data[all_data$category == "Destination" & !is.na(all_data$latitude) & !is.na(all_data$longitude), ]
    dest_df$.dest_id <- seq_len(nrow(dest_df))

    make_dest_labels <- function(sub) {
      has_reg <- !is.na(sub$province_or_region) & nzchar(sub$province_or_region)
      has_sub <- !is.na(sub$subtype) & nzchar(sub$subtype)
      out <- sub$name
      out[has_reg] <- paste0(sub$name[has_reg], " \u2014 ", sub$province_or_region[has_reg])
      idx2 <- !has_reg & has_sub
      out[idx2] <- paste0(sub$name[idx2], " (", sub$subtype[idx2], ")")
      out
    }

    mosques_df <- all_data[all_data$category == "Mosque" & !is.na(all_data$latitude) & !is.na(all_data$longitude), ]
    rests_df   <- all_data[all_data$category == "Halal restaurant" & !is.na(all_data$latitude) & !is.na(all_data$longitude), ]

    # Labels & Header
    output$trip_badge_type_txt <- renderText({ tr("trip_badge_type", lang()) })
    output$trip_badge_note_txt <- renderText({ tr("trip_badge_note", lang()) })
    output$lbl_trip_country    <- renderText({ tr("trip_select_country", lang()) })
    output$lbl_trip_region     <- renderText({ tr("trip_select_region", lang()) })
    output$lbl_trip_dest       <- renderText({ tr("trip_select_dest", lang()) })
    output$lbl_trip_max        <- renderText({ tr("trip_max_results", lang()) })
    output$lbl_trip_cert       <- renderText({ tr("trip_cert_only", lang()) })

    output$trip_header <- renderUI({
      l <- lang()
      div(
        h3(class = "m-0", style = "font-family: var(--font-main); color: var(--dark-navy); font-weight: 700;",
           tr("trip_title", l)),
        p(class = "text-muted m-0 mt-1", tr("trip_subtitle", l))
      )
    })

    # Keep Trip Country choices translated
    observeEvent(lang(), {
      l <- lang()
      cur <- isolate(input$trip_country) %||% "Japan"
      c_choices <- c("Japan", "France", "South Korea", "Thailand")
      names(c_choices) <- tr_country(c_choices, l)
      updateSelectInput(session, "trip_country", choices = c_choices, selected = cur)
    }, ignoreInit = TRUE)

    # Sync global country selection if user picks a specific country globally
    observeEvent(selected_country(), {
      gc <- selected_country()
      if (!is.null(gc) && gc != "All" && gc %in% c("Japan", "France", "South Korea", "Thailand")) {
        updateSelectInput(session, "trip_country", selected = gc)
      }
    }, ignoreInit = TRUE)

    # Update Region choices when Country or Language changes
    observeEvent(list(input$trip_country, lang()), {
      cntry <- input$trip_country %||% "Japan"
      l     <- lang()
      sub   <- dest_df[dest_df$country == cntry, ]
      regs  <- sort(unique(sub$province_or_region[!is.na(sub$province_or_region) & nzchar(sub$province_or_region)]))
      reg_choices <- c("All", regs)
      names(reg_choices) <- c(tr("trip_all_regions", l), regs)
      cur_r <- isolate(input$trip_region)
      sel_r <- if (!is.null(cur_r) && cur_r %in% reg_choices) cur_r else "All"
      updateSelectInput(session, "trip_region", choices = reg_choices, selected = sel_r)
    })

    # Filtered destination subset for server-side selectize
    country_region_dests <- reactive({
      cntry <- input$trip_country %||% "Japan"
      reg   <- input$trip_region %||% "All"
      sub   <- dest_df[dest_df$country == cntry, ]
      if (!is.null(reg) && reg != "All") {
        sub <- sub[!is.na(sub$province_or_region) & sub$province_or_region == reg, ]
      }
      sub
    })

    # Populate server-side selectizeInput lazily when Trip Planner tab is active
    observeEvent(list(country_region_dests(), active_tab()), {
      if (!identical(active_tab(), "trip")) return()
      sub <- country_region_dests()
      if (nrow(sub) == 0) {
        updateSelectizeInput(session, "trip_dest", choices = character(0), server = TRUE)
        return()
      }
      # Order nicely: named landmarks first
      choices_df <- data.frame(
        value = as.character(sub$.dest_id),
        label = make_dest_labels(sub),
        stringsAsFactors = FALSE
      )
      default_sel <- choices_df$value[1]
      updateSelectizeInput(
        session, "trip_dest",
        choices = choices_df,
        selected = default_sel,
        options = list(
          valueField = "value",
          labelField = "label",
          searchField = "label",
          placeholder = tr("trip_dest_placeholder", isolate(lang())),
          maxOptions = 60
        ),
        server = TRUE
      )
    })

    # Quick picks per country (top 4 named attractions in that country)
    quick_pick_rows <- reactive({
      cntry <- input$trip_country %||% "Japan"
      sub <- dest_df[dest_df$country == cntry, ]
      if (nrow(sub) == 0) return(sub)
      # Pick well-known named items near reasonable distance or popular keywords
      keywords <- switch(cntry,
        Japan = c("Senso-ji", "Tokyo Tower", "Fushimi Inari", "Osaka Castle"),
        France = c("Tour Eiffel", "Musée du Louvre", "Mont-Saint-Michel", "Notre-Dame"),
        `South Korea` = c("Gyeongbokgung", "Namsan", "Bukchon", "Haeundae"),
        Thailand = c("Khao Yai", "Doi Inthanon", "Erawan", "Ao Phang"),
        character(0)
      )
      picked_ids <- integer(0)
      for (kw in keywords) {
        m <- which(grepl(kw, sub$name, ignore.case = TRUE))[1]
        if (!is.na(m)) picked_ids <- c(picked_ids, sub$.dest_id[m])
      }
      if (length(picked_ids) < 4) {
        extra <- setdiff(sub$.dest_id[seq_len(min(10, nrow(sub)))], picked_ids)
        picked_ids <- c(picked_ids, head(extra, 4 - length(picked_ids)))
      }
      dest_df[match(picked_ids, dest_df$.dest_id), ]
    })

    output$quick_picks_ui <- renderUI({
      qp <- quick_pick_rows()
      l  <- lang()
      if (nrow(qp) == 0) return(NULL)
      div(
        class = "d-flex align-items-center flex-wrap gap-2",
        span(class = "small fw-bold text-muted", icon("star"), " ", tr("trip_quick_picks", l)),
        lapply(seq_len(nrow(qp)), function(i) {
          r <- qp[i, ]
          actionButton(
            ns(paste0("qp_", i)),
            label = r$name,
            class = "quick-pick-btn"
          )
        })
      )
    })

    # Quick-pick button observers
    lapply(1:4, function(idx) {
      observeEvent(input[[paste0("qp_", idx)]], {
        qp <- quick_pick_rows()
        if (nrow(qp) >= idx) {
          r <- qp[idx, ]
          # Ensure it is included in choices & selected
          updateSelectizeInput(
            session, "trip_dest",
            choices = data.frame(value = as.character(r$.dest_id), label = make_dest_labels(r), stringsAsFactors = FALSE),
            selected = as.character(r$.dest_id),
            server = FALSE
          )
        }
      }, ignoreInit = TRUE)
    })

    # Selected destination row
    selected_dest <- reactive({
      id_val <- suppressWarnings(as.integer(input$trip_dest))
      if (is.na(id_val)) return(NULL)
      idx <- which(dest_df$.dest_id == id_val)
      if (length(idx) == 0) return(NULL)
      dest_df[idx[1], , drop = FALSE]
    })

    # Compute nearest Mosques & Halal Restaurants with exact Haversine distances
    nearest_facilities <- reactive({
      dest <- selected_dest()
      if (is.null(dest)) return(NULL)
      n_max <- suppressWarnings(as.integer(input$trip_max_n %||% 10))
      if (is.na(n_max)) n_max <- 10
      cert_only <- isTRUE(input$trip_cert_only)

      # Mosques
      dm <- haversine_km_vec(dest$latitude, dest$longitude, mosques_df$latitude, mosques_df$longitude)
      ord_m <- order(dm)[seq_len(min(n_max, length(dm)))]
      near_m <- mosques_df[ord_m, ]
      near_m$distance_km <- round(dm[ord_m], 2)

      # Halal Restaurants
      r_pool <- if (cert_only) {
        rests_df[grepl("Certified|KMF", rests_df$halal_status, ignore.case = TRUE), ]
      } else {
        rests_df
      }
      if (nrow(r_pool) > 0) {
        dr <- haversine_km_vec(dest$latitude, dest$longitude, r_pool$latitude, r_pool$longitude)
        ord_r <- order(dr)[seq_len(min(n_max, length(dr)))]
        near_r <- r_pool[ord_r, ]
        near_r$distance_km <- round(dr[ord_r], 2)
      } else {
        near_r <- r_pool
        near_r$distance_km <- numeric(0)
      }

      list(dest = dest, mosques = near_m, restaurants = near_r)
    })

    # Selected Destination Card
    output$selected_dest_card_ui <- renderUI({
      res <- nearest_facilities()
      l   <- lang()
      if (is.null(res)) {
        return(div(class = "alert alert-info text-center", tr("trip_empty_dest", l)))
      }
      dest <- res$dest
      m1 <- if (nrow(res$mosques) > 0) sprintf("%.2f km — %s", res$mosques$distance_km[1], res$mosques$name[1]) else "-"
      r1 <- if (nrow(res$restaurants) > 0) sprintf("%.2f km — %s", res$restaurants$distance_km[1], res$restaurants$name[1]) else "-"

      th_warn <- if (dest$country == "Thailand" && !is.na(dest$coord_accuracy) && grepl("perkiraan", dest$coord_accuracy, ignore.case = TRUE)) {
        div(class = "alert alert-warning py-1 px-2 small mt-2 mb-0", icon("info-circle"), " ", tr("trip_thailand_warn", l))
      } else NULL

      div(
        class = "card",
        div(
          class = "card-body",
          div(
            class = "row g-3 align-items-center",
            div(
              class = "col-lg-6",
              div(class = "small text-uppercase fw-bold text-muted", tr("trip_selected_dest_title", l)),
              h4(class = "fw-bold mb-1", htmltools::htmlEscape(dest$name)),
              div(
                class = "d-flex flex-wrap gap-2 mb-2",
                span(class = "badge badge-palette-navy", tr_country(dest$country, l)),
                if (!is.na(dest$province_or_region) && nzchar(dest$province_or_region))
                  span(class = "badge badge-palette-light", dest$province_or_region),
                if (!is.na(dest$subtype) && nzchar(dest$subtype))
                  span(class = "badge badge-palette-blue", dest$subtype)
              ),
              div(class = "small text-muted", sprintf("GPS: %.5f, %.5f (%s)", dest$latitude, dest$longitude, tr_accuracy(dest$coord_accuracy, l))),
              th_warn
            ),
            div(
              class = "col-lg-4",
              div(
                class = "p-2 rounded mb-2",
                style = "background:#F4F9FD; border-left: 4px solid #7B851C;",
                div(class = "small fw-bold text-muted", icon("mosque"), " ", tr("trip_nearest_mosque_dist", l)),
                div(class = "fw-bold", htmltools::htmlEscape(m1))
              ),
              div(
                class = "p-2 rounded",
                style = "background:#F4F9FD; border-left: 4px solid #5798D7;",
                div(class = "small fw-bold text-muted", icon("utensils"), " ", tr("trip_nearest_halal_dist", l)),
                div(class = "fw-bold", htmltools::htmlEscape(r1))
              )
            ),
            div(
              class = "col-lg-2 text-lg-end",
              tags$a(
                href = gmaps_place_url(dest$latitude, dest$longitude, dest$name),
                target = "_blank", rel = "noopener",
                class = "btn btn-primary w-100",
                icon("map-marked-alt"), " ", tr("map_gmaps_open", l)
              )
            )
          )
        )
      )
    })

    output$trip_map_title_ui        <- renderUI({ h5(class = "m-0", tr("trip_map_title", lang())) })
    output$trip_map_caption_ui      <- renderUI({ tr("trip_map_caption", lang()) })
    output$trip_mosques_title_ui    <- renderUI({ h5(class = "m-0", tr("trip_mosques_title", lang())) })
    output$trip_restaurants_title_ui <- renderUI({ h5(class = "m-0", tr("trip_restaurants_title", lang())) })

    # Interactive Trip Proximity Map (Google Maps base)
    output$trip_map <- leaflet::renderLeaflet({
      res <- nearest_facilities()
      l   <- lang()
      m <- leaflet::leaflet() |>
        leaflet::addTiles(
          urlTemplate = "https://mt1.google.com/vt/lyrs=m&x={x}&y={y}&z={z}",
          attribution = "\u00a9 Google Maps",
          group = "Google Maps"
        ) |>
        leaflet::addTiles(
          urlTemplate = "https://mt1.google.com/vt/lyrs=y&x={x}&y={y}&z={z}",
          attribution = "\u00a9 Google Maps",
          group = "Google Hybrid"
        ) |>
        leaflet::addLayersControl(baseGroups = c("Google Maps", "Google Hybrid"))

      if (is.null(res)) return(m)
      dest <- res$dest
      mq   <- res$mosques
      rs   <- res$restaurants

      # Destination marker
      dest_popup <- sprintf(
        "<div class='map-popup-content-wrapper'><div class='map-popup-header destination'>%s</div><div class='map-popup-body'><b>%s</b><br/><a href='%s' target='_blank' rel='noopener' class='btn-gmaps mt-2'>&#128205; %s</a></div></div>",
        htmltools::htmlEscape(dest$name), tr("trip_selected_dest_title", l),
        gmaps_place_url(dest$latitude, dest$longitude, dest$name), tr("map_gmaps_open", l)
      )
      m <- m |> leaflet::addCircleMarkers(
        lng = dest$longitude, lat = dest$latitude,
        radius = 10, color = "#FFFFFF", weight = 2.5, fillColor = "#1E3A5F", fillOpacity = 1,
        label = dest$name, popup = dest_popup
      )

      # Nearest Mosques + line to closest
      if (nrow(mq) > 0) {
        mq_pop <- sprintf(
          "<div class='map-popup-content-wrapper'><div class='map-popup-header mosque'>#%d %s</div><div class='map-popup-body'>%s: <b>%.2f km</b><br/><a href='%s' target='_blank' rel='noopener' class='btn-gmaps mt-2'>&#10148; %s</a></div></div>",
          seq_len(nrow(mq)), htmltools::htmlEscape(mq$name),
          tr("trip_col_dist", l), mq$distance_km,
          gmaps_dir_url(mq$latitude, mq$longitude, dest$latitude, dest$longitude), tr("map_gmaps_dir", l)
        )
        m <- m |>
          leaflet::addPolylines(
            lng = c(dest$longitude, mq$longitude[1]),
            lat = c(dest$latitude, mq$latitude[1]),
            color = "#7B851C", weight = 2.5, dashArray = "6,6", opacity = 0.85
          ) |>
          leaflet::addCircleMarkers(
            data = mq, lng = ~longitude, lat = ~latitude,
            radius = 7, color = "#FFFFFF", weight = 1.5, fillColor = "#7B851C", fillOpacity = 0.9,
            label = ~sprintf("#%d %s (%.2f km)", seq_len(nrow(mq)), name, distance_km),
            popup = mq_pop
          )
      }

      # Nearest Halal Restaurants + line to closest
      if (nrow(rs) > 0) {
        rs_pop <- sprintf(
          "<div class='map-popup-content-wrapper'><div class='map-popup-header restaurant'>#%d %s</div><div class='map-popup-body'>%s: <b>%.2f km</b><br/>%s: %s<br/><a href='%s' target='_blank' rel='noopener' class='btn-gmaps mt-2'>&#10148; %s</a></div></div>",
          seq_len(nrow(rs)), htmltools::htmlEscape(rs$name),
          tr("trip_col_dist", l), rs$distance_km,
          tr("trip_col_status", l), htmltools::htmlEscape(tr_status(rs$halal_status, l, "Halal restaurant")),
          gmaps_dir_url(rs$latitude, rs$longitude, dest$latitude, dest$longitude), tr("map_gmaps_dir", l)
        )
        m <- m |>
          leaflet::addPolylines(
            lng = c(dest$longitude, rs$longitude[1]),
            lat = c(dest$latitude, rs$latitude[1]),
            color = "#5798D7", weight = 2.5, dashArray = "6,6", opacity = 0.85
          ) |>
          leaflet::addCircleMarkers(
            data = rs, lng = ~longitude, lat = ~latitude,
            radius = 7, color = "#FFFFFF", weight = 1.5, fillColor = "#5798D7", fillOpacity = 0.9,
            label = ~sprintf("#%d %s (%.2f km)", seq_len(nrow(rs)), name, distance_km),
            popup = rs_pop
          )
      }

      all_lng <- c(dest$longitude, mq$longitude, rs$longitude)
      all_lat <- c(dest$latitude, mq$latitude, rs$latitude)
      rng_lng <- range(all_lng, na.rm = TRUE)
      rng_lat <- range(all_lat, na.rm = TRUE)
      pad_lng <- max(0.01, diff(rng_lng) * 0.15)
      pad_lat <- max(0.01, diff(rng_lat) * 0.15)

      m |> leaflet::fitBounds(
        lng1 = rng_lng[1] - pad_lng, lat1 = rng_lat[1] - pad_lat,
        lng2 = rng_lng[2] + pad_lng, lat2 = rng_lat[2] + pad_lat
      )
    })

    # Helper for travel time estimate
    fmt_travel_time <- function(dist_km, l) {
      vapply(dist_km, function(d) {
        if (is.na(d)) return("-")
        if (d <= 2.5) {
          mins <- max(1L, as.integer(round(d / 4.5 * 60)))
          sprintf(tr("trip_walk_est", l), mins)
        } else {
          mins <- max(2L, as.integer(round(d / 35 * 60)))
          sprintf(tr("trip_drive_est", l), mins)
        }
      }, character(1))
    }

    # Nearest Mosques Table
    output$trip_mosques_dt <- DT::renderDataTable({
      res <- nearest_facilities()
      l   <- lang()
      if (is.null(res) || nrow(res$mosques) == 0) {
        return(DT::datatable(data.frame(Message = tr("empty_filter_msg", l)), options = list(dom = "t"), rownames = FALSE))
      }
      mq   <- res$mosques
      dest <- res$dest

      disp <- data.frame(
        Rank = seq_len(nrow(mq)),
        Name = htmltools::htmlEscape(mq$name),
        Region = ifelse(is.na(mq$province_or_region) | !nzchar(mq$province_or_region), tr_country(mq$country, l), htmltools::htmlEscape(mq$province_or_region)),
        Dist = sprintf("%.2f km", mq$distance_km),
        Est = fmt_travel_time(mq$distance_km, l),
        Route = sprintf(
          "<a href='%s' target='_blank' rel='noopener' class='btn-gmaps'>&#10148; %s</a>",
          gmaps_dir_url(mq$latitude, mq$longitude, dest$latitude, dest$longitude),
          tr("trip_btn_directions", l)
        ),
        stringsAsFactors = FALSE
      )
      colnames(disp) <- c(
        tr("trip_col_rank", l), tr("trip_col_name", l), tr("trip_col_region", l),
        tr("trip_col_dist", l), tr("trip_col_est_time", l), tr("trip_col_directions", l)
      )
      DT::datatable(disp, escape = FALSE, rownames = FALSE, class = "table table-hover table-sm",
                    options = list(dom = "tp", pageLength = 10, ordering = FALSE))
    })

    # Nearest Halal Restaurants Table
    output$trip_restaurants_dt <- DT::renderDataTable({
      res <- nearest_facilities()
      l   <- lang()
      if (is.null(res) || nrow(res$restaurants) == 0) {
        return(DT::datatable(data.frame(Message = tr("empty_filter_msg", l)), options = list(dom = "t"), rownames = FALSE))
      }
      rs   <- res$restaurants
      dest <- res$dest

      disp <- data.frame(
        Rank = seq_len(nrow(rs)),
        Name = htmltools::htmlEscape(rs$name),
        Cuisine = ifelse(is.na(rs$subtype) | !nzchar(rs$subtype), "-", htmltools::htmlEscape(rs$subtype)),
        Status = tr_status(rs$halal_status, l, "Halal restaurant"),
        Dist = sprintf("%.2f km", rs$distance_km),
        Route = sprintf(
          "<a href='%s' target='_blank' rel='noopener' class='btn-gmaps'>&#10148; %s</a>",
          gmaps_dir_url(rs$latitude, rs$longitude, dest$latitude, dest$longitude),
          tr("trip_btn_directions", l)
        ),
        stringsAsFactors = FALSE
      )
      colnames(disp) <- c(
        tr("trip_col_rank", l), tr("trip_col_name", l), tr("trip_col_cuisine", l),
        tr("trip_col_status", l), tr("trip_col_dist", l), tr("trip_col_directions", l)
      )
      DT::datatable(disp, escape = FALSE, rownames = FALSE, class = "table table-hover table-sm",
                    options = list(dom = "tp", pageLength = 10, ordering = FALSE))
    })
  })
}
