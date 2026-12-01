# ==============================================================================
# app.R
# Halal Tourism Navigation Intelligence Dashboard
# Production-ready Shiny application with Sidebar + Bento UI Architecture
# ==============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(leaflet)
  library(leaflet.extras)
  library(plotly)
  library(DT)
  library(dplyr)
  library(htmltools)
  library(sf)
})

# Source modular R files with strict UTF-8 encoding
source("R/palette.R", encoding = "UTF-8")
source("R/translations.R", encoding = "UTF-8")
source("R/mod_overview.R", encoding = "UTF-8")
source("R/mod_map.R", encoding = "UTF-8")
source("R/mod_descriptive.R", encoding = "UTF-8")
source("R/mod_regression.R", encoding = "UTF-8")
source("R/mod_infogap.R", encoding = "UTF-8")
source("R/mod_quality.R", encoding = "UTF-8")
source("R/mod_about.R", encoding = "UTF-8")
source("R/mod_opportunity.R", encoding = "UTF-8")
source("R/mod_trip_planner.R", encoding = "UTF-8")

# Load slim precomputed data files (strictly NO remote calls or credentials)
app_all_data   <- readRDS("data/app_all_data.rds")
app_aggregates <- readRDS("data/app_aggregates.rds")
app_models     <- readRDS("data/app_models.rds")
app_quality    <- readRDS("data/app_quality.rds")
app_shapes     <- readRDS("data/app_shapes.rds")

# Precompute fast lowercase search index across all 112k records (without slow ifelse)
.nz <- function(x) { x <- as.character(x); x[is.na(x)] <- ""; x }
SEARCH_INDEX <- tolower(paste(
  .nz(app_all_data$name),
  .nz(app_all_data$subtype),
  .nz(app_all_data$province_or_region),
  .nz(app_all_data$halal_status),
  as.character(app_all_data$country),
  as.character(app_all_data$category),
  sep = " | "
))
rm(.nz)

# Custom Bootstrap 5 Theme honoring strict palette
custom_theme <- bslib::bs_theme(
  version = 5,
  bg = "#EDF4FB",
  fg = BRAND_COLORS$dark_navy,
  primary = BRAND_COLORS$primary,
  secondary = BRAND_COLORS$secondary,
  "card-bg" = BRAND_COLORS$card_bg,
  "font-family-base" = "var(--font-main)",
  "headings-font-family" = "var(--font-main)"
)

sidebar_nav_item <- function(tab_val, icon_name, label_output_id, active = FALSE) {
  tags$button(
    type = "button",
    class = paste("sidebar-nav-btn", if (active) "active" else ""),
    `data-tab` = tab_val,
    icon(icon_name),
    tags$span(textOutput(label_output_id, inline = TRUE))
  )
}

# UI Definition
ui <- bslib::page_fluid(
  title = "Halal Tourism Navigation Intelligence",
  theme = custom_theme,
  padding = 0,
  tags$head(
    tags$meta(charset = "utf-8"),
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1.0"),
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = NA),
    tags$link(href = "https://fonts.googleapis.com/css2?family=Poppins:wght@400;500;600;700;800&display=swap", rel = "stylesheet"),
    includeCSS("www/custom.css"),
    includeScript("www/i18n.js")
  ),

  div(class = "sidebar-backdrop"),

  div(
    class = "app-shell",

    # Left Navigation Sidebar (Inspired by clean reference UI)
    tags$aside(
      class = "app-sidebar",
      div(
        # Brand Logo Block
        div(
          class = "sidebar-brand",
          div(class = "sidebar-brand-icon", icon("compass")),
          div(
            div(style = "font-weight: 800; font-size: 0.95rem; line-height: 1.15; color: #1E3A5F;",
                textOutput("sidebar_brand_title", inline = TRUE)),
            div(style = "font-size: 0.72rem; color: #5C7B9C; font-weight: 500;", "Japan • France • Korea • Thailand")
          )
        ),

        # Group 1: Explore & Plan
        div(class = "sidebar-section-label", textOutput("lbl_sidebar_main", inline = TRUE)),
        sidebar_nav_item("overview", "home", "tab_title_overview", active = TRUE),
        sidebar_nav_item("map", "map-marked-alt", "tab_title_map"),
        sidebar_nav_item("opportunity", "briefcase", "tab_title_opportunity"),
        sidebar_nav_item("trip", "route", "tab_title_trip"),

        # Group 2: Analytics
        div(class = "sidebar-section-label mt-2", textOutput("lbl_sidebar_analytics", inline = TRUE)),
        sidebar_nav_item("descriptive", "chart-bar", "tab_title_descriptive"),
        sidebar_nav_item("regression", "chart-line", "tab_title_regression"),
        sidebar_nav_item("infogap", "exclamation-triangle", "tab_title_infogap")
      ),

      # Bottom Utility Group
      div(
        class = "sidebar-footer",
        div(class = "sidebar-section-label", textOutput("lbl_sidebar_system", inline = TRUE)),
        sidebar_nav_item("quality", "shield-alt", "tab_title_quality"),
        sidebar_nav_item("about", "question-circle", "tab_title_about")
      )
    ),

    # Main Content Canvas
    tags$main(
      class = "app-main",

      # Clean Top Header Bar (Title left + Pill Search & Language right)
      div(
        class = "topbar-shell",
        div(
          class = "d-flex align-items-center gap-2",
          tags$button(
            id = "btn_mobile_sidebar",
            type = "button",
            class = "btn btn-light border d-lg-none",
            icon("bars")
          ),
          div(
            h3(class = "m-0", style = "font-weight: 800; color: #1E3A5F; font-size: 1.4rem;",
               textOutput("nav_app_title", inline = TRUE)),
            div(class = "small text-muted", textOutput("topbar_subtitle", inline = TRUE))
          )
        ),
        div(
          class = "d-flex align-items-center gap-2 flex-wrap",
          # Pill-shaped Search Input
          div(
            class = "input-group search-pill-box",
            tags$span(class = "input-group-text text-muted ps-3", icon("search")),
            tags$input(
              id = "global_search",
              type = "text",
              class = "form-control shiny-input-text",
              placeholder = "Search facility, cuisine, city, status...",
              autocomplete = "off",
              style = "font-family: var(--font-main); font-size: 0.88rem;"
            ),
            actionButton(
              "btn_clear_search",
              label = NULL,
              icon = icon("times"),
              class = "btn text-muted pe-3"
            )
          ),
          # Language Selector Pill
          div(
            class = "lang-select-container",
            selectInput(
              "lang_select",
              label = NULL,
              choices = setNames(names(TRANSLATION_LANGUAGES), unname(TRANSLATION_LANGUAGES)),
              selected = "en",
              width = "160px"
            )
          )
        )
      ),

      # Compact Global Filter Strip (Country + Category + Live Metric Badge)
      div(
        class = "filter-strip-card",
        div(
          class = "row g-3 align-items-end",
          div(
            class = "col-12 col-md-6 col-xl-3",
            div(class = "filter-label", textOutput("filter_label_country", inline = TRUE)),
            selectInput(
              "global_country",
              label = NULL,
              choices = c(
                "All Countries (4)" = "All",
                "Japan" = "Japan",
                "France" = "France",
                "South Korea" = "South Korea",
                "Thailand" = "Thailand"
              ),
              selected = "All",
              width = "100%"
            )
          ),
          div(
            class = "col-12 col-md-6 col-xl-3",
            div(class = "filter-label", textOutput("filter_label_category", inline = TRUE)),
            selectInput(
              "global_category",
              label = NULL,
              choices = c(
                "All Categories" = "All",
                "Mosque / Prayer Space" = "Mosque",
                "Halal Restaurant" = "Halal restaurant",
                "Tourism Destination" = "Destination"
              ),
              selected = "All",
              width = "100%"
            )
          ),
          div(
            class = "col-12 col-xl-6 d-flex align-items-center justify-content-xl-end",
            uiOutput("data_badge_ui", container = div, class = "w-100 d-flex justify-content-xl-end")
          )
        )
      ),

      # Live Search Results Panel (shown automatically when typing in Search)
      uiOutput("search_results_panel_ui"),

      # Hidden Tabset driven by Sidebar & Quick Action triggers
      bslib::navset_hidden(
        id = "main_nav",
        selected = "overview",
        bslib::nav_panel(title = "Overview", value = "overview", overview_ui("overview")),
        bslib::nav_panel(title = "Map", value = "map", map_ui("map")),
        bslib::nav_panel(title = "Opportunity", value = "opportunity", opportunity_ui("opportunity")),
        bslib::nav_panel(title = "Trip", value = "trip", trip_planner_ui("trip")),
        bslib::nav_panel(title = "Descriptive", value = "descriptive", descriptive_ui("descriptive")),
        bslib::nav_panel(title = "Regression", value = "regression", regression_ui("regression")),
        bslib::nav_panel(title = "InfoGap", value = "infogap", infogap_ui("infogap")),
        bslib::nav_panel(title = "Quality", value = "quality", quality_ui("quality")),
        bslib::nav_panel(title = "About", value = "about", about_ui("about"))
      )
    )
  )
)

# Server Definition
server <- function(input, output, session) {
  # Reactive current language
  curr_lang <- reactive({
    lang <- input$lang_select
    if (is.null(lang) || !lang %in% names(TRANSLATION_LANGUAGES)) "en" else lang
  })

  # Handle RTL layout switching for Arabic (ar) and Urdu (ur)
  observeEvent(curr_lang(), {
    lang <- curr_lang()
    direction <- if (lang %in% RTL_LANGUAGES) "rtl" else "ltr"
    session$sendCustomMessage("set_direction", direction)
  }, ignoreInit = TRUE)

  # Sidebar navigation click & active sync
  observeEvent(input$sidebar_nav_click, {
    req(input$sidebar_nav_click)
    bslib::nav_select("main_nav", input$sidebar_nav_click, session = session)
  })
  observeEvent(input$main_nav, {
    req(input$main_nav)
    session$sendCustomMessage("sync_sidebar_active", input$main_nav)
  }, ignoreInit = TRUE)

  # Debounced search query for fast instant searching
  search_query <- debounce(reactive({ input$global_search %||% "" }), 200)

  # Clear search & goto map button handlers
  observeEvent(input$btn_clear_search, {
    session$sendCustomMessage("clear_search_input", TRUE)
  })
  observeEvent(input$btn_clear_search_panel, {
    session$sendCustomMessage("clear_search_input", TRUE)
  })
  observeEvent(input$btn_search_goto_map, {
    bslib::nav_select("main_nav", "map", session = session)
  })

  # Dynamic Multilingual Filter Dropdowns
  observeEvent(curr_lang(), {
    l <- curr_lang()

    cur_c   <- isolate(input$global_country) %||% "All"
    cur_cat <- isolate(input$global_category) %||% "All"

    country_choices <- c("All", "Japan", "France", "South Korea", "Thailand")
    names(country_choices) <- c(
      tr("all_countries", l),
      tr("cntry_japan", l),
      tr("cntry_france", l),
      tr("cntry_korea", l),
      tr("cntry_thailand", l)
    )
    updateSelectInput(session, "global_country", choices = country_choices, selected = cur_c)

    cat_choices <- c("All", "Mosque", "Halal restaurant", "Destination")
    names(cat_choices) <- c(
      tr("all_categories", l),
      tr("cat_mosque", l),
      tr("cat_restaurant", l),
      tr("cat_destination", l)
    )
    updateSelectInput(session, "global_category", choices = cat_choices, selected = cur_cat)

    session$sendCustomMessage("update_search_placeholder", tr("search_placeholder", l))
  }, ignoreInit = TRUE)

  # Shared reactive filtered_data() driven by Country, Category, and Keyword Search
  filtered_data <- reactive({
    keep <- rep(TRUE, nrow(app_all_data))

    cntry <- input$global_country
    if (!is.null(cntry) && cntry != "All") {
      keep <- keep & (app_all_data$country == cntry)
    }

    catg <- input$global_category
    if (!is.null(catg) && catg != "All") {
      keep <- keep & (app_all_data$category == catg)
    }

    q <- trimws(search_query() %||% "")
    if (nzchar(q)) {
      q_low <- tolower(q)
      idx <- which(keep)
      if (length(idx) > 0) {
        matched <- grepl(q_low, SEARCH_INDEX[idx], fixed = TRUE)
        idx <- idx[matched]
      }
      return(app_all_data[idx, , drop = FALSE])
    }

    app_all_data[keep, , drop = FALSE]
  })

  # Translate Sidebar, Header, and Filter Labels
  output$nav_app_title         <- renderText({ tr("app_title", curr_lang()) })
  output$sidebar_brand_title   <- renderText({ tr("app_title", curr_lang()) })
  output$topbar_subtitle       <- renderText({ tr("ov_subtitle", curr_lang()) })
  output$lbl_sidebar_main      <- renderText({ tr("ov_sidebar_main", curr_lang()) })
  output$lbl_sidebar_analytics <- renderText({ tr("ov_sidebar_analytics", curr_lang()) })
  output$lbl_sidebar_system    <- renderText({ tr("ov_sidebar_system", curr_lang()) })
  output$tab_title_overview    <- renderText({ tr("tab_overview", curr_lang()) })
  output$tab_title_map         <- renderText({ tr("tab_map", curr_lang()) })
  output$tab_title_opportunity <- renderText({ tr("tab_opportunity", curr_lang()) })
  output$tab_title_trip        <- renderText({ tr("tab_trip", curr_lang()) })
  output$tab_title_descriptive <- renderText({ tr("desc_nav_title", curr_lang()) })
  output$tab_title_regression  <- renderText({ tr("reg_nav_title", curr_lang()) })
  output$tab_title_infogap     <- renderText({ tr("tab_infogap", curr_lang()) })
  output$tab_title_quality     <- renderText({ tr("tab_quality", curr_lang()) })
  output$tab_title_about       <- renderText({ tr("tab_about", curr_lang()) })
  output$filter_label_country  <- renderText({ tr("filter_country", curr_lang()) })
  output$filter_label_category <- renderText({ tr("filter_category", curr_lang()) })

  # Dynamic Data Badge (Fully Multilingual)
  output$data_badge_ui <- renderUI({
    df <- filtered_data()
    n_dest   <- sum(df$category == "Destination")
    n_mosque <- sum(df$category == "Mosque")
    n_halal  <- sum(df$category == "Halal restaurant")

    cntry <- input$global_country
    catg  <- input$global_category
    q     <- search_query() %||% ""
    l     <- curr_lang()

    is_filtered <- ((!is.null(cntry) && cntry != "All") ||
                    (!is.null(catg) && catg != "All") ||
                    nzchar(trimws(q)))
    label_prefix <- if (is_filtered) tr("badge_filtered", l) else tr("badge_data", l)

    span(
      class = "badge border py-2 px-3 rounded-pill data-metric-badge",
      style = "background-color: #F4F9FD; color: #1E3A5F; border-color: #D0E2F2 !important; font-size: 0.82rem;",
      icon("database"),
      sprintf(" %s %s %s | %s %s | %s %s",
              label_prefix,
              format(n_dest, big.mark = ","), tr("badge_sights", l),
              format(n_mosque, big.mark = ","), tr("badge_mosques", l),
              format(n_halal, big.mark = ","), tr("badge_halal_eats", l))
    )
  })

  # Live Search Results Panel
  output$search_results_panel_ui <- renderUI({
    q <- trimws(search_query() %||% "")
    if (!nzchar(q)) return(NULL)
    l  <- curr_lang()
    df <- filtered_data()
    n_tot <- nrow(df)

    div(
      class = "search-results-card",
      div(
        class = "card-header d-flex justify-content-between align-items-center flex-wrap gap-2 py-2 px-3",
        div(
          class = "d-flex align-items-center gap-2 flex-wrap",
          icon("search"),
          tags$b(sprintf("%s \"%s\"", tr("search_results_title", l), q)),
          span(class = "badge bg-white text-dark",
               sprintf("%s %s | %s %s | %s %s",
                       format(sum(df$category == "Destination"), big.mark = ","), tr("badge_sights", l),
                       format(sum(df$category == "Mosque"), big.mark = ","), tr("badge_mosques", l),
                       format(sum(df$category == "Halal restaurant"), big.mark = ","), tr("badge_halal_eats", l)))
        ),
        div(
          class = "d-flex align-items-center gap-2",
          if (n_tot > 0) actionButton("btn_search_goto_map", tagList(icon("map-marked-alt"), " ", tr("search_goto_map", l)),
                                      class = "btn btn-sm btn-light fw-bold"),
          actionButton("btn_clear_search_panel", tagList(icon("times"), " ", tr("search_clear_btn", l)),
                       class = "btn btn-sm btn-outline-light")
        )
      ),
      div(
        class = "card-body p-2",
        if (n_tot == 0) {
          div(class = "alert alert-warning m-2 text-center",
              icon("exclamation-circle"), " ", tr("search_empty_results", l), " ",
              tags$small(class = "text-muted", tr("empty_filter_tip", l)))
        } else {
          tagList(
            if (n_tot > 500) div(class = "small text-muted px-2 mb-1",
                                 sprintf(tr("search_showing_top", l), "500", format(n_tot, big.mark = ","))),
            DT::dataTableOutput("search_results_dt")
          )
        }
      )
    )
  })

  output$search_results_dt <- DT::renderDataTable({
    q <- trimws(search_query() %||% "")
    req(nzchar(q))
    df <- filtered_data()
    l  <- curr_lang()
    if (nrow(df) == 0) return(NULL)

    q_low <- tolower(q)
    starts_hit <- startsWith(tolower(df$name), q_low)
    cat_rank <- match(df$category, c("Mosque", "Halal restaurant", "Destination"))
    df <- df[order(!starts_hit, cat_rank, df$name), ]
    if (nrow(df) > 500) df <- df[seq_len(500), ]

    cat_badge <- ifelse(
      df$category == "Mosque",
      paste0("<span class='badge badge-palette-olive'>", tr("cat_mosque", l), "</span>"),
      ifelse(
        df$category == "Halal restaurant",
        paste0("<span class='badge badge-palette-blue'>", tr("cat_restaurant", l), "</span>"),
        paste0("<span class='badge badge-palette-navy'>", tr("cat_destination", l), "</span>")
      )
    )

    disp <- data.frame(
      Name     = htmltools::htmlEscape(df$name),
      Category = cat_badge,
      Country  = tr_country(df$country, l),
      Region   = ifelse(is.na(df$province_or_region) | !nzchar(df$province_or_region), "-", htmltools::htmlEscape(df$province_or_region)),
      Subtype  = ifelse(is.na(df$subtype) | !nzchar(df$subtype), "-", htmltools::htmlEscape(df$subtype)),
      Status   = tr_status(df$halal_status, l, df$category),
      MosqueKm = ifelse(is.na(df$dist_mosque_km), "-", sprintf("%.2f km", df$dist_mosque_km)),
      Maps     = sprintf(
        "<a href='%s' target='_blank' rel='noopener' class='btn-gmaps'>&#128205; %s</a>",
        gmaps_place_url(df$latitude, df$longitude, df$name),
        tr("map_gmaps_open", l)
      ),
      stringsAsFactors = FALSE
    )

    colnames(disp) <- c(
      tr("rec_col_name", l),
      tr("rec_col_category", l),
      tr("rec_col_country", l),
      tr("rec_col_region", l),
      tr("rec_col_subtype", l),
      tr("rec_col_status", l),
      tr("search_col_mosque_km", l),
      tr("search_col_gmaps", l)
    )

    DT::datatable(
      disp,
      escape = FALSE,
      rownames = FALSE,
      class = "table table-hover table-sm mb-0",
      options = list(
        pageLength = 5,
        lengthMenu = c(5, 10, 25),
        dom = "tp",
        ordering = FALSE
      )
    )
  })

  # Module Servers
  overview_server(
    "overview",
    curr_lang,
    filtered_data,
    app_all_data,
    reactive({ input$global_country }),
    reactive({ input$global_category }),
    app_aggregates,
    search_query = search_query,
    parent_session = session
  )

  map_server(
    "map",
    curr_lang,
    filtered_data,
    reactive({ input$global_country }),
    reactive({ input$global_category }),
    app_shapes,
    search_query = search_query,
    active_tab = reactive({ input$main_nav }),
    all_data = app_all_data
  )

  opportunity_server(
    "opportunity",
    curr_lang,
    reactive({ input$global_country }),
    app_shapes,
    app_all_data,
    active_tab = reactive({ input$main_nav })
  )

  trip_planner_server(
    "trip",
    curr_lang,
    reactive({ input$global_country }),
    app_all_data,
    active_tab = reactive({ input$main_nav })
  )

  descriptive_server(
    "descriptive",
    curr_lang,
    filtered_data,
    app_all_data,
    reactive({ input$global_country }),
    reactive({ input$global_category }),
    app_aggregates
  )

  regression_server(
    "regression",
    curr_lang,
    filtered_data,
    reactive({ input$global_country }),
    reactive({ input$global_category }),
    app_models
  )

  infogap_server(
    "infogap",
    curr_lang,
    filtered_data,
    app_all_data,
    reactive({ input$global_country }),
    reactive({ input$global_category }),
    app_aggregates
  )

  quality_server(
    "quality",
    curr_lang,
    filtered_data,
    reactive({ input$global_country }),
    reactive({ input$global_category }),
    app_quality,
    app_shapes
  )

  about_server("about", curr_lang)
}

shinyApp(ui = ui, server = server)
