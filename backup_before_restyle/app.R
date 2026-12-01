# ==============================================================================
# app.R
# Halal Tourism Navigation Intelligence Dashboard
# Production-ready Shiny application for shinyapps.io deployment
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
})

# Source modular R files
source("R/palette.R")
source("R/translations.R")
source("R/mod_overview.R")
source("R/mod_map.R")
source("R/mod_descriptive.R")
source("R/mod_regression.R")
source("R/mod_infogap.R")
source("R/mod_quality.R")
source("R/mod_about.R")
source("R/mod_business_modal.R")

# Load slim precomputed data files (strictly NO remote calls or credentials)
app_all_data   <- readRDS("data/app_all_data.rds")
app_points     <- readRDS("data/app_points.rds")
app_aggregates <- readRDS("data/app_aggregates.rds")
app_models     <- readRDS("data/app_models.rds")
app_quality    <- readRDS("data/app_quality.rds")

# Custom Bootstrap 5 Theme honoring strict palette
custom_theme <- bslib::bs_theme(
  version = 5,
  bg = BRAND_COLORS$bg_page,
  fg = BRAND_COLORS$dark_navy,
  primary = BRAND_COLORS$primary,
  secondary = BRAND_COLORS$secondary,
  "card-bg" = BRAND_COLORS$card_bg,
  "navbar-bg" = "#FFFFFF",
  "font-family-base" = "var(--font-main)",
  "headings-font-family" = "var(--font-heading)"
)

# UI Definition
ui <- bslib::page_navbar(
  id = "main_nav",
  window_title = "Halal Tourism Navigation Intelligence",
  title = div(
    class = "d-flex align-items-center gap-2",
    tags$span(style = "color: #5798D7; font-size: 1.3rem;", icon("compass")),
    tags$span(style = "font-weight: 700; color: #132E4F;", textOutput("nav_app_title", inline = TRUE))
  ),
  theme = custom_theme,
  header = tagList(
    tags$head(
      tags$meta(charset = "utf-8"),
      tags$meta(name = "viewport", content = "width=device-width, initial-scale=1.0"),
      includeCSS("www/custom.css"),
      includeScript("www/i18n.js")
    ),
    # Global Filter Bar
    div(
      class = "container-fluid px-3 pt-2 pb-0",
      div(
        class = "filter-card",
        div(
          class = "row g-3 align-items-center",
          div(
            class = "col-12 col-md-4 col-lg-3",
            div(class = "filter-label", textOutput("filter_label_country", inline = TRUE)),
            selectInput(
              "global_country",
              label = NULL,
              choices = c(
                "All Countries" = "All",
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
            class = "col-12 col-md-4 col-lg-3",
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
            class = "col-12 col-md-4 col-lg-6 d-flex align-items-center justify-content-md-end gap-2 mt-md-4",
            uiOutput("data_badge_ui")
          )
        )
      )
    )
  ),
  
  # Tab Panels
  bslib::nav_panel(
    title = textOutput("tab_title_overview", inline = TRUE),
    value = "overview",
    overview_ui("overview")
  ),
  bslib::nav_panel(
    title = textOutput("tab_title_map", inline = TRUE),
    value = "map",
    map_ui("map")
  ),
  bslib::nav_panel(
    title = textOutput("tab_title_descriptive", inline = TRUE),
    value = "descriptive",
    descriptive_ui("descriptive")
  ),
  bslib::nav_panel(
    title = textOutput("tab_title_regression", inline = TRUE),
    value = "regression",
    regression_ui("regression")
  ),
  bslib::nav_panel(
    title = textOutput("tab_title_infogap", inline = TRUE),
    value = "infogap",
    infogap_ui("infogap")
  ),
  bslib::nav_panel(
    title = textOutput("tab_title_quality", inline = TRUE),
    value = "quality",
    quality_ui("quality")
  ),
  bslib::nav_panel(
    title = textOutput("tab_title_about", inline = TRUE),
    value = "about",
    about_ui("about")
  ),
  
  # Right-side Navbar Items: Business Model Button & Language Selector
  bslib::nav_spacer(),
  bslib::nav_item(
    actionButton(
      "btn_open_bmc",
      label = tagList(icon("chart-line"), textOutput("btn_label_bmc", inline = TRUE)),
      class = "btn-business-model"
    )
  ),
  bslib::nav_item(
    div(
      class = "lang-select-container",
      selectInput(
        "lang_select",
        label = NULL,
        choices = setNames(names(TRANSLATION_LANGUAGES), unname(TRANSLATION_LANGUAGES)),
        selected = "en",
        width = "140px"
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
  })
  
  # ONE shared reactive filtered_data() driven by global filters
  filtered_data <- reactive({
    df <- app_all_data
    
    cntry <- input$global_country
    if (!is.null(cntry) && cntry != "All") {
      df <- df[df$country == cntry, ]
    }
    
    catg <- input$global_category
    if (!is.null(catg) && catg != "All") {
      df <- df[df$category == catg, ]
    }
    
    df
  })
  
  # Translate Navbar and Global Filter Strings
  output$nav_app_title <- renderText({ tr("app_title", curr_lang()) })
  output$tab_title_overview <- renderText({ tr("tab_overview", curr_lang()) })
  output$tab_title_map <- renderText({ tr("tab_map", curr_lang()) })
  output$tab_title_descriptive <- renderText({ tr("tab_descriptive", curr_lang()) })
  output$tab_title_regression <- renderText({ tr("tab_regression", curr_lang()) })
  output$tab_title_infogap <- renderText({ tr("tab_infogap", curr_lang()) })
  output$tab_title_quality <- renderText({ tr("tab_quality", curr_lang()) })
  output$tab_title_about <- renderText({ tr("tab_about", curr_lang()) })
  output$btn_label_bmc <- renderText({ tr("btn_business_model", curr_lang()) })
  output$filter_label_country <- renderText({ tr("filter_country", curr_lang()) })
  output$filter_label_category <- renderText({ tr("filter_category", curr_lang()) })
  
  # Dynamic Data Badge
  output$data_badge_ui <- renderUI({
    df <- filtered_data()
    n_dest <- sum(df$category == "Destination")
    n_mosque <- sum(df$category == "Mosque")
    n_halal <- sum(df$category == "Halal restaurant")
    
    cntry <- input$global_country
    catg <- input$global_category
    
    is_filtered <- (cntry != "All" || catg != "All")
    label_prefix <- if (is_filtered) "Filtered: " else "Data: "
    
    span(
      class = "badge bg-white text-muted border py-2 px-3",
      icon("database"),
      sprintf(" %s%s Sights | %s Mosques | %s Halal Eats",
              label_prefix,
              format(n_dest, big.mark = ","),
              format(n_mosque, big.mark = ","),
              format(n_halal, big.mark = ","))
    )
  })
  
  # Business Model Modal Handler
  observeEvent(input$btn_open_bmc, {
    showModal(business_model_modal(curr_lang()))
  })
  
  # Module Servers - All reading from shared filtered_data() reactive
  overview_server(
    "overview",
    curr_lang,
    filtered_data,
    app_all_data,
    reactive({ input$global_country }),
    reactive({ input$global_category })
  )
  
  map_server(
    "map",
    curr_lang,
    filtered_data,
    reactive({ input$global_country }),
    reactive({ input$global_category })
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
    app_quality
  )
  
  about_server("about", curr_lang)
}

shinyApp(ui = ui, server = server)
