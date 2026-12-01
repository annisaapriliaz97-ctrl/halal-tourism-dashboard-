# R/mod_about.R
# About & Methodology Tab UI and Server

about_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(
      class = "mb-4",
      uiOutput(ns("about_header"))
    ),
    
    div(
      class = "row g-4",
      # Column 1: Context & Methodology
      div(
        class = "col-lg-6",
        div(
          class = "card h-100",
          div(class = "card-header", uiOutput(ns("title_context"))),
          div(
            class = "card-body",
            uiOutput(ns("text_context")),
            tags$hr(style = "margin: 1rem 0; border-color: var(--border-light);"),
            uiOutput(ns("title_methods")),
            uiOutput(ns("text_methods"))
          )
        )
      ),
      
      # Column 2: HNGI Formula & Design System
      div(
        class = "col-lg-6",
        div(
          class = "card h-100",
          div(class = "card-header", uiOutput(ns("title_hngi"))),
          div(
            class = "card-body",
            div(
              class = "math-equation-box text-start p-3 mb-3",
              tags$b("HNGI Composite Mathematical Formula:"),
              tags$p(style = "margin: 0.5rem 0;",
                     "$$\\text{HNGI} = 0.40 \\cdot \\text{Distance Gap} + 0.35 \\cdot \\text{Density Deficit} + 0.25 \\cdot \\text{Info Gap}$$"),
              tags$ul(
                class = "small m-0 ps-3",
                tags$li(tags$b("Distance Gap (40%): "), "% of destinations lacking a mosque within 2 km walking distance [0 - 100]."),
                tags$li(tags$b("Density Deficit (35%): "), "Deficit in facility supply per 100 attractions: \\(\\max(0, 100 - (\\text{Facilities}/100\\text{Dest}) \\times 5)\\)."),
                tags$li(tags$b("Information Gap (25%): "), "% of halal dining venues lacking official third-party institutional certification [0 - 100].")
              )
            ),
            uiOutput(ns("text_hngi")),
            tags$hr(style = "margin: 1rem 0; border-color: var(--border-light);"),
            uiOutput(ns("title_fonts")),
            uiOutput(ns("text_fonts"))
          )
        )
      )
    )
  )
}

about_server <- function(id, selected_lang) {
  moduleServer(id, function(input, output, session) {
    lang <- reactive({ selected_lang() })
    
    output$about_header <- renderUI({
      div(
        h3(class = "m-0", style = "font-family: var(--font-heading); color: var(--dark-navy); font-weight: 700;",
           tr("about_title", lang())),
        p(class = "text-muted m-0 mt-1", "Empirical data foundations, mathematical definitions, and architectural transparency")
      )
    })
    
    output$title_context <- renderUI({ h5(class = "m-0", tr("about_topic_title", lang())) })
    output$text_context <- renderUI({ p(class = "text-muted", tr("about_topic_text", lang())) })
    
    output$title_methods <- renderUI({ h5(class = "m-0 mt-2", tr("about_methods_title", lang())) })
    output$text_methods <- renderUI({ p(class = "text-muted", tr("about_methods_text", lang())) })
    
    output$title_hngi <- renderUI({ h5(class = "m-0", tr("about_hngi_title", lang())) })
    output$text_hngi <- renderUI({ p(class = "text-muted", tr("about_hngi_text", lang())) })
    
    output$title_fonts <- renderUI({ h5(class = "m-0 mt-2", tr("about_fonts_title", lang())) })
    output$text_fonts <- renderUI({ p(class = "text-muted", tr("about_fonts_text", lang())) })
  })
}
