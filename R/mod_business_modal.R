# R/mod_business_modal.R
# Business Model Canvas Modal UI & Server Logic

render_bmc_bullets <- function(content_str) {
  if (is.null(content_str) || !nzchar(trimws(content_str))) return(NULL)
  lines <- strsplit(content_str, "\n")[[1]]
  lines <- lines[nzchar(trimws(lines))]
  lapply(lines, function(l) {
    parts <- strsplit(l, ": ", fixed = TRUE)[[1]]
    if (length(parts) >= 2) {
      div(class = "bmc-bullet", tags$b(paste0(parts[1], ": ")), paste(parts[-1], collapse = ": "))
    } else {
      div(class = "bmc-bullet", l)
    }
  })
}

business_model_modal <- function(lang = "en") {
  modalDialog(
    title = div(
      class = "d-flex align-items-center justify-content-between w-100",
      div(
        h4(class = "m-0 text-white", style = "font-family: var(--font-main); font-weight: 700;", tr("bmc_title", lang)),
        p(class = "text-muted small m-0 mt-1", tr("bmc_subtitle", lang))
      )
    ),
    size = "xl",
    easyClose = TRUE,
    fade = TRUE,
    footer = div(
      class = "d-flex justify-content-between align-items-center w-100",
      span(class = "badge bg-light text-dark border", tr("bmc_disclaimer", lang)),
      modalButton(tr("bmc_close_btn", lang))
    ),
    
    div(
      class = "modal-bmc",
      
      # Notice banner linking to empirical findings
      div(
        class = "alert alert-info py-2 px-3 mb-3 border-0",
        style = "background-color: #EBF4FC; color: #1E3A5F; border-left: 4px solid #5798D7 !important;",
        tags$b(tr("bmc_empirical_title", lang)),
        span(tr("bmc_empirical_desc", lang))
      ),
      
      # 5-Column Business Model Canvas Grid
      div(
        class = "bmc-grid",
        
        # 1. Key Partners
        div(
          class = "bmc-box",
          div(class = "bmc-box-header", tr("bmc_partners_title", lang)),
          render_bmc_bullets(tr("bmc_partners_content", lang)),
          span(class = "bmc-evidence-tag", tr("bmc_tag_cert", lang))
        ),
        
        # 2. Key Activities & Resources
        div(
          class = "bmc-box",
          div(class = "bmc-box-header", tr("bmc_activities_title", lang)),
          render_bmc_bullets(tr("bmc_activities_content", lang)),
          tags$hr(style = "margin: 0.5rem 0; border-color: var(--border-light);"),
          div(class = "bmc-box-header", tr("bmc_resources_title", lang)),
          render_bmc_bullets(tr("bmc_resources_content", lang))
        ),
        
        # 3. Value Propositions
        div(
          class = "bmc-box",
          style = "border: 2px solid var(--brand-primary);",
          div(class = "bmc-box-header text-primary", tr("bmc_value_title", lang)),
          render_bmc_bullets(tr("bmc_value_content", lang)),
          span(class = "bmc-evidence-tag", tr("bmc_tag_diff", lang))
        ),
        
        # 4. Customer Relationships & Channels
        div(
          class = "bmc-box",
          div(class = "bmc-box-header", tr("bmc_relationships_title", lang)),
          render_bmc_bullets(tr("bmc_relationships_content", lang)),
          tags$hr(style = "margin: 0.5rem 0; border-color: var(--border-light);"),
          div(class = "bmc-box-header", tr("bmc_channels_title", lang)),
          render_bmc_bullets(tr("bmc_channels_content", lang))
        ),
        
        # 5. Customer Segments
        div(
          class = "bmc-box",
          div(class = "bmc-box-header", tr("bmc_segments_title", lang)),
          render_bmc_bullets(tr("bmc_segments_content", lang)),
          span(class = "bmc-evidence-tag", tr("bmc_tag_platform", lang))
        )
      ),
      
      # Bottom Row: Cost Structure & Revenue Streams
      div(
        class = "row g-3 mt-1",
        div(
          class = "col-md-6",
          div(
            class = "bmc-box h-100",
            div(class = "bmc-box-header", tr("bmc_cost_title", lang)),
            render_bmc_bullets(tr("bmc_cost_content", lang))
          )
        ),
        div(
          class = "col-md-6",
          div(
            class = "bmc-box h-100",
            style = "border: 1px solid var(--brand-secondary);",
            div(class = "bmc-box-header", style = "color: #7B851C; border-bottom-color: #B9C255;", tr("bmc_revenue_title", lang)),
            render_bmc_bullets(tr("bmc_revenue_content", lang))
          )
        )
      )
    )
  )
}
