# R/mod_business_modal.R
# Business Model Canvas Modal UI & Server Logic

business_model_modal <- function(lang = "en") {
  modalDialog(
    title = div(
      class = "d-flex align-items-center justify-content-between w-100",
      div(
        h4(class = "m-0 text-primary", style = "font-family: var(--font-heading); font-weight: 700;", tr("bmc_title", lang)),
        p(class = "text-muted small m-0 mt-1", tr("bmc_subtitle", lang))
      )
    ),
    size = "xl",
    easyClose = TRUE,
    fade = TRUE,
    footer = div(
      class = "d-flex justify-content-between align-items-center w-100",
      span(class = "badge bg-light text-dark border", tr("bmc_disclaimer", lang)),
      modalButton(if (lang == "id") "Tutup" else if (lang == "ar") "إغلاق" else "Close")
    ),
    
    div(
      class = "modal-bmc",
      
      # Notice banner linking to empirical findings
      div(
        class = "alert alert-info py-2 px-3 mb-3 border-0",
        style = "background-color: #EBF4FC; color: #132E4F; border-left: 4px solid #5798D7 !important;",
        tags$b("Empirical Grounding: "),
        span("This proposed business model directly monetizes the empirical gaps quantified in this dashboard: 97% of Japan attractions lack prayer spaces within 2 km, 88% of Korean restaurants lack official certification, and 98% of Thai coordinates rely on provincial centroids.")
      ),
      
      # 5-Column Business Model Canvas Grid
      div(
        class = "bmc-grid",
        
        # 1. Key Partners
        div(
          class = "bmc-box",
          div(class = "bmc-box-header", tr("bmc_partners_title", lang)),
          div(
            class = "bmc-bullet",
            tags$b("Religious Certification Bodies: "), "KMF (Korea), CICOT (Thailand), JHA (Japan), Grand Mosque of Paris."
          ),
          div(
            class = "bmc-bullet",
            tags$b("National Tourism Boards: "), "JNTO, KTO, TAT, Atout France seeking Muslim market insights."
          ),
          div(
            class = "bmc-bullet",
            tags$b("Local Halal Ambassadors: "), "Muslim student associations & verified local food bloggers."
          ),
          span(class = "bmc-evidence-tag", "Addresses Certification Deficit")
        ),
        
        # 2. Key Activities & Resources
        div(
          class = "bmc-box",
          div(class = "bmc-box-header", tr("bmc_activities_title", lang)),
          div(
            class = "bmc-bullet",
            tags$b("Coordinate Ground-Truthing: "), "Resolving coarse provincial centroid ambiguity."
          ),
          div(
            class = "bmc-bullet",
            tags$b("Halal Status Verification: "), "Distinguishing official certification vs pork-free claims."
          ),
          div(
            class = "bmc-bullet",
            tags$b("Spatial Routing Engine: "), "Multi-stop itinerary optimization combining prayer and dining."
          ),
          tags$hr(style = "margin: 0.5rem 0; border-color: var(--border-light);"),
          div(class = "bmc-box-header", tr("bmc_resources_title", lang)),
          div(class = "bmc-bullet", tags$b("Proprietary DB: "), "Validated multi-country spatial dataset."),
          div(class = "bmc-bullet", tags$b("Algorithms: "), "HNGI spatial scoring & offline vector maps.")
        ),
        
        # 3. Value Propositions
        div(
          class = "bmc-box",
          style = "border: 2px solid var(--brand-primary);",
          div(class = "bmc-box-header text-primary", tr("bmc_value_title", lang)),
          div(
            class = "bmc-bullet",
            tags$b("Verified GPS Halal Navigation: "), "Centimeter-accurate routing eliminating Thailand's 98% coordinate gap."
          ),
          div(
            class = "bmc-bullet",
            tags$b("Certification Integrity Badge: "), "Transparent auditing clarifying Korea's 88% unverified pork-free claim."
          ),
          div(
            class = "bmc-bullet",
            tags$b("Prayer-Synchronized Itineraries: "), "Automated routing solving Japan's 48.7 km median mosque gap."
          ),
          div(
            class = "bmc-bullet",
            tags$b("B2B Tourism Analytics: "), "Spatial deprivation intelligence for municipal planning."
          ),
          span(class = "bmc-evidence-tag", "Core Market Differentiator")
        ),
        
        # 4. Customer Relationships & Channels
        div(
          class = "bmc-box",
          div(class = "bmc-box-header", tr("bmc_relationships_title", lang)),
          div(
            class = "bmc-bullet",
            tags$b("Community Verification: "), "Photo-backed user check-ins & prayer room reviews."
          ),
          div(
            class = "bmc-bullet",
            tags$b("Enterprise Advisory: "), "Dedicated consulting for destination marketing organizations."
          ),
          tags$hr(style = "margin: 0.5rem 0; border-color: var(--border-light);"),
          div(class = "bmc-box-header", tr("bmc_channels_title", lang)),
          div(class = "bmc-bullet", tags$b("Mobile App: "), "iOS & Android app with full offline navigation."),
          div(class = "bmc-bullet", tags$b("B2B Travel API: "), "White-label feeds for tour operators."),
          div(class = "bmc-bullet", tags$b("Airport Welcome Hubs: "), "eSIM & tourist information desk partnerships.")
        ),
        
        # 5. Customer Segments
        div(
          class = "bmc-box",
          div(class = "bmc-box-header", tr("bmc_segments_title", lang)),
          div(
            class = "bmc-bullet",
            tags$b("Independent Muslim FIT Travelers: "), "High-spending tourists needing reliable prayer & dining navigation."
          ),
          div(
            class = "bmc-bullet",
            tags$b("Inbound Tour Agencies: "), "Operators requiring compliant, verified group itineraries."
          ),
          div(
            class = "bmc-bullet",
            tags$b("National Tourism Boards: "), "JNTO, KTO, TAT seeking data to attract lucrative Muslim segments."
          ),
          div(
            class = "bmc-bullet",
            tags$b("F&B & Hospitality Owners: "), "Restaurants seeking high-visibility Muslim patron acquisition."
          ),
          span(class = "bmc-evidence-tag", "Multi-Sided Platform")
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
            div(class = "bmc-bullet", tags$b("Spatial Servers & CDN: "), "Hosting high-speed KD-tree routing APIs & offline vector map tiles ($3,500/mo)."),
            div(class = "bmc-bullet", tags$b("On-the-Ground Auditing: "), "Field verifier stipends and certification body inspection fees ($5,000/mo)."),
            div(class = "bmc-bullet", tags$b("Software Engineering: "), "Mobile development, QA testing, and multilingual NLP maintenance ($9,000/mo)."),
            div(class = "bmc-bullet", tags$b("Marketing & Partnerships: "), "Airport kiosk activations and travel agency onboarding ($4,000/mo).")
          )
        ),
        div(
          class = "col-md-6",
          div(
            class = "bmc-box h-100",
            style = "border: 1px solid var(--brand-secondary);",
            div(class = "bmc-box-header text-success", tr("bmc_revenue_title", lang)),
            div(class = "bmc-bullet", tags$b("B2C Premium Subscriptions ($4.99/mo): "), "Offline map downloads, multi-stop route planner, and live adhan prayer alerts."),
            div(class = "bmc-bullet", tags$b("B2B Restaurant Verification ($29 - $59/mo): "), "Audited digital badge, menu verification, and featured search placement."),
            div(class = "bmc-bullet", tags$b("Tourism Board Intelligence ($25k - $60k/yr): "), "Spatial Halal Navigation Gap Index reports and tourist footfall analytics."),
            div(class = "bmc-bullet", tags$b("Tour Operator Affiliate Commissions: "), "8% - 12% revenue share on verified halal group tour bookings.")
          )
        )
      )
    )
  )
}
