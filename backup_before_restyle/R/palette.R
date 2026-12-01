# R/palette.R
# Strict Brand Color System and Plotly Theme

BRAND_COLORS <- list(
  primary        = "#5798D7", # Core Blue
  secondary      = "#B9C255", # Olive Green
  bg_page        = "#E6F1FA", # Very Light Blue
  card_bg        = "#FFFFFF", # Pure White
  dark_navy      = "#132E4F", # Derived high-contrast navy for typography
  navy_muted     = "#3C5A80", # Secondary text
  border_light   = "#D0E2F2", # Soft card border
  grid_line      = "#DFECF7"  # Chart grid lines
)

# Derived shades for 4 Countries
COUNTRY_COLORS <- c(
  "Japan"       = "#C9683E", # Warm terracotta (harmonized accent)
  "France"      = "#2E68A6", # Deep corporate navy blue
  "South Korea" = "#7F8E24", # Deep olive green
  "Thailand"    = "#4499E0"  # Vibrant sky blue
)

# Derived shades for 3 Categories
CATEGORY_COLORS <- c(
  "Mosque"           = "#8F9930", # Deep Olive Green
  "Halal restaurant" = "#3B7BBF", # Core Ocean Blue
  "Destination"      = "#183B63"  # Deep Midnight Navy
)

# Leaflet Marker Icon Colors
LEAFLET_COLORS <- c(
  "Mosque"           = "#7A8522",
  "Halal restaurant" = "#2D6CA8",
  "Destination"      = "#163456"
)

# Plotly Theme Helper
apply_plotly_theme <- function(p, font_family = "system-ui, -apple-system, 'Segoe UI', Roboto, Arial, sans-serif") {
  p %>%
    plotly::layout(
      font = list(
        family = font_family,
        size = 12,
        color = BRAND_COLORS$dark_navy
      ),
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor = "rgba(0,0,0,0)",
      hoverlabel = list(
        bgcolor = BRAND_COLORS$dark_navy,
        bordercolor = BRAND_COLORS$primary,
        font = list(family = font_family, size = 12, color = "#FFFFFF")
      ),
      xaxis = list(
        gridcolor = BRAND_COLORS$grid_line,
        zerolinecolor = BRAND_COLORS$border_light,
        tickfont = list(size = 11, color = BRAND_COLORS$navy_muted),
        title = list(font = list(size = 13, color = BRAND_COLORS$dark_navy))
      ),
      yaxis = list(
        gridcolor = BRAND_COLORS$grid_line,
        zerolinecolor = BRAND_COLORS$border_light,
        tickfont = list(size = 11, color = BRAND_COLORS$navy_muted),
        title = list(font = list(size = 13, color = BRAND_COLORS$dark_navy))
      ),
      legend = list(
        orientation = "h",
        x = 0.5,
        xanchor = "center",
        y = -0.2,
        font = list(size = 11, color = BRAND_COLORS$dark_navy)
      ),
      margin = list(l = 50, r = 30, t = 50, b = 60)
    ) %>%
    plotly::config(displayModeBar = FALSE, responsive = TRUE)
}
