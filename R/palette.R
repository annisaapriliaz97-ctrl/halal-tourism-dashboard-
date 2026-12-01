# R/palette.R
# Strict Brand Color System and Plotly Theme
# Core Palette: #5798D7 (blue), #B9C255 (olive green), #E6F1FA (light blue)
# Text: #1E3A5F (dark navy, text only)

BRAND_COLORS <- list(
  # Core Colors
  primary        = "#5798D7", # Core Blue
  secondary      = "#B9C255", # Olive Green
  bg_page        = "#E6F1FA", # Light Blue Page Background
  card_bg        = "#FFFFFF", # Pure White Card Background
  
  # Text Color (strictly for text only)
  dark_navy      = "#1E3A5F", # Dark navy for primary typography
  navy_muted     = "#355B82", # Medium navy for secondary text (WCAG AAA contrast)
  
  # Lighter / Darker Tints of Core Blue (#5798D7)
  blue_dark      = "#2A68A6", # Darker vibrant blue
  blue_deep      = "#1B4F82", # Deep oceanic blue
  blue_light     = "#89B7E5", # Soft sky blue
  blue_pale      = "#CBE1F6", # Pale ice blue
  
  # Lighter / Darker Tints of Olive Green (#B9C255)
  olive_dark     = "#7B851C", # Darker rich olive
  olive_deep     = "#5F6714", # Deep olive
  olive_light    = "#CAD274", # Bright sunny olive
  olive_pale     = "#EDF1C2", # Pale olive tint
  
  # UI Borders & Grids (tints of #E6F1FA)
  border_light   = "#D0E2F2", # Soft card border
  border_subtle  = "#DEECF7", # Subtle separator
  grid_line      = "#E2EEF8"  # Chart grid lines
)

# Derived tints for 4 Countries (strictly tints of #5798D7 and #B9C255)
COUNTRY_COLORS <- c(
  "Japan"       = "#7B851C", # Darker rich olive tint
  "France"      = "#2A68A6", # Darker oceanic blue tint
  "South Korea" = "#B9C255", # Core olive green
  "Thailand"    = "#5798D7"  # Core vibrant blue
)

# Derived tints for 3 Facility Categories
CATEGORY_COLORS <- c(
  "Mosque"           = "#7B851C", # Darker olive tint
  "Halal restaurant" = "#5798D7", # Core vibrant blue
  "Destination"      = "#2A68A6"  # Darker blue tint
)

# Leaflet Marker Icon Colors
LEAFLET_COLORS <- c(
  "Mosque"           = "#7B851C",
  "Halal restaurant" = "#5798D7",
  "Destination"      = "#2A68A6"
)

# Continuous Color Scale (#E6F1FA -> #5798D7 -> #B9C255)
CONTINUOUS_SCALE <- c("#E6F1FA", "#5798D7", "#B9C255")
CONTINUOUS_SCALE_PLOTLY <- list(
  c(0.0, "#E6F1FA"),
  c(0.5, "#5798D7"),
  c(1.0, "#B9C255")
)

# Plotly Theme Helper applying Poppins and script fallbacks
apply_plotly_theme <- function(p, font_family = "Poppins, 'Noto Naskh Arabic', Tahoma, 'Noto Sans Thai', 'Noto Sans JP', 'Yu Gothic', 'Noto Sans KR', 'Malgun Gothic', 'Noto Sans SC', 'Microsoft YaHei', system-ui, 'Segoe UI', Arial, sans-serif") {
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
        tickfont = list(size = 11, color = BRAND_COLORS$navy_muted, family = font_family),
        title = list(font = list(size = 13, color = BRAND_COLORS$dark_navy, family = font_family))
      ),
      yaxis = list(
        gridcolor = BRAND_COLORS$grid_line,
        zerolinecolor = BRAND_COLORS$border_light,
        tickfont = list(size = 11, color = BRAND_COLORS$navy_muted, family = font_family),
        title = list(font = list(size = 13, color = BRAND_COLORS$dark_navy, family = font_family))
      ),
      legend = list(
        orientation = "h",
        x = 0.5,
        xanchor = "center",
        y = -0.2,
        font = list(size = 11, color = BRAND_COLORS$dark_navy, family = font_family)
      ),
      margin = list(l = 50, r = 30, t = 50, b = 60)
    ) %>%
    plotly::config(displayModeBar = FALSE, responsive = TRUE)
}

# Exact spherical Haversine distance (km) from one point to vectors of coordinates
haversine_km_vec <- function(lat1, lon1, lat2_vec, lon2_vec) {
  r_earth <- 6371.0
  rad <- pi / 180
  dlat <- (lat2_vec - lat1) * rad
  dlon <- (lon2_vec - lon1) * rad
  a <- sin(dlat / 2)^2 + cos(lat1 * rad) * cos(lat2_vec * rad) * sin(dlon / 2)^2
  2 * r_earth * asin(pmin(1, sqrt(pmax(0, a))))
}

# Build Google Maps Search / Place URL (ultra-fast vectorized sprintf)
gmaps_place_url <- function(lat, lon, name = NULL) {
  n <- length(lat)
  if (n == 0) return(character(0))
  if (n <= 10L && !is.null(name)) {
    name_vec <- as.character(name)
    if (length(name_vec) == 1L && n > 1L) name_vec <- rep(name_vec, n)
    q <- vapply(seq_len(n), function(i) {
      nm <- name_vec[i]
      if (!is.na(nm) && nzchar(trimws(nm))) {
        utils::URLencode(paste0(trimws(nm), " ", sprintf("%.6f,%.6f", lat[i], lon[i])), reserved = TRUE)
      } else {
        sprintf("%.6f,%.6f", lat[i], lon[i])
      }
    }, character(1))
    return(paste0("https://www.google.com/maps/search/?api=1&query=", q))
  }
  sprintf("https://www.google.com/maps/search/?api=1&query=%.6f,%.6f", lat, lon)
}

# Build Google Maps Directions URL (vectorized)
gmaps_dir_url <- function(dest_lat, dest_lon, orig_lat = NULL, orig_lon = NULL) {
  if (!is.null(orig_lat) && !is.null(orig_lon)) {
    has_orig <- !is.na(orig_lat) & !is.na(orig_lon)
    ifelse(
      has_orig,
      sprintf("https://www.google.com/maps/dir/?api=1&origin=%.6f,%.6f&destination=%.6f,%.6f",
              orig_lat, orig_lon, dest_lat, dest_lon),
      sprintf("https://www.google.com/maps/dir/?api=1&destination=%.6f,%.6f",
              dest_lat, dest_lon)
    )
  } else {
    sprintf("https://www.google.com/maps/dir/?api=1&destination=%.6f,%.6f",
            dest_lat, dest_lon)
  }
}
