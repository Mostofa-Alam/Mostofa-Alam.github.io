# =====================================================================
# 00_theme.R — shared colors and ggplot2 theme for every chart on the site
# =====================================================================

pacman::p_load(tidyverse, scales)

# Palette: navy = main series / "above", amber = Pennsylvania / "below",
# chosen to stay distinguishable for the common forms of color blindness.
col_ink   <- "#0F172A"
col_navy  <- "#1E3A8A"
col_blue  <- "#2563EB"
col_sky   <- "#93C5FD"
col_amber <- "#D97706"
col_slate <- "#475569"
col_muted <- "#94A3B8"
col_grid  <- "#E2E8F0"

region_cols <- c("Northeast" = "#D97706", "Midwest" = "#64748B",
                 "South" = "#2563EB", "West" = "#0D9488")

chart_font <- "Avenir Next"

theme_story <- function(base_size = 13) {
  theme_minimal(base_size = base_size, base_family = chart_font) +
    theme(
      plot.title = element_text(face = "bold", color = col_ink, size = rel(1.15),
                                margin = margin(b = 4)),
      plot.subtitle = element_text(color = col_slate, size = rel(0.9), margin = margin(b = 10),
                                   lineheight = 1.15),
      plot.title.position = "plot",
      plot.caption = element_text(color = col_muted, size = rel(0.7), hjust = 0,
                                  margin = margin(t = 10), lineheight = 1.2),
      plot.caption.position = "plot",
      axis.text = element_text(color = col_slate, size = rel(0.8)),
      axis.title = element_text(color = col_slate, size = rel(0.8)),
      panel.grid.major = element_line(color = col_grid, linewidth = 0.4),
      panel.grid.minor = element_blank(),
      legend.position = "top",
      legend.justification = "left",
      legend.title = element_blank(),
      legend.text = element_text(color = col_slate, size = rel(0.8)),
      legend.margin = margin(0, 0, 0, 0),
      strip.text = element_text(face = "bold", color = col_ink, hjust = 0, size = rel(0.85)),
      plot.background = element_rect(fill = "white", color = NA),
      plot.margin = margin(12, 16, 10, 10)
    )
}

pct <- function(x, digits = 1) paste0(formatC(x, format = "f", digits = digits), "%")

src_btos <- "Source: U.S. Census Bureau, Business Trends and Outlook Survey (BTOS)."

# ---------------------------------------------------------------------
# Interactive charts: ggiraph turns any ggplot into an SVG with hover
# tooltips and highlighting, keeping the exact same chart design.
# ---------------------------------------------------------------------
pacman::p_load(ggiraph, htmltools)

tip_css <- paste0(
  "background:#0F172A;color:#F8FAFC;padding:9px 12px;border-radius:9px;",
  "font-family:Inter,'Avenir Next',Helvetica,Arial,sans-serif;font-size:13px;line-height:1.5;",
  "box-shadow:0 12px 32px rgba(15,23,42,0.28);max-width:280px;"
)

# Wrap a ggplot as an interactive widget. The chunk's fig-alt text is kept
# as a screen-reader description.
interactive <- function(p, width = 9, height = 5.5, dim_others = TRUE,
                        alt = knitr::opts_current$get("fig.alt")) {
  w <- girafe(
    ggobj = p, width_svg = width, height_svg = height,
    options = list(
      opts_tooltip(css = tip_css, opacity = 1, offx = 14, offy = 14),
      opts_hover(css = "stroke:#0F172A;stroke-width:1.8px;cursor:pointer;"),
      opts_hover_inv(css = if (dim_others) "opacity:0.3;" else ""),
      opts_selection(type = "none"),
      opts_toolbar(saveaspng = TRUE, position = "topright", hidden = c("selection", "zoom")),
      opts_sizing(rescale = TRUE)
    )
  )
  if (!is.null(alt)) w <- htmlwidgets::prependContent(w, tags$p(class = "visually-hidden", alt))
  w
}

# Tooltip helpers
esc <- function(x) htmltools::htmlEscape(as.character(x))
tip <- function(title, ...) paste0("<b>", esc(title), "</b><br>", paste(..., sep = "<br>"))
