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
