# ==================================================
# AR5302 GROUP PROJECT - FIGURE STYLE RULES  (v2, 11 Nov 2026)
# ==================================================
# v1 by Qinran; v2 by Lin Zhiyi. Changes from v1:
#   - Control is now light brown, so Treatment / Control / Before / After
#     never share a colour in the same chart.
#   - Figures are exported at paper size (full width 6.5 in, half width 3.2 in),
#     so text prints at its real size (about 8-9 pt) without being shrunk.
#   - No titles inside the plot: write the title in the paper's figure caption.
#     Put the data source in the caption too (or in `caption =` if needed).
#
# Usage:
#   source("AR5302_group_theme.R")
#   p <- ggplot(...) + ... + theme_project()
#   save_project_plot(p, "fig3_bus_trend.png")              # full width
#   save_project_plot(p, "fig1_scope.png", size = "half")   # half width
# ==================================================

library(ggplot2)

# 1. COLOUR RULES -----------------------------------------------------
COL_BUS      <- "#287F8C"   # teal
COL_MRT      <- "#5479A5"   # blue
COL_INCREASE <- "#287F8C"   # teal
COL_DECREASE <- "#C75A56"   # red
COL_BEFORE   <- "#9CA3A8"   # grey
COL_AFTER    <- "#287F8C"   # teal
COL_TREAT    <- "#287F8C"   # teal  (TEL4 station areas)
COL_CONTROL  <- "#B59A6A"   # light brown (control areas) - changed in v2
COL_EXCLUDED <- "#E3E6E8"   # light grey band for excluded / anomalous months
COL_TEXT     <- "#233D46"
COL_GRID     <- "#E7EAEC"
COL_BUFFER   <- "#DCECF0"

project_colors <- c(
  "Bus"       = COL_BUS,
  "MRT"       = COL_MRT,
  "Increased" = COL_INCREASE,
  "Decreased" = COL_DECREASE,
  "Before"    = COL_BEFORE,
  "After"     = COL_AFTER,
  "Treatment" = COL_TREAT,
  "Control"   = COL_CONTROL
)

# 2. SHARED GGPLOT THEME ----------------------------------------------
# Sizes are in points at the final printed size (figures are saved at
# paper width, so nothing gets scaled down).
theme_project <- function(base_size = 9) {
  theme_minimal(base_size = base_size, base_family = "sans") +
    theme(
      plot.title    = element_blank(),   # title goes in the figure caption
      plot.subtitle = element_blank(),
      plot.caption  = element_text(size = base_size - 2, colour = "#69777E", hjust = 0),
      axis.title    = element_text(size = base_size, colour = COL_TEXT),
      axis.text     = element_text(size = base_size - 1, colour = "#465860"),
      strip.text    = element_text(size = base_size, face = "bold", colour = COL_TEXT, hjust = 0),
      legend.position = "bottom",
      legend.title  = element_text(size = base_size - 1),
      legend.text   = element_text(size = base_size - 1),
      legend.key.height = unit(0.8, "lines"),
      legend.margin = margin(0, 0, 0, 0),
      panel.grid.major = element_line(colour = COL_GRID, linewidth = 0.3),
      panel.grid.minor = element_blank(),
      plot.background  = element_rect(fill = "white", colour = NA),
      panel.background = element_rect(fill = "white", colour = NA),
      plot.margin = margin(4, 14, 4, 4)
    )
}

# 3. MAP THEME --------------------------------------------------------
theme_project_map <- function(base_size = 9) {
  theme_project(base_size) +
    theme(
      axis.title = element_blank(),
      axis.text  = element_blank(),
      axis.ticks = element_blank(),
      panel.grid = element_blank()
    )
}

# 4. LINE AND POINT RULES (for paper-size figures) ---------------------
LINE_WIDTH     <- 0.7
POINT_SIZE     <- 1.4
MAP_LINE_WIDTH <- 0.3

# 5. COLOUR SCALES ----------------------------------------------------
scale_project_change <- function(...) {
  scale_color_manual(values = c("Increased" = COL_INCREASE, "Decreased" = COL_DECREASE), ...)
}

scale_project_mode <- function(...) {
  scale_color_manual(values = c("Bus" = COL_BUS, "MRT" = COL_MRT), ...)
}

scale_project_group <- function(...) {
  scale_color_manual(values = c("Treatment" = COL_TREAT, "Control" = COL_CONTROL), ...)
}

scale_project_period <- function(...) {
  scale_color_manual(values = c("Before" = COL_BEFORE, "After" = COL_AFTER), ...)
}

# Shade excluded / anomalous months, e.g.
#   + shade_excluded(as.Date(c("2024-01-01")), as.Date(c("2024-01-31")))
shade_excluded <- function(xmin, xmax) {
  annotate("rect", xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf,
           fill = COL_EXCLUDED, alpha = 0.8)
}

# 6. EXPORT RULES -----------------------------------------------------
# size = "full": spans the text width (6.5 in)
# size = "half": two figures side by side (3.2 in each)
save_project_plot <- function(plot, filename, size = c("full", "half"),
                              height = NULL) {
  size  <- match.arg(size)
  width <- if (size == "full") 6.5 else 3.2
  if (is.null(height)) height <- if (size == "full") 3.6 else 2.6
  ggsave(
    filename = filename, plot = plot,
    width = width, height = height, units = "in",
    dpi = 300, bg = "white", limitsize = FALSE
  )
}

# 7. EXAMPLE USAGE ----------------------------------------------------
# source("AR5302_group_theme.R")
#
# p <- ggplot(panel, aes(x = month, y = daily_tap_in, colour = group)) +
#   shade_excluded(as.Date("2024-01-01"), as.Date("2024-01-31")) +
#   geom_vline(xintercept = as.Date("2024-06-23"), linetype = "dashed",
#              colour = COL_TEXT, linewidth = 0.3) +
#   geom_line(linewidth = LINE_WIDTH) +
#   geom_point(size = POINT_SIZE) +
#   scale_project_group(name = NULL) +
#   labs(x = NULL, y = "Average weekday tap-ins") +
#   theme_project()
#
# save_project_plot(p, "fig2_bus_trend.png")
#
# Caption in the paper (not in the plot):
#   "Figure 2. Average weekday bus tap-ins around TEL4 stations and control
#    areas, Jan 2023 - Dec 2024. Grey bands: excluded months.
#    Source: LTA DataMall."
