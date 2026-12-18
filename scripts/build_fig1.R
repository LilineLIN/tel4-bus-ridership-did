# Figure 1 for the AR5302 group paper: TEL4 study area (a) + 800 m land-use mix (b).
# Run: Rscript scripts/build_fig1.R
#
# Draft caption (English):
#   Figure 1. Study area and planned land use around the seven TEL4 stations
#   (TE23 Tanjong Rhu to TE29 Bayshore) opened on 23 June 2024. (a) Station
#   outlines with 800 m buffers (solid; main analysis) and 400 m buffers (dashed;
#   sensitivity analysis), and the 122 bus stops within 800 m of a station.
#   (b) Share of each 800 m buffer by planned land use; the denominator is the
#   full buffer, so area without a zoning polygon (all sea, checked against subzone land boundaries) is shown separately;
#   "Water body" is zoned inland water such as the Kallang Basin.
#   Land use is URA Master Plan 2025, which postdates the opening and is shown
#   as context only. Sources: LTA DataMall, URA, data.gov.sg.
#
# Inputs : data/derived/tel4_study_area.gpkg, tel4_landuse_by_station_radius.csv,
#          landuse_display_groups.csv, tel4_zoning_coverage_audit.csv,
#          bus_stop_tel4_assignment.csv
# Outputs: output/figures/fig1_study_area_landuse.png (300 dpi) and .pdf

suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
  library(ggplot2)
  library(readr)
  library(patchwork)
})

argument <- grep("^--file=", commandArgs(), value = TRUE)
root <- dirname(dirname(normalizePath(sub("^--file=", "", argument))))
source(file.path(root, "R", "theme_project.R"))
derived <- file.path(root, "data", "derived")
output  <- file.path(root, "output", "figures")
dir.create(output, recursive = TRUE, showWarnings = FALSE)
gpkg    <- file.path(derived, "tel4_study_area.gpkg")
epsg    <- 3414L

# Data -----------------------------------------------------------------
stations <- st_read(gpkg, layer = "tel4_station_outlines", quiet = TRUE)
centres  <- st_read(gpkg, layer = "tel4_station_centres", quiet = TRUE)
buffers  <- st_read(gpkg, layer = "station_buffers_400_800m", quiet = TRUE) %>%
  mutate(radius_label = paste0(radius_m, " m"))
context  <- st_read(gpkg, layer = "subzones_context", quiet = TRUE)
stops <- read_csv(file.path(derived, "bus_stop_tel4_assignment.csv"), show_col_types = FALSE) %>%
  filter(within_800) %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326) %>% st_transform(epsg)
stopifnot(nrow(centres) == 7L, nrow(stops) == 122L)

# Map extent: hug the 800 m corridor, with a little room for labels.
bb <- st_bbox(filter(buffers, radius_m == 800L))
pad_x <- 120; pad_y <- 520
xlim <- c(bb[["xmin"]] - pad_x, bb[["xmax"]] + pad_x)
ylim <- c(bb[["ymin"]] - pad_y, bb[["ymax"]] + pad_y)

xy <- st_coordinates(centres)
labels <- st_drop_geometry(centres) %>%
  mutate(x = xy[, 1], y = xy[, 2],
         # NW of the corridor is empty land, SE is sea: most labels go above
         side = c(1, -1, 1, -1, 1, -1, -1),
         label_y = y + side * 1020,
         label = paste(station_code, station_name))

scale_x <- xlim[1] + 250
scale_y <- ylim[1] + 220
north_x <- xlim[2] - 260
north_y <- ylim[2] - 900

COL_LAND  <- "#F6F4EF"
COL_SEA   <- "#E8EFF1"
COL_RING  <- "#45777F"
COL_STOP  <- "#C75A56"   # red dots stand out against the teal buffers

map <- ggplot() +
  geom_sf(data = context, fill = COL_LAND, colour = "#DADDD9", linewidth = 0.2) +
  geom_sf(data = filter(buffers, radius_m == 800L), fill = COL_TREAT, alpha = 0.10, colour = NA) +
  geom_sf(data = buffers, aes(linetype = radius_label), fill = NA,
          colour = COL_RING, linewidth = 0.35) +
  geom_sf(data = stations, fill = "#244D59", colour = NA) +
  geom_sf(data = stops, aes(shape = "Bus stop (n = 122)"), colour = COL_STOP,
          fill = COL_STOP, size = 0.75, stroke = 0.2) +
  geom_sf(data = centres, shape = 21, fill = "#153E4B", colour = "white", size = 1.8, stroke = 0.5) +
  geom_segment(data = labels, aes(x = x, xend = x, y = y + side * 90, yend = label_y - side * 110),
               colour = "#7C8A8D", linewidth = 0.25) +
  geom_label(data = labels, aes(x = x, y = label_y, label = label), size = 2.5,
             fill = "white", colour = COL_TEXT, linewidth = 0, label.padding = unit(0.12, "lines")) +
  scale_linetype_manual(values = c("400 m" = "dashed", "800 m" = "solid"),
                        breaks = c("800 m", "400 m"),
                        labels = c("800 m (main)", "400 m (sensitivity)"), name = NULL) +
  scale_shape_manual(values = c("Bus stop (n = 122)" = 16), name = NULL) +
  annotate("segment", x = scale_x, xend = scale_x + 1000, y = scale_y, yend = scale_y,
           linewidth = 0.8, colour = COL_TEXT) +
  annotate("text", x = scale_x + 500, y = scale_y + 150, label = "1 km", size = 2.4, colour = COL_TEXT) +
  annotate("segment", x = north_x, xend = north_x, y = north_y, yend = north_y + 420,
           arrow = grid::arrow(length = grid::unit(0.08, "inches")), colour = COL_TEXT, linewidth = 0.4) +
  annotate("text", x = north_x, y = north_y + 580, label = "N", size = 2.6, fontface = "bold",
           colour = COL_TEXT) +
  coord_sf(crs = epsg, xlim = xlim, ylim = ylim, datum = NA, expand = FALSE) +
  guides(linetype = guide_legend(order = 1, override.aes = list(linewidth = 0.45)),
         shape = guide_legend(order = 2, override.aes = list(size = 1.4))) +
  theme_project_map() +
  theme(panel.background = element_rect(fill = COL_SEA, colour = "#C9D2D5", linewidth = 0.3),
        legend.position = "inside", legend.position.inside = c(0.005, 0.99),
        legend.justification = c(0, 1), legend.direction = "vertical", legend.box = "vertical",
        legend.spacing.y = unit(0, "pt"), legend.key.height = unit(0.75, "lines"),
        legend.background = element_rect(fill = alpha("white", 0.85), colour = NA),
        legend.key.width = unit(1.4, "lines"), legend.spacing.x = unit(2, "pt"),
        legend.box.margin = margin(1, 3, 1, 3),
        plot.margin = margin(2, 4, 2, 4))

# Land-use bars ---------------------------------------------------------
groups <- read_csv(file.path(derived, "landuse_display_groups.csv"), show_col_types = FALSE)
palette <- c("Residential" = "#E2B86F", "Residential mixed use" = "#CF826B",
             "Commercial / business" = "#AA626D", "Education" = "#8598B3",
             "Civic / community" = "#A593BA", "Parks / recreation" = "#8CAF91",
             "Transport / utilities" = "#AAA8AD", "Water body" = "#9DC3D1",
             "Reserve / other" = "#D2CCBE",
             "Sea (no zoning polygon)" = "#EFF1F1")   # same colours as 02_marine_parade_landuse_join
# For this figure only, "Other planned use" from landuse_display_groups.csv is split
# into WATERBODY ("Water body") and the rest ("Reserve / other": RESERVE SITE, WHITE,
# HOTEL, MASS RAPID TRANSIT, SPECIAL USE), which keeps the old beige colour.

lu <- read_csv(file.path(derived, "tel4_landuse_by_station_radius.csv"), show_col_types = FALSE) %>%
  filter(radius_m == 800L) %>%
  left_join(groups, by = "LU_DESC") %>%
  mutate(map_group = case_when(LU_DESC == "WATERBODY" ~ "Water body",
                               map_group == "Other planned use" ~ "Reserve / other",
                               TRUE ~ map_group))
stopifnot(!anyNA(lu$map_group))
coverage <- read_csv(file.path(derived, "tel4_zoning_coverage_audit.csv"), show_col_types = FALSE) %>%
  filter(radius_m == 800L)

shares <- lu %>%
  group_by(station_code, station_name, map_group) %>%
  summarise(area_m2 = sum(intersection_area_m2), buffer_m2 = first(buffer_area_m2), .groups = "drop") %>%
  bind_rows(coverage %>% transmute(station_code, station_name, map_group = "Sea (no zoning polygon)",
                                   area_m2 = unmapped_area_m2, buffer_m2 = buffer_area_m2)) %>%
  mutate(share = 100 * area_m2 / buffer_m2,
         map_group = factor(map_group, levels = names(palette)),
         station = factor(paste(station_code, station_name),
                          levels = rev(sort(unique(paste(station_code, station_name))))))
check <- shares %>% group_by(station_code) %>% summarise(total = sum(share))
stopifnot(all(abs(check$total - 100) < 0.5))
write_csv(shares %>% arrange(station_code, map_group) %>% select(station_code, station_name, map_group, area_m2, share),
          file.path(derived, "fig1_landuse_800m_display_shares.csv"))

# Label positions computed by hand (stacking a filtered subset would shift them).
label_pos <- shares %>% arrange(station, map_group) %>% group_by(station) %>%
  mutate(mid = cumsum(share) - share / 2) %>% ungroup() %>% filter(share >= 5)

bars <- ggplot(shares, aes(x = share, y = station, fill = map_group)) +
  geom_col(width = 0.72, colour = "white", linewidth = 0.2,
           position = position_stack(reverse = TRUE)) +
  geom_text(data = label_pos, aes(x = mid, y = station, label = sprintf("%.0f%%", share)),
            size = 2.3, colour = COL_TEXT, inherit.aes = FALSE) +
  scale_fill_manual(values = palette, name = NULL, drop = FALSE) +
  scale_x_continuous(breaks = seq(0, 100, 25), labels = function(x) paste0(x, "%"),
                     expand = expansion(mult = c(0, 0.01))) +
  labs(x = "Share of 800 m buffer area", y = NULL) +
  guides(fill = guide_legend(ncol = 4, byrow = TRUE)) +
  theme_project() +
  theme(panel.grid.major.y = element_blank(),
        axis.text.y = element_text(size = 8, colour = COL_TEXT),
        legend.key.size = unit(0.7, "lines"),
        plot.margin = margin(4, 10, 2, 4))

# Assemble --------------------------------------------------------------
fig <- (free(map) / bars) +
  plot_layout(heights = c(1, 1.05)) +
  plot_annotation(tag_levels = list(c("(a)", "(b)"))) &
  theme(plot.tag = element_text(size = 10, face = "bold", colour = COL_TEXT),
        plot.tag.position = c(0, 1))

png_file <- file.path(output, "fig1_study_area_landuse.png")
save_project_plot(fig, png_file, height = 6.4)
ggsave(sub("\\.png$", ".pdf", png_file), fig, width = 6.5, height = 6.4, units = "in",
       device = grDevices::pdf, useDingbats = FALSE, bg = "white")  # cairo_pdf unavailable (no XQuartz)
message("Saved ", png_file)
print(shares %>% select(station_code, map_group, share) %>%
        tidyr::pivot_wider(names_from = map_group, values_from = share, values_fill = 0) %>%
        mutate(across(where(is.numeric), ~ round(.x, 1))), width = 200)
