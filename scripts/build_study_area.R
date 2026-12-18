# Reproduce the consultation maps and spatial join from the downloaded URA files.
# Uses the same sf operations as the course: transform, centroid, buffer, intersection.
# Run: Rscript scripts/build_study_area.R

suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
  library(ggplot2)
  library(readr)
  library(jsonlite)
  library(patchwork)
})

argument <- grep("^--file=", commandArgs(), value = TRUE)
root <- dirname(dirname(normalizePath(sub("^--file=", "", argument))))
raw <- file.path(root, "data", "raw")
derived <- file.path(root, "data", "derived")
output <- file.path(root, "output", "figures")
dir.create(derived, recursive = TRUE, showWarnings = FALSE)
dir.create(output, recursive = TRUE, showWarnings = FALSE)
epsg <- 3414L # SVY21; distances and areas are measured in metres and square metres.

# LTA's seven stations opened on 23 June 2024. Do not select every station in
# the MP2025 layer: that layer includes future stations as well.
selected <- tibble(
  station_code = paste0("TE", 23:29),
  station_name = c("Tanjong Rhu", "Katong Park", "Tanjong Katong", "Marine Parade",
                   "Marine Terrace", "Siglap", "Bayshore"),
  source_name = toupper(station_name),
  opening_date = "2024-06-23"
)
stations_raw <- st_read(file.path(raw, "MasterPlan2025RailStationLayer.geojson"), quiet = TRUE)
stations <- stations_raw %>%
  mutate(source_name = trimws(NAME)) %>%
  filter(source_name %in% selected$source_name) %>%
  st_transform(epsg) %>%
  st_make_valid() %>%
  group_by(source_name) %>% summarise(.groups = "drop") %>%
  left_join(selected, by = "source_name") %>%
  arrange(station_code)
stopifnot(nrow(stations) == 7L, !anyDuplicated(stations$station_code),
          setequal(stations$source_name, selected$source_name))
centres <- suppressWarnings(st_centroid(stations))
centres$reference_method <- "Centroid of URA MP2025 station outline in EPSG:3414"
coordinates <- st_coordinates(st_transform(centres, 4326))
station_table <- st_drop_geometry(centres) %>%
  mutate(longitude = coordinates[, 1], latitude = coordinates[, 2])
write_csv(station_table, file.path(derived, "tel4_selected_stations.csv"))

buffers <- bind_rows(lapply(c(400L, 800L), function(radius) {
  b <- st_buffer(centres %>% select(station_code, station_name), radius, nQuadSegs = 64L)
  b$radius_m <- radius
  b$buffer_area_m2 <- as.numeric(st_area(b))
  b
}))
buffers800 <- filter(buffers, radius_m == 800L)
union800 <- st_sf(description = "Union of seven provisional 800 m station-centre buffers",
                  geometry = st_union(buffers800))
extent <- st_as_sfc(st_bbox(st_buffer(st_union(centres), 1550)))
extent_wgs84 <- st_transform(extent, 4326)
context <- st_read(file.path(raw, "MasterPlan2019SubzoneBoundary.geojson"), quiet = TRUE) %>%
  st_transform(epsg) %>% st_make_valid()
context <- suppressWarnings(st_intersection(context %>% select(SUBZONE_N, PLN_AREA_N), extent))
message("Reading the land-use features intersecting the study extent...")
landuse <- st_read(file.path(raw, "MasterPlan2025LandUseLayer.geojson"),
                   wkt_filter = st_as_text(extent_wgs84), quiet = TRUE) %>%
  select(OBJECTID, LU_DESC, GPR) %>%
  st_transform(epsg) %>% st_make_valid()
invalid_before <- sum(!st_is_valid(landuse))
landuse <- suppressWarnings(st_intersection(landuse, extent))
stopifnot(nrow(landuse) > 0L, invalid_before == 0L, all(st_is_valid(landuse)))

# These are display groups only. Preserve LU_DESC for all analytical tables.
landuse <- landuse %>% mutate(map_group = case_when(
  LU_DESC == "RESIDENTIAL" ~ "Residential",
  grepl("RESIDENTIAL", LU_DESC) ~ "Residential mixed use",
  grepl("COMMERCIAL|BUSINESS", LU_DESC) ~ "Commercial / business",
  grepl("EDUCATIONAL", LU_DESC) ~ "Education",
  LU_DESC %in% c("PARK", "OPEN SPACE", "SPORTS & RECREATION", "BEACH AREA") ~ "Parks / recreation",
  grepl("ROAD|TRANSPORT|UTILITY|RAIL|PORT|AIRPORT|CAR PARK", LU_DESC) ~ "Transport / utilities",
  grepl("HEALTH|CIVIC|COMMUNITY|WORSHIP|INSTITUTION|CEMETERY", LU_DESC) ~ "Civic / community",
  TRUE ~ "Other planned use"
))
write_csv(st_drop_geometry(landuse) %>% distinct(LU_DESC, map_group),
          file.path(derived, "landuse_display_groups.csv"))

message("Intersecting 400 m and 800 m buffers with land-use polygons...")
joined <- suppressWarnings(st_intersection(
  landuse %>% select(OBJECTID, LU_DESC, GPR, map_group), buffers))
joined <- joined %>% mutate(intersection_m2 = as.numeric(st_area(geometry))) %>%
  filter(intersection_m2 > 0.0001)
summary_exact <- joined %>% st_drop_geometry() %>%
  group_by(station_code, station_name, radius_m, LU_DESC) %>%
  summarise(intersection_area_m2 = sum(intersection_m2),
            source_polygon_count = n_distinct(OBJECTID), .groups = "drop") %>%
  left_join(st_drop_geometry(buffers) %>%
              select(station_code, radius_m, buffer_area_m2),
            by = c("station_code", "radius_m")) %>%
  group_by(station_code, radius_m) %>%
  mutate(share_of_buffer_pct = 100 * intersection_area_m2 / buffer_area_m2,
         share_of_mapped_zoning_pct = 100 * intersection_area_m2 / sum(intersection_area_m2)) %>%
  ungroup() %>% arrange(station_code, radius_m, desc(intersection_area_m2))
write_csv(summary_exact, file.path(derived, "tel4_landuse_by_station_radius.csv"))

# Areas not covered by source polygons remain explicit. Check for source overlap,
# and do not sum separate station buffers to obtain a corridor total.
coverage <- bind_rows(lapply(seq_len(nrow(buffers)), function(i) {
  b <- buffers[i, ]
  parts <- joined[joined$station_code == b$station_code & joined$radius_m == b$radius_m, ]
  mapped_union <- as.numeric(st_area(st_union(parts)))
  tibble(station_code = b$station_code, station_name = b$station_name,
         radius_m = b$radius_m, buffer_area_m2 = b$buffer_area_m2,
         mapped_zoning_union_m2 = mapped_union,
         unmapped_area_m2 = max(0, b$buffer_area_m2 - mapped_union),
         mapped_coverage_pct = 100 * mapped_union / b$buffer_area_m2,
         source_overlap_m2 = sum(parts$intersection_m2) - mapped_union)
}))
stopifnot(all(coverage$source_overlap_m2 < 5), all(coverage$mapped_coverage_pct <= 100.001))
write_csv(coverage, file.path(derived, "tel4_zoning_coverage_audit.csv"))
overlap <- tibble(radius_m = c(400L, 800L)) %>% rowwise() %>%
  mutate(sum_station_buffer_m2 = sum(as.numeric(st_area(buffers[buffers$radius_m == radius_m, ]))),
         corridor_union_m2 = as.numeric(st_area(st_union(buffers[buffers$radius_m == radius_m, ]))),
         repeated_area_m2 = sum_station_buffer_m2 - corridor_union_m2) %>% ungroup()
write_csv(overlap, file.path(derived, "buffer_overlap_audit.csv"))

example <- joined %>% filter(station_code == "TE26", radius_m == 800L)
example_summary <- summary_exact %>% filter(station_code == "TE26", radius_m == 800L)
write_csv(st_drop_geometry(example), file.path(derived, "marine_parade_800m_join_fragments.csv"))
write_csv(example_summary, file.path(derived, "marine_parade_800m_landuse_summary.csv"))

gpkg <- file.path(derived, "tel4_study_area.gpkg")
layers <- list(tel4_station_outlines = stations, tel4_station_centres = centres,
               station_buffers_400_800m = buffers, corridor_union_800m = union800,
               landuse_context = landuse, landuse_join_800m = filter(joined, radius_m == 800L),
               marine_parade_example = example, subzones_context = context)
for (layer in names(layers)) {
  st_write(layers[[layer]], gpkg, layer = layer, delete_layer = TRUE, quiet = TRUE)
}
st_write(st_transform(centres, 4326), file.path(derived, "tel4_station_centres.geojson"),
         delete_dsn = TRUE, quiet = TRUE)
st_write(st_transform(buffers800, 4326), file.path(derived, "tel4_buffers_800m.geojson"),
         delete_dsn = TRUE, quiet = TRUE)

palette <- c("Residential" = "#E2B86F", "Residential mixed use" = "#CF826B",
             "Commercial / business" = "#AA626D", "Education" = "#8598B3",
             "Parks / recreation" = "#8CAF91", "Transport / utilities" = "#AAA8AD",
             "Civic / community" = "#A593BA", "Other planned use" = "#D2CCBE",
             "No zoning polygon" = "#EFF1F1")
map_theme <- theme_void(base_family = "sans", base_size = 11) +
  theme(plot.background = element_rect(fill = "white", colour = NA),
        panel.background = element_rect(fill = "#E8EFF1", colour = NA),
        plot.title = element_text(size = 19, face = "bold", colour = "#223C44"),
        plot.subtitle = element_text(size = 11, colour = "#42545A", margin = margin(b = 10)),
        plot.caption = element_text(size = 9, colour = "#526167", hjust = 0, lineheight = 1.25),
        legend.position = "bottom", legend.text = element_text(size = 9),
        plot.margin = margin(14, 18, 12, 18))
xy <- st_coordinates(centres)
labels <- st_drop_geometry(centres) %>%
  mutate(x = xy[, 1], y = xy[, 2],
         label_y = y + c(1050, -1120, 1100, -1120, 1100, -1120, 1050),
         label = paste(station_code, station_name, sep = "\n"))
bb <- st_bbox(extent)
scale_x <- as.numeric(bb["xmin"]) + 350
scale_y <- as.numeric(bb["ymin"]) + 260
scope <- ggplot() +
  geom_sf(data = context, fill = "#F6F4EF", colour = "#DADDD9", linewidth = 0.23) +
  geom_sf(data = buffers800, fill = "#658D91", alpha = 0.13, colour = NA) +
  geom_sf(data = buffers %>% mutate(radius_label = paste0(radius_m, " m")),
          aes(linetype = radius_label), fill = NA, colour = "#45777F", linewidth = 0.5) +
  scale_linetype_manual(values = c("400 m" = "dashed", "800 m" = "solid"), name = "Straight-line radius") +
  geom_sf(data = stations, fill = "#244D59", colour = NA) +
  geom_sf(data = centres, shape = 21, fill = "#153E4B", colour = "white", size = 2.8, stroke = 0.7) +
  geom_segment(data = labels, aes(x = x, xend = x, y = y, yend = label_y),
               colour = "#7C8A8D", linewidth = 0.3) +
  geom_label(data = labels, aes(x = x, y = label_y, label = label), size = 3.25,
             fill = "white", colour = "#183C48", linewidth = 0, lineheight = 1.1) +
  annotate("segment", x = scale_x, xend = scale_x + 1000, y = scale_y, yend = scale_y,
           linewidth = 1, colour = "#294A53") +
  annotate("text", x = scale_x + 500, y = scale_y + 170, label = "1 km", size = 3.2) +
  annotate("segment", x = as.numeric(bb["xmax"]) - 400, xend = as.numeric(bb["xmax"]) - 400,
           y = as.numeric(bb["ymax"]) - 750, yend = as.numeric(bb["ymax"]) - 300,
           arrow = grid::arrow(length = grid::unit(0.14, "inches")), colour = "#294A53") +
  annotate("text", x = as.numeric(bb["xmax"]) - 400, y = as.numeric(bb["ymax"]) - 140,
           label = "N", size = 3.5, fontface = "bold") +
  coord_sf(crs = epsg, xlim = bb[c("xmin", "xmax")], ylim = bb[c("ymin", "ymax")], datum = NA, expand = FALSE) +
  map_theme + labs(title = "TEL4 | proposed study area", subtitle =
    "Seven stations opened on 23 June 2024. 800 m main buffers; 400 m sensitivity buffers.",
    caption = "Consultation draft | Circles use station-outline centroids, not entrances or walking routes.\nSources: LTA opening announcement; URA MP2025 station outlines; URA MP2019 subzone boundaries. EPSG:3414.")
ggsave(file.path(output, "01_tel4_study_scope.png"), scope, width = 13.4, height = 6.5,
       dpi = 240, device = ragg::agg_png, bg = "white")
ggsave(file.path(output, "01_tel4_study_scope.svg"), scope, width = 13.4, height = 6.5, bg = "white")

mp <- centres %>% filter(station_code == "TE26")
mp_buffer <- buffers800 %>% filter(station_code == "TE26")
mp_extent <- st_as_sfc(st_bbox(st_buffer(mp, 1040)))
mp_land <- suppressWarnings(st_intersection(landuse, mp_extent))
mp_context <- suppressWarnings(st_intersection(context, mp_extent))
mpxy <- st_coordinates(mp)
detail <- ggplot() +
  geom_sf(data = mp_context, fill = "#F5F5F1", colour = "#E1E3DF", linewidth = 0.15) +
  geom_sf(data = mp_land, aes(fill = map_group), colour = "white", linewidth = 0.08) +
  geom_sf(data = mp_buffer, fill = NA, colour = "#203F4B", linewidth = 0.8) +
  geom_sf(data = mp, shape = 21, fill = "#163E4A", colour = "white", size = 3.2, stroke = 0.8) +
  annotate("label", x = mpxy[1, 1], y = mpxy[1, 2] + 180, label = "TE26 Marine Parade",
           fill = "white", colour = "#193D49", size = 3.1, linewidth = 0) +
  scale_fill_manual(values = palette, guide = "none") +
  coord_sf(crs = epsg, xlim = st_bbox(mp_extent)[c("xmin", "xmax")],
           ylim = st_bbox(mp_extent)[c("ymin", "ymax")], datum = NA, expand = FALSE) +
  map_theme + labs(title = "Spatial intersection", subtitle = "Station-centre buffer intersected with zoning polygons")

grouped <- example %>% st_drop_geometry() %>% group_by(map_group) %>%
  summarise(area_m2 = sum(intersection_m2), .groups = "drop")
unmapped <- coverage %>% filter(station_code == "TE26", radius_m == 800L)
grouped <- bind_rows(grouped, tibble(map_group = "No zoning polygon", area_m2 = unmapped$unmapped_area_m2)) %>%
  mutate(share_pct = 100 * area_m2 / unmapped$buffer_area_m2) %>% arrange(share_pct)
write_csv(grouped, file.path(derived, "marine_parade_800m_display_summary.csv"))
bars <- ggplot(grouped, aes(x = share_pct, y = factor(map_group, levels = map_group), fill = map_group)) +
  geom_col(width = 0.64, show.legend = FALSE) +
  geom_text(aes(label = sprintf("%.1f%%", share_pct)), hjust = -0.15, size = 3.6) +
  scale_fill_manual(values = palette) +
  scale_x_continuous(limits = c(0, max(grouped$share_pct) * 1.24), expand = expansion(mult = c(0, 0.01))) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank(),
        plot.title = element_text(size = 15, face = "bold", colour = "#223C44"),
        plot.subtitle = element_text(size = 10, colour = "#42545A"),
        axis.title.y = element_blank(), axis.text.y = element_text(colour = "#344B54"),
        plot.margin = margin(14, 18, 12, 8)) +
  labs(title = "Share of the full 800 m buffer", subtitle = "Planned use, not observed activity or passenger purpose",
       x = "Area share (%)")
example_plot <- (detail + bars + plot_layout(widths = c(1.12, 1))) +
  plot_annotation(title = "Land-use join example | Marine Parade",
    subtitle = sprintf("%d source zoning polygons intersect the 800 m buffer (%.3f km²).", n_distinct(example$OBJECTID), unmapped$buffer_area_m2 / 1e6),
    caption = "URA Master Plan 2025 land use, gazetted December 2025 | Postdates the June 2024 opening; use as contextual zoning only.\nDisplay groups combine LU_DESC categories. Exact categories, polygon IDs, intersection areas and both denominators are saved in the data tables.",
    theme = theme(plot.title = element_text(size = 20, face = "bold", colour = "#223C44"),
                  plot.subtitle = element_text(size = 11), plot.caption = element_text(size = 9, hjust = 0),
                  plot.margin = margin(14, 18, 12, 18)))
ggsave(file.path(output, "02_marine_parade_landuse_join.png"), example_plot, width = 13.4, height = 7.2,
       dpi = 240, device = ragg::agg_png, bg = "white")
ggsave(file.path(output, "02_marine_parade_landuse_join.svg"), example_plot, width = 13.4, height = 7.2, bg = "white")

# Read exported layers back and verify the study selection and area accounting.
reopened <- st_read(gpkg, layer = "tel4_station_centres", quiet = TRUE)
stopifnot(nrow(reopened) == 7L, st_crs(reopened)$epsg == epsg,
          all(is.finite(summary_exact$share_of_buffer_pct)), all(st_is_valid(example)))
audit <- list(
  build_date_sgt = format(Sys.time(), tz = "Asia/Singapore", usetz = TRUE),
  station_count = nrow(centres), selected_station_codes = centres$station_code,
  analysis_crs = epsg, reference_method = unique(centres$reference_method),
  radii_m = c(400, 800), landuse_context_features = nrow(landuse),
  marine_parade_source_polygon_count = n_distinct(example$OBJECTID),
  marine_parade_800m_buffer_area_m2 = unmapped$buffer_area_m2,
  marine_parade_800m_mapped_coverage_pct = unmapped$mapped_coverage_pct,
  maximum_within_buffer_source_overlap_m2 = max(coverage$source_overlap_m2),
  geometries_valid = all(st_is_valid(joined)), exported_station_layer_readback_passed = TRUE,
  interpretation = "Provisional spatial scope and MP2025 contextual zoning only; no OD, control group, or causal analysis performed",
  package_versions = lapply(c("sf", "ggplot2", "dplyr", "patchwork"), function(p) paste(p, packageVersion(p)))
)
write_json(audit, file.path(root, "metadata", "verification.json"), pretty = TRUE, auto_unbox = TRUE)
capture.output(sessionInfo(), file = file.path(root, "metadata", "R_sessionInfo.txt"))
print(audit[1:10])
print(example_summary %>% select(LU_DESC, intersection_area_m2, share_of_buffer_pct, share_of_mapped_zoning_pct))
