# Land-use comparability table: two untreated comparison areas vs the seven TEL4 stations.
# Supports paper section 3.3 (comparison design).
#
# Comparison-area centres: LTA BusStops snapshot of 26 Nov 2023 (same snapshot as
# build_bus_stop_assignment.R): 66271 Serangoon Gdn Circus, 17041 Blk 726 Clementi West Mkt.
# Same method as build_study_area.R: URA MP2025 land use, EPSG:3414, st_buffer(nQuadSegs = 64),
# st_intersection(); full circle as denominator. Same display groups as build_fig1.R
# ("Other planned use" split into "Water body" and "Reserve / other").
# Area with no zoning polygon is classed as sea (outside MP2019 subzone land) or land.
# TEL4 land use is read from tel4_landuse_by_station_radius.csv (not recomputed); only the
# sea/land split of its unzoned area and the circle bus-stop counts are computed here.
#
# Run: Rscript scripts/build_control_landuse.R
# Outputs (the script stops rather than overwrite the two CSVs; the HTML table is refreshed):
#   data/derived/control_vs_tel4_landuse_800m.csv      long table, 9 areas x {400, 800} m
#   data/derived/control_mrt_station_check.csv         rail stations within 800 m of each control centre
#   output/tables/table_control_comparability.html     compact paper table (800 m)

suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(jsonlite)
})

argument <- grep("^--file=", commandArgs(), value = TRUE)
root <- dirname(dirname(normalizePath(sub("^--file=", "", argument))))
raw <- file.path(root, "data", "raw")
derived <- file.path(root, "data", "derived")
output <- file.path(root, "output", "tables")
dir.create(output, recursive = TRUE, showWarnings = FALSE)
epsg <- 3414L
radii <- c(400L, 800L)

out_csv <- file.path(derived, "control_vs_tel4_landuse_800m.csv")
out_mrt <- file.path(derived, "control_mrt_station_check.csv")
out_html <- file.path(output, "table_control_comparability.html")
for (f in c(out_csv, out_mrt)) if (file.exists(f)) stop("Output exists, not overwriting: ", f)

# 1. Bus stops (same snapshot and anomaly rules as build_bus_stop_assignment.R) ---------
pages <- list.files(file.path(raw, "bus_stops_20231126"), pattern = "^response_[0-9]+\\.json$",
                    full.names = TRUE)
stopifnot(length(pages) == 11L)
stops_raw <- bind_rows(lapply(pages, function(p) {
  v <- fromJSON(p, simplifyVector = TRUE)$value
  tibble(bus_stop_code = as.character(v$BusStopCode), bus_stop_desc = v$Description,
         lat = as.numeric(v$Latitude), lon = as.numeric(v$Longitude))
}))
stops_raw <- stops_raw %>% mutate(anomaly = case_when(
  is.na(bus_stop_code) | !grepl("^[0-9]{5}$", bus_stop_code) ~ "invalid_code",
  is.na(lat) | is.na(lon) ~ "missing_coordinates",
  lat == 0 | lon == 0 ~ "zero_coordinates",
  lat < 1.15 | lat > 1.48 | lon < 103.6 | lon > 104.1 ~ "outside_singapore_bbox",
  TRUE ~ NA_character_))
dup <- stops_raw$bus_stop_code[duplicated(stops_raw$bus_stop_code)]
stops_raw$anomaly[is.na(stops_raw$anomaly) & stops_raw$bus_stop_code %in% dup] <- "duplicate_code"
stops <- stops_raw %>% filter(is.na(anomaly)) %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326) %>% st_transform(epsg)

# 2. Area centres: two bus stops + the seven TEL4 centroids from build_study_area.R --------
control_def <- tibble(area_code = c("C1", "C2"), bus_stop_code = c("66271", "17041"),
                      area_name = c("Serangoon Gardens", "West Coast / Clementi West"))
controls <- stops %>% inner_join(control_def, by = "bus_stop_code") %>%
  transmute(area_code, area_name, area_type = "Control",
            centre = paste0("Bus stop ", bus_stop_code, " ", bus_stop_desc))
stopifnot(nrow(controls) == 2L)
tel4 <- st_read(file.path(derived, "tel4_station_centres.geojson"), quiet = TRUE) %>%
  st_transform(epsg) %>% arrange(station_code) %>%
  transmute(area_code = station_code, area_name = station_name, area_type = "TEL4",
            centre = "Centroid of URA MP2025 station outline")
stopifnot(nrow(tel4) == 7L)
centres <- rbind(tel4, controls)

buffers <- bind_rows(lapply(radii, function(r) {
  b <- st_buffer(centres, r, nQuadSegs = 64L)
  b$radius_m <- r
  b$buffer_area_m2 <- as.numeric(st_area(b))
  b
}))

# 3. Land use for the two control areas (same reading/grouping as build_study_area.R) ----
ctrl_buf <- filter(buffers, area_type == "Control")
extent <- st_as_sfc(st_bbox(st_buffer(st_union(ctrl_buf), 200)))
# Two areas far apart: read each one's own extent to keep the read small.
read_lu <- function(geom) {
  ext <- st_transform(st_as_sfc(st_bbox(st_buffer(geom, 200))), 4326)
  st_read(file.path(raw, "MasterPlan2025LandUseLayer.geojson"),
          wkt_filter = st_as_text(ext), quiet = TRUE) %>%
    select(OBJECTID, LU_DESC, GPR) %>% st_transform(epsg) %>% st_make_valid()
}
message("Reading MP2025 land use around the two comparison areas...")
landuse <- bind_rows(lapply(control_def$area_code, function(code)
  read_lu(st_union(ctrl_buf[ctrl_buf$area_code == code, ])))) %>%
  distinct(OBJECTID, .keep_all = TRUE)
stopifnot(all(st_is_valid(landuse)))

group_lu <- function(x) {
  # build_study_area.R display groups, then the build_fig1.R split of "Other planned use".
  g <- case_when(
    x == "RESIDENTIAL" ~ "Residential",
    grepl("RESIDENTIAL", x) ~ "Residential mixed use",
    grepl("COMMERCIAL|BUSINESS", x) ~ "Commercial / business",
    grepl("EDUCATIONAL", x) ~ "Education",
    x %in% c("PARK", "OPEN SPACE", "SPORTS & RECREATION", "BEACH AREA") ~ "Parks / recreation",
    grepl("ROAD|TRANSPORT|UTILITY|RAIL|PORT|AIRPORT|CAR PARK", x) ~ "Transport / utilities",
    grepl("HEALTH|CIVIC|COMMUNITY|WORSHIP|INSTITUTION|CEMETERY", x) ~ "Civic / community",
    TRUE ~ "Other planned use")
  case_when(x == "WATERBODY" ~ "Water body", g == "Other planned use" ~ "Reserve / other", TRUE ~ g)
}
groups_order <- c("Residential", "Residential mixed use", "Commercial / business", "Education",
                  "Civic / community", "Parks / recreation", "Transport / utilities",
                  "Water body", "Reserve / other", "No zoning polygon (sea)",
                  "No zoning polygon (land)")

message("Intersecting comparison-area circles with land-use polygons...")
ctrl_join <- suppressWarnings(st_intersection(landuse, ctrl_buf %>% select(area_code, radius_m))) %>%
  mutate(area_m2 = as.numeric(st_area(geometry))) %>% filter(area_m2 > 0.0001)
ctrl_lu <- ctrl_join %>% st_drop_geometry() %>% group_by(area_code, radius_m, LU_DESC) %>%
  summarise(area_m2 = sum(area_m2), .groups = "drop")
new_desc <- setdiff(unique(ctrl_lu$LU_DESC),
                    read_csv(file.path(derived, "landuse_display_groups.csv"), show_col_types = FALSE)$LU_DESC)
if (length(new_desc)) message("LU_DESC not seen in the TEL4 corridor (grouped by the same rules): ",
                              paste(new_desc, "->", group_lu(new_desc), collapse = "; "))

# 4. TEL4 land use from the existing table (not recomputed) -------------------------------
tel4_lu <- read_csv(file.path(derived, "tel4_landuse_by_station_radius.csv"), show_col_types = FALSE) %>%
  transmute(area_code = station_code, radius_m, LU_DESC, area_m2 = intersection_area_m2)

# 5. Unzoned area: sea (outside MP2019 subzone land) vs land, for all nine areas ----------
subzones <- st_read(file.path(raw, "MasterPlan2019SubzoneBoundary.geojson"), quiet = TRUE) %>%
  st_transform(epsg) %>% st_make_valid()
land <- st_union(suppressWarnings(st_intersection(st_geometry(subzones),
                                                   st_as_sfc(st_bbox(st_buffer(st_union(buffers), 100))))))
tel4_join <- st_read(file.path(derived, "tel4_study_area.gpkg"), layer = "landuse_context", quiet = TRUE)
unzoned <- bind_rows(lapply(seq_len(nrow(buffers)), function(i) {
  b <- buffers[i, ]
  zoning <- if (b$area_type == "Control") ctrl_join[ctrl_join$area_code == b$area_code &
                                                     ctrl_join$radius_m == b$radius_m, ]
            else tel4_join[lengths(st_intersects(tel4_join, b)) > 0, ]
  gap <- st_difference(st_geometry(b), st_union(st_geometry(zoning)))
  gap_m2 <- if (length(gap)) as.numeric(sum(st_area(gap))) else 0
  gap_land <- if (length(gap)) as.numeric(sum(st_area(st_intersection(gap, land)))) else 0
  tibble(area_code = b$area_code, radius_m = b$radius_m,
         sea = max(0, gap_m2 - gap_land), landgap = gap_land)
})) %>% pivot_longer(c(sea, landgap), names_to = "kind", values_to = "area_m2") %>%
  mutate(LU_DESC = NA_character_,
         display_group = ifelse(kind == "sea", "No zoning polygon (sea)", "No zoning polygon (land)")) %>%
  select(-kind)

# 6. Long table ---------------------------------------------------------------------------
meta <- st_drop_geometry(buffers) %>% select(area_code, area_name, area_type, centre, radius_m, buffer_area_m2)
long <- bind_rows(ctrl_lu, tel4_lu) %>% mutate(display_group = group_lu(LU_DESC)) %>%
  group_by(area_code, radius_m, display_group) %>% summarise(area_m2 = sum(area_m2), .groups = "drop") %>%
  bind_rows(unzoned %>% select(area_code, radius_m, display_group, area_m2)) %>%
  complete(area_code, radius_m, display_group = groups_order, fill = list(area_m2 = 0)) %>%
  left_join(meta, by = c("area_code", "radius_m")) %>%
  mutate(share_pct = 100 * area_m2 / buffer_area_m2,
         display_group = factor(display_group, levels = groups_order)) %>%
  arrange(radius_m, factor(area_type, levels = c("TEL4", "Control")), area_code, display_group)
check <- long %>% group_by(area_code, radius_m) %>% summarise(total = sum(share_pct), .groups = "drop")
print(check, n = 30)
stopifnot(all(abs(check$total - 100) < 0.5))

# Bus stops inside each circle (straight line from the centre; a stop can count for two
# adjacent TEL4 stations, unlike the nearest-station assignment in bus_stop_tel4_assignment.csv).
d <- matrix(as.numeric(st_distance(centres, stops)), nrow = nrow(centres))
bus <- bind_rows(lapply(radii, function(r)
  tibble(area_code = centres$area_code, radius_m = r, bus_stops_in_circle = rowSums(d <= r))))
long <- long %>% left_join(bus, by = c("area_code", "radius_m")) %>%
  select(area_code, area_name, area_type, centre, radius_m, buffer_area_m2, display_group,
         area_m2, share_pct, bus_stops_in_circle)
write_csv(long, out_csv)

# 7. Rail stations within 800 m of each comparison centre --------------------------------
rail <- st_read(file.path(raw, "MasterPlan2025RailStationLayer.geojson"), quiet = TRUE) %>%
  st_transform(epsg) %>% st_make_valid() %>% mutate(NAME = trimws(NAME)) %>%
  group_by(NAME, RAIL_TYPE) %>% summarise(.groups = "drop")
rail_c <- suppressWarnings(st_centroid(rail))
mrt <- bind_rows(lapply(seq_len(nrow(controls)), function(i) {
  tibble(area_code = controls$area_code[i], area_name = controls$area_name[i],
         station = rail$NAME, rail_type = rail$RAIL_TYPE,
         dist_centroid_m = as.numeric(st_distance(controls[i, ], rail_c))[],
         dist_outline_m = as.numeric(st_distance(controls[i, ], rail)))
})) %>% group_by(area_code) %>% arrange(dist_centroid_m, .by_group = TRUE) %>%
  filter(dist_centroid_m <= 800 | dist_outline_m <= 800 | row_number() <= 3) %>% ungroup() %>%
  mutate(within_800_centroid = dist_centroid_m <= 800,
         across(starts_with("dist"), ~ round(.x)))
write_csv(mrt, out_mrt)
print(mrt, width = 200)

# 8. Compact HTML table (800 m) ----------------------------------------------------------
main <- c("Residential", "Commercial / business", "Parks / recreation", "Transport / utilities")
w <- long %>% filter(radius_m == 800L) %>%
  mutate(col = ifelse(as.character(display_group) %in% main, as.character(display_group), "Other")) %>%
  group_by(area_code, area_name, area_type, col) %>% summarise(share = sum(share_pct), .groups = "drop") %>%
  pivot_wider(names_from = col, values_from = share) %>%
  left_join(long %>% filter(radius_m == 800L) %>% group_by(area_code) %>%
              summarise(sea = sum(share_pct[display_group == "No zoning polygon (sea)"]),
                        bus = first(bus_stops_in_circle)), by = "area_code") %>%
  arrange(factor(area_type, levels = c("TEL4", "Control")), area_code)
avg <- w %>% filter(area_type == "TEL4") %>% summarise(across(c(all_of(main), Other, sea, bus), mean)) %>%
  mutate(area_code = "", area_name = "Seven-station mean", area_type = "Mean")
w <- bind_rows(w, avg)
print(w %>% mutate(across(where(is.numeric), ~ round(.x, 1))), width = 200)

pct <- function(x) sprintf("%.0f", x)
other_cell <- function(o, s) ifelse(round(s) >= 1, sprintf("%s <span class=\"sub\">(sea %s)</span>", pct(o), pct(s)), pct(o))
row_html <- function(r, cls) sprintf(
  "<tr class=\"%s\"><th scope=\"row\">%s</th><td>%s</td><td>%s</td><td>%s</td><td>%s</td><td>%s</td><td>%s</td></tr>",
  cls, trimws(paste(r$area_code, r$area_name)), pct(r$Residential), pct(r$`Commercial / business`),
  pct(r$`Parks / recreation`), pct(r$`Transport / utilities`), other_cell(r$Other, r$sea),
  ifelse(r$area_type == "Mean", sprintf("%.1f", r$bus), sprintf("%d", as.integer(r$bus))))
rows <- vapply(seq_len(nrow(w)), function(i) {
  r <- w[i, ]
  cls <- c(TEL4 = "tel4", Control = "ctrl", Mean = "mean")[[r$area_type]]
  if (r$area_code == "C1") cls <- paste(cls, "first-ctrl")
  row_html(r, cls)
}, character(1))
html <- paste0('<!doctype html>
<html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width, initial-scale=1">
<title>Control comparability table</title>
<style>
:root { --text:#233D46; --muted:#5A6B70; --rule:#C9D2D5; --ctrl:#B59A6A; --treat:#287F8C; --bg:#ffffff; }
body { background:var(--bg); color:var(--text); font-family: "Helvetica Neue", Arial, sans-serif; margin:24px 16px; }
table { border-collapse:collapse; font-size:13px; max-width:720px; width:100%; }
caption { text-align:left; font-size:13px; margin-bottom:8px; line-height:1.4; }
th, td { padding:4px 8px; }
thead th { border-top:1.5px solid var(--text); border-bottom:1px solid var(--text); font-weight:600; text-align:right; vertical-align:bottom; }
thead th:first-child, tbody th { text-align:left; font-weight:normal; }
td { text-align:right; font-variant-numeric:tabular-nums; white-space:nowrap; }
tbody th { white-space:nowrap; }
tr.tel4 th { border-left:3px solid var(--treat); }
tr.ctrl th { border-left:3px solid var(--ctrl); }
tr.first-ctrl th, tr.first-ctrl td { border-top:1px solid var(--rule); }
tr.mean th, tr.mean td { border-top:1px solid var(--text); border-bottom:1.5px solid var(--text); font-weight:600; }
.sub { color:var(--muted); font-size:11px; }
.note { font-size:11px; color:var(--muted); max-width:720px; line-height:1.45; margin-top:8px; }
</style></head><body>
<table>
<caption><b>Table X.</b> Planned land use (% of the full 800 m circle) and bus stops within 800 m: seven TEL4 stations and the two comparison areas.</caption>
<thead><tr><th>Area</th><th>Residential</th><th>Commercial / business</th><th>Parks / recreation</th><th>Transport / utilities</th><th>Other<sup>a</sup></th><th>Bus stops<sup>b</sup></th></tr></thead>
<tbody>
', paste(rows, collapse = "\n"), '
</tbody></table>
<p class="note"><sup>a</sup> Residential mixed use, education, civic / community, water body, reserve / other, and area with no zoning polygon; sea (no zoning polygon outside MP2019 subzone land) shown in brackets. Display groups as in Figure 1. Shares may not sum to 100 because of rounding.<br>
<sup>b</sup> Stops in the LTA DataMall BusStops snapshot of 26 Nov 2023 within 800 m straight-line distance of the area centre; adjacent TEL4 circles overlap, so stops can be counted for more than one station.<br>
Centres: TEL4 = centroid of the URA MP2025 station outline; Serangoon Gardens = bus stop 66271 (Serangoon Gdn Circus); West Coast / Clementi West = bus stop 17041 (Blk 726 Clementi West Mkt). EPSG:3414.
Land use is URA Master Plan 2025 (gazetted Dec 2025), which postdates the June 2024 opening; contextual comparison only.</p>
</body></html>')
writeLines(html, out_html)
message("Saved ", out_csv, "\nSaved ", out_mrt, "\nSaved ", out_html)
