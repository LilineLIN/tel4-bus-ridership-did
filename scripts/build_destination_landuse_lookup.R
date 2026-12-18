# Destination land-use lookup tables for Figures 3-5 (MRT OD and bus OD destinations).
# One row per bus stop (all of Singapore) and one row per MRT/LRT OD code, giving the share
# of a 400 m straight-line circle in each Figure 1 display group (URA MP2025 land use).
# Method follows build_study_area.R / build_control_landuse.R: EPSG:3414, nQuadSegs = 64,
# denominator = full circle, area without a zoning polygon split into sea (outside MP2019
# subzone land) and land. MRT centres = centroid of the union of URA MP2025 station outlines
# with the same name (as for the TEL4 centres).
# Inputs : data/raw/{MasterPlan2025LandUseLayer, MasterPlan2025RailStationLayer,
#          MasterPlan2019SubzoneBoundary}.geojson, data/raw/bus_stops_20231126/,
#          data/derived/mrt_code_station_crosswalk.csv (hand-made: OD code -> station name),
#          data/raw/lta_od/origin_destination_train_*.csv (to list every OD code)
# Outputs: data/derived/landuse_400m_bus_stops.csv, landuse_400m_mrt_stations.csv,
#          tel4_400m_lookup_check.csv, metadata/destination_landuse_lookup_verification.json
# Run: Rscript scripts/build_destination_landuse_lookup.R

suppressPackageStartupMessages({
  library(sf); library(dplyr); library(readr); library(jsonlite); library(tidyr)
})
argument <- grep("^--file=", commandArgs(), value = TRUE)
root <- dirname(dirname(normalizePath(sub("^--file=", "", argument))))
raw <- file.path(root, "data", "raw"); derived <- file.path(root, "data", "derived")
od_dir <- file.path(root, "data", "raw", "lta_od")
epsg <- 3414L; radius <- 400
out_bus <- file.path(derived, "landuse_400m_bus_stops.csv")
out_mrt <- file.path(derived, "landuse_400m_mrt_stations.csv")
out_chk <- file.path(derived, "tel4_400m_lookup_check.csv")
out_audit <- file.path(root, "metadata", "destination_landuse_lookup_verification.json")
for (f in c(out_bus, out_mrt, out_chk, out_audit))
  if (file.exists(f) && !("--overwrite" %in% commandArgs())) stop("Output exists, not overwriting: ", f)
sf_use_s2(FALSE)

# 1. Bus stops: same reading and anomaly rules as build_bus_stop_assignment.R ---------------
pages <- list.files(file.path(raw, "bus_stops_20231126"), pattern = "^response_[0-9]+\\.json$", full.names = TRUE)
stopifnot(length(pages) == 11L)
stops_raw <- bind_rows(lapply(pages, function(p) {
  v <- fromJSON(p, simplifyVector = TRUE)$value
  tibble(bus_stop_code = as.character(v$BusStopCode), road_name = v$RoadName,
         description = v$Description, lat = as.numeric(v$Latitude), lon = as.numeric(v$Longitude))
}))
stops_raw <- stops_raw %>% mutate(anomaly = case_when(
  is.na(bus_stop_code) | !grepl("^[0-9]{5}$", bus_stop_code) ~ "invalid_code",
  is.na(lat) | is.na(lon) ~ "missing_coordinates",
  lat == 0 | lon == 0 ~ "zero_coordinates",
  lat < 1.15 | lat > 1.48 | lon < 103.6 | lon > 104.1 ~ "outside_singapore_bbox",
  TRUE ~ NA_character_))
dup <- stops_raw$bus_stop_code[duplicated(stops_raw$bus_stop_code)]
stops_raw$anomaly[is.na(stops_raw$anomaly) & stops_raw$bus_stop_code %in% dup] <- "duplicate_code"
bus_excluded <- filter(stops_raw, !is.na(anomaly))
stops <- stops_raw %>% filter(is.na(anomaly)) %>% select(-anomaly) %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326, remove = FALSE) %>% st_transform(epsg)

# 2. MRT/LRT: every code in the train OD files -> station name -> URA outline centroid ----
od_files <- list.files(od_dir, pattern = "^origin_destination_train_[0-9]{6}\\.csv$", full.names = TRUE)
od_codes <- bind_rows(lapply(od_files, function(f) {
  d <- read_csv(f, col_types = cols(.default = col_character()),
                col_select = c(ORIGIN_PT_CODE, DESTINATION_PT_CODE))
  tibble(pt_code = unique(c(d$ORIGIN_PT_CODE, d$DESTINATION_PT_CODE)),
         month = sub(".*_([0-9]{6})\\.csv$", "\\1", f))
})) %>% group_by(pt_code) %>%
  summarise(od_months = n(), first_month = min(month), last_month = max(month), .groups = "drop")
crosswalk <- read_csv(file.path(derived, "mrt_code_station_crosswalk.csv"), col_types = "cc")
norm <- function(x) {
  x <- toupper(trimws(x)); x <- sub(" INTERCHANGE$", "", x); x <- gsub("-", " ", x)
  # Spellings that differ between LTA station names and the URA layer.
  recode(x, "GARDENS BY THE BAY" = "GARDEN BY THE BAY", "JELAPANG" = "JELEPANG")
}
rail <- st_read(file.path(raw, "MasterPlan2025RailStationLayer.geojson"), quiet = TRUE) %>%
  st_transform(epsg) %>% st_make_valid() %>% mutate(key = norm(NAME))
outlines <- rail %>% group_by(key) %>%
  summarise(rail_type = paste(sort(unique(RAIL_TYPE)), collapse = "+"), n_outlines = n(), .groups = "drop")
mrt_centres <- suppressWarnings(st_centroid(outlines))
cw <- crosswalk %>% mutate(key = norm(station_name))
unmatched_codes <- setdiff(od_codes$pt_code, cw$pt_code)                    # code missing from crosswalk
unmatched_names <- setdiff(cw$key[cw$pt_code %in% od_codes$pt_code], mrt_centres$key)  # name missing in URA
if (length(unmatched_names)) message("Not in URA rail layer: ", paste(unmatched_names, collapse = ", "))
stations_used <- filter(mrt_centres, key %in% cw$key[cw$pt_code %in% od_codes$pt_code]) %>%
  mutate(centre_method = "Centroid of URA MP2025 station outline(s)")
# FORT CANNING (DT20) has no outline in the MP2025 rail layer. Proxy: midpoint of the two LTA
# bus stops named after the station (04331 BEF FORT CANNING STN, 04339 FORT CANNING STN EXIT B).
if ("FORT CANNING" %in% unmatched_names) {
  fc <- stops %>% filter(bus_stop_code %in% c("04331", "04339"))
  stopifnot(nrow(fc) == 2L)
  fc_pt <- st_sf(key = "FORT CANNING", rail_type = "MRT", n_outlines = 0L,
                 centre_method = "Proxy: midpoint of bus stops 04331 and 04339 (no URA outline)",
                 geometry = st_centroid(st_union(st_geometry(fc))))
  stations_used <- rbind(stations_used, fc_pt)
  unmatched_names <- setdiff(unmatched_names, "FORT CANNING")
  proxy_names <- "FORT CANNING"
} else proxy_names <- character(0)

# 3. Circles ----------------------------------------------------------------------------------
pts <- rbind(stops %>% transmute(id = paste0("B", bus_stop_code)),
             stations_used %>% transmute(id = paste0("M", key)))
buffers <- st_buffer(pts, radius, nQuadSegs = 64L)
buffers$buffer_area_m2 <- as.numeric(st_area(buffers))

# 4. Land use (whole island) with the Figure 1 display groups -------------------------------
group_lu <- function(x) {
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
message("Reading the full MP2025 land-use layer...")
landuse <- st_read(file.path(raw, "MasterPlan2025LandUseLayer.geojson"), quiet = TRUE) %>%
  select(LU_DESC) %>% st_transform(epsg) %>% st_make_valid() %>%
  mutate(group = group_lu(LU_DESC))
landuse <- landuse[!st_is_empty(landuse), ]
lu_groups <- distinct(st_drop_geometry(landuse), LU_DESC, group) %>% arrange(group, LU_DESC)
land <- st_union(st_read(file.path(raw, "MasterPlan2019SubzoneBoundary.geojson"), quiet = TRUE) %>%
                   st_transform(epsg) %>% st_make_valid())
land_parts <- st_cast(land, "POLYGON")

groups <- c("Residential", "Residential mixed use", "Commercial / business", "Education",
            "Civic / community", "Parks / recreation", "Transport / utilities", "Water body",
            "Reserve / other", "Sea (no zoning polygon)", "Land (no zoning polygon)")
cols <- c("pct_residential", "pct_residential_mixed_use", "pct_commercial_business", "pct_education",
          "pct_civic_community", "pct_parks_recreation", "pct_transport_utilities", "pct_water_body",
          "pct_reserve_other", "pct_sea_no_zoning", "pct_land_no_zoning")
names(cols) <- groups

message("Intersecting ", nrow(buffers), " circles with land use...")
cand <- st_intersects(buffers, landuse)
cand_land <- st_intersects(buffers, land_parts)
lu_geom <- st_geometry(landuse); lu_grp <- landuse$group; bgeom <- st_geometry(buffers)
one <- function(i) {
  b <- bgeom[i]; k <- cand[[i]]
  if (length(k)) {
    pieces <- suppressWarnings(st_intersection(lu_geom[k], b))
    a <- as.numeric(st_area(pieces))
    by_group <- tapply(a, lu_grp[k], sum)
    zoned <- st_union(pieces)
    overlap <- sum(a) - as.numeric(st_area(zoned))
    # Overlapping source polygons (rare): rescale so the zoned shares sum to the union area.
    if (overlap > 1) by_group <- by_group * as.numeric(st_area(zoned)) / sum(a)
    gap <- st_difference(b, zoned)
  } else { by_group <- numeric(0); overlap <- 0; gap <- b }
  gap_m2 <- if (length(gap)) as.numeric(sum(st_area(gap))) else 0
  gap_land <- if (length(gap) && length(cand_land[[i]]))
    as.numeric(sum(st_area(suppressWarnings(st_intersection(gap, land_parts[cand_land[[i]]]))))) else 0
  v <- setNames(numeric(length(groups)), groups)
  v[names(by_group)] <- by_group
  v["Sea (no zoning polygon)"] <- max(0, gap_m2 - gap_land)
  v["Land (no zoning polygon)"] <- gap_land
  c(v, overlap_m2 = overlap)
}
res <- parallel::mclapply(seq_len(nrow(buffers)), one, mc.cores = max(1L, parallel::detectCores() - 2L))
bad <- vapply(res, inherits, logical(1), "try-error")
stopifnot(!any(bad))
m <- do.call(rbind, res)
shares <- as_tibble(100 * m[, groups] / buffers$buffer_area_m2) %>% setNames(cols[groups])
shares$id <- buffers$id
shares$total <- rowSums(shares[, cols])
shares$overlap_m2 <- m[, "overlap_m2"]
if (Sys.getenv("LOOKUP_DEBUG") != "") saveRDS(list(m = m, shares = shares, buffers = buffers), Sys.getenv("LOOKUP_DEBUG"))
stopifnot(all(abs(shares$total - 100) < 0.5))

# Dominant use: largest land use, ignoring sea, unzoned land, water and transport/utilities.
use_cols <- cols[c("Residential", "Residential mixed use", "Commercial / business", "Education",
                   "Civic / community", "Parks / recreation", "Reserve / other")]
dom <- function(df, cs) { x <- as.matrix(df[, cs]); names(cs)[max.col(x, ties.method = "first")] }
shares$dominant_group <- dom(shares, use_cols)
shares$dominant_group[rowSums(shares[, use_cols]) == 0] <- NA
shares$dominant_group_all <- dom(shares, cols)
shares <- shares %>% mutate(across(all_of(unname(cols)), ~ round(.x, 2)))

# 5. Table A: bus stops -----------------------------------------------------------------------
in_land <- lengths(st_intersects(stops, land)) > 0
bus <- stops %>% st_drop_geometry() %>% mutate(id = paste0("B", bus_stop_code), on_sg_land = in_land) %>%
  left_join(shares, by = "id") %>%
  transmute(bus_stop_code, description, road_name, lon, lat, !!!syms(unname(cols)),
            dominant_group, dominant_group_all,
            note = case_when(!on_sg_land ~ "Stop outside MP2019 subzone land (e.g. Johor or coast); shares unreliable",
                             overlap_m2 > 50 ~ sprintf("MP2025 polygons overlap by %.0f m2 in the circle; zoned shares rescaled", overlap_m2),
                             TRUE ~ NA_character_)) %>%
  arrange(bus_stop_code)
write_csv(bus, out_bus, na = "")

# 6. Table B: MRT/LRT OD codes ----------------------------------------------------------------
mxy <- st_coordinates(st_transform(stations_used, 4326))
mshare <- stations_used %>% st_drop_geometry() %>%
  mutate(id = paste0("M", key), lon = mxy[, 1], lat = mxy[, 2]) %>% left_join(shares, by = "id")
mrt <- od_codes %>% left_join(cw, by = "pt_code") %>% left_join(mshare, by = "key") %>%
  transmute(pt_code, station_name, rail_type, centre_method, lon, lat, !!!syms(unname(cols)),
            dominant_group, dominant_group_all, od_months, first_month, last_month,
            n_ura_outlines = n_outlines,
            note = case_when(is.na(station_name) ~ "Code not in crosswalk",
                             is.na(lon) ~ "Station name not found in URA MP2025 rail layer",
                             key %in% proxy_names ~ "No URA outline; centre from nearby bus stops 04331/04339",
                             pt_code == "PB6/DT1" ~ "Typo of BP6/DT1 in the 2024-07 and 2024-08 OD files",
                             pt_code %in% c("DT10", "TE11") ~ "Stevens coded separately by line from 2024-07",
                             TRUE ~ NA_character_)) %>%
  arrange(pt_code)
write_csv(mrt, out_mrt, na = "")

# 7. Check: TEL4 stations vs tel4_landuse_by_station_radius.csv (400 m) -----------------------
old <- read_csv(file.path(derived, "tel4_landuse_by_station_radius.csv"), show_col_types = FALSE) %>%
  filter(radius_m == 400) %>% mutate(group = group_lu(LU_DESC)) %>%
  group_by(pt_code = station_code, group) %>% summarise(old_pct = sum(share_of_buffer_pct), .groups = "drop")
oldc <- read_csv(file.path(derived, "tel4_selected_stations.csv"), show_col_types = FALSE) %>%
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326) %>% st_transform(epsg)
newc <- mrt %>% filter(pt_code %in% paste0("TE", 23:29)) %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326) %>% st_transform(epsg) %>% arrange(pt_code)
centre_shift <- as.numeric(st_distance(newc, oldc[match(newc$pt_code, oldc$station_code), ], by_element = TRUE))
chk <- mrt %>% filter(pt_code %in% paste0("TE", 23:29)) %>%
  select(pt_code, station_name, all_of(unname(cols[1:9]))) %>%
  pivot_longer(-c(pt_code, station_name), names_to = "col", values_to = "new_pct") %>%
  mutate(group = names(cols)[match(col, cols)]) %>%
  left_join(old, by = c("pt_code", "group")) %>%
  mutate(old_pct = round(coalesce(old_pct, 0), 2), diff_pct_points = round(new_pct - old_pct, 2),
         centre_shift_m = round(centre_shift[match(pt_code, newc$pt_code)], 2)) %>%
  select(pt_code, station_name, group, new_pct, old_pct, diff_pct_points, centre_shift_m)
write_csv(chk, out_chk)

audit <- list(
  build_date_sgt = format(Sys.time(), tz = "Asia/Singapore", usetz = TRUE),
  radius_m = radius, analysis_crs = epsg, denominator = "full 400 m circle",
  bus_stop_records = nrow(stops_raw), bus_stops_written = nrow(bus),
  bus_stops_excluded = bus_excluded %>% select(bus_stop_code, description, anomaly),
  bus_stops_off_land = bus %>% filter(grepl("outside MP2019", note)) %>% select(bus_stop_code, description),
  train_od_files = basename(od_files), mrt_od_codes = nrow(od_codes), mrt_rows_written = nrow(mrt),
  mrt_codes_not_in_crosswalk = unmatched_codes, mrt_names_not_in_ura = unmatched_names,
  mrt_proxy_centres = proxy_names, circles_with_overlap_over_50m2 = shares$id[shares$overlap_m2 > 50],
  mrt_unique_centres = nrow(stations_used),
  max_source_overlap_m2 = max(shares$overlap_m2), max_abs_total_minus_100 = max(abs(shares$total - 100)),
  tel4_max_abs_diff_pct_points = max(abs(chk$diff_pct_points)), tel4_max_centre_shift_m = max(centre_shift),
  landuse_groups = lu_groups)
write_json(audit, out_audit, pretty = TRUE, auto_unbox = TRUE)

# Read back.
b2 <- read_csv(out_bus, col_types = cols(bus_stop_code = col_character()))
stopifnot(nrow(b2) == nrow(bus), all(nchar(b2$bus_stop_code) == 5L), !anyDuplicated(b2$bus_stop_code))
message("Bus stops: ", nrow(bus), " | MRT codes: ", nrow(mrt), " | unmatched: ",
        sum(!is.na(mrt$note) & grepl("not", mrt$note)), " | TEL4 max diff: ", max(abs(chk$diff_pct_points)))
