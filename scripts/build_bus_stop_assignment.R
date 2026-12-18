# Assign November 2023 reference bus stops to the nearest TEL4 station centre.
# Same reference centres as build_study_area.R: URA MP2025 station-outline centroids.
# Rules fixed by the group: EPSG:3414 straight-line metres; each stop goes to its single
# nearest station among the seven; only stops within 800 m of any station are written.
# Run: Rscript scripts/build_bus_stop_assignment.R
# The script stops instead of overwriting existing outputs; pass --overwrite to rebuild.

suppressPackageStartupMessages({
  library(sf)
  library(dplyr)
  library(readr)
  library(jsonlite)
})

argument <- grep("^--file=", commandArgs(), value = TRUE)
root <- dirname(dirname(normalizePath(sub("^--file=", "", argument))))
overwrite <- "--overwrite" %in% commandArgs(trailingOnly = TRUE)
raw <- file.path(root, "data", "raw")
derived <- file.path(root, "data", "derived")
snapshot_dir <- file.path(raw, "bus_stops_20231126")
out_csv <- file.path(derived, "bus_stop_tel4_assignment.csv")
out_audit <- file.path(root, "metadata", "bus_stop_assignment_verification.json")
epsg <- 3414L # SVY21; all distances in metres.
radius_main <- 800
radius_sens <- 400

for (f in c(out_csv, out_audit)) {
  if (file.exists(f) && !overwrite) stop("Output exists, not overwriting: ", f,
                                         "\nRe-run with --overwrite to rebuild.")
}

# 1. LTA DataMall BusStops snapshot of 26 Nov 2023 (course-provided data archive, folder _bus_stops/20231126),
#    stored as 11 pages of up to 500 records. Keep codes as text to preserve leading zeros.
pages <- list.files(snapshot_dir, pattern = "^response_[0-9]+\\.json$", full.names = TRUE)
stopifnot(length(pages) == 11L)
stops_raw <- bind_rows(lapply(pages, function(p) {
  v <- fromJSON(p, simplifyVector = TRUE)$value
  tibble(bus_stop_code = as.character(v$BusStopCode), road_name = v$RoadName,
         bus_stop_desc = v$Description, lat = as.numeric(v$Latitude),
         lon = as.numeric(v$Longitude), source_page = basename(p))
}))
n_raw <- nrow(stops_raw)

# Flag and exclude anomalies rather than repairing them.
stops_raw <- stops_raw %>% mutate(anomaly = case_when(
  is.na(bus_stop_code) | !grepl("^[0-9]{5}$", bus_stop_code) ~ "invalid_code",
  is.na(lat) | is.na(lon) ~ "missing_coordinates",
  lat == 0 | lon == 0 ~ "zero_coordinates",
  lat < 1.15 | lat > 1.48 | lon < 103.6 | lon > 104.1 ~ "outside_singapore_bbox",
  TRUE ~ NA_character_))
dup_codes <- stops_raw$bus_stop_code[duplicated(stops_raw$bus_stop_code)]
stops_raw$anomaly[is.na(stops_raw$anomaly) & stops_raw$bus_stop_code %in% dup_codes] <- "duplicate_code"
anomalies <- filter(stops_raw, !is.na(anomaly))
stops <- stops_raw %>% filter(is.na(anomaly)) %>% select(-anomaly) %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326, remove = FALSE) %>%
  st_transform(epsg)

# 2. The seven reference centres written by build_study_area.R.
centres <- st_read(file.path(derived, "tel4_station_centres.geojson"), quiet = TRUE) %>%
  st_transform(epsg) %>% arrange(station_code)
stopifnot(nrow(centres) == 7L, identical(centres$station_code, paste0("TE", 23:29)))

# 3. Straight-line distance matrix, stops x stations, in metres.
d <- st_distance(stops, centres)
d <- matrix(as.numeric(d), nrow = nrow(d))
ord <- t(apply(d, 1, order))
first <- ord[, 1]
second <- ord[, 2]
idx <- cbind(seq_len(nrow(d)), first)
idx2 <- cbind(seq_len(nrow(d)), second)
# Exact ties for the nearest station would make "nearest" arbitrary; check none exist.
stopifnot(all(d[idx2] - d[idx] > 1e-6))

assignment <- stops %>% st_drop_geometry() %>%
  mutate(nearest_station_code = centres$station_code[first],
         nearest_station_name = centres$station_name[first],
         dist_m = round(d[idx], 2),
         within_800 = d[idx] <= radius_main,
         within_400 = d[idx] <= radius_sens,
         n_stations_within_800 = rowSums(d <= radius_main),
         second_station_code = centres$station_code[second],
         second_dist_m = round(d[idx2], 2)) %>%
  filter(within_800) %>%
  arrange(nearest_station_code, dist_m) %>%
  select(bus_stop_code, bus_stop_desc, road_name, lon, lat, nearest_station_code,
         nearest_station_name, dist_m, within_800, within_400, n_stations_within_800,
         second_station_code, second_dist_m)
stopifnot(!anyDuplicated(assignment$bus_stop_code), all(assignment$n_stations_within_800 >= 1L))
write_csv(assignment, out_csv)

# 4. Summary and audit.
counts <- assignment %>% group_by(nearest_station_code, nearest_station_name) %>%
  summarise(stops_800 = n(), stops_400 = sum(within_400),
            multi_covered_800 = sum(n_stations_within_800 > 1), .groups = "drop")
print(counts)
anomalies_in_corridor <- anomalies %>% filter(!is.na(lat), !is.na(lon), lat != 0, lon != 0) %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326, remove = FALSE) %>% st_transform(epsg)
anomalies_near <- if (nrow(anomalies_in_corridor) > 0) {
  sum(apply(matrix(as.numeric(st_distance(anomalies_in_corridor, centres)),
                   nrow = nrow(anomalies_in_corridor)), 1, min) <= radius_main)
} else 0L
audit <- list(
  build_date_sgt = format(Sys.time(), tz = "Asia/Singapore", usetz = TRUE),
  snapshot = "LTA DataMall BusStops, course-provided data archive, folder _bus_stops/20231126, 11 JSON pages",
  snapshot_records = n_raw, records_used = nrow(stops),
  anomalies_excluded = nrow(anomalies),
  anomaly_types = as.list(table(anomalies$anomaly)),
  anomalies_within_800m = anomalies_near,
  analysis_crs = epsg, rule = "Nearest of seven station-outline centroids; straight-line metres",
  stops_within_800m = nrow(assignment), stops_within_400m = sum(assignment$within_400),
  stops_multi_covered_800m = sum(assignment$n_stations_within_800 > 1),
  per_station = counts
)
write_json(audit, out_audit, pretty = TRUE, auto_unbox = TRUE)

# Read back and verify.
check <- read_csv(out_csv, col_types = cols(bus_stop_code = col_character()))
stopifnot(nrow(check) == nrow(assignment), all(nchar(check$bus_stop_code) == 5L),
          all(check$dist_m <= radius_main), all(check$second_dist_m >= check$dist_m))
print(audit[c("snapshot_records", "records_used", "anomalies_excluded", "anomalies_within_800m",
              "stops_within_800m", "stops_within_400m", "stops_multi_covered_800m")])
