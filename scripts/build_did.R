# TEL4 bus-stop difference-in-differences (Table 1) -- PROVISIONAL panel by Zhiyi, 2026-11-11.
# Run: Rscript scripts/build_did.R
#
# Steps: (1) sum weekday tap-ins (ORIGIN) and tap-outs (DESTINATION) per bus stop and month
# from the 24 LTA bus OD files (cached); (2) build treated (TEL4 800 m / 400 m) and control
# (66271 Serangoon Gdn Circus, 17041 Clementi West Mkt) stop sets; (3) divide by working
# weekdays net of public holidays; (4) two-way FE DiD with stop-clustered SEs; (5) export.
# fixest/sandwich are not installed, so the model is lm() with stop and month dummies and a
# hand-coded CR1 cluster-robust variance (same small-sample rule as fixest: G/(G-1)*(N-1)/(N-K),
# stop FE nested in clusters not counted in K; p-values from t with G-1 df).

suppressPackageStartupMessages({
  library(data.table)
  library(sf)
  library(jsonlite)
})

# ---------------------------------------------------------------- PARAMETERS
argument <- grep("^--file=", commandArgs(), value = TRUE)
root <- if (length(argument)) dirname(dirname(normalizePath(sub("^--file=", "", argument)))) else
  "."
od_dir        <- file.path(root, "data", "raw", "lta_od")
snapshot_dir  <- file.path(root, "data", "raw", "bus_stops_20231126")
assign_csv    <- file.path(root, "data", "derived", "bus_stop_tel4_assignment.csv")
centres_file  <- file.path(root, "data", "derived", "tel4_station_centres.geojson")
od_cache      <- file.path(root, "data", "derived", "did_od_stop_month_weekday.csv")   # all stops
panel_out     <- file.path(root, "data", "derived", "did_panel_provisional.csv")
out_dir       <- file.path(root, "output", "tables")

# Leave empty to use the self-built panel. Fill in an external panel path to switch. Expected columns:
# area, station_code, bus_stop_code, month (YYYY-MM), treated, post, excluded,
# daily_tap_in, daily_tap_out, radius (one block of rows per radius: 800 and 400).
external_panel <- ""

control_anchors <- c(CTRL_SERANGOON = "66271", CTRL_CLEMENTI = "17041")
radius_main <- 800
radius_sens <- 400
epsg <- 3414L
opening_date <- as.Date("2024-06-23")

pre_main  <- c("2024-02", "2024-03", "2024-04", "2024-05")
post_main <- sprintf("2024-%02d", 7:12)
pre_alt   <- c("2023-10", "2023-11", "2023-12", "2024-02", "2024-03", "2024-04", "2024-05")  # no Jan
excluded_months_note <- c("2024-01" = "isolated network-wide spike", "2024-06" = "opening transition")
drop_month_col3 <- "2024-09"   # EWL disruption 25-30 Sep 2024

# Gazetted public holidays incl. observed (in-lieu) days; Saturday holidays have no in-lieu day.
# Sources: MOM revised 2023 dates (Vesak moved to 2 Jun), MOM Polling Day 1 Sep 2023,
# MOM public holidays for 2024 (links in README.md).
holidays <- data.table(
  date = as.Date(c(
    "2023-01-02", # New Year's Day (Sun 1 Jan) observed
    "2023-01-23", "2023-01-24", # CNY Mon 23 Jan; Sun 22 Jan observed Tue 24 Jan
    "2023-04-07", # Good Friday   (Hari Raya Puasa Sat 22 Apr: no weekday effect)
    "2023-05-01", # Labour Day
    "2023-06-02", # Vesak Day (revised)
    "2023-06-29", # Hari Raya Haji
    "2023-08-09", # National Day
    "2023-09-01", # Polling Day
    "2023-11-13", # Deepavali (Sun 12 Nov) observed
    "2023-12-25", # Christmas
    "2024-01-01", # New Year's Day
    "2024-02-12", # CNY (Sat 10 / Sun 11 Feb) observed Mon 12 Feb
    "2024-03-29", # Good Friday
    "2024-04-10", # Hari Raya Puasa
    "2024-05-01", # Labour Day
    "2024-05-22", # Vesak Day
    "2024-06-17", # Hari Raya Haji
    "2024-08-09", # National Day
    "2024-10-31", # Deepavali
    "2024-12-25"  # Christmas
  )))
stopifnot(!any(format(holidays$date, "%u") %in% c("6", "7")))

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
# The Jan 2024 bus OD file has no duplicate rows and one YEAR_MONTH, but 99.999% of its
# TOTAL_TRIPS values are even (about 42% in other months), and its stop totals are exactly 2x
# a teammate's LTA transport-node totals. Halve it. Jan 2024 stays outside every model window.
od_month_scale <- c("2024-01" = 0.5)
months_all <- format(seq(as.Date("2023-01-01"), as.Date("2024-12-01"), by = "month"), "%Y-%m")

# ---------------------------------------------------------------- 1. OD -> stop x month (cached)
if (!file.exists(od_cache)) {
  agg <- rbindlist(lapply(months_all, function(m) {
    f <- file.path(od_dir, sprintf("origin_destination_bus_%s.csv", gsub("-", "", m)))
    x <- fread(f, select = c("YEAR_MONTH", "DAY_TYPE", "ORIGIN_PT_CODE",
                             "DESTINATION_PT_CODE", "TOTAL_TRIPS"),
               colClasses = list(character = c("YEAR_MONTH", "DAY_TYPE", "ORIGIN_PT_CODE",
                                               "DESTINATION_PT_CODE")), showProgress = FALSE)
    stopifnot(all(x$YEAR_MONTH == m))
    x <- x[DAY_TYPE == "WEEKDAY"]
    o <- x[, .(tap_in = sum(TOTAL_TRIPS, na.rm = TRUE)), by = .(bus_stop_code = ORIGIN_PT_CODE)]
    d <- x[, .(tap_out = sum(TOTAL_TRIPS, na.rm = TRUE)), by = .(bus_stop_code = DESTINATION_PT_CODE)]
    r <- merge(o, d, by = "bus_stop_code", all = TRUE)
    r[, month := m]
    if (m %in% names(od_month_scale)) r[, `:=`(tap_in = tap_in * od_month_scale[[m]],
                                               tap_out = tap_out * od_month_scale[[m]])]
    message(m, ": ", nrow(x), " weekday OD rows, ", nrow(r), " stops")
    r
  }))
  agg[is.na(tap_in), tap_in := 0][is.na(tap_out), tap_out := 0]
  fwrite(agg, od_cache)
}
od <- fread(od_cache, colClasses = list(character = c("bus_stop_code", "month")))
stopifnot(all(nchar(od$bus_stop_code) == 5L))

# Working weekdays per month.
days <- data.table(date = seq(as.Date("2023-01-01"), as.Date("2024-12-31"), by = "day"))
days <- days[!format(date, "%u") %in% c("6", "7") & !date %in% holidays$date]
wd <- days[, .(working_days = .N), by = .(month = format(date, "%Y-%m"))]

# ---------------------------------------------------------------- 2. stop sets
pages <- list.files(snapshot_dir, pattern = "^response_[0-9]+\\.json$", full.names = TRUE)
snap <- rbindlist(lapply(pages, function(p) {
  v <- fromJSON(p, simplifyVector = TRUE)$value
  data.table(bus_stop_code = as.character(v$BusStopCode), bus_stop_desc = v$Description,
             lat = as.numeric(v$Latitude), lon = as.numeric(v$Longitude))
}))
snap <- snap[grepl("^[0-9]{5}$", bus_stop_code) & !is.na(lat) & lat > 1.15 & lat < 1.48 &
               lon > 103.6 & lon < 104.1]
snap <- snap[!bus_stop_code %in% bus_stop_code[duplicated(bus_stop_code)]]
snap_sf <- st_transform(st_as_sf(snap, coords = c("lon", "lat"), crs = 4326), epsg)
centres <- st_transform(st_read(centres_file, quiet = TRUE), epsg)
d_tel4 <- apply(matrix(as.numeric(st_distance(snap_sf, centres)), nrow = nrow(snap_sf)), 1, min)

ctrl <- rbindlist(lapply(names(control_anchors), function(a) {
  i <- which(snap$bus_stop_code == control_anchors[[a]]); stopifnot(length(i) == 1L)
  dist <- as.numeric(st_distance(snap_sf, snap_sf[i, ]))
  keep <- dist <= radius_main
  data.table(area = a, station_code = a, bus_stop_code = snap$bus_stop_code[keep],
             dist_m = dist[keep], dist_tel4 = d_tel4[keep])
}))
stopifnot(!anyDuplicated(ctrl$bus_stop_code))
n_ctrl_near_tel4 <- sum(ctrl$dist_tel4 <= radius_main)
stopifnot(n_ctrl_near_tel4 == 0L)

tr <- fread(assign_csv, colClasses = list(character = "bus_stop_code"))
stopifnot(nrow(tr) == 122L)
stops <- rbind(
  tr[, .(area = nearest_station_name, station_code = nearest_station_code, bus_stop_code,
         dist_m, treated = 1L)],
  ctrl[, .(area, station_code, bus_stop_code, dist_m, treated = 0L)])

# ---------------------------------------------------------------- 3. self-built panel
grid <- CJ(bus_stop_code = stops$bus_stop_code, month = months_all)
pan <- merge(grid, od, by = c("bus_stop_code", "month"), all.x = TRUE)
pan[is.na(tap_in), tap_in := 0][is.na(tap_out), tap_out := 0]
pan <- merge(pan, wd, by = "month")
pan[, `:=`(daily_tap_in = tap_in / working_days, daily_tap_out = tap_out / working_days)]
pan <- merge(stops, pan, by = "bus_stop_code")

balanced_stops <- function(p, months) {
  s <- p[month %in% months, .(ok = .N == length(months) && all(daily_tap_in > 0) &&
                                all(daily_tap_out > 0)), by = bus_stop_code]
  s[ok == TRUE, bus_stop_code]
}
window_main <- c(pre_main, post_main)
bal_main <- balanced_stops(pan, window_main)

build_panel <- function(r) {
  p <- pan[dist_m <= r & month %in% months_all[months_all >= "2023-10"]]
  p[, `:=`(radius = r, post = as.integer(month >= "2024-07"),
           excluded = !(month %in% window_main) | !(bus_stop_code %in% bal_main))]
  p[]
}
panel_self <- rbind(build_panel(radius_main), build_panel(radius_sens))
panel_self <- panel_self[, .(area, station_code, bus_stop_code, month, treated, post, excluded,
                             daily_tap_in = round(daily_tap_in, 4),
                             daily_tap_out = round(daily_tap_out, 4), radius)]
setorder(panel_self, radius, treated, station_code, bus_stop_code, month)
if (!file.exists(panel_out)) fwrite(panel_self, panel_out) else
  message("Panel exists, not overwriting: ", panel_out)

panel <- if (nzchar(external_panel)) {
  message("Using external panel: ", external_panel)
  fread(external_panel, colClasses = list(character = c("bus_stop_code", "month")))
} else panel_self
panel[, excluded := as.logical(excluded)]

# ---------------------------------------------------------------- 4. model
cluster_fit <- function(d, yvar, terms) {
  d <- copy(d)
  d[, y := log(get(yvar))]
  f <- as.formula(paste("y ~", paste(terms, collapse = " + "), "+ factor(bus_stop_code) + factor(month)"))
  m <- lm(f, data = d)
  X <- model.matrix(m); keep <- !is.na(coef(m)); X <- X[, keep, drop = FALSE]
  u <- resid(m); g <- d$bus_stop_code
  bread <- solve(crossprod(X))
  S <- rowsum(X * u, g)
  meat <- crossprod(S)
  G <- length(unique(g)); N <- nrow(X)
  K <- ncol(X) - (length(unique(g)) - 1L)       # stop FE nested in clusters
  V <- bread %*% meat %*% bread * G / (G - 1) * (N - 1) / (N - K)
  b <- coef(m)[terms]; se <- sqrt(diag(V)[terms])
  data.table(term = terms, beta = b, se = se, p = 2 * pt(-abs(b / se), df = G - 1),
             pct = exp(b) - 1, n_stops = G, n_obs = N,
             n_treated = uniqueN(d[treated == 1, bus_stop_code]),
             n_control = uniqueN(d[treated == 0, bus_stop_code]))
}
sample_of <- function(r, months = window_main, rebalance = FALSE) {
  d <- panel[radius == r & month %in% months]
  if (rebalance) d <- d[bus_stop_code %in% balanced_stops(d, months)] else d <- d[excluded == FALSE]
  d[, tp := treated * post]
}

specs <- list(
  "(1) 800 m"           = list(d = sample_of(radius_main), y = "daily_tap_in"),
  "(2) 400 m"           = list(d = sample_of(radius_sens), y = "daily_tap_in"),
  "(3) 800 m, excl. Sep 2024" = list(d = sample_of(radius_main)[month != drop_month_col3], y = "daily_tap_in"),
  "(4) 800 m, tap-out"  = list(d = sample_of(radius_main), y = "daily_tap_out"),
  "(A) 800 m, pre Oct 2023-May 2024" = list(
    d = sample_of(radius_main, c(pre_alt, post_main), rebalance = TRUE), y = "daily_tap_in"))
tab <- rbindlist(lapply(names(specs), function(s) {
  cbind(model = s, outcome = specs[[s]]$y, cluster_fit(specs[[s]]$d, specs[[s]]$y, "tp"))
}))
tab[, sig := fifelse(p < 0.01, "***", fifelse(p < 0.05, "**", fifelse(p < 0.1, "*", "")))]
print(tab)
fwrite(tab[, -"term"], file.path(out_dir, "table1_did.csv"))

# Station-specific effects (800 m, tap-in): one treated x post term per TEL4 station.
dh <- copy(specs[[1]]$d)
st_codes <- sort(unique(dh[treated == 1, station_code]))
for (s in st_codes) dh[, (paste0("tp_", s)) := as.integer(station_code == s) * post]
het <- cluster_fit(dh, "daily_tap_in", paste0("tp_", st_codes))
het[, `:=`(station_code = sub("tp_", "", term),
           n_stops_station = sapply(st_codes, function(s) uniqueN(dh[station_code == s, bus_stop_code])))]
het <- merge(het, unique(dh[treated == 1, .(station_code, area)]), by = "station_code")
fwrite(het[, .(station_code, station_name = area, beta, se, p, pct, n_stops_station,
               n_stops_model = n_stops, n_obs)], file.path(out_dir, "did_by_station.csv"))
print(het[, .(station_code, area, beta, se, p, pct, n_stops_station)])

# ---------------------------------------------------------------- 5. diagnostics
counts <- rbindlist(lapply(c(radius_main, radius_sens), function(r) {
  p <- panel[radius == r & month == window_main[1]]
  b <- sample_of(r)
  p[, .(radius = r, candidate = .N), by = .(treated, station_code)][
    b[, .(kept = uniqueN(bus_stop_code)), by = .(treated, station_code)], on = c("treated", "station_code")][
      , dropped := candidate - kept][]
}))
print(counts)
fwrite(counts, file.path(out_dir, "did_stop_counts.csv"))

# Zero / missing weekday stop-months among candidates in the main window.
zeros <- panel[radius == radius_main & month %in% window_main,
               .(stop_months = .N, zero_tap_in = sum(daily_tap_in == 0),
                 zero_tap_out = sum(daily_tap_out == 0)), by = treated]
print(zeros)

# Pre-period parallel-trend check: mean log daily tap-in by group and month, balanced 800 m stops.
pre_d <- panel[radius == radius_main & bus_stop_code %in% balanced_stops(panel[radius == radius_main],
                                                                       c(pre_alt, post_main)) &
                 month %in% c(pre_alt, post_main)]
trend <- dcast(pre_d[, .(mean_log = mean(log(daily_tap_in)), mean_daily = mean(daily_tap_in)),
                     by = .(month, grp = fifelse(treated == 1, "treated", "control"))],
               month ~ grp, value.var = c("mean_log", "mean_daily"))
trend[, gap_log := mean_log_treated - mean_log_control]
print(trend)
fwrite(trend, file.path(out_dir, "did_pretrend_check.csv"))
# Placebo: linear differential trend in the pre-period only (alt window, so 7 months).
pl <- pre_d[month %in% pre_alt]
pl[, t := match(month, months_all)]
pl[, tt := treated * t]
placebo <- cluster_fit(pl, "daily_tap_in", "tt")
print(placebo)
# Placebo with the main window: fake opening at Apr 2024 inside Feb-May 2024.
pf <- sample_of(radius_main, pre_main)
pf[, tp := treated * as.integer(month >= "2024-04")]
placebo2 <- cluster_fit(pf, "daily_tap_in", "tp")
print(placebo2)

write_json(list(
  cross_check = paste("Treated and control areas cross-checked against a teammate's LTA transport-node",
    "aggregates (monthly totals by area): differences < 0.12% in every",
    "month except Jan 2024. Jan 2024 bus OD values were exactly 2x and are halved (od_month_scale)."),
  built = format(Sys.time(), tz = "Asia/Singapore", usetz = TRUE),
  panel_source = if (nzchar(external_panel)) external_panel else "self-built provisional",
  control_stops_800 = as.list(table(ctrl$area)),
  control_stops_400 = as.list(table(ctrl[dist_m <= radius_sens, area])),
  control_stops_within_800m_of_TEL4 = n_ctrl_near_tel4,
  min_dist_control_to_TEL4_m = round(min(ctrl$dist_tel4)),
  zero_stop_months_main_window = zeros, stop_counts = counts,
  placebo_linear_pretrend = placebo, placebo_fake_opening_apr2024 = placebo2,
  holidays = format(holidays$date), working_days = wd
), file.path(root, "metadata", "did_verification.json"), pretty = TRUE, auto_unbox = TRUE, digits = 6)

# ---------------------------------------------------------------- 6. formatted Table 1 (HTML)
suppressPackageStartupMessages(library(kableExtra))
t4 <- tab[1:4]
fmt <- function(x, d = 3) formatC(x, format = "f", digits = d)
pfmt <- function(p) ifelse(p < 0.001, "<0.001", formatC(p, format = "f", digits = 3))
body <- data.frame(
  row = c("Treated × Post (β)", "", "p-value", "Effect, exp(β) − 1",
          "Bus stops (treated / control)", "Observations"),
  rbind(paste0(fmt(t4$beta), t4$sig), paste0("(", fmt(t4$se), ")"), pfmt(t4$p),
        paste0(formatC(100 * t4$pct, format = "f", digits = 1), "%"),
        paste0(t4$n_stops, " (", t4$n_treated, " / ", t4$n_control, ")"),
        format(t4$n_obs, big.mark = ",")), check.names = FALSE)
names(body) <- c("", "(1) 800 m", "(2) 400 m", "(3) 800 m, excl. Sep 2024", "(4) 800 m, tap-out")
html <- kbl(body, format = "html", escape = TRUE, align = c("l", rep("c", 4)),
            caption = "Table 1. Difference-in-differences estimates of TEL4 opening on weekday bus-stop demand (PROVISIONAL panel)") |>
  kable_classic(full_width = FALSE, html_font = "Arial") |>
  add_header_above(c(" " = 1, "log daily tap-ins" = 3, "log daily tap-outs" = 1)) |>
  row_spec(0, bold = TRUE) |>
  footnote(general = paste(
    "Two-way fixed effects (bus stop, month); standard errors clustered by bus stop in parentheses (CR1).",
    "Outcome: weekday trips per working weekday (public holidays removed), LTA bus OD data.",
    "Pre: Feb–May 2024; post: Jul–Dec 2024; Jan and Jun 2024 excluded. Treated: stops within 800 m (400 m)",
    "of the seven TEL4 stations TE23–TE29; control: stops within 800 m (400 m) of stops 66271 and 17041.",
    "Balanced panel of stops with weekday records in every window month.",
    "*** p<0.01, ** p<0.05, * p<0.1."), general_title = "Note: ", footnote_as_chunk = TRUE)
# pandoc is not installed, so write a plain standalone HTML page instead of save_kable().
writeLines(c("<!doctype html><html><head><meta charset='utf-8'><title>Table 1 DiD</title>",
             "<style>body{font-family:Arial;margin:24px;color:#233D46} table{font-size:13px}</style>",
             "</head><body>", as.character(html), "</body></html>"),
           file.path(out_dir, "table1_did.html"))
