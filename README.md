# Did a new MRT line change bus use? TEL4 and bus ridership in Singapore

A spatial and difference-in-differences (DiD) analysis in R of how bus tap-ins changed around the seven Thomson–East Coast Line Stage 4 (TEL4) stations after they opened on 23 June 2024.

Group project for **AR5302 Fundamentals of Urban Analytics**, National University of Singapore (Semester 1, AY2026/27). Group members: Cai, Lin, Wang, Yu.
**This repository contains my part of the work (Lin Zhiyi):** the study area, the land-use spatial joins, the bus-stop assignment and the DiD model. Other members' code is not included.

![Study area and land use around the seven TEL4 stations](output/figures/fig1_study_area_landuse.png)

## Main result

Compared with two control areas without a new MRT line (Serangoon Gardens and Clementi West), average weekday bus tap-ins at stops within 800 m of a TEL4 station fell by about **20%** after opening.

| Model | Change in daily tap-ins | Stops (treated / control) |
|---|---|---|
| 800 m buffer (main) | −20.4% (p < 0.001) | 109 / 59 |
| 400 m buffer | −23.2% (p < 0.001) | 45 / 16 |
| 800 m, Sep 2024 excluded (EWL disruption) | −19.8% (p < 0.001) | 109 / 59 |
| 800 m, tap-outs | −20.9% (p < 0.001) | 109 / 59 |
| 800 m, longer pre-period | −19.1% (p < 0.001) | 109 / 59 |

Full table: [`output/tables/table1_did.csv`](output/tables/table1_did.csv). Results by station: [`did_by_station.csv`](output/tables/did_by_station.csv).

This is an aggregate, observational result. Tap-ins are trips, not unique people, and the data cannot show where individual riders moved.

## Method

1. **Study area.** The seven TEL4 stations (TE23 Tanjong Rhu to TE29 Bayshore) are taken from LTA's opening announcement. Station centres are centroids of URA Master Plan 2025 station outlines. Buffers of 800 m (main) and 400 m (sensitivity) use straight-line distance in SVY21 (EPSG:3414).
2. **Land-use join.** Each buffer is intersected with the URA Master Plan 2025 Land Use Layer (`sf::st_intersection`) to describe the land-use mix around each station and to compare treated and control areas.
3. **Bus-stop assignment.** Each bus stop within 800 m goes to its single nearest station, so overlapping buffers do not double-count stops.
4. **Panel.** Weekday tap-ins and tap-outs per stop per month come from LTA monthly origin-destination files. Totals are divided by working weekdays net of public holidays. Pre-period: Feb–May 2024. Post-period: Jul–Dec 2024. January 2024 (network-wide spike) and June 2024 (opening month) are left out.
5. **Model.** Two-way fixed-effects DiD on log daily tap-ins, with stop and month fixed effects and standard errors clustered by stop (CR1, coded by hand in base R).

![Marine Parade land-use join example](output/figures/02_marine_parade_landuse_join.png)

## Repository layout

```
scripts/   R pipeline (run in the order below) and a Python download helper
R/         shared ggplot theme for the group's figures
data/      only two small hand-made lookup tables; raw data is not included
output/    figures and result tables
metadata/  data sources, file hashes and R session info
```

## How to reproduce

Run from the repository root, in this order:

```
python3 scripts/download_sources.py           # URA layers from data.gov.sg
Rscript scripts/build_study_area.R
Rscript scripts/build_bus_stop_assignment.R
Rscript scripts/build_control_landuse.R
Rscript scripts/build_destination_landuse_lookup.R
Rscript scripts/build_did.R
Rscript scripts/build_fig1.R
```

R packages: `sf`, `dplyr`, `tidyr`, `readr`, `data.table`, `jsonlite`, `ggplot2`, `patchwork`, `kableExtra`. Built with R 4.6.1.

### Data (not included)

The raw files are too large for GitHub, and the LTA data are under LTA's own terms, so they are not committed. Place them as follows:

| Data | Source | Path |
|---|---|---|
| URA Master Plan 2025 Land Use Layer, Rail Station Layer; MP2019 Subzone Boundary | [data.gov.sg](https://data.gov.sg), Singapore Open Data Licence (downloaded by `download_sources.py`) | `data/raw/` |
| Monthly bus and train origin-destination files, Jan 2023–Dec 2024 | [LTA DataMall](https://datamall.lta.gov.sg) (passenger volume by origin-destination) | `data/raw/lta_od/` |
| Bus stop locations, snapshot of 26 Nov 2023 | LTA DataMall BusStops API (11 JSON pages) | `data/raw/bus_stops_20231126/` |

LTA DataMall only serves recent months, so older months must come from an archive.

## Sources

- LTA, TEL4 opening news release (passenger service from 23 June 2024).
- MOM public holiday announcements for 2023 and 2024.
- Sun, G., Zhao, J., Webster, C., & Lin, H. (2020). New metro system and active travel: A natural experiment. *Environment International, 138*, 105605.
- Gadepalli, R., Gumireddy, S., Bhamidipati, S., & Cats, O. (2022). Impact of introducing a metro line on urban bus services. *Case Studies on Transport Policy, 10*(2), 940–947.

Contains information from URA Master Plan data, accessed via data.gov.sg under the Singapore Open Data Licence, and from LTA DataMall.
