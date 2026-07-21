# Zurich Campuses Project

Spatial amenity comparison of six Zurich university campuses (UZH, ETH, ZHdK) against ten residential neighbourhoods used as a reference baseline.

## What this does

The script pulls cafes, restaurants, libraries, bookshops, transport stops, parks, sports facilities, and cultural venues from OpenStreetMap via the Overpass API, and combines them with university-run facilities (mensas, sports centres, libraries) scraped and geocoded from official websites, with a manual list as fallback.

Green space is measured by area rather than by counting points, since a single park can otherwise be represented by many separate map features. Each amenity category is weighted and rescaled across campuses so no single category dominates the comparison, and access is also expressed relative to student numbers. With only six campuses, the analysis stays descriptive (medians, spread, diversity) rather than relying on significance tests. Where available, real walking-time isochrones are computed as a more realistic alternative to simple distance circles.

Results are saved as CSV tables, static charts, and interactive Leaflet maps, all sharing one colour-blind-safe (Okabe-Ito) palette.

## Campuses covered

| Campus | Institution |
|---|---|
| Zentrum | UZH + ETH (merged — centres ~160 m apart) |
| UZH Irchel | UZH |
| UZH Oerlikon | UZH |
| UZH Schlieren | UZH |
| ETH Hoenggerberg | ETH |
| ZHdK Toni-Areal | ZHdK |

UZH Zentrum and ETH Zentrum are merged into one "Zentrum" campus because their centres sit well inside a single 300 m catchment; keeping them separate would double-count the same surrounding amenities. Ten residential neighbourhoods (Altstetten, Oerlikon, Letten, Seefeld, Wiedikon, Wipkingen, Enge, Hottingen, Albisrieden, Schwamendingen) serve as the baseline for comparison.

## Repository structure

```
campus_project.R           Full analysis pipeline (~970 lines)
Campus_Report_Tamari.pdf   Final written report
data/                      CSV outputs and cached intermediate data
figures/                   Static charts (PNG) and interactive maps (HTML)
```

## Requirements

R with the following packages:

```r
install.packages(c("httr", "jsonlite", "rvest", "dplyr", "tidyr", "ggplot2",
                    "leaflet", "htmlwidgets", "sf", "osmdata"))

# optional — enables real walking-time isochrones in Step 9
install.packages("osrm")
```

If `osrm` isn't installed, the script skips the isochrone step and prints a message rather than failing.

## Running it

1. Open the project folder in RStudio.
2. Session → Set Working Directory → To Source File Location.
3. `source("campus_project.R")`

The first run downloads data from OpenStreetMap and takes several minutes; results are cached to disk in `data/` afterwards, so later runs are much faster. If campus coordinates, thresholds, or amenity categories are changed, delete the corresponding cache files in `data/` so they get rebuilt with the new settings.

Charts and maps print to the RStudio Plots/Viewer panes as they're generated, and are also saved to `figures/`. Any chart can be redisplayed afterward with `all_charts[["<name>"]]` (e.g. `all_charts[["composite_score"]]`), and any per-campus map with `campus_maps[["<campus>"]]` (e.g. `campus_maps[["Zentrum"]]`).

## Pipeline overview

| Step | What it does |
|---|---|
| 1 | Collect amenities from the Overpass API |
| 2 | Scrape, geocode, and parse opening hours for university facilities |
| 3 | Combine sources, deduplicate, measure distance to campus |
| 3b | Green space: fetch and clip park/nature polygons, measure area |
| 4 | Weighted amenity counts, rescaled across campuses |
| 5 | Metrics: weighted score, diversity (Shannon), per-student access |
| 6 | Baseline residential control points, composite score, facility availability |
| 7 | Charts |
| 8 | Interactive Leaflet maps (overview + one per campus) |
| 9 | Walking-time isochrones (real routes vs. straight-line distance circles) |

## Methodology notes

- **Distance thresholds**: 300 m and 600 m from each campus centre.
- **Baseline comparison**: median and MAD (median absolute deviation) are used rather than mean/SD, since MAD is robust to outlier amenities.
- **Composite score**: campus and baseline points are pooled into one normalisation base, so non-park amenity counts and park area can be combined into a single score without inventing an exchange rate between the two.
- **Bookshops**: `shop=books` is combined with `shop=stationery`, since Swiss stationery shops ("Papeterie") commonly sell course textbooks — a low count for `shop=books` alone near these campuses is plausible, since Zurich's bookshops cluster around the Altstadt and Niederdorf rather than the more technical or peripheral campuses.
- **Student numbers**: approximate enrolment is documented at the institution level (UZH ~28,700, ETH ~26,942, ZHdK ~2,100), but no public source breaks this down by individual campus, so the per-campus split in the script is an estimate.
- **Walking isochrones**: computed via a public OSRM foot-routing server at a pace of 100 m/min (~6 km/h), derived from the outer distance threshold so it stays consistent if thresholds change.

## Known limitations

- Per-campus student counts are estimated, not officially published.
- The baseline Seefeld point is an estimated position on Seefeldstrasse rather than a precisely geocoded address.
- Isochrone routing depends on a public OSRM server's availability; the script degrades gracefully (falls back to the circle-based analysis) if it can't be reached.
- With six campuses, results are descriptive rather than statistically tested.

## Outputs

**`data/`** — cleaned amenity data, baseline data, weighted/rescaled counts, per-campus metrics, composite scores, facility availability, and a runtime timing breakdown.

**`figures/`** — static comparison charts (distribution, ranking, diversity, per-student access, category mix, circle-vs-walking-access) plus an overview map and one interactive map per campus, all as self-contained HTML.

**`Campus_Report_Tamari.pdf`** — the written report summarizing findings.
