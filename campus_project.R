# ============================================================================
# campus_project.R
# Urban amenity comparison around Zurich's university campuses
# ============================================================================
# This script compares the surrounding urban infrastructure of six Zurich
# university campuses (UZH, ETH, ZHdK) against ten residential neighbourhoods
# used as a point of reference.
#
# Amenities (cafes, restaurants, libraries, bookshops, transport stops,
# parks, sports facilities, cultural venues) are collected from OpenStreetMap
# through the Overpass API. University-run facilities such as mensas, sports
# centres, and libraries are scraped and geocoded from official websites,
# with a manual list as a fallback. Green space is measured by area rather
# than by counting points, since a single park can otherwise be represented
# by many separate map features. Each amenity category is weighted and
# rescaled across campuses so that no one category dominates the comparison,
# and access is also expressed relative to student numbers. Because there
# are only six campuses, the analysis stays descriptive (medians, spread,
# diversity) rather than relying on significance tests. Where available,
# real walking-time isochrones are computed as a more realistic alternative
# to simple distance circles. Results are saved as CSV tables, static charts,
# and interactive maps, all sharing one colour-blind-safe palette.
#
# TO RUN:
#   1. Save this file inside the project folder.
#   2. Session -> Set Working Directory -> To Source File Location.
#   3. source("campus_project.R")
# The first run downloads data from OpenStreetMap and takes several minutes;
# results are cached to disk afterwards, so later runs are much faster. If
# campus coordinates, thresholds, or categories are changed, delete the
# corresponding files in data/ so they get rebuilt with the new settings.
# ============================================================================

# ---- Packages --------------------------------------------------------------
library(httr); library(jsonlite); library(rvest)
library(dplyr); library(tidyr); library(ggplot2)
library(leaflet); library(htmlwidgets)
library(sf); library(osmdata)          # for park polygons + areas
have_osrm <- requireNamespace("osrm", quietly = TRUE)   # walking isochrones (optional)

for (d in c("data", "figures")) dir.create(d, showWarnings = FALSE)

# Tracks how long each step takes. Call log_time("name") once a step is
# finished; a percentage breakdown of the full run is printed at the end.
.timing_log <- list()
.last_checkpoint <- Sys.time()
log_time <- function(section) {
  now  <- Sys.time()
  mins <- as.numeric(difftime(now, .last_checkpoint, units = "mins"))
  .timing_log[[section]] <<- mins
  message(sprintf("[TIMING] %-40s %6.2f min", section, mins))
  .last_checkpoint <<- now
}

# ============================================================================
# COLOURS AND CHART STYLE
# ============================================================================
# A single palette and theme are shared by every chart and map. The eight
# category colours follow Okabe & Ito's colour-blind-safe scheme, which
# stays distinguishable under deuteranopia, protanopia, and tritanopia.
category_colours <- c(
  Cafe       = "#E69F00",  # orange
  Restaurant = "#D55E00",  # vermilion
  Library    = "#0072B2",  # blue
  Bookshop   = "#56B4E9",  # sky blue
  Transport  = "#F0E442",  # yellow
  Park       = "#117733",  # green
  Sports     = "#CC79A7",  # reddish purple
  Culture    = "#332288"   # indigo
)
source_colours <- c(osm = "#56B4E9", official = "#0072B2")
centre_colour  <- "#D55E00"   # campus-centre marker / baseline reference line

# A plain ggplot theme: white background, light gridlines, and restrained
# type, used by every chart in Steps 7 and 9.
theme_clean <- theme_minimal(base_size = 12) +
  theme(
    plot.title      = element_text(size = 13, colour = "#222222", margin = margin(b = 4)),
    plot.subtitle   = element_text(size = 10, colour = "#767676", margin = margin(b = 8)),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(colour = "grey90", linewidth = 0.3),
    axis.text   = element_text(size = 10, colour = "#3A3A3A"),
    axis.title  = element_text(size = 10, colour = "#5A5A5A"),
    legend.title = element_text(size = 10, colour = "#3A3A3A"),
    legend.text  = element_text(size = 9,  colour = "#3A3A3A"),
    legend.position = "right"
  )

# ============================================================================
# SETTINGS
# ============================================================================
# `students` is an approximate enrolment figure for each site. Total
# students are documented for each institution (UZH ~28,700, ETH ~26,942,
# ZHdK ~2,100), but no public source breaks this down by individual campus,
# so the split below is an estimate and should be treated as such.
#
# UZH Zentrum and ETH Zentrum are combined into one "Zentrum" campus, since
# their centres sit only around 160 m apart -- well inside a single 300 m
# catchment -- so keeping them separate would count the same surrounding
# amenities twice. The combined centre is the midpoint of the two original
# coordinates, and student numbers are summed across both institutions.
campuses <- data.frame(
  campus      = c("Zentrum","UZH Irchel","UZH Oerlikon","UZH Schlieren",
                  "ETH Hoenggerberg","ZHdK Toni-Areal"),
  institution = c("UZH+ETH","UZH","UZH","UZH","ETH","ZHdK"),
  lat         = c((47.37485 + 47.37626) / 2, 47.39695, 47.41319, 47.39888, 47.40849, 47.39062),
  lon         = c(( 8.54851 +  8.54766) / 2,  8.55008,  8.54875,  8.45794,  8.50850,  8.51167),
  students    = c(15000 + 14000, 9000, 3000, 1700, 13000, 2100),
  stringsAsFactors = FALSE
)

thresholds <- c(300, 600)

# Assumed walking pace for the isochrone maps in Step 9: 100 m per minute,
# roughly 6 km/h. Walking time is derived from `thresholds` rather than set
# separately, so changing the radii above updates it automatically.
WALK_SPEED_M_PER_MIN <- 100

categories <- data.frame(
  category = c("Cafe","Restaurant","Restaurant","Restaurant",
               "Library","Bookshop","Bookshop",
               "Transport","Transport","Transport",
               "Park","Park",
               "Sports","Sports","Sports",
               "Culture","Culture","Culture","Culture"),
  key      = c("amenity","amenity","amenity","amenity",
               "amenity","shop","shop",
               "highway","railway","railway",
               "leisure","leisure",
               "leisure","leisure","amenity",
               "amenity","amenity","tourism","tourism"),
  value    = c("cafe","restaurant","fast_food","bar",
               "library","books","stationery",
               "bus_stop","tram_stop","station",
               "park","garden",
               "fitness_centre","sports_centre","gym",
               "theatre","cinema","museum","gallery"),
  stringsAsFactors = FALSE
)
# Bookshop covers shop=books, the standard OSM bookshop tag, together with
# shop=stationery, since stationery shops ("Papeterie") in Switzerland
# commonly sell course textbooks near universities. A low count for
# shop=books alone near these campuses is plausible: Zurich's bookshops are
# concentrated around the Altstadt and Niederdorf rather than near the more
# technical or peripheral campuses.

# ============================================================================
# HELPER FUNCTIONS
# ============================================================================
haversine <- function(lat1, lon1, lat2, lon2) {   # great-circle distance, metres
  R <- 6371000; rad <- pi/180
  dlat <- (lat2 - lat1) * rad; dlon <- (lon2 - lon1) * rad
  a <- sin(dlat/2)^2 + cos(lat1*rad) * cos(lat2*rad) * sin(dlon/2)^2
  2 * R * asin(pmin(1, sqrt(a)))
}
shannon <- function(n) { n <- n[n > 0]; p <- n / sum(n); -sum(p * log(p)) }  # diversity

weekly_hours <- function(s) {                      # rough weekly open-hours
  if (is.na(s) || s == "") return(NA_real_)
  m <- regmatches(s, regexpr("([0-9]{1,2}):[0-9]{2}\\D+([0-9]{1,2}):[0-9]{2}", s))
  if (length(m) == 0) return(NA_real_)
  nums <- as.numeric(unlist(regmatches(m, gregexpr("[0-9]{1,2}(?=:)", m, perl = TRUE))))
  if (length(nums) < 2) return(NA_real_)
  daily <- nums[2] - nums[1]
  days  <- if (grepl("Sun|Sat", s, ignore.case = TRUE)) 7 else 5
  daily * days
}

# ============================================================================
# STEP 1 - Collect amenities from the Overpass API
# ============================================================================
build_query <- function(lat, lon, radius, key, value) {
  paste0("[out:json][timeout:60];(",
         'node["', key, '"="', value, '"](around:', radius, ',', lat, ',', lon, ');',
         'way["',  key, '"="', value, '"](around:', radius, ',', lat, ',', lon, ');',
         ");out center;")
}
overpass <- function(query) {
  res <- POST("https://overpass-api.de/api/interpreter",
              body = list(data = query), encode = "form")
  if (status_code(res) != 200) return(NULL)
  fromJSON(content(res, as = "text", encoding = "UTF-8"), flatten = TRUE)$elements
}
get_amenities <- function(camp_lat, camp_lon, key, value, category, radius = 1000) {
  q  <- build_query(camp_lat, camp_lon, radius, key, value)
  el <- tryCatch(overpass(q), error = function(e) NULL)
  Sys.sleep(2)
  if (is.null(el) || length(el) == 0 || nrow(el) == 0) return(NULL)
  n <- nrow(el); lat <- rep(NA_real_, n); lon <- rep(NA_real_, n)
  if ("lat" %in% names(el))        lat <- el$lat
  if ("lon" %in% names(el))        lon <- el$lon
  if ("center.lat" %in% names(el)) lat <- ifelse(is.na(lat), el$center.lat, lat)
  if ("center.lon" %in% names(el)) lon <- ifelse(is.na(lon), el$center.lon, lon)
  nm <- if ("tags.name" %in% names(el)) el$tags.name else NA
  data.frame(category = category, name = nm, lat = lat, lon = lon, stringsAsFactors = FALSE)
}
collect_osm <- function() {
  cache <- "data/osm_amenities.csv"
  if (file.exists(cache)) { message("Loading cached OSM data."); return(read.csv(cache, stringsAsFactors = FALSE)) }
  message("Querying OpenStreetMap (~10 min the first time)...")
  out <- list()
  for (i in 1:nrow(campuses)) {
    camp <- campuses[i, ]
    for (j in 1:nrow(categories)) {
      cr <- categories[j, ]
      message(camp$campus, " - ", cr$category, " (", cr$key, "=", cr$value, ")")
      df <- get_amenities(camp$lat, camp$lon, cr$key, cr$value, cr$category, radius = max(thresholds))
      if (!is.null(df)) { df$campus <- camp$campus; df$camp_lat <- camp$lat; df$camp_lon <- camp$lon
      out[[length(out)+1]] <- df }
    }
  }
  amen <- bind_rows(out); amen <- amen[!is.na(amen$lat) & !is.na(amen$lon), ]
  write.csv(amen, cache, row.names = FALSE)
  message("Saved ", nrow(amen), " amenities."); amen
}
osm <- collect_osm()
log_time("Step 1: OSM amenities")

# ============================================================================
# STEP 2 - University facilities: scraping, geocoding, and opening hours
# ============================================================================
facility_pages <- data.frame(
  name     = c("Mensa Polyterrasse","ETH Library",
               "ASVZ Sport Center Hoenggerberg","ASVZ Sport Center Irchel"),
  category = c("Restaurant","Library","Sports","Sports"),
  campus   = c("Zentrum","Zentrum","ETH Hoenggerberg","UZH Irchel"),
  url      = c(
    "https://ethz.ch/en/campus/getting-to-know/cafes-restaurants-shops/gastronomy/restaurants-and-cafeterias/zentrum/mensa-polyterrasse.html",
    "https://library.ethz.ch/en/",
    "https://asvz.ch/anlage/45590-sport-center-hoenggerberg",
    "https://asvz.ch/anlage/45591-sport-center-irchel"),
  stringsAsFactors = FALSE
)
scrape_address <- function(url) {
  txt <- tryCatch(read_html(url) %>% html_text2(), error = function(e) NA_character_)
  Sys.sleep(2)
  if (is.na(txt)) return(NA_character_)
  hit <- regmatches(txt, regexpr(
    "[A-Za-z\u00e4\u00f6\u00fc]+(strasse|weg|platz|gasse)\\s*[0-9]+[^0-9]{0,15}80[0-9]{2}\\s+Z[u\u00fc]rich",
    txt, ignore.case = TRUE))
  if (length(hit) == 0) return(NA_character_)
  trimws(hit[1])
}
official_manual <- data.frame(
  name     = c("Mensa Polyterrasse","ETH Library","ASVZ Sport Center Hoenggerberg",
               "ASVZ Sport Center Irchel","ASVZ Polyterrasse","UZH Main Library"),
  category = c("Restaurant","Library","Sports","Sports","Sports","Library"),
  campus   = c("Zentrum","Zentrum","ETH Hoenggerberg",
               "UZH Irchel","Zentrum","Zentrum"),
  address  = c("Leonhardstrasse 34, 8092 Zuerich","Raemistrasse 101, 8092 Zuerich",
               "Wolfgang-Pauli-Strasse 12, 8093 Zuerich","Winterthurerstrasse 190, 8057 Zuerich",
               "Leonhardstrasse 34, 8092 Zuerich","Zaehringerplatz 6, 8001 Zuerich"),
  opening_hours = c("Mon-Fri 11:00-14:00","Mon-Fri 08:00-20:00","Mon-Sun 06:30-23:00",
                    "Mon-Sun 06:30-23:00","Mon-Sun 06:30-23:00","Mon-Fri 08:00-22:00"),
  stringsAsFactors = FALSE
)
geocode <- function(address) {
  res <- GET("https://nominatim.openstreetmap.org/search",
             query = list(q = paste0(address, ", Zuerich, Switzerland"), format = "json", limit = 1),
             add_headers(`User-Agent` = "uzh-student-project"))
  Sys.sleep(1)
  if (status_code(res) != 200) return(c(lat = NA, lon = NA))
  d <- fromJSON(content(res, as = "text", encoding = "UTF-8"))
  if (length(d) == 0) return(c(lat = NA, lon = NA))
  c(lat = as.numeric(d$lat[1]), lon = as.numeric(d$lon[1]))
}
collect_official <- function() {
  cache <- "data/official.csv"
  if (file.exists(cache)) { message("Loading cached official data."); return(read.csv(cache, stringsAsFactors = FALSE)) }
  message("Scraping university facility pages...")
  scraped <- facility_pages[, c("name","category","campus")]
  scraped$address <- unname(sapply(facility_pages$url, scrape_address))
  need <- is.na(scraped$address)
  scraped$address[need] <- official_manual$address[match(scraped$name[need], official_manual$name)]
  scraped <- left_join(scraped, official_manual[, c("name","opening_hours")], by = "name")
  extra <- official_manual[!official_manual$name %in% scraped$name,
                           c("name","category","campus","address","opening_hours")]
  official <- bind_rows(scraped, extra)
  official <- official[!is.na(official$address), ]
  message("Geocoding ", nrow(official), " facilities...")
  coords <- do.call(rbind, lapply(official$address, geocode))
  official$lat <- coords[, "lat"]; official$lon <- coords[, "lon"]
  official <- official[!is.na(official$lat), ]
  official <- left_join(official, campuses[, c("campus","lat","lon")], by = "campus", suffix = c("", "_camp"))
  names(official)[names(official) == "lat_camp"] <- "camp_lat"
  names(official)[names(official) == "lon_camp"] <- "camp_lon"
  write.csv(official, cache, row.names = FALSE)
  message("Saved ", nrow(official), " official facilities."); official
}
official <- collect_official()
log_time("Step 2: University facilities (scrape+geocode)")

# ============================================================================
# STEP 3 - Combine, deduplicate, measure distance
# ============================================================================
osm$source <- "osm"; osm$opening_hours <- NA
official$source <- "official"
if (!"opening_hours" %in% names(official)) official$opening_hours <- NA_character_
cols <- c("campus","category","name","lat","lon","camp_lat","camp_lon","source","opening_hours")
amen <- bind_rows(osm[, intersect(cols, names(osm))],
                  official[, intersect(cols, names(official))])
amen$dist <- haversine(amen$camp_lat, amen$camp_lon, amen$lat, amen$lon)
amen <- amen %>%
  mutate(rlat = round(lat, 4), rlon = round(lon, 4)) %>%
  distinct(campus, category, rlat, rlon, .keep_all = TRUE) %>%
  select(-rlat, -rlon)
write.csv(amen, "data/amenities_clean.csv", row.names = FALSE)
log_time("Step 3: Combine & dedupe")

# ============================================================================
# STEP 3b - Green space: area and shape of nearby parks
# ============================================================================
# Green-space polygons are fetched once per point, at the largest radius
# needed, then clipped locally to each distance threshold, so only one
# network request per point is required. Tags sharing the same key are
# combined into a single query, and each request has a timeout and one
# retry so a slow response cannot stall the whole run.
#
# The tag set covers more than maintained parks: hillside or fringe
# campuses such as Hoenggerberg are often bordered by forest or nature
# reserve land rather than a tagged "leisure=park", so limiting the search
# to that one tag would understate their green space.

GREEN_TAG_GROUPS <- list(
  list(key = "leisure", values = c("park","garden","nature_reserve","common")),
  list(key = "landuse", values = c("forest","meadow","recreation_ground")),
  list(key = "natural", values = "wood")
)

# Fetches raw green-space polygons at the largest radius needed. Each tag
# group has a 30-second timeout and one retry; a group that keeps failing
# is skipped so the point still returns whatever data succeeded.
green_space_raw_for <- function(camp_lat, camp_lon, radius, tag_groups = GREEN_TAG_GROUPS) {
  bb <- c(camp_lon - 0.02, camp_lat - 0.015, camp_lon + 0.02, camp_lat + 0.015)
  all_polys <- list()
  for (g in tag_groups) {
    val_regex <- paste(g$values, collapse = "|")
    message("    querying ", g$key, "~", val_regex, " ...")
    q <- opq(bbox = bb, timeout = 45) %>%
      add_osm_feature(key = g$key, value = val_regex, value_exact = FALSE)
    
    res <- NULL
    for (attempt in 1:2) {
      res <- tryCatch(
        httr::with_config(httr::timeout(30), osmdata_sf(q)),   # hard client-side timeout
        error = function(e) { message("      timed out/failed: ", conditionMessage(e)); NULL }
      )
      if (!is.null(res)) break
      Sys.sleep(3)
    }
    Sys.sleep(1)
    if (is.null(res)) next
    if (!is.null(res$osm_polygons) && nrow(res$osm_polygons) > 0)
      all_polys[[length(all_polys)+1]] <- st_make_valid(st_transform(res$osm_polygons[, "geometry"], 2056))
    if (!is.null(res$osm_multipolygons) && nrow(res$osm_multipolygons) > 0)
      all_polys[[length(all_polys)+1]] <- st_make_valid(st_transform(res$osm_multipolygons[, "geometry"], 2056))
  }
  if (length(all_polys) == 0) return(NULL)
  do.call(rbind, all_polys)
}

# Clips polygons already in memory to one specific radius, returning both
# the area and the geometry. No network request is made here, so this can
# be repeated cheaply for every threshold.
clip_green_to_radius <- function(campus_name, camp_lat, camp_lon, radius, raw_polys) {
  if (is.null(raw_polys)) return(list(area = data.frame(), poly = NULL))
  camp_pt <- st_transform(st_sfc(st_point(c(camp_lon, camp_lat)), crs = 4326), 2056)
  buffer  <- st_buffer(camp_pt, radius)
  d    <- as.numeric(st_distance(camp_pt, raw_polys))
  keep <- d <= radius
  if (!any(keep)) return(list(area = data.frame(), poly = NULL))
  clipped <- suppressWarnings(st_intersection(st_geometry(raw_polys[keep, ]), buffer))
  clipped <- clipped[!st_is_empty(clipped)]
  if (length(clipped) == 0) return(list(area = data.frame(), poly = NULL))
  list(area = data.frame(campus = campus_name, area_m2 = as.numeric(st_area(clipped))),
       poly = st_transform(st_sf(campus = campus_name, geometry = clipped), 4326))
}

# Fetches raw polygons once per point at the outer radius, caching progress
# after each point so an interrupted run can pick up where it left off, then
# clips that geometry to every threshold locally. Returns a list keyed by
# threshold, each holding $area (a data frame) and $poly (an sf object).

collect_green_space_all <- function(points, prefix) {
  raw_cache <- paste0("data/", prefix, "_raw.rds")
  raw_list <- if (file.exists(raw_cache)) {
    message("Loading cached raw green space for ", prefix, ".")
    readRDS(raw_cache)
  } else {
    setNames(vector("list", nrow(points)), points$campus)
  }
  
  for (i in 1:nrow(points)) {
    p <- points[i, ]
    if (!is.null(raw_list[[p$campus]])) next     # already have this point, skip ahead
    message("  [", i, "/", nrow(points), "] ", p$campus)
    raw_list[[p$campus]] <- tryCatch(
      green_space_raw_for(p$lat, p$lon, radius = max(thresholds)),
      error = function(e) NULL)
    saveRDS(raw_list, raw_cache)                 # save progress after each point
  }
  
  out <- list()
  for (r in thresholds) {
    area_out <- list(); poly_out <- list()
    for (i in 1:nrow(points)) {
      p <- points[i, ]
      cl <- clip_green_to_radius(p$campus, p$lat, p$lon, r, raw_list[[p$campus]])
      if (nrow(cl$area) > 0) area_out[[length(area_out)+1]] <- cl$area
      if (!is.null(cl$poly)) poly_out[[length(poly_out)+1]] <- cl$poly
    }
    out[[as.character(r)]] <- list(
      area = bind_rows(area_out),
      poly = if (length(poly_out) > 0) do.call(rbind, poly_out) else NULL
    )
  }
  message("Green space ready for ", prefix, ".")
  out
}

# Build the campus cache first, since later steps depend on it.
green_campus_by_threshold <- collect_green_space_all(campuses, "campus_green")

park_area_by_campus_at <- function(radius) {
  green_campus_by_threshold[[as.character(radius)]]$area %>%
    group_by(campus) %>% summarise(area_m2 = sum(area_m2), .groups = "drop") %>%
    rename(park_weight = area_m2)
}
green_polygons_at <- function(radius) green_campus_by_threshold[[as.character(radius)]]$poly
log_time("Step 3b: Campus green space (area and polygons)")

# ============================================================================
# STEP 4 - Weighted counts, rescaled across campuses
# ============================================================================
# Point amenities are weighted by how many fall within the radius. Parks are
# weighted by total polygon area per campus instead, since a single park can
# otherwise be counted as several separate points. Within each category,
# weights are then divided by that category's total across all campuses, so
# every category contributes equally to the overall comparison.

weighted_at <- function(radius) {
  nonpark <- amen %>%
    filter(dist <= radius, category != "Park") %>%
    group_by(campus, category) %>% summarise(w = n(), n = n(), .groups = "drop")
  park <- park_area_by_campus_at(radius) %>%
    transmute(campus, category = "Park", w = park_weight, n = NA_integer_)
  bind_rows(nonpark, park) %>% mutate(threshold = radius)
}
wcounts <- bind_rows(lapply(thresholds, weighted_at)) %>%
  group_by(category, threshold) %>%
  mutate(cat_total = sum(w, na.rm = TRUE),
         w_norm = ifelse(cat_total > 0, w / cat_total, 0)) %>%
  ungroup()
write.csv(wcounts, "data/weighted_counts.csv", row.names = FALSE)
print(wcounts)

# raw counts are kept alongside the weighted ones for easier reading
counts <- bind_rows(lapply(thresholds, function(r)
  amen %>% filter(dist <= r) %>% group_by(campus, category) %>%
    summarise(n = n(), .groups = "drop") %>% mutate(threshold = r)))
write.csv(counts, "data/counts.csv", row.names = FALSE)
log_time("Step 4: Weighted + raw counts")

# ============================================================================
# STEP 5 - Metrics: weighted score, diversity, per-student
# ============================================================================
metrics <- wcounts %>%
  group_by(campus, threshold) %>%
  summarise(weighted_score = sum(w_norm),
            n_categories   = sum(w > 0),
            diversity      = shannon(w_norm),
            raw_total      = sum(n, na.rm = TRUE), .groups = "drop") %>%
  left_join(campuses[, c("campus","students")], by = "campus") %>%
  mutate(per_1000_students = raw_total / students * 1000)
write.csv(metrics, "data/metrics.csv", row.names = FALSE)
print(metrics)

# distance between every pair of campus centres, to flag overlapping catchments
pairs <- expand.grid(a = campuses$campus, b = campuses$campus, stringsAsFactors = FALSE)
pairs <- pairs[pairs$a < pairs$b, ]
pairs$dist_m <- mapply(function(a, b) {
  ca <- campuses[campuses$campus == a, ]; cb <- campuses[campuses$campus == b, ]
  haversine(ca$lat, ca$lon, cb$lat, cb$lon)
}, pairs$a, pairs$b)
pairs$buffers_1km_overlap <- pairs$dist_m < 2000
overlap <- pairs[order(pairs$dist_m), ]
write.csv(overlap, "data/overlap.csv", row.names = FALSE)
log_time("Step 5: Metrics & overlap")

# ============================================================================
# STEP 6 - Baseline residential control points + availability
# ============================================================================
set.seed(42)
baseline_pts <- data.frame(
  campus = c("Altstetten","Oerlikon","Letten","Seefeld","Wiedikon",
             "Wipkingen","Enge","Hottingen","Albisrieden","Schwamendingen"),
  institution = "Baseline",
  # The Seefeld point sits on Seefeldstrasse itself, the residential and
  # commercial street, rather than on the lakefront promenade. It is an
  # estimated position; a more precise one can be obtained with
  #   geocode("Seefeldstrasse 100, 8008 Zuerich")
  lat = c(47.3910, 47.4110, 47.3905, 47.3600, 47.3690,
          47.3945, 47.3600, 47.3690, 47.3760, 47.4030),
  lon = c(8.4880, 8.5440, 8.5330, 8.5490, 8.5170,
          8.5250, 8.5320, 8.5670, 8.4900, 8.5710),
  students = NA, stringsAsFactors = FALSE
)
collect_baseline <- function() {
  cache <- "data/baseline.csv"
  if (file.exists(cache)) return(read.csv(cache, stringsAsFactors = FALSE))
  message("Collecting baseline control points...")
  out <- list()
  for (i in 1:nrow(baseline_pts)) {
    bp <- baseline_pts[i, ]
    for (j in 1:nrow(categories)) {
      cr <- categories[j, ]
      df <- get_amenities(bp$lat, bp$lon, cr$key, cr$value, cr$category, radius = max(thresholds))
      if (!is.null(df)) { df$campus <- bp$campus; df$camp_lat <- bp$lat; df$camp_lon <- bp$lon
      out[[length(out)+1]] <- df }
    }
  }
  b <- bind_rows(out); b <- b[!is.na(b$lat), ]
  b$dist <- haversine(b$camp_lat, b$camp_lon, b$lat, b$lon)
  write.csv(b, cache, row.names = FALSE); b
}
baseline <- collect_baseline()

# non-park amenity totals per baseline point, using the same logic as the campuses
baseline_totals <- baseline %>%
  filter(dist <= max(thresholds), category != "Park") %>%
  group_by(campus) %>% summarise(total = n(), .groups = "drop")

# green space is measured for the baseline points too, using the same
# fetch-and-clip approach as the campuses, so parks are compared fairly
green_baseline_by_threshold <- collect_green_space_all(baseline_pts, "baseline_green")

baseline_park_area_by_pt_at <- function(radius) {
  green_baseline_by_threshold[[as.character(radius)]]$area %>%
    group_by(campus) %>% summarise(area_m2 = sum(area_m2), .groups = "drop") %>%
    rename(park_weight = area_m2)
}
baseline_green_polygons_at <- function(radius) green_baseline_by_threshold[[as.character(radius)]]$poly

# uses the outer radius throughout, matching camp_total and the composite score below
baseline_park_area_by_pt <- baseline_park_area_by_pt_at(max(thresholds))

# combines non-park totals and park area into one table; sites with no park get zero
baseline_combined <- baseline_totals %>%
  rename(non_park_total = total) %>%
  full_join(baseline_park_area_by_pt, by = "campus") %>%
  mutate(non_park_total = ifelse(is.na(non_park_total), 0, non_park_total),
         park_weight    = ifelse(is.na(park_weight), 0, park_weight))
write.csv(baseline_combined, "data/baseline_combined.csv", row.names = FALSE)

# median and MAD (a spread measure robust to outliers) for both totals
baseline_median_nonpark <- median(baseline_combined$non_park_total)
baseline_mad_nonpark    <- mad(baseline_combined$non_park_total)
baseline_median_park    <- median(baseline_combined$park_weight)
baseline_mad_park       <- mad(baseline_combined$park_weight)

# Composite score: campuses and baseline points are pooled into one
# normalisation base (the same idea as the category weighting in Step 4,
# applied across all sites), so a single combined score can be produced
# without having to invent an exchange rate between amenity counts and
# park area.

pool_nonpark <- bind_rows(
  camp_total_pre <- amen %>% filter(dist <= max(thresholds), category != "Park") %>%
    group_by(campus) %>% summarise(non_park_total = n(), .groups = "drop") %>% mutate(group = "Campus"),
  baseline_combined %>% select(campus, non_park_total) %>% mutate(group = "Baseline")
)
pool_park <- bind_rows(
  park_area_by_campus_at(max(thresholds)) %>% mutate(group = "Campus"),
  baseline_park_area_by_pt_at(max(thresholds)) %>% mutate(group = "Baseline")
)
nonpark_total_all <- sum(pool_nonpark$non_park_total, na.rm = TRUE)
park_total_all    <- sum(pool_park$park_weight, na.rm = TRUE)

composite <- pool_nonpark %>%
  left_join(pool_park %>% select(campus, park_weight), by = "campus") %>%
  mutate(park_weight = ifelse(is.na(park_weight), 0, park_weight),
         share_nonpark = non_park_total / nonpark_total_all,   # share of all non-park amenities
         share_park    = park_weight / park_total_all,          # share of all park area
         composite_score = share_nonpark + share_park)          # sum of the two shares
write.csv(composite, "data/composite_score.csv", row.names = FALSE)

# average weekly opening hours for university-run facilities
if (!"opening_hours" %in% names(official)) official$opening_hours <- NA_character_
official$weekly_hours <- if (nrow(official) > 0)
  vapply(official$opening_hours, function(x) weekly_hours(x), numeric(1)) else numeric(0)
avail <- official %>% filter(!is.na(weekly_hours)) %>%
  group_by(campus) %>%
  summarise(facilities = n(), mean_weekly_hours = round(mean(weekly_hours), 1), .groups = "drop")
write.csv(avail, "data/availability.csv", row.names = FALSE)
log_time("Step 6: Baseline + baseline green + composite + availability")

# ============================================================================
# STEP 7 - Charts
# ============================================================================
big <- max(thresholds)
FLAT_BLUE <- "#0072B2"   # single-colour accents for one-series charts,
FLAT_GOLD <- "#E69F00"   # both taken from the category palette above

# every chart is also stored here by name, so any of them can be
# redisplayed later, e.g.  all_charts[["weighted_by_category"]]
all_charts <- list()

# (1) weighted score by category: stacked category shares per campus
p1 <- wcounts %>% filter(threshold == big) %>%
  ggplot(aes(reorder(campus, w_norm, sum), w_norm, fill = category)) +
  geom_col(width = 0.65) + coord_flip() +
  scale_fill_manual(values = category_colours) +
  labs(title = paste0("Weighted access score by category (", big, " m)"),
       subtitle = "Each category sums to 1 across campuses; parks weighted by area",
       x = NULL, y = "Category share", fill = NULL) +
  theme_clean
print(p1)   # show in the RStudio Plots pane
all_charts[["weighted_by_category"]] <- p1
ggsave("figures/weighted_by_category.png", p1, width = 8, height = 5)

# (1b) raw counts by category, excluding parks since they are area-weighted
p1b <- wcounts %>% filter(threshold == big, category != "Park") %>%
  ggplot(aes(reorder(campus, n, sum), n, fill = category)) +
  geom_col(width = 0.65) + coord_flip() +
  scale_fill_manual(values = category_colours) +
  labs(title = paste0("Raw amenity counts (", big, " m, excl. parks)"),
       x = NULL, y = "Count", fill = NULL) +
  theme_clean
print(p1b)   # show in the RStudio Plots pane
all_charts[["counts_by_category"]] <- p1b
ggsave("figures/counts_by_category.png", p1b, width = 8, height = 5)

# (2) amenities per 1,000 students: provision relative to enrolment, using
# a single flat colour since campus is already labelled on the axis
p2 <- metrics %>% filter(threshold == big) %>%
  ggplot(aes(reorder(campus, per_1000_students), per_1000_students)) +
  geom_col(fill = FLAT_BLUE, width = 0.6) +
  geom_text(aes(label = round(per_1000_students, 1)), hjust = -0.2,
            colour = "#4A4A4A", size = 3) +
  coord_flip(clip = "off") +
  labs(title = paste0("Amenities per 1,000 students (", big, " m)"),
       x = NULL, y = "Amenities per 1,000 students") +
  theme_clean
print(p2)   # show in the RStudio Plots pane
all_charts[["per_student"]] <- p2
ggsave("figures/per_student.png", p2, width = 8, height = 5)

# (3) diversity of the weighted mix
p3 <- metrics %>% filter(threshold == big) %>%
  ggplot(aes(reorder(campus, diversity), diversity)) +
  geom_col(fill = FLAT_BLUE, width = 0.6) +
  geom_text(aes(label = round(diversity, 2)), hjust = -0.3, colour = "#4A4A4A", size = 3) +
  coord_flip(clip = "off") +
  labs(title = "Diversity of weighted amenity mix", x = NULL, y = "Shannon diversity") +
  theme_clean
print(p3)   # show in the RStudio Plots pane
all_charts[["diversity_ranking"]] <- p3
ggsave("figures/diversity_ranking.png", p3, width = 7, height = 4)

# (4) heatmap of weighted share by campus and category, using a single-hue gradient
heat <- wcounts %>% filter(threshold == big) %>%
  complete(campus, category, fill = list(w_norm = 0))
p4 <- ggplot(heat, aes(category, campus, fill = w_norm)) +
  geom_tile(colour = "white", linewidth = 0.8) +
  geom_text(aes(label = sprintf("%.2f", w_norm)), colour = "#333333", size = 3) +
  scale_fill_gradient(low = "#F5F5F5", high = FLAT_BLUE) +
  labs(title = paste0("Weighted category share by campus (", big, " m)"),
       x = NULL, y = NULL, fill = "Share") +
  theme_clean + theme(axis.text.x = element_text(angle = 30, hjust = 1))
print(p4)   # show in the RStudio Plots pane
all_charts[["heatmap_campus_category"]] <- p4
ggsave("figures/heatmap_campus_category.png", p4, width = 9, height = 5)

# (5) amenity mix per campus, as a 100%-stacked bar
p5 <- wcounts %>% filter(threshold == big) %>%
  ggplot(aes(reorder(campus, w_norm, sum), w_norm, fill = category)) +
  geom_col(position = "fill", width = 0.65) + coord_flip() +
  scale_fill_manual(values = category_colours) +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Weighted amenity mix by campus", x = NULL, y = "Share", fill = NULL) +
  theme_clean
print(p5)   # show in the RStudio Plots pane
all_charts[["mix_by_campus"]] <- p5
ggsave("figures/mix_by_campus.png", p5, width = 8, height = 5)

# (6) dumbbell chart: change in weighted score from the inner to the outer radius
dumb <- metrics %>% select(campus, threshold, weighted_score) %>%
  pivot_wider(names_from = threshold, values_from = weighted_score, names_prefix = "t")
tmin <- paste0("t", min(thresholds)); tmax <- paste0("t", max(thresholds))
p6 <- ggplot(dumb, aes(y = reorder(campus, .data[[tmax]]))) +
  geom_segment(aes(x = .data[[tmin]], xend = .data[[tmax]],
                   yend = reorder(campus, .data[[tmax]])), colour = "grey80", linewidth = 1) +
  geom_point(aes(x = .data[[tmin]], colour = paste0(min(thresholds), " m")), size = 2.6) +
  geom_point(aes(x = .data[[tmax]], colour = paste0(max(thresholds), " m")), size = 2.6) +
  scale_colour_manual(values = c(FLAT_GOLD, FLAT_BLUE)) +
  labs(title = "Weighted-score gain from inner to outer radius",
       x = "Weighted access score", y = NULL, colour = NULL) +
  theme_clean
print(p6)   # show in the RStudio Plots pane
all_charts[["dumbbell_thresholds"]] <- p6
ggsave("figures/dumbbell_thresholds.png", p6, width = 8, height = 5)

# (7) OpenStreetMap vs university-run facilities, raw counts
src <- amen %>% filter(dist <= big) %>% group_by(campus, source) %>% summarise(n = n(), .groups = "drop")
p7 <- ggplot(src, aes(reorder(campus, n, sum), n, fill = source)) +
  geom_col(width = 0.65) + coord_flip() +
  scale_fill_manual(values = source_colours) +
  labs(title = "OpenStreetMap vs. university-run facilities",
       x = NULL, y = "Count", fill = NULL) +
  theme_clean
print(p7)   # show in the RStudio Plots pane
all_charts[["osm_vs_official"]] <- p7
ggsave("figures/osm_vs_official.png", p7, width = 8, height = 5)

# (8a) non-park amenities compared with the baseline neighbourhoods; the
# dashed line marks the baseline median, explained in the subtitle
camp_total <- amen %>% filter(dist <= big, category != "Park") %>%
  group_by(campus) %>% summarise(total = n(), .groups = "drop")

p8a <- ggplot(camp_total, aes(reorder(campus, total), total)) +
  geom_col(fill = FLAT_BLUE, width = 0.6) + coord_flip() +
  geom_hline(yintercept = baseline_median_nonpark, colour = "#4A4A4A",
             linewidth = 0.6, linetype = "dashed") +
  labs(title = paste0("Non-park amenities vs. typical Zurich neighbourhood (", big, " m)"),
       subtitle = paste0("Dashed line: baseline median across 10 neighbourhoods (", 
                         baseline_median_nonpark, "; MAD ", round(baseline_mad_nonpark, 1), ")"),
       x = NULL, y = "Total amenities (excl. parks)") +
  theme_clean
print(p8a)   # show in the RStudio Plots pane
all_charts[["vs_baseline_nonpark"]] <- p8a
ggsave("figures/vs_baseline_nonpark.png", p8a, width = 8, height = 5)

# (8b) park area compared with the baseline neighbourhoods, in hectares
camp_park <- park_area_by_campus_at(max(thresholds)) %>% mutate(park_ha = park_weight / 10000)
p8b <- ggplot(camp_park, aes(reorder(campus, park_ha), park_ha)) +
  geom_col(fill = category_colours[["Park"]], width = 0.6) + coord_flip() +
  geom_hline(yintercept = baseline_median_park / 10000, colour = "#4A4A4A",
             linewidth = 0.6, linetype = "dashed") +
  labs(title = paste0("Park area vs. typical Zurich neighbourhood (", big, " m)"),
       subtitle = paste0("Dashed line: baseline median (", round(baseline_median_park/10000, 1),
                         " ha; MAD ", round(baseline_mad_park/10000, 1), " ha)"),
       x = NULL, y = "Park area (hectares)") +
  theme_clean
print(p8b)   # show in the RStudio Plots pane
all_charts[["vs_baseline_park"]] <- p8b
ggsave("figures/vs_baseline_park.png", p8b, width = 8, height = 5)

# (8c) composite score (non-park share plus park share), campuses and baseline together
composite_median <- median(composite$composite_score[composite$group == "Baseline"])
composite_mad    <- mad(composite$composite_score[composite$group == "Baseline"])

p8c <- ggplot(composite, aes(reorder(campus, composite_score), composite_score, fill = group)) +
  geom_col(width = 0.65) + coord_flip() +
  geom_hline(yintercept = composite_median, colour = "#4A4A4A",
             linewidth = 0.6, linetype = "dashed") +
  scale_fill_manual(values = c(Campus = FLAT_BLUE, Baseline = "grey60")) +
  labs(title = paste0("Composite access score: campuses vs. Zurich neighbourhoods (", big, " m)"),
       subtitle = "Equal-weight sum of non-park share and park-area share; dashed line: baseline median",
       x = NULL, y = "Composite score", fill = NULL) +
  theme_clean
print(p8c)   # show in the RStudio Plots pane
all_charts[["composite_score"]] <- p8c
ggsave("figures/composite_score.png", p8c, width = 8, height = 6)

# (9) distribution of non-park amenities and park area across the baseline neighbourhoods
p9 <- baseline_combined %>%
  mutate(park_ha = park_weight / 10000) %>%
  select(campus, non_park_total, park_ha) %>%
  pivot_longer(c(non_park_total, park_ha), names_to = "measure", values_to = "value") %>%
  mutate(measure = recode(measure, non_park_total = "Non-park amenities",
                          park_ha = "Park area (ha)")) %>%
  ggplot(aes(x = value)) +
  geom_histogram(bins = 6, fill = FLAT_BLUE, colour = "white", linewidth = 0.4) +
  facet_wrap(~measure, scales = "free_x") +
  labs(title = "Distribution across 10 Zurich baseline neighbourhoods",
       x = NULL, y = "Number of neighbourhoods") +
  theme_clean + theme(strip.text = element_text(colour = "#3A3A3A"),
                      strip.background = element_rect(fill = "grey95", colour = NA))
print(p9)   # show in the RStudio Plots pane
all_charts[["baseline_distribution"]] <- p9
ggsave("figures/baseline_distribution.png", p9, width = 9, height = 4.5)

# (9b) baseline neighbourhoods ranked by non-park amenities
p9b <- ggplot(baseline_combined, aes(x = reorder(campus, non_park_total), y = non_park_total)) +
  geom_col(fill = FLAT_BLUE, width = 0.6) + coord_flip() +
  geom_hline(yintercept = baseline_median_nonpark, colour = "#4A4A4A",
             linewidth = 0.6, linetype = "dashed") +
  labs(title = "Baseline neighbourhoods, ranked by non-park amenities",
       x = NULL, y = paste0("Amenities within ", big, " m")) +
  theme_clean
print(p9b)   # show in the RStudio Plots pane
all_charts[["baseline_ranked"]] <- p9b
ggsave("figures/baseline_ranked.png", p9b, width = 7, height = 5)

# ============================================================================
# STEP 8 - Interactive maps
# ============================================================================
pal <- colorFactor(palette = unname(category_colours), levels = names(category_colours))
# parks are shown as green polygon area rather than points, so they are excluded here
amen_in <- amen[amen$dist <= big & amen$category != "Park", ]

campus_green   <- green_polygons_at(big)            # clipped green-space polygons, campuses
baseline_green <- baseline_green_polygons_at(big)   # clipped green-space polygons, baseline points

overview_map <- leaflet() %>%
  addProviderTiles(providers$CartoDB.Positron) %>%
  { if (!is.null(campus_green) && nrow(campus_green) > 0)
    addPolygons(., data = campus_green, color = "#117733", weight = 1,
                fillColor = "#117733", fillOpacity = 0.30, label = ~campus)
    else . } %>%
  { if (!is.null(baseline_green) && nrow(baseline_green) > 0)
    addPolygons(., data = baseline_green, color = "grey40", weight = 1,
                fillColor = "grey40", fillOpacity = 0.25, label = ~campus)
    else . } %>%
  addCircleMarkers(data = amen_in, lng = ~lon, lat = ~lat,
                   color = "white", weight = 0.6, fillColor = ~pal(category),
                   fillOpacity = 0.85, radius = 5, popup = ~paste0(name, " (", category, ")")) %>%
  addCircles(data = campuses, lng = ~lon, lat = ~lat, radius = big,
             color = "black", weight = 1, fill = FALSE, dashArray = "4") %>%
  addCircles(data = campuses, lng = ~lon, lat = ~lat, radius = min(thresholds),
             color = "black", weight = 1, fill = FALSE) %>%
  addCircleMarkers(data = campuses, lng = ~lon, lat = ~lat,       # campus centre dots
                   color = "black", weight = 1.5, fillColor = centre_colour,
                   fillOpacity = 1, radius = 6) %>%
  addLabelOnlyMarkers(data = campuses, lng = ~lon, lat = ~lat, label = ~campus,
                      labelOptions = labelOptions(noHide = TRUE, textOnly = TRUE,
                                                  direction = "top", style = list("font-weight" = "bold"))) %>%
  # baseline residential control points
  addCircleMarkers(data = baseline_pts, lng = ~lon, lat = ~lat,
                   color = "black", weight = 1.5, fillColor = "grey40",
                   fillOpacity = 0.9, radius = 7, popup = ~campus) %>%
  addCircles(data = baseline_pts, lng = ~lon, lat = ~lat, radius = big,
             color = "grey40", weight = 1, fill = FALSE, dashArray = "2") %>%
  addLabelOnlyMarkers(data = baseline_pts, lng = ~lon, lat = ~lat, label = ~campus,
                      labelOptions = labelOptions(noHide = TRUE, textOnly = TRUE,
                                                  direction = "bottom",
                                                  style = list("color" = "grey30", "font-style" = "italic"))) %>%
  addLegend(pal = pal, values = names(category_colours), title = "Category")
print(overview_map)   # show in the RStudio Viewer pane
saveWidget(overview_map, normalizePath("figures/map_overview.html", mustWork = FALSE), selfcontained = TRUE)

# each per-campus map is stored here so it can be redisplayed later,
# e.g.  campus_maps[["Zentrum"]]
campus_maps <- list()

for (k in 1:nrow(campuses)) {
  camp <- campuses[k, ]
  pts  <- amen[amen$campus == camp$campus & amen$dist <= big & amen$category != "Park", ]
  camp_green_k <- if (!is.null(campus_green)) campus_green[campus_green$campus == camp$campus, ] else NULL
  
  m <- leaflet() %>%
    addProviderTiles(providers$CartoDB.Positron) %>%
    setView(lng = camp$lon, lat = camp$lat, zoom = 15) %>%
    { if (!is.null(camp_green_k) && nrow(camp_green_k) > 0)
      addPolygons(., data = camp_green_k, color = "#117733", weight = 1,
                  fillColor = "#117733", fillOpacity = 0.30)
      else . } %>%
    addCircleMarkers(data = pts, lng = ~lon, lat = ~lat, color = "white", weight = 0.6,
                     fillColor = ~pal(category), fillOpacity = 0.85, radius = 6,
                     popup = ~paste0(name, " (", category, ")")) %>%
    addCircles(lng = camp$lon, lat = camp$lat, radius = big,
               color = "black", weight = 1, fill = FALSE, dashArray = "4") %>%
    addCircles(lng = camp$lon, lat = camp$lat, radius = min(thresholds),
               color = "black", weight = 1, fill = FALSE) %>%
    addCircleMarkers(lng = camp$lon, lat = camp$lat, color = "black", weight = 1.5,
                     fillColor = centre_colour, fillOpacity = 1, radius = 6) %>%
    addLabelOnlyMarkers(lng = camp$lon, lat = camp$lat, label = camp$campus,
                        labelOptions = labelOptions(noHide = TRUE, textOnly = TRUE)) %>%
    addLegend(pal = pal, values = names(category_colours), title = "Category")
  campus_maps[[camp$campus]] <- m   # store for later reuse
  print(m)   # show in the RStudio Viewer pane
  saveWidget(m, normalizePath(paste0("figures/map_", gsub("[^A-Za-z]", "_", camp$campus), ".html"),
                              mustWork = FALSE), selfcontained = TRUE)
}
log_time("Step 8: Maps (overview + per-campus)")

# ============================================================================
# STEP 9 - Walking isochrones
# ============================================================================
iso_counts <- NULL
if (have_osrm) {
  library(osrm)
  options(osrm.server = "https://routing.openstreetmap.de/routed-foot/",
          osrm.profile = "foot")
  sf::sf_use_s2(FALSE)                         # planar test -> avoids degenerate-edge error
  amen_sf <- st_as_sf(amen, coords = c("lon","lat"), crs = 4326)
  iso_list <- list()
  iso_map <- leaflet() %>% addProviderTiles(providers$CartoDB.Positron)
  
  # walking time is derived from the outer threshold rather than fixed, so
  # it stays consistent if `thresholds` changes
  walk_minutes <- round(big / WALK_SPEED_M_PER_MIN)
  walk_label   <- paste0(walk_minutes, "-min walk")
  message("Isochrone walking time: ", walk_minutes, " min (matches ", big, " m at ",
          WALK_SPEED_M_PER_MIN, " m/min)")
  
  for (k in 1:nrow(campuses)) {
    camp <- campuses[k, ]
    iso <- tryCatch(osrmIsochrone(loc = c(camp$lon, camp$lat), breaks = c(0, walk_minutes), res = 30),
                    error = function(e) NULL)
    if (is.null(iso)) next
    iso <- st_make_valid(st_transform(iso, 4326))
    # keep only the polygon piece that contains the campus, dropping any detached fragments
    parts <- suppressWarnings(st_cast(iso, "POLYGON"))
    camp_pt <- st_sfc(st_point(c(camp$lon, camp$lat)), crs = 4326)
    keep <- which(st_intersects(parts, camp_pt, sparse = FALSE)[, 1])
    if (length(keep) == 0) keep <- which.max(as.numeric(st_area(parts)))
    iso <- parts[keep, ]
    inside <- st_within(amen_sf, iso, sparse = FALSE)[, 1]
    iso_list[[camp$campus]] <- data.frame(campus = camp$campus, total_walk = sum(inside))
    iso_map <- iso_map %>%
      addPolygons(data = iso, color = "#0072B2", weight = 1, fillOpacity = 0.15) %>%
      addCircleMarkers(lng = camp$lon, lat = camp$lat, color = "black", weight = 1.5,
                       fillColor = centre_colour, fillOpacity = 1, radius = 6) %>%
      addLabelOnlyMarkers(lng = camp$lon, lat = camp$lat, label = camp$campus,
                          labelOptions = labelOptions(noHide = TRUE, textOnly = TRUE,
                                                      direction = "top", style = list("font-weight" = "bold")))
    Sys.sleep(1)
  }
  sf::sf_use_s2(TRUE)
  if (length(iso_list) > 0) {
    iso_counts <- bind_rows(iso_list)
    write.csv(iso_counts, "data/isochrone_counts.csv", row.names = FALSE)
    print(iso_map)   # show in the RStudio Viewer pane
    saveWidget(iso_map, normalizePath("figures/map_isochrones.html", mustWork = FALSE), selfcontained = TRUE)
    cmp <- metrics %>% filter(threshold == big) %>% select(campus, circle = raw_total) %>%
      left_join(iso_counts, by = "campus")
    p9_iso <- cmp %>% pivot_longer(c(circle, total_walk), names_to = "method", values_to = "n") %>%
      mutate(method = recode(method, circle = paste0(big, " m circle"), total_walk = walk_label)) %>%
      ggplot(aes(reorder(campus, n), n, fill = method)) +
      geom_col(position = "dodge", width = 0.65) + coord_flip() +
      scale_fill_manual(values = setNames(c(FLAT_GOLD, FLAT_BLUE),
                                          c(paste0(big, " m circle"), walk_label))) +
      labs(title = "Straight-line circle vs. real walking access",
           x = NULL, y = "Total amenities", fill = NULL) +
      theme_clean
    print(p9_iso)   # show in the RStudio Plots pane
    all_charts[["circle_vs_walk"]] <- p9_iso
    ggsave("figures/circle_vs_walk.png", p9_iso, width = 8, height = 5)
    message("Isochrones done.")
  }
} else {
  message("osrm not installed - skipping walking isochrones. install.packages('osrm')")
}
log_time("Step 9: Walking isochrones")

message("ALL DONE. Data in data/, charts and maps in figures/.")
message("Redisplay any chart with all_charts[[\"<name>\"]], e.g. all_charts[[\"composite_score\"]]")
message("Redisplay any campus map with campus_maps[[\"<campus>\"]], e.g. campus_maps[[\"Zentrum\"]]")

# Full, unambiguous paths to the output folders
cat("\nFull path to data folder:    ", normalizePath("data"),  "\n")
cat("Full path to figures folder: ", normalizePath("figures"), "\n")

# ---- Timing profile: percentage of total runtime per section --------------
total_min <- sum(unlist(.timing_log))
timing_df <- data.frame(
  section = names(.timing_log),
  minutes = round(unlist(.timing_log), 2),
  row.names = NULL
)
timing_df$percent <- round(100 * timing_df$minutes / total_min, 1)
timing_df <- timing_df[order(-timing_df$minutes), ]
write.csv(timing_df, "data/timing_profile.csv", row.names = FALSE)

cat("\n===== TIMING PROFILE =====\n")
print(timing_df, row.names = FALSE)
cat(sprintf("\nTotal runtime: %.2f min\n", total_min))
