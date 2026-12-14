# Re-count who lives near each top candidate site using real 10-minute walking areas (isochrones) instead of 1/2-mile circles, and compare the two
#
# Notes for replication:
#   - Run 04_candidate_sites.R before running this script because 04_candidate_sites.R generates two inputs for this script.
#   - Walking areas must be created in QGIS using the TravelTime plugin before this script can be run because this script uses QGIS isochrones as an input
#   Inputs:
#     1. candidate_sites_top.gpkg (an output from 04_candidate_sites.R)
#     2. residential_lots_pop.csv (an output from 04_candidate_sites.R)
#     3. isochrones_10min_walk.gpkg (an output from QGIS)
#     4. Data/city_selected_sites.csv and Data/isochrones_city_sites_10min_walk.gpkg (QGIS) for the City's two sites
#
# Outputs:
#   catchments_circle_vs_walk.csv
#   isochrones_with_stats.gpkg
#   city_sites_catchments.csv
#   isochrones_city_sites_with_stats.gpkg

library(tidyverse)
library(sf)

iso_path <- "Data/isochrones_10min_walk.gpkg"

# Inputs (everything transformed to NY's CRS EPSG: 2263)
sites <- st_read("output/gis/candidate_sites_top.gpkg", quiet = TRUE) %>%
  st_transform(2263)

iso <- st_read(iso_path, quiet = TRUE) %>%
  st_transform(2263) %>%
  st_make_valid() %>%
  st_set_geometry("geom") %>%
  mutate(iso_row = row_number())

res_pts <- read_csv("output/residential_lots_pop.csv",
                    col_types = cols(bbl = "c", GEOID = "c", .default = col_guess())) %>%
  filter(!is.na(est_pop)) %>%
  st_as_sf(coords = c("xcoord", "ycoord"), crs = 2263)

# Link each walking area to its candidate site
#    Each area is assigned to the site closest to it (distance 0 = the site is inside).
#    Rule: If two sites both fall inside one area, the site nearest the area's center wins. Sites can sit slightly outside their own area when the lot's center point is far from a street, so a small gap is allowed.
max_gap_ft <- 500

d_site_iso  <- st_distance(sites, iso)                          # sites x areas, feet
d_site_cent <- st_distance(sites, st_centroid(st_geometry(iso)))

link <- map_dfr(seq_len(nrow(iso)), function(j) {
  d   <- as.numeric(d_site_iso[, j])
  hit <- which(d == min(d))
  if (length(hit) > 1) hit <- hit[which.min(as.numeric(d_site_cent[hit, j]))]
  tibble(iso_row = j, cand_id = sites$cand_id[hit], gap_ft = round(d[hit]))
})

# Checks (recommended by Claude)
if (any(link$gap_ft > max_gap_ft)) {
  warning("These walking areas are more than ", max_gap_ft, " ft from any site - check them in QGIS: ",
          paste(link$iso_row[link$gap_ft > max_gap_ft], collapse = ", "))
}
dupes <- link$cand_id[duplicated(link$cand_id)]
if (length(dupes) > 0) {
  warning("More than one walking area matched these sites (was Result aggregation set to NORMAL?): ",
          paste(unique(dupes), collapse = ", "))
}
missing <- setdiff(sites$cand_id, link$cand_id)
if (length(missing) > 0) {
  warning("No walking area for these sites (re-run them in QGIS): ", paste(missing, collapse = ", "))
}

iso <- iso %>%
  inner_join(link %>% filter(gap_ft <= max_gap_ft), by = "iso_row") %>%
  group_by(cand_id) %>%                         # if a site got 2+ pieces, merge them
  summarize(geom = st_union(geom), .groups = "drop")

# Count residents in each walking area
walk_stats <- st_join(res_pts, iso, join = st_within, left = FALSE) %>%
  st_drop_geometry() %>%
  group_by(cand_id) %>%
  summarize(
    walk_res_units     = sum(unitsres),
    walk_pop           = round(sum(est_pop, na.rm = TRUE)),
    walk_high_need_pop = round(sum(est_high_need_pop, na.rm = TRUE)),
    walk_households    = round(sum(est_hh, na.rm = TRUE)),
    walk_noveh_hh      = round(sum(est_noveh_hh, na.rm = TRUE)),
    walk_snap_hh       = round(sum(est_snap_hh, na.rm = TRUE)),
    .groups = "drop"
  )

walk_area <- iso %>%
  mutate(walk_area_sqmi = as.numeric(st_area(geom)) / 27878400) %>%   # sq ft -> sq mi
  st_drop_geometry()

# Compare with the 1/2-mile circles from previous step (coworker recommendation)
circle_area_sqmi <- pi * 0.5^2

comparison <- sites %>%
  st_drop_geometry() %>%
  select(cand_id, BoroName, NTAName, address, site_type,
         circle_pop = pop, circle_high_need_pop = high_need_pop) %>%
  left_join(walk_stats, by = "cand_id") %>%
  left_join(walk_area,  by = "cand_id") %>%
  mutate(
    walk_area_pct_of_circle = round(100 * walk_area_sqmi / circle_area_sqmi),
    walk_pop_pct_of_circle  = round(100 * walk_pop / circle_pop),
    walk_pct_snap_hh        = round(100 * walk_snap_hh / walk_households, 1),
    walk_pct_noveh_hh       = round(100 * walk_noveh_hh / walk_households, 1),
    walk_area_sqmi          = round(walk_area_sqmi, 2)
  ) %>%
  arrange(BoroName, desc(walk_high_need_pop)) %>%
  group_by(BoroName) %>%
  mutate(walk_rank = row_number()) %>%
  ungroup()

write_csv(comparison, "output/tables/catchments_circle_vs_walk.csv")
st_write(iso %>% left_join(comparison, by = "cand_id"),
         "output/gis/isochrones_with_stats.gpkg", delete_dsn = TRUE, quiet = TRUE)

# City-selected sites (La Marqueta and the Peninsula): same counts, to compare with the candidate sites
#   Inputs: Data/city_selected_sites.csv (lat/long from Google Maps)
#           Data/isochrones_city_sites_10min_walk.gpkg (QGIS TravelTime: walking, 10 min, NORMAL)
city_iso_path <- "Data/isochrones_city_sites_10min_walk.gpkg"

city_sites <- read_csv("Data/city_selected_sites.csv", show_col_types = FALSE) %>%
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326) %>%
  st_transform(2263)

city_iso <- st_read(city_iso_path, quiet = TRUE) %>%
  st_transform(2263) %>%
  st_make_valid() %>%
  st_set_geometry("geom")

# Each walking area goes to the nearest city site
city_iso$site_id <- city_sites$site_id[st_nearest_feature(city_iso, city_sites)]
city_iso <- city_iso %>%
  group_by(site_id) %>%
  summarize(geom = st_union(geom), .groups = "drop")

# Residents within a 1/2-mile circle (same as the candidate sites in 04)
city_circles <- st_buffer(city_sites, 2640) %>% select(site_id)

count_people <- function(areas, prefix) {
  st_join(res_pts, areas, join = st_within, left = FALSE) %>%
    st_drop_geometry() %>%
    group_by(site_id) %>%
    summarize(pop           = round(sum(est_pop, na.rm = TRUE)),
              high_need_pop = round(sum(est_high_need_pop, na.rm = TRUE)),
              households    = round(sum(est_hh, na.rm = TRUE)),
              noveh_hh      = round(sum(est_noveh_hh, na.rm = TRUE)),
              snap_hh       = round(sum(est_snap_hh, na.rm = TRUE)),
              .groups = "drop") %>%
    rename_with(~ paste0(prefix, .x), -site_id)
}

city_stats <- city_sites %>%
  st_drop_geometry() %>%
  select(site_id, name, borough, sq_ft) %>%
  left_join(count_people(city_circles, "circle_"), by = "site_id") %>%
  left_join(count_people(city_iso, "walk_"), by = "site_id") %>%
  left_join(city_iso %>%
              mutate(walk_area_sqmi = round(as.numeric(st_area(geom)) / 27878400, 2)) %>%
              st_drop_geometry(), by = "site_id") %>%
  mutate(walk_pct_snap_hh  = round(100 * walk_snap_hh / walk_households, 1),
         walk_pct_noveh_hh = round(100 * walk_noveh_hh / walk_households, 1))

# Where each city site would rank if added to its borough's candidate sites (by high-need residents within a 10-minute walk)
city_stats <- city_stats %>%
  rowwise() %>%
  mutate(rank_vs_borough_candidates = 1 + sum(comparison$walk_high_need_pop[comparison$BoroName == borough] > walk_high_need_pop),
         n_sites_compared           = 1 + sum(comparison$BoroName == borough)) %>%
  ungroup()

write_csv(city_stats, "output/tables/city_sites_catchments.csv")
st_write(city_iso %>% left_join(city_stats, by = "site_id"),
         "output/gis/isochrones_city_sites_with_stats.gpkg", delete_dsn = TRUE, quiet = TRUE)
