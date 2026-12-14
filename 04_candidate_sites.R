# Find candidate grocery store sites in the top-need neighborhoods of each borough (set in boros_open), and estimate how many people - and how many high-need residents - live within walking distance of each.
#
# Steps:
#   1. Estimate population for every residential tax lot: each tract's ACS population is split among its lots in proportion to residential units (PLUTO UnitsRes).
#   2. Candidate lots (PLUTO) inside the top-5 need neighborhoods per borough:
#        a) City-owned (OwnerType C or M) vacant land of 10,000+ sq ft, or
#        b) City-owned lot with 10,000+ sq ft of existing retail space, or
#        c) Privately owned lot with 10,000+ sq ft of existing retail space
#      Retail area (not total commercial area) is used because PLUTO's commercial area also counts offices.
#      (10,000 sq ft = the city's minimum for municipal groceries sites.)
#   3. Count residents within a 1/2-mile straight-line radius of each candidate (USDA's urban walking threshold). Repeat this step in QGIS using walking-network plug-in
#   4. Keep the best non-overlapping sites per borough (at least 1 mile apart, so their 1/2-mile catchments don't overlap)
#
# Outputs:
#   residential_lots_pop.csv      - lot-level population estimates
#   candidate_sites_all.gpkg      - every candidate lot, with catchment stats
#   candidate_sites_top.gpkg      - top 5 distinct sites per borough
#   candidate_sites_top.csv

library(tidyverse)
library(sf)

half_mile_ft <- 2640           # NYC data use EPSG:2263
min_sqft     <- 10000
# Boroughs to search. The city has already chosen sites in Manhattan (La Marqueta) and the Bronx (Hunts Point); they're included here so the method's picks can be compared with the city's. Remove them to search only the boroughs still open.
boros_open   <- c("Manhattan", "Bronx", "Brooklyn", "Queens", "Staten Island")
boro_codes   <- c("Manhattan" = "MN", "Bronx" = "BX", "Brooklyn" = "BK",
                  "Queens" = "QN", "Staten Island" = "SI")   # used in site IDs
n_ntas       <- 5              # top-N need neighborhoods per borough to search in
n_sites      <- 5              # sites to keep per borough

# Inputs
pluto <- read_csv(
  "Data/nyc_pluto_26v3_csv/pluto_26v3.csv",
  col_select = c(bbl, address, bct2020, landuse, ownertype, ownername,
                 lotarea, comarea, retailarea, unitsres, xcoord, ycoord),
  col_types = cols(bbl = "c", bct2020 = "c", landuse = "c", .default = col_guess()),
  progress = FALSE
) %>%
  filter(!is.na(xcoord), !is.na(ycoord)) %>%
  mutate(bbl = sprintf("%.0f", as.numeric(bbl)))   # "3022360009.000" -> "3022360009"

# Tract ID lookup: PLUTO uses BoroCT2020 (e.g. 3026400), Census uses GEOID
tract_ids <- st_read("Data/nyct2020_26d/nyct2020.shp", quiet = TRUE) %>%
  st_drop_geometry() %>%
  select(BoroCT2020, GEOID)

need <- st_read("output/gis/need_index_2020tracts.gpkg", quiet = TRUE) %>%
  st_drop_geometry() %>%
  select(GEOID, BoroName, NTAName, need_class)

acs <- read_csv("Data/acs_tracts_nyc.csv",
                col_types = cols(GEOID = "c", .default = col_guess())) %>%
  transmute(GEOID, popE, hhE = hh_totE,
            noveh_hhE = noveh_ownE + noveh_rentE,
            snap_hhE  = snap_yesE)

nta_rank <- read_csv("output/tables/nta_priority_ranking.csv", show_col_types = FALSE)

# Population per residential lot
res_lots <- pluto %>%
  filter(unitsres > 0) %>%
  left_join(tract_ids, by = c("bct2020" = "BoroCT2020")) %>%
  group_by(GEOID) %>%
  mutate(unit_share = unitsres / sum(unitsres)) %>%
  ungroup() %>%
  left_join(acs,  by = "GEOID") %>%
  left_join(need, by = "GEOID") %>%
  mutate(
    est_pop       = popE      * unit_share,
    est_hh        = hhE       * unit_share,
    est_noveh_hh  = noveh_hhE * unit_share,
    est_snap_hh   = snap_hhE  * unit_share,
    est_high_need_pop = if_else(need_class == "High need", est_pop, 0, missing = 0)
  ) %>%
  select(bbl, GEOID, unitsres, xcoord, ycoord, starts_with("est_"))

write_csv(res_lots, "output/residential_lots_pop.csv")

res_pts <- res_lots %>%
  filter(!is.na(est_pop)) %>%
  st_as_sf(coords = c("xcoord", "ycoord"), crs = 2263)

# Candidate lots in the top-need neighborhoods
top_ntas <- nta_rank %>%
  filter(BoroName %in% boros_open) %>%
  group_by(BoroName) %>%
  slice_min(rank_in_borough, n = n_ntas) %>%
  ungroup() %>%
  select(BoroName, NTAName, nta_rank_in_borough = rank_in_borough)

# Candidate lots:
#   1. City-owned (PLUTO ownertype = C) or mixed city and private ownership (M) vacant land (PLUTO landuse = 11) and lot area >= 10,000 sq ft (as per NYC's municipal grocery store guidelines)
#   2. City-owned retail space (PLUTO = C or M) and retail floor area >= 10,000 sq ft
#   3. Any other retail space (private/non-city owned lot) with retail floor area >= 10,000 sq ft
#   Sets site_type labels for evaluation of candidates
candidates <- pluto %>%
  left_join(tract_ids, by = c("bct2020" = "BoroCT2020")) %>%
  left_join(need %>% select(GEOID, BoroName, NTAName), by = "GEOID") %>%
  inner_join(top_ntas, by = c("BoroName", "NTAName")) %>%
  mutate(
    city_owned = ownertype %in% c("C", "M"),
    site_type = case_when(
      city_owned & landuse == "11" & lotarea >= min_sqft      ~ "City-owned, vacant land",
      city_owned & retailarea >= min_sqft                     ~ "City-owned, retail space",
      retailarea >= min_sqft                                  ~ "Private or other owner, retail space",
      TRUE                                                    ~ NA_character_
    )
  ) %>%
  filter(!is.na(site_type)) %>%
  st_as_sf(coords = c("xcoord", "ycoord"), crs = 2263, remove = FALSE)

# Who lives within 1/2 mile of each candidate?
catchment_stats <- function(zones, id_col) {
  # zones: polygons with an id column; returns sums of lot estimates inside each
  zones <- zones %>% select(zone_id = all_of(id_col))
  st_join(res_pts, zones, join = st_within, left = FALSE) %>%
    st_drop_geometry() %>%
    group_by(zone_id) %>%
    summarize(
      res_units      = sum(unitsres),
      pop            = round(sum(est_pop, na.rm = TRUE)),
      high_need_pop  = round(sum(est_high_need_pop, na.rm = TRUE)),
      households     = round(sum(est_hh, na.rm = TRUE)),
      noveh_hh       = round(sum(est_noveh_hh, na.rm = TRUE)),
      snap_hh        = round(sum(est_snap_hh, na.rm = TRUE)),
      .groups = "drop"
    ) %>%
    mutate(pct_noveh_hh = round(100 * noveh_hh / households, 1),
           pct_snap_hh  = round(100 * snap_hh  / households, 1)) %>%
    rename(!!id_col := zone_id)
}

buffers <- candidates %>% select(bbl) %>% st_buffer(half_mile_ft)
cand_stats <- catchment_stats(buffers, "bbl")

candidates <- candidates %>%
  left_join(cand_stats, by = "bbl") %>%
  arrange(BoroName, desc(high_need_pop))

st_write(candidates, "output/gis/candidate_sites_all.gpkg", delete_dsn = TRUE, quiet = TRUE)

# Pick the top sites per borough
pick_distinct <- function(df, n, min_gap) {
  kept <- df[0, ]
  for (i in seq_len(nrow(df))) {
    if (nrow(kept) == n) break
    if (nrow(kept) == 0 ||
        all(as.numeric(st_distance(df[i, ], kept)) > min_gap)) {
      kept <- rbind(kept, df[i, ])
    }
  }
  kept
}

top_sites <- candidates %>%
  group_split(BoroName) %>%
  map(~ pick_distinct(.x, n_sites, 2 * half_mile_ft)) %>%
  bind_rows() %>%
  group_by(BoroName) %>%
  mutate(site_rank = row_number()) %>%
  ungroup() %>%
  mutate(cand_id = paste0(boro_codes[BoroName], "_", site_rank))

top_sites <- top_sites %>%
  relocate(cand_id, BoroName, site_rank, NTAName, address, ownername, site_type,
           pop, high_need_pop, pct_noveh_hh, pct_snap_hh)

# WGS84 (EPSG: 4326) copy for QGIS walking distance ranges
st_write(st_transform(top_sites, 4326), "output/gis/candidate_sites_top.gpkg",
         delete_dsn = TRUE, quiet = TRUE)

top_tbl <- top_sites %>%
  st_drop_geometry() %>%
  select(cand_id, BoroName, site_rank, NTAName, address, bbl, ownername, site_type,
         comarea, retailarea, lotarea, res_units, pop, high_need_pop,
         households, pct_noveh_hh, pct_snap_hh)
write_csv(top_tbl, "output/tables/candidate_sites_top.csv")
