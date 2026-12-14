# Existing grocery stores around each candidate site and the City's two sites, a rough estimate of how much a public store would compete with them, and the yearly cost of the 30% discount.
#
# Run after 05_isochrone_catchments.R and 06_spending.R
#
# Inputs: Data/NY_Retail_Food_Stores_20261204.csv
#   NYS Dept. of Agriculture & Markets, "Retail Food Stores", data.ny.gov
#   Data/city_selected_sites.csv - the City's two sites and their announced sizes
#
# Store classes (licensed stores only):
#   Supermarket  = 6,000+ sq ft (the FRESH program's full-service threshold), or a known supermarket chain/"supermarket" in the name when size is blank
#   Small food store = everything else (bodegas, delis, small grocers, gas-station marts)
#   Excluded     = pharmacies, dollar stores, convenience chains, Target, Amazon, and licensed food businesses that aren't grocery stores (breweries, bakeries, coffee roasters, manufacturers, wholesalers)
#
# Steps:
#   1. Classify stores, and check, with 2026 stores, the earlier (2019 USDA) finding that most high-need residents live within 1/2 mile of a supermarket.
#   2. Competition within a 10-minute walk of each candidate site and the City's two sites: supermarkets and small stores, distance to the nearest supermarket,
#      whether a supermarket is already on the site, and residents' supermarket spending (06_spending.R) vs. existing supermarkets' estimated sales.
#   3. Yearly cost of the 30% discount (what shoppers save; roughly what the City covers), by store size and by site,
#      and by site if only SNAP households get the discount.
#   4. Supermarket capacity by neighborhood (NTA): supermarket square feet per 10,000 residents, compared with the City's target of 30,000 sq ft per 10,000, plus small stores per supermarket.
#   5. Supermarket capacity by tract: supermarket sq ft per 10,000 residents within 1/2 mile of each tract's population center.
#
# Outputs:
#   food_stores_nyc.gpkg                 - classified store points, for QGIS
#   supermarket_access_2026.csv          - step 1
#   site_competition.csv                 - step 2, candidate sites
#   city_sites_competition.csv           - step 2, the City's two sites
#   subsidy_scenarios.csv                - step 3, by store size and for all five stores
#   site_subsidy.csv                     - step 3, by site (all shoppers and SNAP shoppers only)
#   supermarket_capacity_nta.gpkg        - step 4, neighborhood layer for QGIS
#   supermarket_capacity_nta.csv         - step 4, all neighborhoods
#   supermarket_capacity_by_hardship.csv - step 4, by hardship level
#   supermarket_capacity_tracts.gpkg/.csv - step 5

library(tidyverse)
library(sf)

half_mile_ft   <- 2640
sales_low      <- 500    # $ per total sq ft per year
# FMI 2025: $19.59 a week per sq ft of selling area (fmi.org/our-research/food-industry-facts)
sales_high     <- round(19.59 * 52, -1)                    # $1,020 per selling sq ft per year
# FMI 2020: sales per total sq ft were 72% of sales per selling sq ft ($12.33 vs $17.02, Supermarket News)
sales_mid      <- round(sales_high * 12.33 / 17.02, -1)    # $740 per total sq ft per year
new_store_sqft <- 15000  # typical store; also used for vacant lots in step 3
max_store_sqft <- 20000  # step 3: cap for candidates in existing retail space
discount       <- 0.30   # NYC Groceries' average discount on the essentials basket
basket_share   <- c(low = 0.50, mid = 0.58, high = 2/3)  # essentials' share of store sales (06's basket_share.csv, less non-food)
snap_spend_ratio <- c(low = 0.82, high = 1)  # SNAP households' grocery spending vs. other households (USDA ERS: EIB-176, 2017; ERR-348, 2025)
sqft_cap       <- 60000  # a few license records are clearly mistyped (e.g. 1.2 million sq ft for a deli)
city_target    <- 30000  # City's goal: sq ft of full-service grocery per 10,000 residents
min_nta_pop    <- 1000   # skip park/airport NTAs with almost no residents

# 1. Read and classify stores
exclude_re <- regex(paste(
  "PHARMACY", "\\bCVS\\b", "DUANE READE?", "WALGREEN", "RITE AID", "DOLLAR", "99 ?CENT",
  "MAX DEALS", "TARGET", "PRIME NOW", "AMAZON", "7-ELEVEN", "GOPUFF",
  # licensed food businesses that aren't grocery stores
  "CHOCOLAT", "BREW(ING|ERY)?\\b", "\\bBEER\\b", "WINERY", "WIDOW JANE", "COFFEE", "\\bCAF(E|FE)\\b",
  "ITO EN", "JUICE", "SUSHI", "BAKERY", "BKRY", "\\bBREADS?\\b", "BAGEL", "DONUT", "PRETZEL",
  "CANNOLI", "PATISSERIE", "CAKE", "RAVIOLI", "PICKLE", "\\bNUTS\\b", "ORWASHER", "SCHALLER",
  "RESTAURANT DEPOT", "RESTAURANT OWNERS", "CHEFS CHOICE", "BRUNCKHORST", "COLUCCIO", "CANNERY",
  "PAPERIFIC", "PRODUCTIONS", "CONVIVE BRANDS", "GOURMET BOUTIQUE", sep = "|"), ignore_case = TRUE)

chain_re <- regex(paste(
  "KEY ?FOOD", "C[- ]?TOWN", "FINE FARE", "FOOD BAZAAR", "IDEAL FOOD", "FOOD ?TOWN", "GRISTEDE",
  "FOOD UNIVERSE", "BRAVO", "TRADER JOE", "WESTERN BEEF", "WHOLE FOODS", "STOP ?& ?SHOP",
  "MORTON WILLIAMS", "SHOP ?FAIR", "BJ'?S WHOLESALE", "D'?AGOSTINO", "ASSOCIATED", "LIDL",
  "CITY FRESH", "H ?MART", "SUPER ?FRESH", "NET ?COST", "FOOD EMPORIUM", "TRADE FAIR",
  "MET (FRESH|FOOD)", "ALDI", "PIONEER", "COSTCO", "BROOKLYN FARE", "FOOD DYNASTY",
  "FAIRWAY", "SHOPRITE", "COMPARE FOODS", "WEGMANS", "SUPERMARKET", sep = "|"), ignore_case = TRUE)

stores <- read_csv("Data/NY_Retail_Food_Stores_20261204.csv",
                   col_types = cols(.default = "c")) %>%
  filter(County %in% c("BRONX", "KINGS", "NEW YORK", "QUEENS", "RICHMOND"),
         !is.na(Georeference)) %>%
  mutate(
    name     = coalesce(`DBA Name`, `Entity Name`),
    sqft     = as.numeric(str_remove_all(`Square Footage`, ",")),   # "1,000" -> 1000
    excluded = str_detect(name, exclude_re),
    chain    = str_detect(name, chain_re),
    deli     = str_detect(name, regex("\\bDELI\\b|GRILL", ignore_case = TRUE)) & !chain,
    store_class = case_when(
      excluded                                   ~ "Excluded (not a grocery store)",
      !deli & (sqft >= 6000 | (is.na(sqft) & chain)) ~ "Supermarket",
      TRUE                                       ~ "Small food store"
    )
  ) %>%
  st_as_sf(wkt = "Georeference", crs = 4326) %>%
  st_transform(2263)

# Supermarket floor space for supply estimates: fix typos, etc.
med_super_sqft <- median(stores$sqft[stores$store_class == "Supermarket" & !is.na(stores$sqft)])
stores <- stores %>%
  mutate(super_sqft = if_else(store_class == "Supermarket",
                              pmin(coalesce(sqft, med_super_sqft), sqft_cap), 0))

st_write(stores %>% select(License = `License Number`, name, County, sqft, store_class, super_sqft),
         "output/gis/food_stores_nyc.gpkg", delete_dsn = TRUE, quiet = TRUE)

supers <- stores %>% filter(store_class == "Supermarket")
smalls <- stores %>% filter(store_class == "Small food store")

# Check the 2019 access finding with 2026 stores: residents within 1/2 mile of a supermarket, by hardship level
need <- st_read("output/gis/need_index_2020tracts.gpkg", quiet = TRUE) %>%
  st_drop_geometry() %>%
  select(GEOID, need_class)

res_lots <- read_csv("output/residential_lots_pop.csv",
                     col_types = cols(bbl = "c", GEOID = "c", .default = col_guess())) %>%
  filter(!is.na(est_pop)) %>%
  st_as_sf(coords = c("xcoord", "ycoord"), crs = 2263)

lots <- res_lots %>%
  left_join(need, by = "GEOID") %>%
  filter(!is.na(need_class))

near_zone <- st_union(st_buffer(supers, half_mile_ft))
lots$near_super <- lengths(st_intersects(lots, near_zone)) > 0

access_2026 <- lots %>%
  st_drop_geometry() %>%
  group_by(need_class) %>%
  summarise(residents = round(sum(est_pop)),
            pct_within_half_mile = round(100 * sum(est_pop[near_super]) / sum(est_pop), 1),
            .groups = "drop") %>%
  mutate(need_class = factor(need_class, levels = c("Low need", "Medium need", "High need"))) %>%
  arrange(need_class)
write_csv(access_2026, "output/tables/supermarket_access_2026.csv")

# 2. Competition within a 10-minute walk of each candidate site and the City's two sites (city sites use their name as cand_id)
city_csv <- read_csv("Data/city_selected_sites.csv", show_col_types = FALSE)

sites <- bind_rows(
  st_read("output/gis/candidate_sites_top.gpkg", quiet = TRUE) %>%
    st_transform(2263) %>%
    select(cand_id, retailarea),
  city_csv %>%
    st_as_sf(coords = c("longitude", "latitude"), crs = 4326) %>%
    st_transform(2263) %>%
    transmute(cand_id = name) %>%
    st_set_geometry("geom"))

zones <- bind_rows(
  st_read("output/gis/isochrones_with_stats.gpkg", quiet = TRUE) %>% st_transform(2263) %>% select(cand_id),
  st_read("output/gis/isochrones_city_sites_with_stats.gpkg", quiet = TRUE) %>% st_transform(2263) %>% transmute(cand_id = name))

in_zone <- function(points, zones) {
  st_join(points, zones, join = st_within, left = FALSE) %>% st_drop_geometry()
}
super_in <- in_zone(supers, zones) %>%
  group_by(cand_id) %>%
  summarise(supermarkets = n(), super_sqft = sum(super_sqft), .groups = "drop")
small_in <- in_zone(smalls, zones) %>% count(cand_id, name = "small_food_stores")

nearest <- st_nearest_feature(sites, supers)
sites$nearest_super_ft   <- round(as.numeric(st_distance(sites, supers[nearest, ], by_element = TRUE)))
sites$nearest_super_name <- supers$name[nearest]

# Demand: residents' supermarket spending within the walk ($ millions/yr), from 06_spending.R
spend <- read_csv("output/tables/site_spending.csv", show_col_types = FALSE)

competition_all <- sites %>%
  st_drop_geometry() %>%
  left_join(spend %>% select(cand_id, BoroName, NTAName, address, site_type, demand_m = walk_supermkt_m), by = "cand_id") %>%
  left_join(super_in, by = "cand_id") %>%
  left_join(small_in, by = "cand_id") %>%
  mutate(
    across(c(supermarkets, super_sqft, small_food_stores), ~ replace_na(.x, 0)),
    supermarket_on_site = nearest_super_ft <= 150,     # flag: check before recommending
    # Existing supermarkets' estimated sales in the area ($ millions/yr)
    supply_low_m  = round(super_sqft * sales_low  / 1e6, 1),
    supply_mid_m  = round(super_sqft * sales_mid  / 1e6, 1),
    supply_high_m = round(super_sqft * sales_high / 1e6, 1),
    # Positive = residents spend more at supermarkets than nearby stores sell (money leaves)
    leakage_mid_m = round(demand_m - supply_mid_m, 1),
    # Share of local supermarket spending a new store would need to capture
    new_store_sales_m = round(new_store_sqft * sales_mid / 1e6, 1),
    capture_share_pct = round(100 * new_store_sales_m / demand_m, 1)
  )

competition <- competition_all %>%
  filter(site_type != "City-selected") %>%
  select(cand_id, BoroName, NTAName, address, site_type, nearest_super_ft, nearest_super_name,
         supermarkets, super_sqft, small_food_stores, demand_m, supermarket_on_site,
         starts_with("supply_"), leakage_mid_m, new_store_sales_m, capture_share_pct) %>%
  arrange(BoroName, cand_id)
write_csv(competition, "output/tables/site_competition.csv")

city_competition <- competition_all %>%
  filter(site_type == "City-selected") %>%
  left_join(city_csv %>% select(name, site_id, sq_ft), by = c("cand_id" = "name")) %>%
  select(site_id, name = cand_id, borough = BoroName, sq_ft, nearest_super_ft, nearest_super_name,
         demand_m, supermarkets, super_sqft, supply_mid_m, leakage_mid_m, new_store_sales_m, capture_share_pct)
write_csv(city_competition, "output/tables/city_sites_competition.csv")

# 3. Yearly cost of the 30% discount = store sales x essentials' share of sales x 30%
sales_psf <- c(low = sales_low, mid = sales_mid, high = sales_high)
cost_m    <- function(sales_m, scen) sales_m * basket_share[[scen]] * discount

# By store size, and for all five stores (the City's two sites plus three typical stores)
lamarqueta_sqft <- city_csv$sq_ft[city_csv$name == "La Marqueta"]
subsidy_scenarios <- tibble(label = c(sprintf("La Marqueta (%s sq ft)", format(lamarqueta_sqft, big.mark = ",")),
                                      sprintf("Typical store (%s sq ft)", format(new_store_sqft, big.mark = ",")),
                                      sprintf("Larger store (%s sq ft)", format(max_store_sqft, big.mark = ",")),
                                      "All five stores"),
                            sqft  = c(lamarqueta_sqft, new_store_sqft, max_store_sqft,
                                      sum(city_csv$sq_ft) + 3 * new_store_sqft))
for (sc in names(sales_psf)) {
  subsidy_scenarios[[sc]] <- round(cost_m(subsidy_scenarios$sqft * sales_psf[[sc]] / 1e6, sc), 2)
}
write_csv(subsidy_scenarios, "output/tables/subsidy_scenarios.csv")

# By site. Store size: the city's announced sizes; existing retail space (capped); new_store_sqft on vacant lots.
# Sales: the smaller of capacity and the store's floor-space share of supermarket spending within the walk
#   (walking shoppers only, so sales may be understated).
high_need <- bind_rows(
  read_csv("output/tables/catchments_circle_vs_walk.csv", show_col_types = FALSE) %>% select(site = cand_id, walk_high_need_pop, walk_snap_hh),
  read_csv("output/tables/city_sites_catchments.csv", show_col_types = FALSE) %>% select(site = name, walk_high_need_pop, walk_snap_hh))

site_subsidy <- competition_all %>%
  left_join(city_csv %>% select(name, sq_ft), by = c("cand_id" = "name")) %>%
  transmute(site = cand_id, borough = BoroName, city_selected = site_type == "City-selected", demand_m, super_sqft,
            store_sqft = case_when(city_selected                ~ sq_ft,
                                   str_detect(site_type, "vacant") ~ new_store_sqft,
                                   TRUE                          ~ pmin(retailarea, max_store_sqft))) %>%
  mutate(fair_share_m = demand_m * store_sqft / (super_sqft + store_sqft))

# SNAP shoppers only: SNAP households' share of supermarket spending within the walk
#   Tract spending is spread to lots by units (as in 06); within a tract, SNAP households spend snap_spend_ratio x other households.
snap_lots <- res_lots %>%
  inner_join(st_read("output/gis/need_spending_tracts.gpkg", quiet = TRUE) %>%
               st_drop_geometry() %>%
               select(GEOID, supermkt_total, pct_snap), by = "GEOID") %>%
  filter(!is.na(supermkt_total), !is.na(pct_snap)) %>%
  group_by(GEOID) %>%
  mutate(spend = supermkt_total * unitsres / sum(unitsres)) %>%
  ungroup() %>%
  mutate(s         = pct_snap / 100,
         snap_low  = spend * s * snap_spend_ratio[["low"]] / (s * snap_spend_ratio[["low"]] + 1 - s),
         snap_high = spend * s * snap_spend_ratio[["high"]] / (s * snap_spend_ratio[["high"]] + 1 - s))

snap_share <- in_zone(snap_lots, zones) %>%
  group_by(cand_id) %>%
  summarise(snap_share_low  = sum(snap_low)  / sum(spend),
            snap_share_high = sum(snap_high) / sum(spend), .groups = "drop") %>%
  mutate(snap_share_mid = (snap_share_low + snap_share_high) / 2)

site_subsidy <- site_subsidy %>% left_join(snap_share, by = c("site" = "cand_id"))

for (sc in names(sales_psf)) {
  sales <- pmin(site_subsidy$store_sqft * sales_psf[[sc]] / 1e6, site_subsidy$fair_share_m)
  site_subsidy[[paste0("sales_", sc, "_m")]] <- round(sales, 2)
  site_subsidy[[paste0("cost_", sc, "_m")]]  <- round(cost_m(sales, sc), 2)
  site_subsidy[[paste0("cost_snap_", sc, "_m")]] <- round(cost_m(sales, sc) * site_subsidy[[paste0("snap_share_", sc)]], 2)
}

site_subsidy <- site_subsidy %>%
  left_join(high_need, by = "site") %>%
  mutate(cost_low_per_resident  = round(1e6 * cost_low_m  / walk_high_need_pop),
         cost_mid_per_resident  = round(1e6 * cost_mid_m  / walk_high_need_pop),
         cost_high_per_resident = round(1e6 * cost_high_m / walk_high_need_pop),
         # SNAP-only scenario, per SNAP household within the walk
         cost_snap_mid_per_snap_hh = round(1e6 * cost_snap_mid_m / walk_snap_hh),
         snap_share_low_pct  = round(100 * snap_share_low),
         snap_share_high_pct = round(100 * snap_share_high)) %>%
  select(site, borough, city_selected, store_sqft, starts_with("sales_"), cost_low_m, cost_mid_m, cost_high_m,
         cost_low_per_resident, cost_mid_per_resident, cost_high_per_resident,
         snap_share_low_pct, snap_share_high_pct, cost_snap_low_m, cost_snap_mid_m, cost_snap_high_m, cost_snap_mid_per_snap_hh) %>%
  arrange(borough, desc(cost_mid_m))

write_csv(site_subsidy, "output/tables/site_subsidy.csv")

# 4. Supermarket capacity by neighborhood (NTA)
#    Accessibility measured as store CAPACITY relative to population, not distance.
#    Stores are assigned to the 2020 tract they sit in; tracts roll up to NTAs.
tract_layer <- st_read("output/gis/need_index_2020tracts.gpkg", quiet = TRUE) %>%
  select(GEOID, BoroName, NTAName, popE, eligible, need_class)

stores_by_tract <- stores %>%
  filter(store_class != "Excluded (not a grocery store)") %>%
  st_join(tract_layer %>% select(GEOID), join = st_within) %>%
  st_drop_geometry() %>%
  filter(!is.na(GEOID)) %>%
  group_by(GEOID) %>%
  summarise(supermarkets = sum(store_class == "Supermarket"),
            super_sqft   = sum(super_sqft),
            small_stores = sum(store_class == "Small food store"),
            .groups = "drop")

tracts_cap <- tract_layer %>%
  left_join(stores_by_tract, by = "GEOID") %>%
  mutate(across(c(supermarkets, super_sqft, small_stores), ~ replace_na(.x, 0)),
         popE = replace_na(popE, 0))

# NTA hardship for context (population-weighted need score and rank, from the need index script)
nta_rank <- read_csv("output/tables/nta_priority_ranking.csv", show_col_types = FALSE) %>%
  select(BoroName, NTAName, need_score_wtd, rank_citywide)

capacity_nta <- tracts_cap %>%
  group_by(BoroName, NTAName) %>%
  summarise(residents    = sum(popE),
            supermarkets = sum(supermarkets),
            super_sqft   = sum(super_sqft),
            small_stores = sum(small_stores),
            geom         = st_union(geom),
            .groups = "drop") %>%
  filter(residents >= min_nta_pop) %>%
  mutate(
    super_sqft_per_10k   = round(super_sqft / residents * 1e4),
    meets_city_target    = super_sqft_per_10k >= city_target,
    # extra supermarket floor space needed to reach the target (0 if already met)
    sqft_gap_to_target   = pmax(0, round(city_target * residents / 1e4 - super_sqft)),
    small_per_supermarket = if_else(supermarkets > 0, round(small_stores / supermarkets, 1), NA_real_),
    capacity_class = cut(super_sqft_per_10k, c(-Inf, 15000, 30000, 45000, Inf), right = FALSE,
                         labels = c("Under 15K (lowest)", "15K-30K", "30K-45K", "45K+ (highest)"))
  ) %>%
  left_join(nta_rank, by = c("BoroName", "NTAName")) %>%
  mutate(capacity_class = as.character(capacity_class))

st_write(capacity_nta, "output/gis/supermarket_capacity_nta.gpkg", delete_dsn = TRUE, quiet = TRUE)
write_csv(st_drop_geometry(capacity_nta) %>% arrange(super_sqft_per_10k),
          "output/tables/supermarket_capacity_nta.csv")

# Capacity and store mix by hardship level (tract-based, ranked tracts only)
capacity_by_hardship <- tracts_cap %>%
  st_drop_geometry() %>%
  filter(eligible == 1, !is.na(need_class)) %>%
  group_by(need_class) %>%
  summarise(residents             = sum(popE),
            super_sqft_per_10k    = round(sum(super_sqft) / sum(popE) * 1e4),
            small_stores_per_10k  = round(sum(small_stores) / sum(popE) * 1e4, 1),
            small_per_supermarket = round(sum(small_stores) / sum(supermarkets), 1),
            .groups = "drop") %>%
  mutate(need_class = factor(need_class, levels = c("Low need", "Medium need", "High need"))) %>%
  arrange(need_class)
write_csv(capacity_by_hardship, "output/tables/supermarket_capacity_by_hardship.csv")

# 5. Supermarket capacity by tract
#    Most tracts contain no supermarket, so capacity is measured within 1/2 mile of each tract's population-weighted center
all_lots <- res_lots %>% filter(est_pop > 0)

tract_centers <- all_lots %>%
  mutate(x = st_coordinates(.)[, 1], y = st_coordinates(.)[, 2]) %>%
  st_drop_geometry() %>%
  group_by(GEOID) %>%
  summarise(x = weighted.mean(x, est_pop), y = weighted.mean(y, est_pop), .groups = "drop") %>%
  st_as_sf(coords = c("x", "y"), crs = 2263)

catchments <- st_buffer(tract_centers, half_mile_ft)

catch_supply <- st_join(catchments, supers %>% select(super_sqft), join = st_contains) %>%
  st_drop_geometry() %>%
  group_by(GEOID) %>%
  summarise(supermarkets_half_mi = sum(!is.na(super_sqft)),
            super_sqft_half_mi   = sum(super_sqft, na.rm = TRUE), .groups = "drop")

catch_pop <- st_join(catchments, all_lots %>% select(est_pop), join = st_contains) %>%
  st_drop_geometry() %>%
  group_by(GEOID) %>%
  summarise(residents_half_mi = sum(est_pop, na.rm = TRUE), .groups = "drop")

capacity_tract <- tracts_cap %>%
  select(GEOID, BoroName, NTAName, popE, eligible, need_class,
         supermarkets_in_tract = supermarkets, super_sqft_in_tract = super_sqft) %>%
  left_join(catch_supply, by = "GEOID") %>%
  left_join(catch_pop, by = "GEOID") %>%
  mutate(across(c(supermarkets_half_mi, super_sqft_half_mi), ~ replace_na(.x, 0)),
         super_sqft_per_10k_half_mi = if_else(residents_half_mi > 0,
                                              round(super_sqft_half_mi / residents_half_mi * 1e4), NA_real_),
         meets_city_target = super_sqft_per_10k_half_mi >= city_target)

st_write(capacity_tract, "output/gis/supermarket_capacity_tracts.gpkg", delete_dsn = TRUE, quiet = TRUE)
write_csv(st_drop_geometry(capacity_tract), "output/tables/supermarket_capacity_tracts.csv")

