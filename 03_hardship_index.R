# Combine supermarket access (USDA LRAM) with household need (ACS 2020-2024) to find where a public grocery store would help most
#
# Methods:
#   NEED: for each tract, rank it against all NYC tracts (0-100 percentile) on 3 indicators, then average the 3 ranks:
#     % households receiving SNAP (food budget pressure)
#     % people below the poverty line
#     % renter households paying 30%+ of income on rent
#     Note: % households without a vehicle is kept as a separate column that isn't included in the need score. It's included as a check because those without a car can't drive to other food retailers that may be cheaper
#   ACCESS - share of residents living more than 1/2 mile from a supermarket or large grocery store (LRAM) (using USDA's straight-line distance)
#   Tracts are then put in a 3 x 3 grid (need low/med/high x access near/partial/far) for a bivariate map, and summed up to neighborhoods (NTAs) to rank candidate areas.
#
# Outputs:
#   need_index_2020tracts.gpkg     - tract layer for QGIS maps
#   need_index_nta.gpkg            - neighborhood (NTA) layer for QGIS maps (tracts are too small, so they roll up into NTAs)
#   hardship_profile_by_class.csv  - typical tract in each hardship group
#   hardship_by_borough.csv        - residents and tracts in each hardship group, by borough and citywide
#   nta_priority_ranking.csv       - all NTAs, ranked
#   top_ntas_by_borough.csv        - top 5 per borough
#   selected_sites_check.csv       - where the city's 2 chosen sites rank
#   sensitivity_weights.csv        - does the ranking hold if weights change?
#   sensitivity_top5_by_version.csv   - side-by-side comparison of the top 5 neighborhoods under each of the 6 versions of the need score

library(tidyverse)
library(sf)

min_pop <- 500   # tracts with fewer residents are excluded from ranking (ACS too noisy)

# Load inputs
compare <- st_read("output/gis/lram_sram_compare_2020tracts.gpkg", quiet = TRUE)

acs <- read_csv("Data/acs_tracts_nyc.csv",
                col_types = cols(GEOID = col_character(), .default = col_guess())) %>%
  mutate(
    # Share of households under $50,000 (B19001 brackets 1-9)
    pct_under_50k = 100 * (inc_b01E + inc_b02E + inc_b03E + inc_b04E + inc_b05E +
                           inc_b06E + inc_b07E + inc_b08E + inc_b09E) / inc_totE,
    pct_under_50k = if_else(is.finite(pct_under_50k), pct_under_50k, NA_real_)
  ) %>%
  select(GEOID, popE, med_hh_incE, hh_totE,
         pct_no_vehicle, pct_snap, pct_poverty, pct_rent_burdened, pct_under_50k)

fi <- read_csv("Data/CityHealthDash-tracts.csv",
               col_types = cols(geo_fips = "c", .default = col_guess())) %>%
  filter(metric_name == "Food Insecurity") %>%
  transmute(GEOID = str_pad(geo_fips, 11, pad = "0"), food_insecure_pct = est)

tracts <- compare %>%
  select(GEOID, BoroName, NTAName,
         lram_share_half, lram_lapop_half, lram_la_half,
         sram_share_half, agreement) %>%
  left_join(acs, by = "GEOID") %>%
  left_join(fi, by = "GEOID")

# Need score: average percentile rank of the 3 indicators
pctile <- function(x) 100 * percent_rank(x)   # 0 = lowest tract in NYC, 100 = highest

ranked <- tracts %>%
  mutate(eligible = !is.na(popE) & popE >= min_pop &
                    !is.na(lram_share_half) &
                    if_all(c(pct_no_vehicle, pct_snap, pct_poverty, pct_rent_burdened,
                             pct_under_50k), ~ !is.na(.x)))

elig <- ranked %>%
  st_drop_geometry() %>%
  filter(eligible) %>%
  mutate(
    p_no_vehicle = pctile(pct_no_vehicle),
    p_snap       = pctile(pct_snap),
    p_poverty    = pctile(pct_poverty),
    p_rent_burd  = pctile(pct_rent_burdened),
    p_under_50k  = pctile(pct_under_50k),
    p_food_insec = pctile(food_insecure_pct),
    need_score   = (p_snap + p_poverty + p_rent_burd) / 3,
    need_class   = cut(need_score, quantile(need_score, c(0, 1/3, 2/3, 1)),
                       labels = c("Low need", "Medium need", "High need"),
                       include.lowest = TRUE),
    # Access classes follow USDA's thresholds (USDA defines low-access when 33%+ of residents live more than 1/2 mile from large food retailer)
    # Share of each tract's residents who live more than 1/2 mile from the nearest supermarket/large grocery store (via straight-line distance from USDA LRAM)
    #   Near = under 10% of residents live more than 1/2 mile away
    #   Partly near = 10% to <33% of residents live more than 1/2 mile away
    #   Far = 33%+ of residents live more than 1/2 mile away
    # I used 10% as a cutoff to separate tracts where nearly everyone lives within 1/2 mile from the nearest supermarket/large grocery bc NYC is dense and using the standard USDA definition alone would make it hard to rank tracts
    access_class = cut(lram_share_half, c(-Inf, 10, 33, Inf), right = FALSE,
                       labels = c("Near (<10% beyond 1/2 mi)",
                                  "Partial (10-33%)",
                                  "Far (33%+)")),
    # Bivariate code for QGIS: e.g. "3-3" = high need AND far from a supermarket
    bivar_code   = paste0(as.integer(need_class), "-", as.integer(access_class)),
    # Residents who are both far from a supermarket and in a high-need tract
    high_need_far_pop = if_else(need_class == "High need", lram_lapop_half, 0)
  ) %>%
  select(GEOID, starts_with("p_"), need_score, need_class, access_class,
         bivar_code, high_need_far_pop)

ranked <- ranked %>% left_join(elig, by = "GEOID")

st_write(ranked %>% mutate(across(where(is.factor), as.character)),
         "output/gis/need_index_2020tracts.gpkg", delete_dsn = TRUE, quiet = TRUE)

# Profile of a typical tract in each hardship group (medians across tracts), for describing the groups in plain terms
hardship_profile <- ranked %>%
  st_drop_geometry() %>%
  filter(eligible) %>%
  group_by(need_class) %>%
  summarise(
    tracts                   = n(),
    residents                = sum(popE),
    min_score                = round(min(need_score), 1),
    max_score                = round(max(need_score), 1),
    median_pct_snap          = round(median(pct_snap), 1),
    median_pct_poverty       = round(median(pct_poverty), 1),
    median_pct_rent_burdened = round(median(pct_rent_burdened), 1),
    median_hh_income         = round(median(med_hh_incE, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  mutate(hardship = recode(as.character(need_class), "Low need" = "Low hardship",
                           "Medium need" = "Medium hardship", "High need" = "High hardship"),
         .before = 1) %>%
  select(-need_class)

write_csv(hardship_profile, "output/tables/hardship_profile_by_class.csv")

# Residents and tracts in each hardship group, by borough and citywide
hardship_tracts <- ranked %>%
  st_drop_geometry() %>%
  filter(eligible)

hardship_by_borough <- bind_rows(
  hardship_tracts %>% mutate(area = BoroName),
  hardship_tracts %>% mutate(area = "New York City")) %>%
  group_by(area, need_class) %>%
  summarise(tracts = n(), residents = sum(popE), .groups = "drop_last") %>%
  mutate(pct_residents = round(100 * residents / sum(residents), 1),
         pct_tracts    = round(100 * tracts / sum(tracts), 1)) %>%
  ungroup() %>%
  mutate(hardship = recode(as.character(need_class), "Low need" = "Low hardship",
                           "Medium need" = "Medium hardship", "High need" = "High hardship"),
         .after = area) %>%
  select(-need_class)

write_csv(hardship_by_borough, "output/tables/hardship_by_borough.csv")

# Neighborhood (NTA) ranking
#    Tracts are too small for siting a store, so sum up to NTAs
#    Main metric: residents living in high-need tracts
#    Tie-breaker: population-weighted need score
#    Also reported: residents of high-need tracts > 1/2 mile from a supermarket
nta_summary <- function(df) {
  df %>%
    group_by(BoroName, NTAName) %>%
    summarise(
      pop                 = sum(popE, na.rm = TRUE),
      high_need_pop       = sum(popE[need_class == "High need"], na.rm = TRUE),
      high_need_far_pop   = round(sum(high_need_far_pop, na.rm = TRUE)),
      far_pop             = round(sum(lram_lapop_half, na.rm = TRUE)),
      need_score_wtd      = weighted.mean(need_score, popE, na.rm = TRUE),
      pct_no_vehicle_wtd  = weighted.mean(pct_no_vehicle, hh_totE, na.rm = TRUE),
      high_need_tracts    = sum(need_class == "High need", na.rm = TRUE),
      .groups = "drop"
    )
}

nta <- ranked %>%
  st_drop_geometry() %>%
  filter(eligible) %>%
  nta_summary() %>%
  mutate(pct_pop_far = 100 * far_pop / pop) %>%
  arrange(desc(high_need_pop), desc(need_score_wtd)) %>%
  mutate(rank_citywide = row_number()) %>%
  group_by(BoroName) %>%
  mutate(rank_in_borough = row_number()) %>%
  ungroup()

write_csv(nta, "output/tables/nta_priority_ranking.csv")

top_ntas <- nta %>%
  group_by(BoroName) %>%
  slice_head(n = 5) %>%
  ungroup()
write_csv(top_ntas, "output/tables/top_ntas_by_borough.csv")

# NTA polygons for QGIS
nta_shapes <- ranked %>%
  group_by(BoroName, NTAName) %>%
  summarise(geometry = st_union(geom), .groups = "drop") %>%
  left_join(nta, by = c("BoroName", "NTAName"))
st_write(nta_shapes, "output/gis/need_index_nta.gpkg", delete_dsn = TRUE, quiet = TRUE)

# How do the city's two chosen sites score relative to my rules for classifying need/access?
#    La Marqueta: East Harlem North, Manhattan
#    The Peninsula: Hunts Point, Bronx
site_check <- nta %>%
  filter(NTAName %in% c("East Harlem (North)", "East Harlem (South)", "Hunts Point")) %>%
  select(BoroName, NTAName, pop, high_need_pop, need_score_wtd, pct_no_vehicle_wtd,
         pct_pop_far, rank_citywide)
write_csv(site_check, "output/tables/selected_sites_check.csv")

# Sensitivity check: does the ranking change if the need measure changes?
# Each line is one version of the need score. A weight of 0 leaves an indicator out. Metrics are weighted equally.
#   veh = % no vehicle, snap = % using SNAP, pov = % poverty,
#   rent = % rent burdened, inc50 = % households under $50k, fi = % adults food insecure
weight_sets <- list(
  main_3_indicators    = c(veh = 0, snap = 1, pov = 1, rent = 1, inc50 = 0),
  plus_no_vehicle      = c(veh = 1, snap = 1, pov = 1, rent = 1, inc50 = 0),
  under_50k_not_pov    = c(veh = 0, snap = 1, pov = 0, rent = 1, inc50 = 1),
  no_rent_burden       = c(veh = 0, snap = 1, pov = 1, rent = 0, inc50 = 0),
  snap_poverty_heavy   = c(veh = 0, snap = 2, pov = 2, rent = 1, inc50 = 0),
  food_insecurity_only = c(veh = 0, snap = 0, pov = 0, rent = 0, inc50 = 0, fi = 1)
)

top5_under <- function(w, name) {
  fi_w <- if ("fi" %in% names(w)) w[["fi"]] else 0
  scored <- ranked %>%
    st_drop_geometry() %>%
    filter(eligible) %>%
    mutate(need_score = (w["veh"] * p_no_vehicle + w["snap"] * p_snap +
                         w["pov"] * p_poverty + w["rent"] * p_rent_burd +
                         w["inc50"] * p_under_50k +
                         (if (fi_w > 0) fi_w * p_food_insec else 0)) / sum(w),
           need_class = cut(need_score, quantile(need_score, c(0, 1/3, 2/3, 1), na.rm = TRUE),
                            labels = c("Low need", "Medium need", "High need"),
                            include.lowest = TRUE),
           high_need_far_pop = if_else(need_class == "High need", lram_lapop_half, 0))
  nta_summary(scored) %>%
    arrange(desc(high_need_pop), desc(need_score_wtd)) %>%
    group_by(BoroName) %>%
    slice_head(n = 5) %>%
    ungroup() %>%
    transmute(weights = name, BoroName, NTAName)
}

# Top 5 NTAs per borough under each weight set, stacked into one table (Claude's recommended method)
sens <- imap_dfr(weight_sets, top5_under)

# How often each NTA makes its borough's top 5?
stability <- sens %>%
  count(BoroName, NTAName, name = "times_in_top5_of_6") %>%
  arrange(BoroName, desc(times_in_top5_of_6))
write_csv(stability, "output/tables/sensitivity_weights.csv")

# Wide version: which NTAs each version puts in the top 5
sens_wide <- sens %>%
  group_by(weights, BoroName) %>%
  mutate(rank = row_number()) %>%
  ungroup() %>%
  pivot_wider(names_from = weights, values_from = NTAName)
write_csv(sens_wide, "output/tables/sensitivity_top5_by_version.csv")
