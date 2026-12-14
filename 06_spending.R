# Add household grocery spending to the economic hardship index, and estimate the grocery spending within a 10-minute walk of each candidate site and the City's two sites.
#
# Run after 03_hardship_index.R, 04_candidate_sites.R and 05_isochrone_catchments.R
#
# Input: Excel export from SimplyAnalytics (Consumer Buying Power, 2026) for census tract-level income, food at home expenditures, retail expenditures, and grocery spending by category

# Outputs:
#   need_spending_tracts.gpkg     - hardship index + spending, for QGIS
#   spending_by_need_class.csv    - grocery spending by hardship level (low / medium / high)
#   site_spending.csv             - spending within a 10-minute walk of each candidate site and city site
#   basket_share.csv              - share of food-at-home spending by category (citywide)

library(tidyverse)
library(readxl)
library(sf)

# 1. Import the SimplyAnalytics export
sa_cols <- c(
  GEOID               = "FIPS",
  med_hh_inc_2025     = "Median Household Income, 2025 [Estimated]",
  food_home_total     = "Food at home ($), 2026",
  food_home_avg       = "Average Food at home ($), 2026",
  supermkt_total      = "Supermarkets and Other Grocery (except Convenience) Retailers (NAICS 44511) ($), 2026",
  supermkt_avg        = "Average Supermarkets and Other Grocery (except Convenience) Retailers (NAICS 44511) ($), 2026",
  fruitveg_total      = "Fruits and vegetables ($), 2026",
  fruitveg_avg        = "Average Fruits and vegetables ($), 2026",
  meat_total          = "Meats, poultry, fish, and eggs ($), 2026",
  dairy_total         = "Dairy products ($), 2026",
  cereal_total        = "Cereals and bakery products ($), 2026",
  sugar_total         = "Sugar and other sweets ($), 2026",
  fats_total          = "Fats and oils ($), 2026",
  misc_total          = "Miscellaneous foods ($), 2026"
)

spend <- read_excel("Data/NYC_consumer_expenditures_and_store_counts.xlsx",
                    col_types = "text") %>%            # keep FIPS as text (leading digits intact)
  select(all_of(sa_cols)) %>%
  mutate(across(-GEOID, as.numeric)) %>%
  mutate(
    sa_households = if_else(food_home_avg > 0, food_home_total / food_home_avg, NA_real_),
    # Approximate grocery burden: average food-at-home spending as % of median income
    food_home_pct_inc = if_else(med_hh_inc_2025 > 0, 100 * food_home_avg / med_hh_inc_2025, NA_real_)
  )

stopifnot(!any(duplicated(spend$GEOID)), all(nchar(spend$GEOID) == 11))

# 2. Join to the economic hardship index and compare spending by hardship level
need <- st_read("output/gis/need_index_2020tracts.gpkg", quiet = TRUE)

need_spend <- need %>%
  left_join(spend, by = "GEOID")

st_write(need_spend, "output/gis/need_spending_tracts.gpkg", delete_dsn = TRUE, quiet = TRUE)

by_need <- need_spend %>%
  st_drop_geometry() %>%
  filter(eligible == 1, !is.na(need_class), sa_households > 0) %>%
  group_by(need_class) %>%
  summarise(
    tracts                 = n(),
    households             = round(sum(sa_households)),
    # true per-household averages: total spending / total households
    avg_food_home_per_hh   = round(sum(food_home_total) / sum(sa_households)),
    avg_supermkt_per_hh    = round(sum(supermkt_total)  / sum(sa_households)),
    avg_fruitveg_per_hh    = round(sum(fruitveg_total)  / sum(sa_households)),
    # typical tract: median of (avg food-at-home / median income)
    median_food_home_pct_inc = round(median(food_home_pct_inc, na.rm = TRUE), 1),
    # share of food-at-home spending on staples: core = produce, meat, dairy, cereals; broad adds sugar, fats and oils
    pct_core_basket  = round(100 * sum(fruitveg_total + meat_total + dairy_total + cereal_total) / sum(food_home_total), 1),
    pct_broad_basket = round(100 * sum(fruitveg_total + meat_total + dairy_total + cereal_total +
                                         sugar_total + fats_total) / sum(food_home_total), 1),
    .groups = "drop"
  ) %>%
  mutate(hardship = factor(recode(need_class, "Low need" = "Low hardship",
                                  "Medium need" = "Medium hardship", "High need" = "High hardship"),
                           levels = c("Low hardship", "Medium hardship", "High hardship")),
         .before = 1) %>%
  select(-need_class) %>%
  arrange(hardship)

write_csv(by_need, "output/tables/spending_by_need_class.csv")

# Citywide category shares of food-at-home spending (SimplyAnalytics applies the same mix in every tract)
basket <- spend %>%
  summarise(across(c(fruitveg_total, meat_total, dairy_total, cereal_total, sugar_total, fats_total, misc_total),
                   ~ round(100 * sum(.x, na.rm = TRUE) / sum(food_home_total, na.rm = TRUE), 1))) %>%
  pivot_longer(everything(), names_to = "category", values_to = "pct_of_food_at_home") %>%
  mutate(category = str_remove(category, "_total"))
write_csv(basket, "output/tables/basket_share.csv")

# 3. Spread each tract's spending across its residential lots (by units)
lots <- read_csv("output/residential_lots_pop.csv",
                 col_types = cols(bbl = "c", GEOID = "c", .default = col_guess())) %>%
  filter(!is.na(GEOID)) %>%
  group_by(GEOID) %>%
  mutate(unit_share = unitsres / sum(unitsres)) %>%
  ungroup() %>%
  left_join(spend %>% select(GEOID, food_home_total, supermkt_total), by = "GEOID") %>%
  mutate(est_food_home = food_home_total * unit_share,
         est_supermkt  = supermkt_total  * unit_share) %>%
  filter(!is.na(est_food_home)) %>%
  st_as_sf(coords = c("xcoord", "ycoord"), crs = 2263)

# 4. Spending within a 10-minute walk of each candidate site (cand_id) and city site (cand_id = its name)
walks <- bind_rows(
  st_read("output/gis/isochrones_with_stats.gpkg", quiet = TRUE) %>%
    st_transform(2263) %>%
    select(cand_id, BoroName, NTAName, address, site_type),
  st_read("output/gis/isochrones_city_sites_with_stats.gpkg", quiet = TRUE) %>%
    st_transform(2263) %>%
    transmute(cand_id = name, BoroName = borough, site_type = "City-selected"))

site_spend <- st_join(lots, walks %>% select(cand_id), join = st_within, left = FALSE) %>%
  st_drop_geometry() %>%
  group_by(cand_id) %>%
  summarise(walk_food_home_m = round(sum(est_food_home) / 1e6, 1),    # $ millions per year
            walk_supermkt_m  = round(sum(est_supermkt)  / 1e6, 1),
            .groups = "drop")

site_spend <- walks %>%
  st_drop_geometry() %>%
  left_join(site_spend, by = "cand_id")

write_csv(site_spend, "output/tables/site_spending.csv")
