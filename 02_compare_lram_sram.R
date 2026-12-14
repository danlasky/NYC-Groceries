# Compare two USDA measures of food access for NYC census tracts:
#   - LRAM (Large Retailer Access Map, 2019 data, 2010 tracts): distance to supermarkets, supercenters, and large grocery stores
#   - SRAM (SNAP-authorized Retailer Access Map, 2025 release, 2020 tracts): distance to ANY SNAP-authorized store (includes bodegas, pharmacies, etc.)
# LRAM is moved onto 2020 tracts with the NHGIS 2010->2020 tract crosswalk so the two can be compared tract by tract
#
# Inputs:
#   NYC LRAM FoodAccessResearchAtlasData2019.xlsx - USDA ERS Food Access Research Atlas (LRAM), filtered to NYC by county name (i.e., New York county, Bronx county, Queens county, Kings county, and Richmond county)
#   NYC 2025 SRAM FARA data.xlsx                  - USDA ERS Food Access Research Atlas (SRAM), filtered to NYC by county name
#   nhgis_tr2010_tr2020_36/                       - IPUMS NHGIS 2010->2020 tract crosswalk, New York
#   nyct2020_26d/                                 - NYC DCP 2020 census tracts (shoreline clipped)

library(tidyverse)
library(readxl)
library(sf)

dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("output/tables",  recursive = TRUE, showWarnings = FALSE)
dir.create("output/gis",     recursive = TRUE, showWarnings = FALSE)

# USDA urban low-access rule at 1/2 mile: a tract is low access if >= 500 people or >= 33% of residents live more than 1/2 mile from the nearest store.
la_rule <- function(lapop, share) (lapop >= 500) | (share >= 33)

boro_from_fips <- c("005" = "Bronx", "047" = "Brooklyn", "061" = "Manhattan",
                    "081" = "Queens", "085" = "Staten Island")

# Read LRAM (2010 tracts)
lram_raw <- read_excel("Data/NYC LRAM FoodAccessResearchAtlasData2019.xlsx",
                       sheet = "Food Access Research Atlas",
                       na = c("", "NULL"))   # LRAM marks missing values with the text "NULL"

lram <- lram_raw %>%
  transmute(
    GEOID10      = as.character(CensusTract), # Excel stores IDs as numbers
    pop2010      = Pop2010,
    lowinc       = LowIncomeTracts,
    la_half      = LATracts_half,
    lila_half    = LILATracts_halfAnd10,
    # lapophalf is blank only in tracts that aren't flagged low access
    # Treat blank as 0 people beyond 1/2 mile; this slightly undercounts
    lapop_half   = replace_na(lapophalf, 0),
    share_half   = replace_na(lapophalfshare, 0)
  )

# Check: blanks only occur in non-low-access tracts
stopifnot(all(lram_raw$LATracts_half[is.na(lram_raw$lapophalf)] == 0))

# Read SRAM (2020 tracts) - straight-line distance, to match LRAM's method
sram_sd <- read_excel("Data/NYC 2025 SRAM FARA data.xlsx",
                      sheet = "Straight-Line Distance Data", skip = 1, na = c("", "N/A")) # skip row 1 because it's the title row
sram_gen <- read_excel("Data/NYC 2025 SRAM FARA data.xlsx",
                       sheet = "GeneralTractCharacteristic Data", skip = 1, na = c("", "N/A"))

sram <- sram_sd %>%
  transmute(
    GEOID           = as.character(CensusTract20),
    sram_la_half    = SD_SRAM_LATracts_half,
    sram_lila_half  = SD_SRAM_LILATracts_halfAnd10,
    sram_lapop_half = SD_SRAM_lapophalf,
    sram_share_half = SD_SRAM_lapophalfshare
  ) %>%
  left_join(sram_gen %>%
              transmute(GEOID = as.character(CensusTract20),
                        pop2020 = POP2020,
                        sram_lowinc = LowIncomeTracts),
            by = "GEOID")

# Crosswalk LRAM from 2010 to 2020 tracts (Claude helped correct this section)
#    Counts are multiplied by wt_pop and summed into each 2020 tract
#    Flags can't be split, so low access is re-derived from the moved counts, and low-income status comes from the 2010 tract contributing the most people
xwalk <- read_csv("Data/nhgis_tr2010_tr2020_36/nhgis_tr2010_tr2020_36.csv",
                  col_types = cols(tr2010ge = "c", tr2020ge = "c", .default = "?")) %>%
  filter(substr(tr2020ge, 3, 5) %in% names(boro_from_fips))   # NYC targets only

lram20 <- xwalk %>%
  inner_join(lram, by = c("tr2010ge" = "GEOID10")) %>%
  mutate(pop_part   = pop2010 * wt_pop,
         lapop_part = lapop_half * wt_pop) %>%
  group_by(GEOID = tr2020ge) %>%
  summarize(
    lram_pop2010    = sum(pop_part),
    lram_lapop_half = sum(lapop_part),
    lram_lowinc     = lowinc[which.max(pop_part)],
    .groups = "drop"
  ) %>%
  mutate(
    lram_share_half = if_else(lram_pop2010 > 0, 100 * lram_lapop_half / lram_pop2010, NA_real_),
    lram_la_half    = as.integer(la_rule(lram_lapop_half, coalesce(lram_share_half, 0))),
    lram_lila_half  = as.integer(lram_la_half == 1 & lram_lowinc == 1)
  )

# Combine on 2020 tracts and classify agreement
tracts20 <- st_read("Data/nyct2020_26d/nyct2020.shp", quiet = TRUE) %>%
  select(GEOID, BoroName, NTAName)

compare <- tracts20 %>%
  left_join(sram,   by = "GEOID") %>%
  left_join(lram20, by = "GEOID") %>%
  mutate(
    agreement = case_when(
      is.na(lram_la_half) | is.na(sram_la_half) ~ NA_character_,
      lram_la_half == 1 & sram_la_half == 1     ~ "Both",
      lram_la_half == 1                         ~ "Supermarkets only (LRAM)",
      sram_la_half == 1                         ~ "Any SNAP store only (SRAM)",
      TRUE                                      ~ "Neither"
    ),
    agreement = factor(agreement, levels = c("Supermarkets only (LRAM)",
                                             "Both",
                                             "Any SNAP store only (SRAM)",
                                             "Neither"))
  )

st_write(compare, "output/gis/lram_sram_compare_2020tracts.gpkg",
         delete_dsn = TRUE, quiet = TRUE) 

# Summary tables
citywide <- compare %>%
  st_drop_geometry() %>%
  summarize(
    tracts                        = n(),
    lram_low_access_tracts        = sum(lram_la_half,   na.rm = TRUE),
    sram_low_access_tracts        = sum(sram_la_half,   na.rm = TRUE),
    lram_lila_tracts              = sum(lram_lila_half, na.rm = TRUE),
    sram_lila_tracts              = sum(sram_lila_half, na.rm = TRUE),
    lram_people_beyond_half_mile  = round(sum(lram_lapop_half, na.rm = TRUE)),
    sram_people_beyond_half_mile  = sum(sram_lapop_half, na.rm = TRUE)
  )
write_csv(citywide, "output/tables/lram_vs_sram_citywide.csv")

by_boro <- compare %>%
  st_drop_geometry() %>%
  group_by(BoroName) %>%
  summarize(
    lram_people_beyond_half_mile = round(sum(lram_lapop_half, na.rm = TRUE)),
    sram_people_beyond_half_mile = sum(sram_lapop_half, na.rm = TRUE),
    lram_low_access_tracts       = sum(lram_la_half, na.rm = TRUE),
    sram_low_access_tracts       = sum(sram_la_half, na.rm = TRUE),
    .groups = "drop"
  )
write_csv(by_boro, "output/tables/lram_vs_sram_by_borough.csv")

agree_tab <- compare %>%
  st_drop_geometry() %>%
  count(agreement, name = "tracts")
write_csv(agree_tab, "output/tables/lram_vs_sram_agreement.csv")
