# Pull ACS 2020-2024 5-year estimates for NYC census tracts for the municipal grocery store siting analysis
#
# Note for replicating my work: I used my Census API key to pull data and ran it from my console so the line isn't included in this script. To run this script, use your own Census API key with the tidycensus function: census_api_key
#
# Outputs: Data/acs_tracts_nyc.csv - tract-level demographics to be used to join with SNAP-authorized Retailer Access Map (SRAM)
#          output/tables/acs_borough_city_summary.csv - borough and citywide poverty, SNAP, rent burden, and median income

library(tidycensus)
library(tidyverse)

acs_year <- 2024   # 2020-2024 ACS 5-year: same as SRAM
nyc_counties <- c("005", "047", "061", "081", "085")  # Bronx, Brooklyn, Manhattan, Queens, Staten Island

# Variables
acs_vars <- c(
  pop            = "B01003_001",  # total population
  med_hh_inc     = "B19013_001",  # median household income
  med_earnings   = "B20002_001",  # median earnings, workers 16+
  # Rent burden (B25070): gross rent as % of household income, renter households
  rent_tot       = "B25070_001",
  rent_30_35     = "B25070_007",
  rent_35_40     = "B25070_008",
  rent_40_50     = "B25070_009",
  rent_50plus    = "B25070_010",
  rent_notcomp   = "B25070_011",  # "not computed" - excluded from denominator
  # SNAP usage
  snap_tot       = "B22001_001",
  snap_yes       = "B22001_002",
  # Vehicle availability by tenure (B25044) (to understand households' (in)ability to drive to more distant food retailers)
  hh_tot         = "B25044_001",
  noveh_own      = "B25044_003",
  noveh_rent     = "B25044_010",
  # Poverty: ratio of income to poverty level (C17002)
  pov_tot        = "C17002_001",
  pov_u050       = "C17002_002",
  pov_050_099    = "C17002_003",
  # Tenure
  tenure_tot     = "B25003_001",
  renter_occ     = "B25003_003"
)

# Household income distribution (B19001_001 to _017): total households + 16 income brackets
# Used in the need index sensitivity check for % of households under $50k (brackets 1-9)
inc_vars <- setNames(sprintf("B19001_%03d", 1:17),
                     c("inc_tot", sprintf("inc_b%02d", 1:16)))

# Tract-level pull
acs_tracts_raw <- get_acs(
  geography = "tract",
  state     = "NY",
  county    = nyc_counties,
  variables = c(acs_vars, inc_vars),
  year      = acs_year,
  survey    = "acs5",
  output    = "wide"          # one row per tract; columns end in E (estimate) and M (MOE)
)

acs_tracts <- acs_tracts_raw %>%
  mutate(
    borough = recode(substr(GEOID, 3, 5),
                     "005" = "Bronx", "047" = "Brooklyn", "061" = "Manhattan",
                     "081" = "Queens", "085" = "Staten Island"),

    # Rent burden: share of renter households paying 30%+ (and 50%+) of income on rent
    rent_denom          = rent_totE - rent_notcompE,
    pct_rent_burdened   = 100 * (rent_30_35E + rent_35_40E + rent_40_50E + rent_50plusE) / rent_denom,
    pct_severe_burden   = 100 * rent_50plusE / rent_denom,

    pct_snap            = 100 * snap_yesE / snap_totE,
    pct_no_vehicle      = 100 * (noveh_ownE + noveh_rentE) / hh_totE,
    pct_poverty         = 100 * (pov_u050E + pov_050_099E) / pov_totE,
    pct_renter          = 100 * renter_occE / tenure_totE,

    # Reliability check: coefficient of variation for median income (recommended by a coworker to deal with the fact that ACS is a sample, not a full count, so we can better account for uncertainty)
    med_hh_inc_cv       = 100 * (med_hh_incM / 1.645) / med_hh_incE
  ) %>%
  mutate(across(starts_with("pct_"), ~ if_else(is.finite(.x), .x, NA_real_)))

write_csv(acs_tracts, "Data/acs_tracts_nyc.csv")

# Borough (county) and citywide (place) summaries, for context in the write-up
# Pulled directly so medians are official ACS values (tract medians can't be combined)
acs_areas_raw <- bind_rows(
  get_acs(geography = "county", state = "NY", county = nyc_counties,
          variables = acs_vars, year = acs_year, survey = "acs5", output = "wide"),
  get_acs(geography = "place", state = "NY", variables = acs_vars,
          year = acs_year, survey = "acs5", output = "wide") %>%
    filter(GEOID == "3651000")   # New York city
)

acs_areas <- acs_areas_raw %>%
  mutate(
    area              = recode(GEOID,
                               "36005" = "Bronx", "36047" = "Brooklyn", "36061" = "Manhattan",
                               "36081" = "Queens", "36085" = "Staten Island",
                               "3651000" = "New York City"),
    rent_denom        = rent_totE - rent_notcompE,
    pct_rent_burdened = 100 * (rent_30_35E + rent_35_40E + rent_40_50E + rent_50plusE) / rent_denom,
    pct_severe_burden = 100 * rent_50plusE / rent_denom,
    pct_snap          = 100 * snap_yesE / snap_totE,
    pct_poverty       = 100 * (pov_u050E + pov_050_099E) / pov_totE,
    pct_renter        = 100 * renter_occE / tenure_totE
  ) %>%
  select(area, popE, med_hh_incE, med_hh_incM, pct_poverty, pct_snap,
         pct_rent_burdened, pct_severe_burden, pct_renter) %>%
  mutate(across(starts_with("pct_"), ~ round(.x, 1)))

dir.create("output/tables", recursive = TRUE, showWarnings = FALSE)
write_csv(acs_areas, "output/tables/acs_borough_city_summary.csv")
