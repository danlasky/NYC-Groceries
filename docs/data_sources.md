# Data sources

Files marked **included** are in this repository's `Data/` folder. Files marked **download** are too large or licensed, so download them from the source and save them in `Data/` under the file name shown.

## Food access

**USDA Economic Research Service, Food Access Research Atlas**: https://www.ers.usda.gov/data-products/food-access-research-atlas
Data downloads: https://www.ers.usda.gov/data-products/food-access-research-atlas/download-the-data

- **LRAM (Large Retailer Access Map), 2019**, based on 2010 census tracts. *Included:* `NYC LRAM FoodAccess…2019.xlsx`
- **SRAM (SNAP-authorized Retailer Access Map), 2025**, based on 2020 census tracts. *Included:* `NYC 2025 SRAM FARA data.xlsx`
- Both were downloaded as Excel workbooks and filtered to New York County (Manhattan), Kings County (Brooklyn), Queens County, Richmond County (Staten Island) and Bronx County.

## Geography

**NYC census tract boundaries (NYC Department of City Planning)**: https://www.nyc.gov/content/planning/pages/resources/datasets/census-tracts

- 2010 census tracts, clipped to shoreline (used for the LRAM map). *Included:* `nyct2010_26d/`
- 2020 census tracts, clipped to shoreline (used for the SRAM map and all tract analysis). *Included:* `nyct2020_26d/`

**IPUMS NHGIS geographic crosswalks**: https://www.nhgis.org/geographic-crosswalks

- 2010 census tracts to 2020 census tracts, New York. *Included:* `nhgis_tr2010_tr2020_36/`

**Borough outlines.** *Included:* `Borough_outlines.gpkg` [add source link]

## Land use and residential units

**NYC MapPLUTO and PLUTO (NYC Department of City Planning), version 26v3**: https://www.nyc.gov/content/planning/pages/resources/datasets/mappluto-pluto-change

- MapPLUTO, shoreline clipped (file geodatabase). *Download:* save as `nyc_mappluto_26v3_fgdb/`
- PLUTO (CSV). *Download:* save as `nyc_pluto_26v3_csv/`
- Used for candidate lots and residential unit counts that spread tract populations across lots.

## Food stores

**New York State Department of Agriculture and Markets, Retail Food Stores**: https://data.ny.gov/Economic-Development/Retail-Food-Stores/9a8c-vfzj/about_data

- Downloaded as CSV. *Included:* `NY_Retail_Food_Stores_…1204.csv` (if over 25 MB, *download* instead)
- Input for `08_competition.R`.

## Demographics

**U.S. Census Bureau, American Community Survey 5-year estimates, 2020–2024**: https://www.census.gov/programs-surveys/acs

- Pulled with the `tidycensus` R package in `01_pull_acs_final_proj.R` (requires a free Census API key). *Included:* `acs_tracts_nyc.csv`, so the API pull isn't needed to reproduce results.

## Food insecurity

**City Health Dashboard, food insecurity (2023), census tracts**: https://www.cityhealthdashboard.com/NY/New%20York/metric-detail?metricId=50&dataPeriod=2023

- *Included:* `CityHealthDash-tracts.csv`
- The dashboard uses CDC PLACES model-based estimates, built from the Behavioral Risk Factor Surveillance System: https://www.cdc.gov/places/measure-definitions/Health-Related-Social-Needs.html
- The CDC's tract-level measure is used rather than the USDA's food insecurity measure, which is only published at the state and national level: https://www.ers.usda.gov/topics/food-nutrition-assistance/food-security-in-the-us/measurement

## Consumer spending (licensed, not included)

**SimplyAnalytics, Consumer Buying Power 2026, census tracts, five boroughs** (accessed through NYU Libraries)

- Annual household spending ($ totals and $ averages): food at home; fruits and vegetables; meat, poultry, fish and eggs; supermarkets and other grocery (except convenience), NAICS 44511; food and beverage retailers, NAICS 445.
- Not redistributed under the license. NYU affiliates can request access through NYU Libraries. *Download:* save as `NYC_consumer_expenditures_and_store_counts.xlsx`

## Transit

**MTA subway routes and stations.** *Included:* `MTA_subway_routes.csv`, `MTA_subway_stations.csv`, `mta_subway_stations.gpkg` [add source link]

## Sites and walking areas

- **City-selected sites** (La Marqueta, The Peninsula), compiled from City announcements. *Included:* `city_selected_sites.csv`
- **10-minute walking areas** from the TravelTime API (https://traveltime.com). *Included:* `isochrones_10min_walk.gpkg`, `isochrones_city_sites_10min_walk.gpkg`, so a TravelTime API key isn't needed to reproduce results.
