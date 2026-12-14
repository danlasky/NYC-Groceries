# NYC Groceries: where should the City's municipal grocery stores go?

Analysis supporting the Medium post "[NYC Doesn't Have a Grocery Access Problem. It Has an Affordability Problem]" (https://medium.com/@laskydaniel/nyc-doesnt-have-a-grocery-access-problem-it-has-an-affordability-problem-80846b9e48a8?sharedUserId=laskydaniel). It maps economic hardship, supermarket access, food insecurity and grocery spending across New York City's census tracts, then evaluates candidate sites in Brooklyn, Queens and Staten Island for NYC Groceries stores, alongside the City's two selected sites.

**Full data and methodology:** [docs/methodology.md](docs/methodology.md)
**Data sources and download links:** [docs/data_sources.md](docs/data_sources.md)

## Repository contents

- `00_style.R` – `10_tables.R` — R scripts (run in order; see below)
- `Data/` — public input data (see "Data not included" for files to download)
- `output/tables/` — CSV results used in the post
- `output/figures/` — charts and tables as PNGs
- `output/gis/` — GeoPackages for the QGIS maps
- `NYC_Groceries_maps.qgz` — QGIS project for the maps (open it from the repository's top folder)
- `NYC_groceries_tables.xlsx` — all output tables, with column descriptions
- `NYC_Municipal_Grocery_Stores_Project_Documentation.docx` — project documentation, including step-by-step QGIS instructions
- `docs/` — full methodology and data sources

## How to run

1. Download the data listed as "download" in `docs/data_sources.md` into `Data/`.
2. Set a Census API key once in the R console: `tidycensus::census_api_key("YOUR_KEY", install = TRUE)`. (Optional: `Data/acs_tracts_nyc.csv` is included.)
3. Run the scripts from the repository's top folder (for example, open it as an RStudio project), since file paths are relative to it.
4. Run `01` through `04`, then the walking areas (QGIS instructions in the project documentation, or use the included files in `Data/`), then `05` through `10`.

## Data not included

- **SimplyAnalytics consumer spending (licensed):** not redistributed. NYU affiliates can request access through NYU Libraries.
- **NYC MapPLUTO and PLUTO (version 26v3):** too large for GitHub; download from NYC Planning.
- **`output/residential_lots_pop.csv`:** too large for GitHub; created by `04_candidate_sites.R`.
- **TravelTime walking areas** are included, so you don't need an API key to reproduce the results.

## Author

Dan Lasky
