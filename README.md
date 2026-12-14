# NYC Groceries: where should the City's municipal grocery stores go?

Analysis supporting the Medium post "[NYC Doesn't Have a Grocery Access Problem. It Has an Affordability Problem]" (https://medium.com/@laskydaniel/nyc-doesnt-have-a-grocery-access-problem-it-has-an-affordability-problem-80846b9e48a8?sharedUserId=laskydaniel). It maps economic hardship, supermarket access, food insecurity and grocery spending across New York City's census tracts, then evaluates candidate sites in Brooklyn, Queens and Staten Island for NYC Groceries stores, alongside the City's two selected sites.

**Full data and methodology:** [docs/methodology.md](docs/methodology.md)

## Repository contents

- `R/` — scripts 00–10 (run in order; see below)
- `output/tables/` — CSV results used in the post
- `output/figures/` — charts and tables as PNGs
- `output/gis/` — GeoPackages for the QGIS maps
- `docs/` — full methodology and QGIS instructions
- `NYC_groceries_tables.xlsx` — all output tables, with column descriptions

## How to run

1. Download the public data listed in `docs/methodology.md` into `Data/`.
2. Set a Census API key once in the R console: `tidycensus::census_api_key("YOUR_KEY", install = TRUE)`.
3. Run the scripts in order: `01` through `04`, then build the walking areas (QGIS instructions in `docs/`, or use the included isochrone files), then `05` through `10`.

## Data not included

- **SimplyAnalytics consumer spending (licensed):** not redistributed. NYU affiliates can request access through NYU Libraries.
- **NYC MapPLUTO:** too large for GitHub; download from NYC Planning (version 26v3).
- **TravelTime walking areas** are included, so you don't need an API key to reproduce the results.

## Author

Dan Lasky
