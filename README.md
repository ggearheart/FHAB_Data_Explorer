# California Freshwater HAB Data Explorer

An R / Shiny app for exploring **open** freshwater harmful algal bloom (FHAB) data in California.

| Tab | What it shows |
|---|---|
| **Overview** | Bloom reports by year and advisory level, seasonality, most-reported water bodies, reports by Regional Water Board |
| **Map** | Bloom reports (coloured by advisory) and lab stations (coloured by highest cyanotoxin tier) |
| **Lab results** | Cyanotoxin results against California's recreational trigger levels, results over time for any analyte, detections by analyte |
| **Data** | Every dataset as a searchable table, with a filtered CSV download |

Filters in the sidebar (years, Regional Water Board, county, water body, advisory level) apply to every tab.

## Data sources

| Data | Source | Notes |
|---|---|---|
| Bloom reports, cases, advisory responses, field results | [data.ca.gov: Surface Water - Freshwater Harmful Algal Blooms](https://data.ca.gov/dataset/surface-water-freshwater-harmful-algal-blooms) | Official staff-reviewed release. File URLs are looked up through the CKAN API, so new dated releases are picked up automatically. |
| Lab chemistry (cyanotoxins, qPCR toxin genes, pigments, nutrients, microscopy) | [FHAB Database Modernized open-data API](https://fhab-web.onrender.com/api/open/index.json): `chemistry-results` joined to `chemistry-crosswalk` on `ResultRowID` | **Provisional**: the live database, subject to change. |

Both are fetched once when the app process starts. If either can't be reached (the API host
sleeps when idle and can take a minute to wake), the app uses the snapshot in
`data/snapshot/` and says so in the sidebar.

## Run locally

```r
install.packages(c("shiny", "bslib", "dplyr", "plotly", "leaflet", "DT", "jsonlite", "curl"))
shiny::runApp()
```

Environment variables:

- `FHAB_API_BASE`: point at another FHAB API host (default `https://fhab-web.onrender.com`)
- `FHAB_OFFLINE=1`: skip the network and use the bundled snapshot

Refresh the bundled snapshot:

```bash
Rscript scripts/refresh_snapshot.R
```

## Deploy

**Posit Connect Cloud** (free tier, deploys from GitHub): push this repo to GitHub, then in
Connect Cloud choose *Publish > Shiny*, pick the repo, and set the primary file to `app.R`.
It reads `manifest.json` for the R version and packages. After changing packages, regenerate it:

```r
rsconnect::writeManifest()
```

**shinyapps.io**: `rsconnect::deployApp()` from the project root.

## Layout

- `app.R`: UI and server
- `R/data.R`: fetching, cleaning, trigger tiers, snapshot fallback
- `scripts/refresh_snapshot.R`: rebuild `data/snapshot/fhab_snapshot.rds`

## Caveats

- A lab "tier" compares one result with the trigger levels. It is not a posted advisory.
- About 40% of lab results are from stations not yet geocoded: they show in charts and tables
  but not on the map, and drop out under a region or county filter.
- Not for deciding whether it is safe to swim. See the [California HABs Portal](https://mywaterquality.ca.gov/habs/).
