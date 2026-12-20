# Maui water map

An interactive, self-contained map of Maui's water system: drinking-water sources and treatment, the distribution
footprint, wastewater treatment and injection wells, sewer and recycled-water lines, aquifers, ditches, streams,
wellhead protection zones and cesspools, built from public data.

**Open the map:** <https://spedron.github.io/maui-water-map/> (opens in any browser; nothing to install).

To keep a copy offline, open [`Plots/maui_water/maui_water_map.html`](Plots/maui_water/maui_water_map.html) on
GitHub and click the **Download raw file** button (the ⬇ icon above the file), then double-click the downloaded file.
It is one self-contained ~6 MB file. Saving the GitHub page itself (or the "View raw" text) will not work.

- **Hover** any feature for treatment and flow details; **click** to pin a popup whose links open each source
  document at the cited page.
- **Search** (top left) takes an address or GPS coordinates; **click and hold** (or right-click) anywhere to drop a
  pin. Both report the tax parcel (TMK), aquifer, sewer service area, wellhead protection zone, and the nearest
  County well, treatment plant, and injection-well wastewater plant for that spot.
- Every number and treatment detail on the map is a row in `Datasets/maui_water/facts.csv`, with its source,
  page, and a locator (table, section, heading); sources are listed in
  [`Datasets/maui_water/SOURCES.md`](Datasets/maui_water/SOURCES.md).

## Data
Public GIS layers from the Hawaiʻi Statewide GIS Program, County of Maui GIS, the University of Hawaiʻi HIGP well
database, US EPA water-system boundaries, and the National Park Service, cached as GeoJSON in
`Datasets/maui_water/gis/`. Facts come from County Water Use & Development Plan sectors, Water Quality Reports, EPA
and Hawaiʻi DOH permits, court decisions, and news coverage, each cited.

## Caveats
- Pipe-level drinking-water distribution networks are not published (critical infrastructure); the County's
  fire-hydrant layer stands in for the distribution footprint.
- Some drinking-water plant locations are approximate (noted in each tooltip).
- Individual injection-well locations are not public; a UIC permit number on a wastewater plant means it disposes
  of effluent through permitted injection wells.
- Facts were checked on 2026-11-03. Flows, permits, and treatment change; check the cited sources before relying
  on a number.

## Rebuild
Requires R with `data.table`, `jsonlite`, `leaflet`, `htmlwidgets`, `htmltools` (installed automatically) and pandoc
(bundled with RStudio). From the repository root:
```r
source("Scripts/maui_water_map.R")
```
Set `refresh_gis <- TRUE` in the script to re-download the GIS layers. The cited public PDFs it can reach are
downloaded to `Datasets/maui_water/source_documents/` (not committed, ~56 MB).

## License
Code: MIT. Data remain under the terms of their original publishers.
