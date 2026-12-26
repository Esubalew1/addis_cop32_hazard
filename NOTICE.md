# Data sources, licences and attribution

The **code** in this repository is released under the MIT licence (see `LICENSE`).
The **data** are not ours to license; each source keeps its own terms.

## Must appear in any published map or report

* **OpenStreetMap contributors** (ODbL 1.0) — roads, facilities, water, light rail, city and
  sub-city boundaries: "© OpenStreetMap contributors, available under the Open Database Licence."
* **Copernicus** — Sentinel-2 (29 October 2026): "Contains modified Copernicus Sentinel data 2026."
  Sentinel-5P NO2 and Copernicus DEM GLO-30 also carry Copernicus terms.
* **ESA WorldCover 2021** — CC BY 4.0.
* **Google Open Buildings v3** — CC BY 4.0 / ODbL.
* **WorldPop 2025** — CC BY 4.0.
* **Landsat 8/9 Collection 2** (USGS) — public domain.
* **ACAG PM2.5 V6.GL.02.02** (Washington University) — CC BY 4.0.
* **ERA5 via Open-Meteo** — CC BY 4.0.
* **ISRIC SoilGrids 2.0** — CC BY 4.0.
* **NOAA GHCN-Daily** — public domain.
* **NASA FIRMS / VIIRS** — open, cite NASA FIRMS.
* **OpenAQ** station 9714 — see OpenAQ terms.
* **Agza 2026**, *Hydrology* 14(1):1-14 — CC BY 4.0 (design rain).
* **Addis Ababa City Administration woreda boundaries**, published through HDX — public domain (CC0).
* **Your own boundary and location layers** (`Addis_Ababa`, `AA_subcities`, `AA_Woreda_Boundary`,
  `6_LocationsP`), supplied by the user — the owner's terms. The GeoJSON exports are in
  `data/raw/boundary/`.
* **Leaflet 1.9.4** (BSD-2-Clause) is bundled in the interactive map.

## Non-commercial restriction

**FABDEM V1-2** (University of Bristol) is licensed **CC BY-NC-SA 4.0**. It is the ground
surface of the flood model, so every flood depth, flood class and storm-runoff product derived
from it shares that restriction: **not for commercial use**.

## Terms of the base maps in the interactive map

The online base maps are used under the providers' terms. The four Google layers use Google's
public tile address without an API key; Google's terms allow its tiles only through its official
APIs. Before an official publication, obtain a Google Maps Platform key (Map Tiles API) or remove
the Google layers from the `ON` list in `web/template.html`. OpenStreetMap, OpenTopoMap and Esri
tiles also have usage policies for high-traffic sites.

## Supplied data

The traffic crash file and the hotel list were supplied by the user. They are not redistributed
here and remain subject to the owner's terms.
