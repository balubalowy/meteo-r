# Synoptic meteorology mapping in R (`meteo-r`)

Publication-ready spatial interpolation and weather map generator in **R** built on top of CSV snapshots exported from [B-Mapa](https://balubalowy.github.io/meteo-mapa/) (IMGW-PIB, private 10-minute telemetry, SYNOP, METAR/ASOS, and DWD ICON feeds).

It projects station observations into Poland's metric coordinate system **PUWG 1992 (`EPSG:2180`)**, runs 2D Inverse Distance Weighting (IDW) interpolation clipped to Polish borders, and renders 300 DPI maps with labeled isolines (`metR`), voivodeship boundaries (`sf`, `rnaturalearth`), scale bars (`ggspatial`), and min/max station callouts.

<p align="center">
  <img src="wyniki/bmapa_temp_aktualne_20261019T1720Z.png" width="760" alt="Sample 300 DPI synoptic air temperature map rendered by meteo-r">
</p>

## Repository layout

```text
.
├── main.R                       # Batch entry point processing all CSV snapshots in dane/
├── meteo-mapy.Rproj             # RStudio project file
├── R/
│   ├── instalacja.R             # Automatic CRAN + r-universe package installer
│   ├── wczytaj.R                # UTF-8 BOM CSV reader and WGS84 -> EPSG:2180 projection
│   ├── granice.R                # Poland and voivodeship boundary loader with RDS cache
│   ├── interpolacja.R           # 2D IDW grid interpolation (gstat, 2.5 km resolution)
│   ├── skale.R                  # Parameter color scales and contour intervals matching B-Mapa
│   └── mapa.R                   # ggplot2 + metR + ggspatial 300 DPI synoptic renderer
├── dane/
│   ├── bmapa_temp_aktualne_20261019T1720Z.csv  # Sample B-Mapa temperature export
│   └── granice_pl_2180.rds                     # Cached Polish borders in EPSG:2180
└── wyniki/
    └── bmapa_temp_aktualne_20261019T1720Z.png  # Sample rendered 300 DPI map
```

## Quick start

1. Open `meteo-mapy.Rproj` in RStudio (or run from the repository root via `Rscript main.R`).
2. Drop any CSV snapshot exported from `B-Mapa` into `dane/` (a sample temperature snapshot is already included).
3. Run `main.R` (`Ctrl + Shift + Enter` in RStudio). On first launch, `R/instalacja.R` automatically installs missing CRAN packages (`readr`, `dplyr`, `sf`, `terra`, `gstat`, `ggplot2`, `metR`, `ggspatial`, `scales`, `rnaturalearth`, `rnaturalearthdata`) and `rnaturalearthhires` from `r-universe`.
4. Rendered 300 DPI PNG maps are saved under `wyniki/`.

## Input CSV schema

`B-Mapa` exports long-format UTF-8 BOM CSV files with one observation per row:

| Column | Type | Description |
| :--- | :--- | :--- |
| `id_stacji` | string | IMGW / ICAO station identifier |
| `nazwa` | string | Synoptic or telemetry station name |
| `lat`, `lon` | float | WGS84 coordinates |
| `parametr` | string | Variable name (`temp`, `cisnienie`, `wiatr`, `wilg`, `snieg`, etc.) |
| `wartosc`, `jednostka` | float / string | Measured value and unit (`degC`, `hPa`, `km/h`, `%`, `cm`) |
| `kierunek_deg` | float | Wind direction in degrees (`0-360`) |
| `czas_utc` | string | Measurement timestamp in ISO 8601 UTC |
| `zrodlo` | string | Source (`IMGW`, `RR`, `SYNOP`, `ASOS`, `ICON`, `SNIEG`) |
| `typ` | string | Point type: `ODCZYT` (station reading) or `MODEL` (grid fill) |
