# CensusPop_FUN

## Census Population Estimates and TIGER/Line Helpers (R)

This repository provides a set of R functions to discover, download, and reshape  
U.S. Census **Population Estimates** and **TIGER/Line geometries** for the following  
Legal/Statistical Area Descriptions (LSADs):

- Core-Based Statistical Areas (CBSAs)
- Metropolitan Divisions
- Counties
- States

The functions return **tidy tibbles**, with optional `sf` geometry columns for  
mapping and spatial analysis.

---

## Design Notes

### Puerto Rico (PR) CBSAs

- **Puerto Rico CBSA population estimates are typically only available in the
  2020 decennial vintage**.
- When present, PR CBSA population estimate files:
  - Share the same column layout as U.S. CBSA population estimate files
  - Are automatically included when resolving CBSA population estimates
- Absence of PR CBSAs for non‑decennial years is expected behavior and **not an error**

---

## Features

- Discover Census data URLs for:
  - CBSA population estimates
  - Metro Division population estimates
  - County and State population estimates
  - TIGER/Line shapefiles for CBSAs, Metro Divisions, Counties, and States
- Download and parse population estimates from **2000 through the latest available year**
- Attach TIGER/Line geometry by matching **decennial periods** to annual population estimates
- Derive **EPA Region codes** for all LSADs
- Robust network layer:
  - Uses **FTP (`ftp2.census.gov`) for directory discovery** (faster, more reliable)
  - Prefers **HTTPS (`www2.census.gov`) for file downloads**
  - Automatic fallback to alternate Census servers
  - Per‑request timeout handling
  - Recovery from rare HTML‑response parsing failures

---

## Dependencies

### CRAN Packages

- `R.utils`
- `tidyr`
- `dplyr`
- `magrittr`
- `lubridate`
- `stringr`
- `readr`
- `RCurl`
- `sf`

### System Libraries (required for `sf`)

- **GDAL**, **GEOS**, **PROJ**

Platform notes:
- **macOS**: `brew install gdal geos proj`
- **Linux**: `apt-get install libgdal-dev libgeos-dev proj-bin proj-data`
- **Windows**: use CRAN binary for `sf`

### Network Requirements

Access to:
- Census servers:
  - `https://www2.census.gov`
  - `ftp://ftp2.census.gov`
  - `ftp://ftp.census.gov`
- EPA AQS code tables:
  - https://aqs.epa.gov/aqsweb/documents/codetables/states_and_counties.csv

---

## Installation

Install dependencies from CRAN:

```r
install.packages(c(
  "R.utils","tidyr","dplyr","magrittr","lubridate",
  "stringr","readr","RCurl","sf"
))