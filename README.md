# CensusPop_FUN()

## Census Population and TIGER Line Helpers (R)

This repository provides a set of R functions to discover, download, and reshape 
U.S. Census Population Estimates for the following Legal/Statistical Area 
Descriptions (LSAD):

- CBSA, 
- Metro Divisions, 
- Counties, and
- States. 

Data retrieval is optimized to download from multiple census servers (www2, ftp2, 
ftp) with timeouts and fallbacks for performance and reliability.  The population 
estimate results for the LSADs include a column for the associated EPA region(s).

The core functions return tidy tibbles, with optional TIGER/Line `geometry` columns 
(from `sf`).  ***(TODO: mention sf and leaflet)*** When the `geometry` columns 
are included in the tibble/dataframe output, the geometry is aligned to the 
appropriate decennial periods of the annual population estimates.

### Features

- Discover Census data URLs for:
  - CBSA population estimates
  - Metro-Division population estimates
  - State & County population estimates
  - TIGER/Line shapefiles for CBSAs, Metro-Divisions, Counties, and States
- Download and parse population estimates from 2000 through the latest available 
year
- Attach geometry from TIGER/Line shapefiles by matching decennial periods to 
appropriate annual population estimates
- Resilient network layer:
  - Chooses faster `https://www2.census.gov` when possible
  - Falls back to `ftp://ftp2.census.gov` or `ftp://ftp.census.gov` on errors
  - Per-request timeout handling
  - Workaround for rare html parsing issues found for population estimates on 
  `www2.census.gov`
- EPA Region mapping via AQS code tables to add region metadata ***TODO: Item in Development; strike if this is not included***

### Dependencies

CRAN packages:
- R.utils
- tidyr
- dplyr
- magrittr
- lubridate
- stringr
- readr
- RCurl
- sf


System libraries (for `sf`) ***TODO: check on the veracity of this AI guidance***

- GDAL, GEOS, PROJ
  - macOS: install via Homebrew (e.g., `brew install gdal geos proj`)
  - Linux: install via system package manager (e.g., `apt-get install libgdal-dev libgeos-dev proj-bin proj-data`)
  - Windows: use the binary `sf` from CRAN; avoid outdated toolchains

Network Requirements:

- Internet access to:
  - Census servers (`https://www2.census.gov`, `ftp://ftp2.census.gov`, `ftp://ftp.census.gov`)
  - AQS code tables (`https://aqs.epa.gov/aqsweb/documents/codetables/states_and_counties.csv`)

### Installation

Install dependencies from CRAN:
```r
install.packages(c("R.utils","tidyr","dplyr","magrittr","lubridate","stringr",
                   "readr","RCurl","sf"))
```
Source the functions into your R session:
```r
source("path/to/your/CensusPop_FUN_3.0.R")
```
- If packages are not manually installed prior to sourcing, the R script will
auto-check/installation packages via `.helper_check_and_install()`

- A message announcing functions are loaded upon source():

  - "Census_*() functions loaded to the Global Environment."
  - "Helper functions loaded as .helper_*() functions."
  - "`ls( all.names = TRUE)` displays all items in Global Environment."

### Quick Start

Get CBSA population estimates for the latest published year:
```r
cbsa_latest <- Census_CbsaPop()
head(cbsa_latest)
# Note: Census_CbsaPop() does not include records for the counties associated
#       with the CBSA. For Joining local data that includes FIPS codes, like EPA 
#       AQS site ID's, use Census_CbsaPop_Fips().
```

Get CBSA population estimates with counties identified in the CBSAs for specific 
years (e.g., 2019 and 2023):  
```r
cbsa_19_23 <- Census_CbsaPop(yr = c(2019,2023))
head(cbsa_19_23)
# Note: `all_years = TRUE`, overrides the `yr=` argument and all available
#       years from 2000 to most recently published census data is returned.
#       Pop. Est. for Puerto Rico CBSAs are only available from 2000-Present.
```

Find the earliest and latest CBSA population estimate years:
```r
Census_CbsaPop_minYear()        # always returns 2000 as a numeric vector
Census_CbsaPop_maxYear()        # returns latest available year as a numeric vector
# Note: When `Export_path = TRUE` a dataframe is returned containing the start
#       and end of the decennial block and the Census URL for the population 
#       estimate .csv file.
```

- Include TIGER/Line geometry with CBSA population estimates (returns a tibble
with `geometry`):
```r
cbsa_geo <- Census_CbsaPop(yr = 2023, incl_geo = TRUE)
# Convert to sf, if desired:
county_sf <- sf::st_as_sf(county_geo, sf_column_name = "geometry", remove = FALSE)
```
***TODO check class of output above, attempt to map in leaflet to see if sf::st_as_sf() is needed***


- Retrieve Metro Division data with FIPS:
```r
mdiv_fips <- Census_DivPop_Fips(yr = 2020)
```

### Function Reference

Note: Helper functions prefixed `.helper_` are internal and intended to be called 
by the main functions.

##### `URL_Locator(yr = NA, all_years = FALSE, file_type)`
Discover remote Census file URLs for a given type and year(s).

- file_type: one of
  - "cbsa_popest"
  - "st_cnty_popest"
  - "cbsa_geo"
  - "mdiv_geo"
  - "county_geo"
  - "state_geo"
- yr: integer year(s) between 2000 and the latest available year; use `yr=NA` to 
return only the latest published year
- all_years: if TRUE, returns all years/decennials since 2000; ignores yr input
- No inputs for all arguments yields a single URL for most current CBSA Pop Est

Returns:
- tibble with columns:
  - decennial_begin, decennial_end, decade_block, census_rev_yr, URL

Behavior:
- Validates connectivity and chooses an available Census server (www2 or ftp fallbacks).
- Identifies the most recent year/decennial block by listing remote directories.

#### Census_CbsaPop_minYear(Export_path = FALSE)
- Returns the earliest CBSA population estimate year (typically 2000).
- If Export_path = TRUE, returns the URL locator tibble for that period.

#### Census_CbsaPop_maxYear(Export_path = FALSE)
- Returns the latest CBSA population estimate year available.
- If Export_path = TRUE, returns the URL locator tibble for the latest period.

#### Census_CbsaPop(yr = NA, all_years = FALSE, incl_geo = FALSE)
CBSA-level population estimates, optionally with geometries.

Inputs:
- yr: integer year(s) or NA for latest
- all_years: TRUE to return all years since 2000
- incl_geo: TRUE to attach TIGER/Line geometry

Returns:
- tibble with columns:
  - cbsa_code, cbsa_name, cbsa_states, cbsa_regions, lsad, cbsa_pop, year
  - When incl_geo = TRUE, also includes:
    - geometry (sfc), decennial (decennial_begin), geo_year (decennial_end)
Notes:
- cbsa_regions are derived from EPA regions of the states composing the CBSA.
- Output is a tibble; call `sf::st_as_sf()` to cast to sf if desired.

### Census_CbsaPop_Fips(yr = NA, all_years = FALSE, incl_geo = FALSE)
CBSA population estimates with county-level FIPS and county names.

Returns:
- tibble with columns:
  - cbsa_code, cbsa_name, cbsa_states, cbsa_regions, lsad, cbsa_pop, year, fips, county_name
  - With incl_geo = TRUE: geometry, decennial, geo_year

#### Census_DivPop_Cbsa(yr = NA, all_years = FALSE, incl_geo = FALSE)
Metro Division population estimates at the CBSA/division level.

Returns:
- tibble with columns:
  - cbsa_code, cbsa_name, mdiv_code, mdiv_name, mdiv_states, mdiv_pop, mdiv_regions, year
  - With incl_geo = TRUE: geometry, decennial, geo_year

Notes:
- Filters to records with non-NA MDIV_CODE (i.e., CBSAs with divisions).
- mdiv_states and mdiv_regions summarize multi-state divisions.

#### Census_DivPop_Fips(yr = NA, all_years = FALSE, incl_geo = FALSE)
Metro Division population estimates with county-level FIPS.

Returns:
- tibble with columns:
  - cbsa_code, cbsa_name, mdiv_code, mdiv_name, mdiv_states, mdiv_pop, year, fips, county_name
  - With incl_geo = TRUE: geometry, decennial, geo_year

#### Census_CountyPop(yr = NA, all_years = FALSE, incl_geo = FALSE)
County-level population estimates.

Returns:
- tibble with columns:
  - state_code, county_code, fips, state_name, county_name, population, year, region
  - With incl_geo = TRUE: geometry, decennial, geo_year

Behavior:
- Filters out state total rows (COUNTY != "000").
- Removes unused columns (SUMLEV, REGION, DIVISION) before reshaping.

#### Census_StatePop(yr = NA, all_years = FALSE, incl_geo = FALSE)
State-level population estimates (from the state rows in county datasets).

Returns:
- tibble with columns:
  - state_code, state_name, population, year, region
  - With incl_geo = TRUE: geometry, decennial, geo_year

Behavior:
- Selects state total rows (COUNTY == "000") and reshapes by year.

### Geometry Attachment and Decennial Validity

When `incl_geo = TRUE`, geometry from TIGER/Line shapefiles is added with validity scoped to the corresponding decennial period:
- decennial: start of the decennial (e.g., 2010, 2020)
- geo_year: end (or latest) year of the decennial block
- For any record where `year` is not between `decennial` and `geo_year`, geometry is set to `NA`.

Tip:
- Results are returned as tibbles with an `sfc` column `geometry`. To treat the result as an `sf` object:
```r
result_sf <- sf::st_as_sf(result, sf_column_name = "geometry", remove = FALSE)
```

### EPA Region Mapping

The functions request the AQS code table:
- https://aqs.epa.gov/aqsweb/documents/codetables/states_and_counties.csv

They derive:
- `state_code` from FIPS
- `region` from the AQS table
- Roll-up to CBSA/division level (e.g., `cbsa_regions`, `mdiv_regions`) across multi-state areas

If the AQS endpoint is unavailable, region mapping may fail; consider caching a local copy if needed.

### Network Resilience and Timeouts

Downloads are wrapped with:
- `R.utils::withTimeout()` to avoid hanging requests
- Fallbacks among Census servers:
  - Primary: `https://www2.census.gov`
  - Fallbacks: `ftp://ftp2.census.gov` -> `ftp://ftp.census.gov`
- Special handling for a rare parsing bug where response looks like HTML:
  - Retries via `ftp2` before failing

Adjustable timeouts:
- `http_timeout` (default ~60s in most calls)
- `ftp_timeout` (default ~300s for larger files)

### Example Workflows

- Get all CBSA population estimates with geometry since 2000:
```r
cbsa_all_geo <- Census_CbsaPop(all_years = TRUE, incl_geo = TRUE)
```

- Filter CBSAs by EPA region:
```r
cbsa_latest <- Census_CbsaPop()
epa10_only <- dplyr::filter(cbsa_latest, grepl("\\b10\\b", cbsa_regions))
```

- County-level population for specific years:
```r
cnty_2015_2020 <- Census_CountyPop(yr = c(2015, 2020))
```

- Metro Division geometry for the latest year:
```r
mdiv_latest_geo <- Census_DivPop_Cbsa(incl_geo = TRUE)
mdiv_sf <- sf::st_as_sf(mdiv_latest_geo, sf_column_name = "geometry", remove = FALSE)
```


## Tips and Misc.

- Some older Census files omit leading zeros in FIPS codes; functions pad leading
zeros (0) when they are missing to retain 5-digit FIPS codes.
- In the 2000–2009 county folder, the US Census left “popchg” files; The URL 
discovery filters these out.
- When `all_years = TRUE` is requested, the returned dataset can be large; 
consider filtering to select years with the `yr=` argument.
- Census `LSAD` is retained in data tables.  This column can be used to 
differentiate metropolitan vs micropolitan CBSAs.
- Puerto Rico population estimates are only available for CBSAs and only from 
2020 to present.

### Troubleshooting

- sf installation errors:
  - Ensure GDAL/GEOS/PROJ are installed and visible to R
  - Use CRAN binaries on Windows
- RCurl/FTP issues:
  - Corporate proxies may block FTP; rely on `https://www2.census.gov` or set proxy config in R
- Timeouts:
  - Use a stable network connection; increase `http_timeout` or `ftp_timeout` if necessary
- If the AQS Code List webpage is down and the functions are unable to read 
`states_and_counties.csv` from EPA, functions will error out.

### Data Sources

- U.S. Census Bureau Population Estimates:
  - https://www2.census.gov/programs-surveys/popest/datasets/
- U.S. Census Bureau TIGER/Line:
  - https://www2.census.gov/geo/tiger/
- EPA AQS Code Tables:
  - https://aqs.epa.gov/aqsweb/documents/codetables/states_and_counties.csv

### Contributing

Issues and pull requests are welcome. When contributing:

- Follow tidyverse style for code clarity
- Add unit tests where feasible (mock URLs or small local fixtures)
- Document any new arguments or behaviors

### License

Project license is MIT. Ensure your organization’s policies allow for 
using and contributing to projects using MIT Licenses.