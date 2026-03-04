# CensusPop_FUN

## Census Population and TIGER Line Helpers (R)

This repository provides a set of R functions to discover, download, and reshape 
U.S. Census Population Estimates for the following Legal/Statistical Area 
Descriptions (LSAD):

- Core-Based Statistical Areas (CBSAs)
- Metropolitan Divisions
- Counties
- States

The functions return **tidy tibbles**, with optional `sf` geometry columns for  
mapping and spatial analysis. Data retrieval is optimized to download from multiple census servers (www2, ftp2, ftp) with timeouts and fallbacks for performance and reliability.  The population estimate results for the LSADs include a column for the associated EPA region(s).

The core functions return tidy tibbles, with optional TIGER/Line `geometry` columns 
that are used by the `sf::` package.  When the `geometry` columns 
are included in the tibble/dataframe output, the geometry is aligned to the 
appropriate decennial periods of the annual population estimates.  The tibbles 
are also "simple feature" `sf` class objects for direct plotting in the `leaflet` 
package.

---

### Features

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
- Returned data include a column for the EPA Region(s) of the Census LSAD.

---

### Dependencies

CRAN packages:

- `R.utils`
- `tidyr`
- `dplyr`
- `magrittr`
- `lubridate`
- `stringr`
- `readr`
- `RCurl`
- `sf`

System libraries (for `sf`)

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

---)

### Installation

Install dependencies from CRAN:
```r
install.packages(c("R.utils","tidyr","dplyr","magrittr","lubridate","stringr",
                   "readr","RCurl","sf"))
```
Source the functions into your R session:
```r
source("path/to/your/CensusPop_FUN_3.1.R")
```
- If packages are not manually installed prior to sourcing, the R script will
auto-check/installation packages via `.helper_check_and_install()`

- A message announcing functions are loaded upon source():

  - "Census_*() functions loaded to the Global Environment."
  - "Helper functions loaded as .helper_*() functions are not visible in Rstudio 
  Environment Pane."
  - "`ls( all.names = TRUE)` displays all items in Global Environment."

### Quick Start

Get CBSA population estimates for the latest published year:
```r
cbsa_latest <- Census_CbsaPop()
head(cbsa_latest)
# Note: Census_CbsaPop() does not include records for the counties associated
#       with the CBSA. For joining data from other sources that includes FIPS codes,  
#       like EPA AQS Site ID's, use Census_CbsaPop_Fips().
```

Get CBSA population estimates with counties identified in the CBSAs for specific 
years (e.g., 2019 and 2023):  
```r
cbsa_19_23 <- Census_CbsaPop_Fips(yr = c(2019,2023))
head(cbsa_19_23)
# Note: `all_years = TRUE`, overrides the `yr=` argument and all available
#       years from 2000 to most recently published census data is returned.
#       Pop. Est. for Puerto Rico CBSAs are only available from 2000-Present.
```

Find the earliest and latest CBSA population estimate years:
```r
Census_CbsaPop_minYear()        # always returns 2000
Census_CbsaPop_maxYear()        # returns the year of the most recently 
#                                 published Census CBSA population estimates as 
#                                 a numeric vector.
# Note: When `Export_path = TRUE` a dataframe is returned containing the start
#       and end of the decennial block and the Census URL for the population 
#       estimate .csv file.
```

Include TIGER/Line geometry with CBSA population estimates (returns a tibble
with `sf:: geometry`):
```r
cbsa_geo <- Census_CbsaPop(yr = 2023, incl_geo = TRUE)
head(cbsa_geo)
```


Displaying Results using package Leaflet::
```r
source("./CensusPop_FUN_3.0.R")

library('leaflet')

cbsas_2023 <- Census_CbsaPop(yr=2023, incl_geo = TRUE)

leaflet( cbsas_2023 %>%
           filter( cbsa_code == '20500')) %>%  # limiting CBSAs to Durham, NC
  addTiles() %>%
  addPolygons(
    color = "blue",      # Border color
    weight = 2,          # Border thickness
    fillColor = "cyan",  # Fill color
    fillOpacity = 0.15,
    popup = ~paste("CBSA Name:", cbsa_name, "<br>",
                   "Population:", cbsa_pop, "<br>",
                   "Census Yr:", year, "<br>")
  )
```

<!-- Cannot render in Markdown using Github (<iframe> not allowed)
Markdown does not allow  much control of embedded images.  Using <html> tags below
![Leaflet Map of the Raleigh-Durham NC area with the Durham CBSA highlighted in a polygon](./image/Durham_CBSA_2023.png "2023 Durham NC CBSA")

<!-- Cannot render in Markdown using Github (<iframe> not allowed)
     (static .png map from leaflet; using markdown syntax)
<iframe src="./html/Durham_CBSA_map.html" 
        width="100%" 
        height="520"
        frameborder="0" 
        style="border:0;" 
        allowfullscreen="">
</iframe>
<p>Interactive Leaflet Map of the Raleigh-Durham NC area with the Durham CBSA highlighted in a polygon</p> -->


<!-- Using <html> tags and not Markdown for positioning and sizing image below: -->
<img src="./image/Durham_CBSA_2023.png" 
     alt=" Map of the Raleigh-Durham NC area with the Durham CBSA highlighted in a polygon" 
     style="float/: left; margin-left: auto; margin-right: auto; width: 60%;" />

<br><br>

### Function Reference


#### `Census_CbsaPop_maxYear(Export_path = FALSE)`

- Returns the year that the Census has published the most recent CBSA population 
estimates.  When `Export_path = FALSE` the output is a numeric vector.
- If `Export_path = TRUE`, a tibble/dataframe is returned containing:
  - the year of the most recently published Census CBSA population estimates,
  - the URL for obtaining those population estimates, and 
  - the start and end of the decennial periods.

<br>

#### `Census_CbsaPop_minYear(Export_path = FALSE)`
- Returns the earliest year that the Census published CBSA population estimates 
(always 2000). This function is little more than a "Hello World" function but provides 
symmetry for the function `Census_CbsaPop_maxYear()`. When `Export_path = FALSE` 
the output is a numeric vector.
- If `Export_path = TRUE`, a tibble/dataframe is returned containing:
  - the year 2000,
  - the URL for obtaining the earliest CBSA population estimates, and 
  - the start and end of the decennial period.

<br>

#### `Census_CbsaPop(yr = NA, all_years = FALSE, incl_geo = FALSE)`
CBSA-level population estimates, optionally with geometries.

Inputs:

- yr: integer year(s) or NA for most recently published CBSA population estimates
- all_years: TRUE to return all years since 2000
- incl_geo: TRUE to attach TIGER/Line geometry as simple features to the population
estimate records

Returns:

- tibble with columns:
  - cbsa_code, cbsa_name, cbsa_states, cbsa_regions, lsad, cbsa_pop, year
  - When incl_geo = TRUE, also includes:
    - geometry (sfc), decennial (decennial_begin), geo_year (decennial_end)
    
Behavior:

- Returns CBSA population estimates.
- cbsa_regions are derived from EPA regions of the states composing the CBSA.

<br>

#### `Census_CbsaPop_Fips(yr = NA, all_years = FALSE, incl_geo = FALSE)`
CBSA population estimates and the counties that comprise the CBSAs.

Inputs:

- yr: integer year(s) or NA for most recently published CBSA population estimates
- all_years: TRUE to return all years since 2000
- incl_geo: TRUE to attach TIGER/Line geometry as simple features to the population
estimate records

Returns:

- tibble with columns:
  - cbsa_code, cbsa_name, cbsa_states, cbsa_regions, lsad, cbsa_pop, year, 
  fips, county_name
 - When incl_geo = TRUE, also includes:
    - geometry (sfc), decennial (decennial_begin), geo_year (decennial_end)
    
Behavior:

- Returns CBSA population estimates and identifies the counties residing within
the CBSA.  This function is useful for associating AQS site IDs to respective CBSAs 
via joining on the `fips` field.
- cbsa_regions are derived from EPA regions of the states composing the CBSA.

<br>

#### `Census_DivPop_Cbsa(yr = NA, all_years = FALSE, incl_geo = FALSE)`
Metro Division population estimates at the CBSA/division level.

Inputs:

- yr: integer year(s) or NA for most recently published CBSA population estimates
- all_years: TRUE to return all years since 2000
- incl_geo: TRUE to attach TIGER/Line geometry as simple features to the population
estimate records

Returns:

- tibble with columns:
  - cbsa_code, cbsa_name, mdiv_code, mdiv_name, mdiv_states, mdiv_pop, mdiv_regions, year
  - When incl_geo = TRUE, also includes:
    - geometry (sfc), decennial (decennial_begin), geo_year (decennial_end)

Behavior:

- Filters CBSA results to where non-NA MDIV_CODE records exist (i.e., CBSAs with 
divisions).
- cbsa_code field provided for joining to CBSAs

<br>

#### `Census_DivPop_Fips(yr = NA, all_years = FALSE, incl_geo = FALSE)`
Metro Division population estimates with county-level FIPS.

Inputs:

- yr: integer year(s) or NA for most recently published CBSA population estimates
- all_years: TRUE to return all years since 2000
- incl_geo: TRUE to attach TIGER/Line geometry as simple features to the population
estimate records

Returns:

- tibble with columns:
  - cbsa_code, cbsa_name, mdiv_code, mdiv_name, mdiv_states, mdiv_pop, year, fips, county_name
  - When incl_geo = TRUE, also includes:
    - geometry (sfc), decennial (decennial_begin), geo_year (decennial_end)
    
Behavior:

- Filters CBSA results to where non-NA MDIV_CODE records exist.
- fips field provided for joining Counties to Metro-Divisions    
    
<br>

#### `Census_CountyPop(yr = NA, all_years = FALSE, incl_geo = FALSE)`
County-level population estimates.

Inputs:

- yr: integer year(s) or NA for most recently published CBSA population estimates
- all_years: TRUE to return all years since 2000
- incl_geo: TRUE to attach TIGER/Line geometry as simple features to the population
estimate records

Returns:

- tibble with columns:
  - state_code, county_code, fips, state_name, county_name, population, year, region
  - When incl_geo = TRUE, also includes:
    - geometry (sfc), decennial (decennial_begin), geo_year (decennial_end)

Behavior:
- Obtains Census County Population Estimate data from County .csv files. Removes 
state level records so only rows with county totals are present, `(COUNTY != "000")` 
and reshapes by year.

<br>

#### `Census_StatePop(yr = NA, all_years = FALSE, incl_geo = FALSE)`
State-level population estimates.

Inputs:

- yr: integer year(s) or NA for most recently published CBSA population estimates
- all_years: TRUE to return all years since 2000
- incl_geo: TRUE to attach TIGER/Line geometry as simple features to the population
estimate records

Returns:

- tibble with columns:
  - state_code, state_name, population, year, region
  - When incl_geo = TRUE, also includes:
    - geometry (sfc), decennial (decennial_begin), geo_year (decennial_end)

Behavior:
- Obtains Census State Population Estimate data from County .csv files. Removes 
county level records so only rows with state totals are present, `(COUNTY == "000")` 
and reshapes by year.

<br>

#### `URL_Locator(yr = NA, all_years = FALSE, file_type)`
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

<br>

##### Note: Helper functions prefixed `.helper_` are internal and intended to be called by the main functions.



### EPA Region Codes

The functions derive the EPA Regions Code from EPA's AQS code list table at:
- https://aqs.epa.gov/aqsweb/documents/codetables/states_and_counties.csv

When CBSAs or Metro-Divisions cross Region boundaries, region codes are 
concatenated into a single result in their respective fields: (e.g., `cbsa_regions`, 
`mdiv_regions`).

If the AQS Code List webpage is unavailable, scripts will fallback to static
tribble() look up table for relating states to EPA Regions.  The static reference 
table is loaded to the environment as `.state_region`.

### Network Resilience and Timeouts

Downloads are wrapped with:

- `R.utils::withTimeout()` to avoid hanging requests
- Fall-backs for Census servers:
  - Primary: `https://www2.census.gov`
  - Fallbacks: `ftp://ftp2.census.gov` -> `ftp://ftp.census.gov`
- Special handling for a rare parsing bug where response looks like HTML:
  - Retries via `ftp2` before failing

Adjustable timeouts:
- `http_timeout` (default ~60s in most calls)
- `ftp_timeout` (default ~300s when downloading via slower ftp servers)


## Tips and Misc.

- Some older Census files omit leading zeros in FIPS codes; functions pad leading
zeros (0) when they are missing to retain 5-digit FIPS codes.
- In the 2000–2009 county folder, the US Census left “popchg” files; The URL 
discovery filters these out.
- When `all_years = TRUE` is requested, the returned dataset can be large; 
consider filtering to select years with the `yr=` argument.
- Census `LSAD` is retained in data tables.  This column can be used to 
differentiate metropolitan vs micropolitan CBSAs.
- **Puerto Rico CBSA population estimates are typically only available in the
  2020 decennial vintage**.
  - When present, PR CBSA population estimate files:
  - Share the same column layout as U.S. CBSA population estimate files
  - Are automatically included when resolving CBSA population estimates
  - Absence of PR CBSAs for non‑decennial years is expected behavior and **not an error**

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

## License and Notices

Except where otherwise noted, portions of this project were authored by U.S. 
Government employees in the course of their official duties and are in the public 
domain under 17 U.S.C. § 105.

To facilitate reuse and contributions, this repository is distributed under the 
MIT License. See the LICENSE file for the full text. Contributions from non‑federal 
participants are accepted under the terms of the MIT License.

---

### Disclaimer

The United States Environmental Protection Agency (EPA) GitHub project code is provided on an "as is" basis and the user assumes responsibility for its use.  EPA has relinquished control of the information and no longer has responsibility to protect the integrity , confidentiality, or availability of the information.  Any reference to specific commercial products, processes, or services by service mark, trademark, manufacturer, or otherwise, does not constitute or imply their endorsement, recommendation or favoring by EPA.  The EPA seal and logo shall not be used in any manner to imply endorsement of any commercial product or activity by EPA or the United States Government.

If you discover a security issue, please do not open a public GitHub issue or Pull Request. Instead, contact repository owner directly at jager.doug@epa.gov.




