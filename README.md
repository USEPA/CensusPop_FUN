# CensusPop_FUN

<br>

## Census Population and TIGER Line Helpers (R)

This repository provides a set of R functions to discover, download, and reshape 
U.S. Census Population Estimates for the following Legal/Statistical Area 
Descriptions (LSAD):

- Core-Based Statistical Areas (CBSAs)
- Metropolitan Divisions
- Counties
- States

The functions return tidy **tibbles**, with optional `sf` geometry for 
mapping and spatial analysis. Data retrieval is optimized to download from 
multiple census servers (www2, ftp2, ftp) with timeouts and fallbacks for performance 
and reliability. The returned population estimates for the LSADs include a column 
for the corresponding US EPA region(s).

When the `geometry` columns are optionally included in the output, the 
`sf` geometry is aligned to the appropriate decennial periods of the annual population 
estimates.  The tibbles are also "simple feature" `sf` class objects for direct 
plotting in the `leaflet` package.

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
  - Automatic fallback to alternate Census servers when primary server does not
  provide response
  - Per‑request timeout handling
  - Recovery from rare HTML‑response parsing failures
- Returned data includes a column for the EPA Region(s) of the Census LSAD.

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

---

### Installation

Install dependencies from CRAN:
```r
install.packages(c("R.utils","tidyr","dplyr","magrittr","lubridate","stringr",
                   "readr","RCurl","sf"))
```
Source the functions into your R session:
```r
source("path/to/your/CensusPop_FUN.R")
```
- If packages are not manually installed prior to sourcing, the R script will
auto-check/installation packages via `.helper_check_and_install()`

- A message announcing functions are loaded upon source():

  - "Census_*() functions loaded to the Global Environment."
  - "Helper functions loaded as .helper_*() functions are not visible in Rstudio 
  Environment Pane."
  - "`ls( all.names = TRUE)` displays all items in Global Environment."

---

### Version 3.1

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
source("./CensusPop_FUN_3.1.R")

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

---

### Function Reference

<br>



#### `Census_CbsaPop_maxYear(year_only = TRUE)`

Inputs:

  - `year_only`: Optional.

Returns:

- When `year_only = TRUE`
  - returns the integer year of the most recent CBSA population estimates.
- When `year_only = FALSE`
  - returns a tibble/dataframe containing:
    - `requested_year`: The year of Sys.Date() when the function is executed
    - `resolved_year`: the year of the most recently published Census CBSA population estimates
    - `vintage_folder`: vintage year sub-directory folder used for building the file path
    - `dir_url`: Census directory containing the CBSA population estimates, and 
    - `filename`: filenames(s) of the CBSA popuations estimates in the folder `dir_url`
    - `url`: Full path and filename to the CBSA file(s)
    - `URL`: Alias for `url`
    - `decennial_begin`: Begin year for the decennial period. (E.g., 2000, 2010, 2020...)
    - `decennial_end`: End year for the decennial period.  When `resolved_year` is 
  within the current decennial, `decennial_end = resolved_year`
    - `census_rev_yr`: Alias for `resolved_year`
    
Behavior:

- Returns the integer year of the most recent CBSA population estimates.

<br>

---

#### `Census_CbsaPop_minYear(year_only = TRUE)`

Inputs:

  - `year_only`: Optional.

Returns:

- When `year_only = TRUE`
  - returns the integer year of the most recent CBSA population estimates.
- When `year_only = FALSE`
  - returns a tibble/dataframe containing:
    - `requested_year`: Always 2009; end year for the 2000-2009 decennial
    - `resolved_year`: Always 2009; end year for the 2000-2009 decennial
    - `vintage_folder`: Always "2000-2009/"
    - `dir_url`: Census directory containing the 2000 CBSA population estimates, and 
    - `filename`: filenames(s) of the CBSA popuations estimates in the folder `dir_url`
    - `url`: Full path and filename to the CBSA file(s)
    - `URL`: Alias for `url`
    - `decennial_begin`: Begin year for the decennial period. (E.g., 2000, 2010, 2020...)
    - `decennial_end`: End year for the decennial period.  When `resolved_year` is 
    within the current decennial, `decennial_end = resolved_year`
    - `census_rev_yr`: Alias for `resolved_year`

Behavior:

- Returns the integer year of the oldest CBSA population estimates.

<br>


---

#### `Census_CbsaPop(yr = NA, all_years = FALSE, incl_geo = FALSE)`
CBSA-level population estimates, optionally with geometries.

Inputs:

- `yr`: Optional. When `NA`, returns most recently published CBSA population estimates.
Integer year(s) to return the CBSA population estimate for specified year.
- `all_years`: Optional.  When `TRUE`, returns all CBSA population estimates from 2000
to most recently published CBSA population estimates. `yr` argument is ignored 
when `all_years = TRUE`
- `incl_geo`: Optional. `TRUE` to attach TIGER/Line geometry as simple features 
to the population estimate records
- `download_timeout`: Optional. Timeout for datafile download, default = 60 sec.
- `path_discovery_timeout`: Optional. Timeout for URL path discovery, default = 30 sec.

Returns:

- tibble with columns:
  - cbsa_code, cbsa_name, cbsa_states, cbsa_regions, lsad, cbsa_pop, year
  - When `incl_geo = TRUE`, also includes:
    - geometry (sfc), decennial (decennial_begin), geo_year (decennial_end)
    
Behavior:

- Returns CBSA population estimates.
- cbsa_regions are derived from EPA regions of the states composing the CBSA.

<br>


---

#### `Census_CbsaPop_Fips(yr = NA, all_years = FALSE, incl_geo = FALSE)`
CBSA population estimates and the counties that comprise the CBSAs.

Inputs:

  - `yr`: Optional. When `NA`, returns most recently published CBSA population estimates.
Integer year(s) to return the CBSA population estimate for specified year.
  - `all_years`: Optional.  When `TRUE`, returns all CBSA population estimates from 2000
to most recently published CBSA population estimates. `yr` argument is ignored 
when `all_years = TRUE`
  - `incl_geo`: Optional. `TRUE` to attach TIGER/Line geometry as simple features 
to the population estimate records
- `download_timeout`: Optional. Timeout for datafile download, default = 300 sec.
- `path_discovery_timeout`: Optional. Timeout for URL path discovery, default = 30 sec.


Returns:

- tibble with columns:
  - cbsa_code, cbsa_name, cbsa_states, cbsa_regions, lsad, cbsa_pop, year, 
  fips, county_name
 - When `incl_geo = TRUE`, also includes:
    - geometry (sfc), decennial (decennial_begin), geo_year (decennial_end)
    
Behavior:

- Returns CBSA population estimates and identifies the counties residing within
the CBSA.  This function is useful for associating AQS site IDs to respective CBSAs 
via joining on the `fips` field.
- cbsa_regions are derived from EPA regions of the states composing the CBSA.

<br>


---

#### `Census_DivPop_Cbsa(yr = NA, all_years = FALSE, incl_geo = FALSE)`
Metro Division population estimates at the CBSA/division level.

Inputs:

  - `yr`: Optional. When `NA`, returns most recently published CBSA population estimates.
Integer year(s) to return the CBSA population estimate for specified year.
  - `all_years`: Optional.  When `TRUE`, returns all CBSA population estimates from 2000
to most recently published CBSA population estimates. `yr` argument is ignored 
when `all_years = TRUE`
  - `incl_geo`: Optional. `TRUE` to attach TIGER/Line geometry as simple features 
to the population estimate records
- `download_timeout`: Optional. Timeout for datafile download, default = 300 sec.
- `path_discovery_timeout`: Optional. Timeout for URL path discovery, default = 30 sec.

Returns:

- tibble with columns:
  - cbsa_code, cbsa_name, mdiv_code, mdiv_name, mdiv_states, mdiv_pop, mdiv_regions, year
  - When `incl_geo = TRUE`, also includes:
    - geometry (sfc), decennial (decennial_begin), geo_year (decennial_end)

Behavior:

- Filters CBSA results to where non-NA MDIV_CODE records exist (i.e., CBSAs with 
divisions).
- cbsa_code field provided for joining to CBSAs

<br>


---

#### `Census_DivPop_Fips(yr = NA, all_years = FALSE, incl_geo = FALSE)`
Metro Division population estimates with county-level FIPS.

Inputs:

  - `yr`: Optional. When `NA`, returns most recently published CBSA population estimates.
Integer year(s) to return the CBSA population estimate for specified year.
  - `all_years`: Optional.  When `TRUE`, returns all CBSA population estimates from 2000
to most recently published CBSA population estimates. `yr` argument is ignored 
when `all_years = TRUE`
  - `incl_geo`: Optional. `TRUE` to attach TIGER/Line geometry as simple features 
to the population estimate records
- `download_timeout`: Optional. Timeout for datafile download, default = 300 sec.
- `path_discovery_timeout`: Optional. Timeout for URL path discovery, default = 30 sec.

Returns:

- tibble with columns:
  - cbsa_code, cbsa_name, mdiv_code, mdiv_name, mdiv_states, mdiv_pop, year, fips, county_name
  - When `incl_geo = TRUE`, also includes:
    - geometry (sfc), decennial (decennial_begin), geo_year (decennial_end)
    
Behavior:

- Filters CBSA results to where non-NA MDIV_CODE records exist.
- fips field provided for joining Counties to Metro-Divisions    
    
<br>


---

#### `Census_CountyPop(yr = NA, all_years = FALSE, incl_geo = FALSE)`
County-level population estimates.

Inputs:

  - `yr`: Optional. When `NA`, returns most recently published CBSA population estimates.
Integer year(s) to return the CBSA population estimate for specified year.
  - `all_years`: Optional.  When `TRUE`, returns all CBSA population estimates from 2000
to most recently published CBSA population estimates. `yr` argument is ignored 
when `all_years = TRUE`
  - `incl_geo`: Optional. `TRUE` to attach TIGER/Line geometry as simple features 
to the population estimate records
- `download_timeout`: Optional. Timeout for datafile download, default = 300 sec.
- `path_discovery_timeout`: Optional. Timeout for URL path discovery, default = 30 sec.

Returns:

- tibble with columns:
  - state_code, county_code, fips, state_name, county_name, population, year, region
  - When `incl_geo = TRUE`, also includes:
    - geometry (sfc), decennial (decennial_begin), geo_year (decennial_end)

Behavior:
- Obtains Census County Population Estimate data from County .csv files. Removes 
state level records so only rows with county totals are present, `(COUNTY != "000")` 
and reshapes by year.

<br>


---

#### `Census_StatePop(yr = NA, all_years = FALSE, incl_geo = FALSE)`
State-level population estimates.

Inputs:

  - `yr`: Optional. When `NA`, returns most recently published CBSA population estimates.
Integer year(s) to return the CBSA population estimate for specified year.
  - `all_years`: Optional.  When `TRUE`, returns all CBSA population estimates from 2000
to most recently published CBSA population estimates. `yr` argument is ignored 
when `all_years = TRUE`
  - `incl_geo`: Optional. `TRUE` to attach TIGER/Line geometry as simple features 
to the population estimate records
- `download_timeout`: Optional. Timeout for datafile download, default = 300 sec.
- `path_discovery_timeout`: Optional. Timeout for URL path discovery, default = 30 sec.

Returns:

- tibble with columns:
  - state_code, state_name, population, year, region
  - When `incl_geo = TRUE`, also includes:
    - geometry (sfc), decennial (decennial_begin), geo_year (decennial_end)

Behavior:
- Obtains Census State Population Estimate data from County .csv files. Removes 
county level records so only rows with state totals are present, `(COUNTY == "000")` 
and reshapes by year.

<br>


---

#### `URL_Locator(yr = NA, all_years = FALSE, file_type)`
Discover remote Census file URLs for a given type and year(s).

Inputs:

  - `yr`: Optional. When `NA`, returns most recently published CBSA population estimates.
Integer year(s) to return the CBSA population estimate for specified year.
  - `all_years`: Optional.  When `TRUE`, returns all CBSA population estimates from 2000
to most recently published CBSA population estimates. `yr` argument is ignored 
when `all_years = TRUE`
  - `file_type`: Optional. One of c("cbsa", "county", "mdiv"). Defaults to `"cbsa"`
  - `data_type`: Optional. One of c("pop", "geo"). Defaults to `"pop"`
  - `min_year`: Optional. Defaults to 2000
  - `path_discovery_timeout`: Optional. Timeout for URL path discovery, default = 60 sec.
  - `url_only`: Optional
  - `quiet`: Optional

Returns:
  - When `url_only = TRUE`:
    - character vector for the URL of the census dataset of interest.
  - When `url_only = FALSE`:
    - tibble with columns:
      - `requested_year`: The year of Sys.Date() when the function is executed
      - `resolved_year`: the year of the most recently published Census CBSA population estimates
      - `vintage_folder`: vintage year sub-directory folder used for building the file path
      - `dir_url`: Census directory containing the CBSA population estimates, and 
      - `filename`: filenames(s) of the CBSA popuations estimates in the folder `dir_url`
      - `url`: Full path and filename to the CBSA file(s)
      - `URL`: Alias for `url`
      - `decennial_begin`: Begin year for the decennial period. (E.g., 2000, 2010, 2020...)
      - `decennial_end`: End year for the decennial period.  When `resolved_year` is 
      within the current decennial, `decennial_end = resolved_year`
      - `census_rev_yr`: Alias for `resolved_year`
      
Behavior:
  - Identifies the URL for the requested census population estimates and optional
  tiger census geometry through directory walking of the US Census ftp2 server. 
  

<br>

##### Note: Helper functions prefixed `.helper_` are internal and intended to be called by the main functions.

<br>



---

### EPA Region Codes

The functions derive the EPA Regions Code from EPA's AQS code list table at:
- https://aqs.epa.gov/aqsweb/documents/codetables/states_and_counties.csv

When CBSAs or Metro-Divisions cross Region boundaries, region codes are 
concatenated into a single result in their respective fields: (e.g., `cbsa_regions`, 
`mdiv_regions`).

If the AQS Code List webpage is unavailable, scripts will fallback to static
tribble() look up table for relating states to EPA Regions.  The static reference 
table is loaded to the environment as `.state_region`.


<br>

---

### Network Resilience and Timeouts

Downloads are wrapped with:

- URL Discovery through ftp directory walking (directory discovery is faster via ftp)

- Fall-backs for Census servers downloads:
  - Primary: `https://www2.census.gov` (downloads are typically faster via http server)
  - Fallbacks: `ftp://ftp2.census.gov` -> `ftp://ftp.census.gov`
- Special handling for a rare HTML parsing bug:
  - Retries via `ftp2` before failing

Adjustable timeouts:
- `path_discovery_timeout` (default ~60s in most calls)
- `download_timeout` (default ~300s in most calls)

<br>

---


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
  - Absence of PR CBSAs for some years is expected behavior and **not an error**

<br>



### Troubleshooting

  - sf installation errors:
    - Ensure GDAL/GEOS/PROJ are installed and visible to R
    - Use CRAN binaries on Windows
  - Use a stable network connection; 
    - increase `path_discovery_timeout` if URL Discovery fails
    - increase `download_timeout=` if download fails
    
  - If the AQS Code List webpage is down and the functions are unable to read 
`states_and_counties.csv` from EPA, functions will error out.

<br>



### Data Sources

- U.S. Census Bureau Population Estimates:
  - https://www2.census.gov/programs-surveys/popest/datasets/
- U.S. Census Bureau TIGER/Line:
  - https://www2.census.gov/geo/tiger/
- EPA AQS Code Tables:
  - https://aqs.epa.gov/aqsweb/documents/codetables/states_and_counties.csv

<br>



### Contributing

Issues and pull requests are welcome. When contributing:

  - Follow tidyverse style for code clarity
  - Add unit tests where feasible (mock URLs or small local fixtures)
  - Document any new arguments or behaviors

<br>

---

## License

Except where otherwise noted, this project is authored by U.S. Government 
employees in the course of their official duties and are in the public 
domain under 17 U.S.C. § 105.

To facilitate reuse and contributions, this repository is distributed under the 
MIT License. See the LICENSE file for the full text. Contributions from federal 
and non‑federal participants are accepted under the terms of the MIT License.

<br>

---


## Disclaimer

The United States Environmental Protection Agency (EPA) GitHub project code is 
provided on an "as is" basis and the user assumes responsibility for its use. 
EPA has relinquished control of the information and no longer has responsibility 
to protect the integrity, confidentiality, or availability of the information.
Any reference to specific commercial products, processes, or services by service 
mark, trademark, manufacturer, or otherwise, does not constitute or imply their 
endorsement, recommendation or favoring by EPA. The EPA seal and logo shall not 
be used in any manner to imply endorsement of any commercial product or activity 
by EPA or the United States Government.

If you discover a security issue, please do not open a public GitHub issue or Pull 
Request. Instead, contact repository owner directly at jager.doug@epa.gov.




