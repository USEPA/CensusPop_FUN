
#
library(tidyverse)
library(plumber)

source( './CensusPop_FUN_1.1_www.R' )

#* @apiTitle Census CBSA Population
#* @apiDescription Provides Populations of Core Based Statistical Areas (CBSAs) from 2000 to the Most Recently Released Census Estimates.

#* Year of the Most Recent CBSA Population Statistics Released by the US Census
#* @serializer text
#* @get /Latest_Year
function() {
    Census_CbsaPop_maxYear()
}

#* Yearly CBSA Population Estimates (json)
#* @param latest_only
#* @get /CBSA_Pop.json
function(latest_only = FALSE) {
  Census_CbsaPop_Fips(latest_year = as.logical(latest_only))
}

#* Yearly CBSA Population Estimates (csv)
#* @serializer csv
#* @param latest_only
#* @get /CBSA_Pop.csv
function(latest_only = FALSE) {
  Census_CbsaPop_Fips(latest_year = as.logical(latest_only))
}
