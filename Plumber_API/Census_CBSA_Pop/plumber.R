library(tidyverse)
library(plumber)

options(timeout=3600) # sec


#* @apiTitle Census CBSA Population
#* @apiDescription Provides Populations of Core Based Statistical Areas (CBSAs) from 2000 to the Most Recently Released Census Estimates.


source( './R/CensusPop_FUN_3.0.R' )
source( './R/loadHelperFunctions.R' )

# creating a user selection list of output formats.  see: plumber::registered_serializers()
serializers <- list(
  "csv" = serializer_csv(),
  "rds" = serializer_rds(),
  "json" = serializer_json()
)


#* Year of the Most Recent CBSA Population Statistics Released by the US Census
#* 
#* @tag 'Reference Lists for Query Parameter Inputs'
#* 
#* @param outputFormat one of "csv", "rds", or "json"
#* @get /Latest_Year
#* 
function( outputFormat= NA, res) {
  
  outputFormat <- if_else( is.na(outputFormat) | outputFormat == "",
                           "csv",
                           tolower(outputFormat))
  
  if ( valid_serializer(outputFormat, res)) {
    
    res$serializer <- serializers[[outputFormat]]
    
    return( as.data.frame( Census_CbsaPop_maxYear()))
  } else {
    res$status <- 400 # Bad Request. Apparent client error (e.g., malformed request)
    return( "Invalid output selected.  Output must be one of 'csv', 'rds', or 'json'")
  }
}


  



#* Yearly CBSA Population Estimates
#* 
#* @tag 'Reference Lists for Query Parameter Inputs'
#*
#* @param outputFormat one of "csv", "rds", or "json"
#* @param yr year must be between 2000-Present
#* @param all_years returns all years from 2000 to Present
#* @get /CBSA_Pop
function( outputFormat= NA, yr= NA, all_years= FALSE, res) {
  
  outputFormat <- if_else( is.na(outputFormat) | outputFormat == "",
                           "csv",
                           tolower(outputFormat))
  
  if ( valid_serializer(outputFormat, res)) {
    
    res$serializer <- serializers[[outputFormat]]
    
    if (all_years == 'FALSE') {
      all_years <- FALSE
    }
    
    return( as.data.frame( Census_CbsaPop(yr=yr, all_years = all_years)))
  } else {
    res$status <- 400 # Bad Request. Apparent client error (e.g., malformed request)
    return( "Invalid output selected.  Output must be one of 'csv', 'rds', or 'json'")
  }
}

#* Yearly CBSA Population Estimates (csv)
#* @serializer csv
#* @param latest_only
#* @get /CBSA_Pop.csv
function(latest_only = FALSE) {
  Census_CbsaPop_Fips(latest_year = as.logical(latest_only))
}
