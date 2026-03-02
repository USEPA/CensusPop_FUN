# TODO: have script first try www2 addresses and if fail, then try ftp address
# TODO: add in PR (may be able to be done via ftp site but may need to use tidycensus to get it)
require(tidyverse)          # Douglas Jager
require(lubridate)          # USEPA  OAQPS  AQAD  AAMG
require(httr)               # jager.doug@epa.gov
require(RCurl)              # 919-541-4804

# Version 2.1 connects to census ftp server for data instead of using www. address
# Version 2.1 Revision since version 1.1: EPA Region column added to table.  Obtained frmo AQS Code List.

# These functions obtain census data from 2000 through the current year. 
# Function "Census_CbsaPop_Fips()" is a crosswalk from Fips to CBSA Pop.
# Code modification of function will be needed after 2030.



Census_CbsaPop_minYear <- function ( Yr_Only = TRUE ) {   # Hardcoded to return URL for 2000-2009 CBSA Pops
  CY <- 2000              
  CBSA_URL <- as.data.frame( CY) %>%
    mutate( cbsa_url = 'ftp://ftp.census.gov/programs-surveys/popest/datasets/2000-2009/metro/totals/cbsa-est2009-alldata.csv')
  
  if( !RCurl::url.exists( CBSA_URL$cbsa_url)) {
    warning( paste( CBSA_URL$cbsa_url, "not found.  Census server may be offline or directory path has changed."))
  } 
  
  if ( Yr_Only ) {
    return( CY)
  } else {
    return( CBSA_URL)
  }
}



Census_CbsaPop_maxYear <- function ( Yr_Only = TRUE ) {
  
  current_CY <- year( Sys.Date()) - 1
  Initial_Release <- TRUE
  
  # example URL Format:
  # https://www2.census.gov/programs-surveys/popest/datasets/2000-2009/metro/totals/cbsa-est2009-alldata.csv
  
  url_template0 <- c('ftp://ftp.census.gov/programs-surveys/popest/datasets/', # Pre-June Release, not all columns present (e.g., death_rate etc.)
                     '/metro/totals/',
                     'cbsa-est',
                     '.csv'
  )
  
  url_template1 <- c('ftp://ftp.census.gov/programs-surveys/popest/datasets/', # Final release
                     '/metro/totals/',
                     'cbsa-est',
                     '-alldata.csv'
  )
  
  
  url_latest_census_years <- paste0( url_template0[1],
                                     '2020-',
                                     current_CY,
                                     url_template0[2], url_template0[3],
                                     current_CY,
                                     url_template0[4])
  
  
  # gathering status code to test if Server is operational
  url_file <- httr::HEAD( url_template0[1])
  
  
  if ( str_starts( as.character( url_file$status_code), "5") ) {
    stop ( paste("The server for",  
                 url_template0[1], 
                 "is currently unavailable."))
  }
  
  
  for ( CY in current_CY:2021 ) {
    
    if ( Initial_Release ) {
      url_latest_census_years <- paste0( url_template0[1],
                                         '2020-',
                                         current_CY,
                                         url_template0[2], url_template0[3],
                                         current_CY,
                                         url_template0[4])
      
      # not sure I need this here anymore:     url_file <- httr::HEAD( url_latest_census_years)
      
      
      if ( RCurl::url.exists( url_latest_census_years) ) {
        
        break  # Found URL for Census CBSA, break/exit from for() loop
        
      } else {
        
        Initial_Release <- FALSE
        
        url_latest_census_years <- paste0( url_template1[1],
                                           '2020-',
                                           CY,
                                           url_template1[2], url_template1[3],
                                           CY,
                                           url_template1[4])
        
        # not sure I need this here anymore:     url_file <- httr::HEAD( url_latest_census_years)
        
        if ( RCurl::url.exists( url_latest_census_years) ) {
          break  # Found URL for Census CBSA, break/exit from for() loop
          
        } else 
          Initial_Release <- TRUE
      }
    } # if census file does not exist, decrease year by 1-yr again
  }
  
  if ( !RCurl::url.exists( url_latest_census_years) & CY == 2021 ) {
    stop ( paste( "Function Fault: Census Server Operational, data not found") )
  } 
  
  if ( RCurl::url.exists( url_latest_census_years) ) {
    
    CBSA_URL <- as.data.frame( CY) %>%
      mutate( cbsa_url = url_latest_census_years)
    
    if ( Yr_Only ) {
      return ( CY)
    } else {
      return ( CBSA_URL)
    }
  } 
}



Census_CbsaPop_Fips <- function ( yr = NA, latest_year = FALSE ) {
  
  if ( !is.logical( latest_year) | length( latest_year ) > 1 ) {
    stop ( "option latest_year must be LOGICAL and of length 1" )
  }
  
  if ( any( is.na( yr)) ) {  # refusing to evaluate vectorized if any element of
    yr <- NA                 # of vector is "NA"
  }
  
  if ( any( is.character( yr)) & !latest_year )  {
    stop ( "yr must be type Integer or NA")
  }
  
  if ( all( !is.na( yr)) & !latest_year ) {
    if ( any( yr != ceiling( yr) | is.logical( yr)) )  {
      stop ( "yr must be type Integer or NA" )
    }
  }
  
  latest_census <- Census_CbsaPop_maxYear( Yr_Only = FALSE)
  
  # example URL Format:
  # ftp://ftp.census.gov/programs-surveys/popest/datasets/2000-2009/metro/totals/cbsa-est2009-alldata.csv
  
  
  # gathering status code to test if Server is operational
  url_file <- httr::HEAD( latest_census$cbsa_url)
  
  
  
  if ( str_starts( as.character( url_file$status_code), "5") ) {
    stop ( "The server for ftp://ftp.census.gov/programs-surveys/popest/datasets/ is currently unavailable.")
  }
  
  
  if ( !RCurl::url.exists( latest_census$cbsa_url) ) {
    stop( paste("Function Fault:",
                "Data was not able to be downloaded sucessfully.",
                "No further attempts performed."))
  }
  
  if ( all( !is.na(yr)) & !latest_year ) {
    if (any( !between(yr, 2000, latest_census$CY)) ) { 
      stop ( paste("yr must be between 2000 and", latest_census$CY) )
    }
  }
  
  # obtain EPA Regions from AQS Code List page
  state_region <- read_csv('https://aqs.epa.gov/aqsweb/documents/codetables/states_and_counties.csv',
                           col_types = cols( .default = "c")
  )
  colnames( state_region) <- tolower( str_replace_all( colnames( state_region),
                                                       ' ', 
                                                       '_')
  )
  state_region <- state_region %>%
    mutate( region = epa_region) %>%
    select( state_code, region) %>%
    distinct()
  
  
  
  # Census URLs to get CBSA Pop from 2000 through most recently released pop est.
  # first 2 elements/URLs in 'url_census' vector are static.
  url_census <- c( 'ftp://ftp.census.gov/programs-surveys/popest/datasets/2000-2009/metro/totals/cbsa-est2009-alldata.csv',
                   'ftp://ftp.census.gov/programs-surveys/popest/datasets/2010-2019/metro/totals/cbsa-est2019-alldata.csv',
                   latest_census$cbsa_url
  )
  
  for ( datafile in url_census ) {
    
    CBSA_tmp <- read_csv( datafile, 
                          col_types = cols( .default = "n",
                                            CBSA = "c",
                                            MDIV = "c",
                                            STCOU = "c",
                                            NAME = "c",
                                            LSAD = "c")
    )
    
    CBSA_tmp <- CBSA_tmp %>%             # older FIPS Codes are found to be missing leading 0 on state codes
      mutate( STCOU = ifelse( nchar( STCOU) == 4, paste0( '0', STCOU), STCOU) )
    
    CBSA_list <- CBSA_tmp %>%
      filter( !is.na( LSAD)) %>%
      filter( is.na( STCOU) & is.na( MDIV)) %>%
      select( CBSA, NAME, LSAD, starts_with( "POPESTIMATE")) %>%
      pivot_longer( cols = starts_with( "POPESTIMATE"),
                    names_to = "YEAR",
                    names_prefix = "POPESTIMATE",
                    values_to = "CBSA_POP") %>%
      mutate( CBSA_CODE = CBSA,
              CBSA_NAME = str_split( NAME, " /", simplify = TRUE)[,1],  # resolves unknown "/" trailing  some state abbr in text
              YEAR = as.numeric( YEAR)) %>%
      select( CBSA_CODE, CBSA_NAME, LSAD, YEAR, CBSA_POP)
    
    
    
    FIPS_list <- CBSA_tmp %>%
      filter( !is.na( LSAD)) %>%
      filter( !is.na( STCOU)) %>%
      select( CBSA, STCOU, NAME, starts_with( "POPESTIMATE")) %>%
      pivot_longer( cols = starts_with( "POPESTIMATE"),
                    names_to = "YEAR",
                    names_prefix = "POPESTIMATE",
                    values_to = "COUNTY_POP") %>%
      mutate( CBSA_CODE = CBSA,
              FIPS = STCOU,
              COUNTY_NAME = str_split(NAME, " /", simplify = TRUE)[,1],   # resolves unknown "/" trailing  some state abbr in text
              COUNTY_NAME = str_split(COUNTY_NAME, ", ", simplify = TRUE)[,1],
              YEAR = as.numeric(YEAR)) %>%
      select( CBSA_CODE, FIPS, COUNTY_NAME, YEAR)
    
    if ( datafile == url_census[1] ) {
      
      CBSA_Table <- CBSA_list %>%
        left_join( FIPS_list, by = c( "CBSA_CODE", "YEAR"))
      
    } else {
      
      CBSA_Table <- rbind( CBSA_Table,
                           CBSA_list %>%
                             left_join( FIPS_list, 
                                        by = c( "CBSA_CODE", "YEAR")))
    }
    
  }
  
  CBSA_Table <- CBSA_Table %>%
    arrange( LSAD, CBSA_CODE, YEAR, FIPS)
  
  Encoding( CBSA_Table$CBSA_NAME) <- "latin1"    # allows R to display non-English  
  Encoding( CBSA_Table$COUNTY_NAME) <- "latin1"  # characters such as "~" over n
  
  
  cbsa_names_now <- CBSA_Table %>%          # US Census .csv files do not have consistent CBSA Names
    filter( YEAR == latest_census$CY) %>%   # for the CBSA_CODE from year to year. 
    distinct( CBSA_CODE, CBSA_NAME)         # This routine uses the most recent CBSA Name available and
                                            # and for CBSA_CODEs no longer in use, names from cbsa_names_2019, 
  cbsa_names_2019 <- CBSA_Table %>%         # cbsa_names_2009 are used as needed
    filter( YEAR == 2019) %>%
    mutate( CBSA_NAME_19 = CBSA_NAME) %>%
    distinct( CBSA_CODE, CBSA_NAME_19)
  
  cbsa_names_2009 <- CBSA_Table %>%
    filter( YEAR == 2009) %>%
    mutate( CBSA_NAME_09 = CBSA_NAME) %>%
    distinct( CBSA_CODE, CBSA_NAME_09)
  
  
  
  CBSA_Table <- CBSA_Table %>%
    select( -CBSA_NAME) %>%
    left_join( cbsa_names_now, by = 'CBSA_CODE') %>%
    left_join( cbsa_names_2019, by = 'CBSA_CODE') %>%
    left_join( cbsa_names_2009, by = 'CBSA_CODE') %>%
    
    mutate( CBSA_NAME = ifelse( is.na(CBSA_NAME),
                                CBSA_NAME_19,
                                CBSA_NAME),
            CBSA_NAME = ifelse( is.na(CBSA_NAME),
                                CBSA_NAME_09,
                                CBSA_NAME),
            CBSA_STATES = str_split( CBSA_NAME, ", ", simplify = TRUE)[,2]
            
    ) %>%
    select( CBSA_CODE, CBSA_NAME, CBSA_STATES, LSAD, 
            CBSA_POP, YEAR, FIPS, COUNTY_NAME) 
  
  
  colnames( CBSA_Table) <- tolower( colnames( CBSA_Table))
  
  # Joining in Region Codes:
  CBSA_Table <- CBSA_Table %>%
    mutate( state_code = str_sub( fips, 1, 2)) %>%
    left_join( state_region, by = 'state_code') %>%
    group_by(cbsa_code, year) %>%
    mutate( cbsa_regions = paste( sort( unique( region)), 
                                  collapse = '-')
    ) %>%
    select( cbsa_code, cbsa_name, cbsa_states, cbsa_regions, lsad, 
            cbsa_pop, year, fips, county_name, region) %>%
    ungroup()
    
  
  if ( all( is.na( yr)) & !latest_year ) {
    return( CBSA_Table)
  }
  
  if ( all( !is.na( yr)) & !latest_year ) {
    return( CBSA_Table %>%
              filter( year %in% yr)) 
  }
  
  if( latest_year ) {
    return( CBSA_Table %>%
              filter( year == latest_census$CY )
    )
  }
}



Census_CbsaPop_Div <- function ( yr = NA, latest_year = FALSE ) {
  
  if ( !is.logical( latest_year) | length( latest_year) > 1 ) {
    stop ( "option latest_year must be LOGICAL and of length 1" )
  }
  
  if ( any( is.na( yr)) ) {  # refusing to evaluate vectorized if any element of
    yr <- NA                # of vector is "NA"
  }
  
  if ( any( is.character( yr)) & !latest_year )  {
    stop ( "yr must be type Integer or NA")
  }
  
  if ( all( !is.na( yr)) & !latest_year ) {
    if ( any( yr != ceiling( yr) | is.logical(yr)) )  {
      stop ( "yr must be type Integer or NA" )
    }
  }
  
  latest_census <- Census_CbsaPop_maxYear( Yr_Only = FALSE)
  
  # example URL Format:
  # ftp://ftp.census.gov/programs-surveys/popest/datasets/2000-2009/metro/totals/cbsa-est2009-alldata.csv
  
  
  # gathering status code to test if Server is operational
  url_file <- httr::HEAD( latest_census$cbsa_url)
  
  
  if (str_starts(as.character(url_file$status_code), "5") ) {
    stop ( "The server for ftp://ftp.census.gov/programs-surveys/popest/datasets/ is currently unavailable.")
  }
  
  
  if ( !RCurl::url.exists( latest_census$cbsa_url) ) {
    stop ( paste( "Function Fault:",
                  "Data was not able to be downloaded sucessfully.",
                  "No further attempts performed.") )
  }
  
  if ( all( !is.na( yr)) & !latest_year ) {
    if ( any( !between( yr, 2000, latest_census$CY)) ) { 
      stop ( paste( "yr must be between 2000 and", latest_census$CY) )
    }
  }
  
  
  
  # TODO: obtain EPA Regions.  
  # No fips field for joining (investigate using sf:: package to intersect cbsa and region polygons
  # fips_region <- read_csv('https://aqs.epa.gov/aqsweb/documents/codetables/states_and_counties.csv',
  #                         col_types = cols( .default = "c")
  # )
  # colnames( fips_region) <- tolower( str_replace_all( colnames( fips_region),
  #                                                     ' ', 
  #                                                     '_')
  # )
  # fips_region <- fips_region %>%
  #   mutate(fips = paste0(state_code, county_code),
  #          county_region = epa_region
  #   ) %>%
  #   select( fips, county_region)
  
  
  
  # Census URLs to get CBSA Pop from 2000 through most recently released pop est.
  # first 2 elements/URLs in 'url_census' vector are static.
  url_census <- c( 'ftp://ftp.census.gov/programs-surveys/popest/datasets/2000-2009/metro/totals/cbsa-est2009-alldata.csv',
                   'ftp://ftp.census.gov/programs-surveys/popest/datasets/2010-2019/metro/totals/cbsa-est2019-alldata.csv',
                   latest_census$cbsa_url
  )
  
  for ( datafile in url_census ) {
    
    CBSA_tmp <- read_csv( datafile, 
                          col_types = cols( .default = "n",
                                            CBSA = "c",
                                            MDIV = "c",
                                            STCOU = "c",
                                            NAME = "c",
                                            LSAD = "c")
    ) 
    
    CBSA_tmp <- CBSA_tmp %>%             # older FIPS Codes are found to be missing leading 0 on state codes
      mutate( STCOU = ifelse( nchar( STCOU) == 4, paste0( '0', STCOU), STCOU))
    
    CBSA_list <- CBSA_tmp %>%
      filter( !is.na( LSAD)) %>%
      filter( is.na( STCOU) & is.na( MDIV)) %>%
      select( CBSA, NAME, LSAD, starts_with( "POPESTIMATE")) %>%
      pivot_longer( cols = starts_with( "POPESTIMATE"),
                    names_to = "YEAR",
                    names_prefix = "POPESTIMATE",
                    values_to = "CBSA_POP") %>%
      mutate( CBSA_CODE = CBSA,
              CBSA_NAME = NAME,
              YEAR = as.numeric(YEAR),
              CBSA_STATES = str_split(CBSA_NAME, ", ", simplify = TRUE)[,2]) %>%
      select( CBSA_CODE, CBSA_NAME, CBSA_STATES, LSAD, YEAR, CBSA_POP)
    
    
    Division_list = CBSA_tmp %>%
      filter( !is.na( LSAD)) %>%
      filter( is.na( STCOU) & !is.na( MDIV)) %>%
      
      select( CBSA, MDIV, NAME, starts_with( "POPESTIMATE")) %>%
      pivot_longer( cols = starts_with( "POPESTIMATE"),
                    names_to = "YEAR",
                    names_prefix = "POPESTIMATE",
                    values_to = "MDIV_POP") %>%
      mutate( CBSA_CODE = CBSA,
              MDIV_CODE = MDIV,
              MDIV_NAME = NAME,
              YEAR = as.numeric( YEAR)) %>%
      select( CBSA_CODE, MDIV_CODE, MDIV_NAME, YEAR, MDIV_POP)
    
    
    if ( datafile == url_census[1] ) {
      
      Div_Table <- CBSA_list %>%
        left_join( Division_list, by = c("CBSA_CODE", "YEAR"))
      
    } else {
      
      Div_Table <- rbind( Div_Table,
                          CBSA_list %>%
                            left_join( Division_list,
                                       by = c("CBSA_CODE", "YEAR"))
      )
    }
    
  }
  
  
  Div_Table <- Div_Table %>%
    filter( !is.na( MDIV_CODE)) %>%
    arrange( LSAD, CBSA_CODE, YEAR, MDIV_CODE)
  
  Encoding( Div_Table$CBSA_NAME) <- "latin1"    # allows R to display non-English  
  Encoding( Div_Table$MDIV_NAME) <- "latin1"    # characters such as "~" over n
  
  
  cbsa_names_now <- Div_Table %>%           # US Census .csv files do not have consistent CBSA Names
    filter( YEAR == latest_census$CY) %>%   # for the CBSA_CODE from year to year. 
    distinct( CBSA_CODE, CBSA_NAME)         # This routine uses the most recent CBSA Name available and
                                            # and for CBSA_CODEs no longer in use, names from cbsa_names_2019, 
  cbsa_names_2019 <- Div_Table %>%          # cbsa_names_2009 are used as needed
    filter( YEAR == 2019) %>%
    mutate( CBSA_NAME_19 = CBSA_NAME) %>%
    distinct( CBSA_CODE, CBSA_NAME_19)
  
  cbsa_names_2009 <- Div_Table %>%
    filter( YEAR == 2009) %>%
    mutate( CBSA_NAME_09 = CBSA_NAME) %>%
    distinct( CBSA_CODE, CBSA_NAME_09)
  
  mdiv_names_now <- Div_Table %>%
    filter( YEAR == latest_census$CY) %>%
    distinct( MDIV_CODE, MDIV_NAME)
  
  mdiv_names_2019 <- Div_Table %>%
    filter( YEAR == 2019) %>%
    mutate( MDIV_NAME_19 = MDIV_NAME) %>%
    distinct( MDIV_CODE, MDIV_NAME_19)
  
  mdiv_names_2009 <- Div_Table %>%
    filter( YEAR == 2009) %>%
    mutate( MDIV_NAME_09 = MDIV_NAME) %>%
    distinct( MDIV_CODE, MDIV_NAME_09)
  
  
  
  Div_Table <- Div_Table %>%
    select( -CBSA_NAME) %>%
    left_join( cbsa_names_now, by = 'CBSA_CODE') %>%
    left_join( cbsa_names_2019, by = 'CBSA_CODE') %>%
    left_join( cbsa_names_2009, by = 'CBSA_CODE') %>%
    
    mutate( CBSA_NAME = ifelse( is.na(CBSA_NAME),
                                CBSA_NAME_19,
                                CBSA_NAME),
            CBSA_NAME = ifelse( is.na(CBSA_NAME),
                                CBSA_NAME_09,
                                CBSA_NAME),
            CBSA_STATES = str_split( CBSA_NAME, ", ", simplify = TRUE)[,2]
            
    ) %>%
    select( CBSA_CODE, CBSA_NAME, CBSA_STATES, LSAD, 
            YEAR, CBSA_POP, MDIV_CODE, MDIV_NAME, MDIV_POP) %>%
    select( -MDIV_NAME) %>%
    left_join( mdiv_names_now, by = 'MDIV_CODE') %>%
    left_join( mdiv_names_2019, by = 'MDIV_CODE') %>%
    left_join( mdiv_names_2009, by = 'MDIV_CODE') %>%
    
    mutate( MDIV_NAME = ifelse( is.na( MDIV_NAME),
                                MDIV_NAME_19,
                                MDIV_NAME),
            MDIV_NAME = ifelse( is.na( MDIV_NAME),
                                MDIV_NAME_09,
                                MDIV_NAME)
    ) %>%
    select( CBSA_CODE, CBSA_NAME, CBSA_STATES, LSAD, 
            CBSA_POP, YEAR, MDIV_CODE, MDIV_NAME)
  
  
  colnames( Div_Table) <- tolower( colnames( Div_Table))
  
  # TODO: Joining in Region Codes via sf:: package:  Below doesn't work because no fips field
  # Div_Table <- Div_Table %>%
  #   left_join( fips_region, by = 'fips') %>%
  #   group_by(cbsa_code, year) %>%
  #   mutate( cbsa_regions = paste( sort( unique( county_region)), 
  #                                 collapse = '-')
  #   ) %>%
  #   select( cbsa_code, cbsa_name, cbsa_states, cbsa_regions, lsad, 
  #           cbsa_pop, year, fips, county_name, county_region)
  
  
  if ( all( is.na(yr)) & !latest_year ) {
    return ( Div_Table )
  }
  
  if ( all( !is.na( yr)) & !latest_year ) {
    return( Div_Table %>%
              filter( year %in% yr) ) 
  }
  
  if ( latest_year ) {
    return ( Div_Table %>%
               filter( year == Census_CbsaPop_maxYear()) ) 
  }
}



Census_DivPop_Fips <- function ( yr = NA, latest_year = FALSE ) {
  
  if ( !is.logical(latest_year) | length(latest_year) > 1 ) {
    stop ( "option latest_year must be LOGICAL and of length 1" )
  }
  
  if ( any( is.na( yr)) ) {  # refusing to evaluate vectorized if any element of
    yr <- NA             # of vector is "NA"
  }
  
  if ( any( is.character( yr)) & !latest_year )  {
    stop ( "yr must be type Integer or NA" )
  }
  
  if ( all( !is.na( yr)) & !latest_year ) {
    if ( any( yr != ceiling( yr) | is.logical(yr)) )  {
      stop ( "yr must be type Integer or NA" )
    }
  }
  
  latest_census <- Census_CbsaPop_maxYear( Yr_Only = FALSE)
  
  # testing URL and gathering status code 
  url_file <- httr::HEAD( latest_census$cbsa_url)
  
  
  if ( str_starts(as.character(url_file$status_code), "5") ) {
    stop ( "The server for ftp://ftp.census.gov/programs-surveys/popest/datasets/ is currently unavailable.")
  }
  
  
  if ( !RCurl::url.exists( latest_census$cbsa_url) ) {
    stop ( paste( "Function Fault:",
                  "Data was not able to be downloaded sucessfully.",
                  "No further attempts performed.") )
  }
  
  if ( all( !is.na( yr)) & !latest_year ) {
    if ( any( !between( yr, 2000, latest_census$CY)) ) { 
      stop ( paste( "yr must be between 2000 and", latest_census$CY) )
    }
  }
  
  
  
  # obtain EPA Regions from AQS Code List page
  state_region <- read_csv('https://aqs.epa.gov/aqsweb/documents/codetables/states_and_counties.csv',
                           col_types = cols( .default = "c")
  )
  colnames( state_region) <- tolower( str_replace_all( colnames( state_region),
                                                       ' ', 
                                                       '_')
  )
  state_region <- state_region %>%
    mutate( region = epa_region) %>%
    select( state_code, region) %>%
    distinct()
  
  
  
  # Census URLs to get CBSA Pop from 2000 through most recently released pop est.
  # first 2 elements/URLs in 'url_census' vector are static.
  url_census <- c( 'ftp://ftp.census.gov/programs-surveys/popest/datasets/2000-2009/metro/totals/cbsa-est2009-alldata.csv',
                   'ftp://ftp.census.gov/programs-surveys/popest/datasets/2010-2019/metro/totals/cbsa-est2019-alldata.csv',
                   latest_census$cbsa_url
  )
  
  for ( datafile in url_census ) {
    
    CBSA_tmp <- read_csv( datafile, 
                          col_types = cols( .default = "n",
                                            CBSA = "c",
                                            MDIV = "c",
                                            STCOU = "c",
                                            NAME = "c",
                                            LSAD = "c")
    )
    
    CBSA_tmp <- CBSA_tmp %>%             # older FIPS Codes are found to be missing leading 0 on state codes
      mutate( STCOU = ifelse( nchar( STCOU) == 4, paste0( '0', STCOU), STCOU))
    
    
    CBSA_list <- CBSA_tmp %>%
      filter( !is.na( LSAD)) %>%
      filter( is.na( STCOU) & is.na( MDIV)) %>%
      select( CBSA, NAME, LSAD, starts_with( "POPESTIMATE")) %>%
      pivot_longer( cols = starts_with( "POPESTIMATE"),
                    names_to = "YEAR",
                    names_prefix = "POPESTIMATE",
                    values_to = "CBSA_POP") %>%
      mutate( CBSA_CODE = CBSA,
              CBSA_NAME = NAME,
              YEAR = as.numeric(YEAR),
              CBSA_STATES = str_split( CBSA_NAME, ", ", simplify = TRUE)[,2]) %>%
      select( CBSA_CODE, CBSA_NAME, CBSA_STATES, LSAD, YEAR, CBSA_POP)
    
    
    Division_list = CBSA_tmp %>%
      filter( !is.na( LSAD)) %>%
      filter( is.na( STCOU) & !is.na( MDIV)) %>%
      
      select( CBSA, MDIV, NAME, starts_with( "POPESTIMATE")) %>%
      pivot_longer( cols = starts_with( "POPESTIMATE"),
                    names_to = "YEAR",
                    names_prefix = "POPESTIMATE",
                    values_to = "MDIV_POP") %>%
      mutate( CBSA_CODE = CBSA,
              MDIV_CODE = MDIV,
              MDIV_NAME = NAME,
              YEAR = as.numeric( YEAR)) %>%
      select( CBSA_CODE, MDIV_CODE, MDIV_NAME, YEAR, MDIV_POP)
    
    
    FIPS_list <- CBSA_tmp %>%
      filter( !is.na( LSAD)) %>%
      filter( !is.na( STCOU)) %>%
      select( CBSA, STCOU, NAME, starts_with( "POPESTIMATE")) %>%
      pivot_longer( cols = starts_with( "POPESTIMATE"),
                    names_to = "YEAR",
                    names_prefix = "POPESTIMATE",
                    values_to = "COUNTY_POP") %>%
      mutate( CBSA_CODE = CBSA,
              FIPS = STCOU,
              COUNTY_NAME = str_split( NAME, ", ", simplify = TRUE)[,1],
              YEAR = as.numeric( YEAR)) %>%
      select( CBSA_CODE, FIPS, COUNTY_NAME, YEAR, COUNTY_POP)
    
    if ( datafile == url_census[1] ) {
      
      Div_Table <- CBSA_list %>%
        left_join( Division_list, 
                   by = c("CBSA_CODE", "YEAR")) %>%
        left_join( FIPS_list, 
                   by = c("CBSA_CODE", "YEAR"),
                   relationship = "many-to-many")
      
    } else {
      
      Div_Table <- rbind( Div_Table,
                          CBSA_list %>%
                            left_join( Division_list,
                                       by = c("CBSA_CODE", "YEAR")) %>%
                            left_join( FIPS_list, 
                                       by = c("CBSA_CODE", "YEAR"),
                                       relationship = "many-to-many"))
    }
  }
  
  
  Div_Table <- Div_Table %>%
    filter( !is.na( MDIV_CODE)) %>%
    select( MDIV_CODE, MDIV_NAME, YEAR, MDIV_POP, FIPS, COUNTY_NAME) %>%
    distinct( MDIV_CODE, MDIV_NAME, YEAR, MDIV_POP, FIPS, COUNTY_NAME) %>%
    arrange( MDIV_CODE, MDIV_NAME, YEAR, MDIV_POP, FIPS)
  
  
  Encoding( Div_Table$MDIV_NAME) <- "latin1"    # allows R to display non-English  
  Encoding( Div_Table$COUNTY_NAME) <- "latin1"  # characters such as "~" over n
  
  
  mdiv_names_now <- Div_Table %>%
    filter( YEAR == latest_census$CY) %>%
    distinct( MDIV_CODE, MDIV_NAME)
  
  mdiv_names_2019 <- Div_Table %>%
    filter( YEAR == 2019) %>%
    mutate( MDIV_NAME_19 = MDIV_NAME) %>%
    distinct( MDIV_CODE, MDIV_NAME_19)
  
  mdiv_names_2009 <- Div_Table %>%
    filter( YEAR == 2009) %>%
    mutate( MDIV_NAME_09 = MDIV_NAME) %>%
    distinct( MDIV_CODE, MDIV_NAME_09)
  
  
  
  Div_Table <- Div_Table %>%
    select( -MDIV_NAME) %>%
    left_join( mdiv_names_now, by = 'MDIV_CODE') %>%
    left_join( mdiv_names_2019, by = 'MDIV_CODE') %>%
    left_join( mdiv_names_2009, by = 'MDIV_CODE') %>%
    
    mutate( MDIV_NAME = ifelse( is.na( MDIV_NAME),
                                MDIV_NAME_19,
                                MDIV_NAME),
            MDIV_NAME = ifelse( is.na( MDIV_NAME),
                                MDIV_NAME_09,
                                MDIV_NAME),
            MDIV_STATES = str_split( MDIV_NAME, ", ", simplify = TRUE)[,2]
    ) %>%
    select( MDIV_CODE, MDIV_NAME, MDIV_STATES, 
            MDIV_POP, YEAR, FIPS, COUNTY_NAME)
  
  
  colnames( Div_Table) <- tolower( colnames( Div_Table))
  
  # Joining in Region Codes:
  Div_Table <- Div_Table %>%
    mutate( state_code = str_sub( fips, 1, 2)) %>%
    left_join( state_region, by = 'state_code') %>%
    group_by(mdiv_code, year) %>%
    mutate( mdiv_regions = paste( sort( unique( region)), 
                                  collapse = '-')
    ) %>%
    select( mdiv_code, mdiv_name, mdiv_states, mdiv_regions,  
            mdiv_pop, year, fips, county_name, region) %>%
    ungroup()
  
  
  
  if ( all( is.na( yr)) & !latest_year ) {
    return ( Div_Table)
  }
  
  if ( all( !is.na( yr)) & !latest_year ) {
    return( Div_Table %>%
              filter(year %in% yr)) 
  }
  
  if( latest_year ) {
    return ( Div_Table %>%
               filter( year == Census_CbsaPop_maxYear())) 
  }
}



Census_CountyPop <- function ( yr = NA, latest_year = FALSE ) {
  
  if ( !is.logical(latest_year) | length(latest_year) > 1 ) {
    stop ( "option latest_year must be LOGICAL and of length 1" )
  }
  
  if ( any(is.na( yr)) ) {  # refusing to evaluate vectorized if any element of
    yr <- NA             # of vector is "NA"
  }
  
  if ( any(is.character(yr)) & !latest_year )  {
    stop ( "yr must be type Integer or NA" )
  }
  
  if ( all( !is.na( yr)) & !latest_year ) {
    if ( any( yr != ceiling( yr) | is.logical(yr)) )  {
      stop ( "yr must be type Integer or NA")
    }
  }
  
  latest_census <- Census_CbsaPop_maxYear( Yr_Only = FALSE)
  
  
  url_template <- c( 'ftp://ftp.census.gov/programs-surveys/popest/datasets/',
                     '/counties/totals/co-est',
                     '-alldata.csv'
  )
  
  
  url_latest_census_years <- paste0( url_template[1],  # Cannot use URL passed from Census_CbsaPop_maxYear()
                                     '2020-',          # must build new path/URL for County and State Pops.
                                     latest_census$CY,
                                     url_template[2],
                                     latest_census$CY,
                                     url_template[3])
  
  
  # testing URL and gathering status code
  url_file <- httr::HEAD( url_latest_census_years)
  
  
  if ( str_starts( as.character( url_file$status_code), "5")) {
    stop ( "The server for https://www2.census.gov/programs-surveys/popest/datasets/ is currently unavailable." )
  }
  
  
  if ( !RCurl::url.exists( latest_census$cbsa_url) ) {
    stop ( paste("Function Fault:",
                 "Data was not able to be downloaded sucessfully.",
                 "No further attempts performed.") )
  }
  
  if ( all( !is.na( yr)) & !latest_year ) {
    if ( any( !between( yr, 2000, latest_census$CY)) ) { 
      stop ( paste( "yr must be between 2000 and", latest_census$CY) )
    }
  }
  
  
  
  # obtain EPA Regions from AQS Code List page
  state_region <- read_csv('https://aqs.epa.gov/aqsweb/documents/codetables/states_and_counties.csv',
                           col_types = cols( .default = "c")
  )
  colnames( state_region) <- tolower( str_replace_all( colnames( state_region),
                                                       ' ', 
                                                       '_')
  )
  state_region <- state_region %>%
    mutate( region = epa_region) %>%
    select( state_code, region) %>%
    distinct()
  
  
  
  # Census URLs to get CBSA Pop from 2000 through most recently released pop est.
  # first 2 elements/URLs in 'url_census' vector are static.
  url_census <- c('ftp://ftp.census.gov/programs-surveys/popest/datasets/2000-2009/counties/totals/co-est2009-alldata.csv',
                  'ftp://ftp.census.gov/programs-surveys/popest/datasets/2010-2019/counties/totals/co-est2019-alldata.csv',
                  url_latest_census_years
  )
  
  for ( datafile in url_census ) {
    
    Census_tmp <- read_csv( datafile, 
                            col_select = -8,  # skipping decennial column to remove warning parsing issue; this variable is not needed anyway in script.
                            col_types = cols( .default = "n",
                                              STATE = "c",
                                              COUNTY = "c",
                                              STNAME = "c",
                                              CTYNAME = "c")
    ) 
    
    Census_tmp <- Census_tmp %>%
      select( -SUMLEV, -REGION, -DIVISION)
    
    
    Census_tmp <- Census_tmp %>%
      filter( COUNTY != '000') %>%
      select( STATE, COUNTY, STNAME, CTYNAME, starts_with( "POPESTIMATE")) %>%
      pivot_longer( cols = starts_with("POPESTIMATE"),
                    names_to = "YEAR",
                    names_prefix = "POPESTIMATE",
                    values_to = "POPULATION") %>%
      mutate( FIPS = paste0(STATE, COUNTY)) %>%
      select( STATE, COUNTY, FIPS, STNAME, CTYNAME, YEAR, POPULATION)
    
    
    if ( datafile == url_census[1] ) {
      
      County_Table <- Census_tmp
      
    } else {
      
      County_Table <- rbind( County_Table, Census_tmp)
    }
    
  }
  
  
  County_Table <- County_Table %>%
    mutate( STATE_CODE = STATE,
            COUNTY_CODE = COUNTY,
            STATE_NAME = STNAME,
            COUNTY_NAME = CTYNAME) %>%
    select( STATE_CODE, COUNTY_CODE, FIPS, STATE_NAME, COUNTY_NAME, 
            POPULATION, YEAR) %>%
    arrange( FIPS, YEAR)
  
  Encoding( County_Table$COUNTY_NAME) <- "latin1"  # allows characters such as "~" over n
  
  colnames( County_Table) <- tolower( colnames( County_Table))
  
  County_Table <- County_Table %>%
    left_join( state_region, by = 'state_code')
  
  if ( all( is.na( yr)) & !latest_year ) {
    return ( County_Table )
  }
  
  if ( all( !is.na( yr)) & !latest_year ) {
    return ( County_Table %>%
               filter( year %in% yr)) 
  }
  
  if ( latest_year ) {
    return ( County_Table %>%
               filter (year == Census_CbsaPop_maxYear())) 
  }
  
}



Census_StatePop <- function ( yr = NA, latest_year = FALSE ) {
  
  if ( !is.logical( latest_year) | length( latest_year) > 1 ) {
    stop ( "option latest_year must be LOGICAL and of length 1" )
  }
  
  if ( any( is.na(yr)) ) {  # refusing to evaluate vectorized if any element of
    yr <- NA             # of vector is "NA"
  }
  
  if ( any( is.character( yr)) & !latest_year )  {
    stop ( "yr must be type Integer or NA" )
  }
  
  if ( all( !is.na( yr)) & !latest_year ) {
    if ( any( yr != ceiling( yr) | is.logical( yr)) )  {
      stop ( "yr must be type Integer or NA" )
    }
  }
  
  latest_census <- Census_CbsaPop_maxYear( Yr_Only = FALSE)
  
  url_template <- c('ftp://ftp.census.gov/programs-surveys/popest/datasets/',
                    '/counties/totals/co-est',
                    '-alldata.csv'
  )
  
  
  url_latest_census_years <- paste0( url_template[1],     # Cannot use URL passed from Census_CbsaPop_maxYear()
                                     '2020-',             # must build new path/URL for County and State Pops.
                                     latest_census$CY,
                                     url_template[2],
                                     latest_census$CY,
                                     url_template[3])
  
  
  # testing URL and gathering status code 
  url_file <- httr::HEAD( url_latest_census_years)
  
  
  if ( str_starts( as.character( url_file$status_code), "5") ) {
    stop ( "The server for ftp://ftp.census.gov/programs-surveys/popest/datasets/ is currently unavailable." )
  }
  
  if ( !RCurl::url.exists( latest_census$cbsa_url) ) {
    stop ( paste( "Function Fault:",
                  "Data was not able to be downloaded sucessfully.",
                  "No further attempts performed.") )
  }
  
  if ( all( !is.na( yr)) & !latest_year ) {
    if( any( !between( yr, 2000, latest_census$CY)) ) { 
      stop ( paste( "yr must be between 2000 and", latest_census$CY) )
    }
  }
  
  
  
  # obtain EPA Regions from AQS Code List page
  state_region <- read_csv('https://aqs.epa.gov/aqsweb/documents/codetables/states_and_counties.csv',
                           col_types = cols( .default = "c")
  )
  colnames( state_region) <- tolower( str_replace_all( colnames( state_region),
                                                      ' ', 
                                                      '_')
  )
  state_region <- state_region %>%
    mutate( region = epa_region) %>%
    select( state_code, region) %>%
    distinct()
  
  
  
  
  
  # Census URLs to get CBSA Pop from 2000 through most recently released pop est.
  # first 2 elements/URLs in 'url_census' vector are static.
  url_census <- c('ftp://ftp.census.gov/programs-surveys/popest/datasets/2000-2009/counties/totals/co-est2009-alldata.csv',
                  'ftp://ftp.census.gov/programs-surveys/popest/datasets/2010-2019/counties/totals/co-est2019-alldata.csv',
                  url_latest_census_years
  )
  
  for ( datafile in url_census ) {
    
    Census_tmp <- read_csv( datafile, 
                            col_select = -8,  # skipping decennial column to remove warning parsing issue; this variable is not needed anyway in script.
                            col_types = cols( .default = "n",
                                              STATE = "c",
                                              COUNTY = "c",
                                              STNAME = "c",
                                              CTYNAME = "c") 
    ) 
    
    Census_tmp <- Census_tmp %>%
      select( -SUMLEV, -REGION, -DIVISION)
    
    Census_tmp <- Census_tmp %>%
      filter( COUNTY == '000') %>%
      select( STATE, COUNTY, STNAME, CTYNAME, starts_with( "POPESTIMATE")) %>%
      pivot_longer( cols = starts_with("POPESTIMATE"),
                    names_to = "YEAR",
                    names_prefix = "POPESTIMATE",
                    values_to = "POPULATION") %>%
      mutate( FIPS = paste0( STATE, COUNTY)) %>%
      select( STATE, COUNTY, FIPS, STNAME, CTYNAME, YEAR, POPULATION)
    
    
    if ( datafile == url_census[1] ) {
      
      State_Table <- Census_tmp
      
    } else {
      
      State_Table <- rbind( State_Table, Census_tmp)
    }
    
  }
  
  
  State_Table <- State_Table %>%
    mutate( STATE_CODE = STATE,
            STATE_NAME = STNAME) %>%
    select( STATE_CODE, STATE_NAME, POPULATION, YEAR) %>%
    arrange( STATE_CODE, YEAR)
  
  colnames( State_Table) <- tolower( colnames( State_Table))
  
  State_Table <- State_Table %>% 
    left_join( state_region, by = 'state_code')
  
  
  if ( all( is.na( yr)) & !latest_year ) {
    return( State_Table)
  }
  
  if ( all( !is.na( yr)) & !latest_year ) {
    return ( State_Table %>%
               filter(year %in% yr) ) 
  }
  
  if ( latest_year ) {
    return ( State_Table %>%
               filter( year == Census_CbsaPop_maxYear()) ) 
  }
  
}
