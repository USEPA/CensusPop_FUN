# Version 3.1
#
# Douglas Jager
# USEPA  OSAP  AQAD  AQAB
# jager.doug@epa.gov
# 919-541-4804

# Note:
# Census CBSA population estimates for Puerto Rico (PR) are only available for 
# the 2020 decennial. ( ftp://ftp2.census.gov/programs-surveys/popest/datasets/ )  


.helper_check_and_install <- function( package_name) {  # Detect if Package is present and install it if it's not present
  if ( !requireNamespace (package_name, quietly = TRUE)) {
    print( paste0( "Package '", package_name, "' is not Installed."))
    print( "Installing Required Package.")
    install.packages( package_name, dependencies = TRUE)
  }
}


.helper_check_and_install('R.utils')
.helper_check_and_install('tidyr')
.helper_check_and_install('dplyr')
.helper_check_and_install('magrittr')
.helper_check_and_install('lubridate')
.helper_check_and_install('stringr')
.helper_check_and_install('readr')
.helper_check_and_install('RCurl')
.helper_check_and_install('sf')
.helper_check_and_install('rvest')

require('R.utils')
require('tidyr')
require('dplyr')
require('magrittr')
require('lubridate')
require('stringr')
require('readr')
require('RCurl')
require('sf')
require('rvest')


.helper_download_tiger <- function( tiger_url, yr) {
  
  # Setting maximum Timeouts for downloads  
  orig_timeout <- getOption("timeout")   # Store the orig. global timeout value
  on.exit(options(timeout = orig_timeout)) # On fun. exit, restore orig timeout
  options(timeout = 600)                   # Set temporary timeout
  # When the function ends, on.exit() runs and restores the original option; 
  #                                         (even when function exits on error).
  temp_zip <- tempfile( fileext = ".zip")
  temp_dir <- tempfile()
  dir.create( temp_dir)
  
  download.file( tiger_url, temp_zip, mode = "wb")
  unzip( zipfile = temp_zip, exdir = temp_dir)
  tiger_df_shp <- sf::st_read( temp_dir, quiet = TRUE) %>%
    # st_read automatically reads the files located in the shapefile
    mutate( geo_year = yr)
                  
  unlink(c(temp_zip, temp_dir))
  
  return( tiger_df_shp)
}  # End of Function .helper_download_tiger()

.helper_download_PopEst_CBSA <- function( CBSA_url, yr=NA) { # year is unused variable input.
  # Two inputs needed to make .helper_Server_Optimizer() work for 
  # both Pop Est. and Tiger files.
  
  # Setting maximum Timeouts for downloads  
  orig_timeout <- getOption("timeout")   # Store the orig. global timeout value
  on.exit(options(timeout = orig_timeout)) # On fun. exit, restore orig timeout
  options(timeout = 600)                   # Set temporary timeout
  # When the function ends, on.exit() runs and restores the original option; 
  #                                         (even when function exits on error).
  
  CBSA_df <- 
    suppressWarnings(   # suppressing due to warnings on some latin characters 
      read_csv( CBSA_url,
                col_types = cols( .default = "c"),
                locale = locale(encoding = "UTF-8")
      )
    )
  
  if ( length( colnames( CBSA_df)) == 1) {
    # Parsing error occurred on file transmission from www2.census.gov/
    # return single column dataframe as is and .helper_Server_Optimizer() will
    # fallback to ftp2 server to try download again.
    return( CBSA_df)
  }
  
  if ( 'MDIV' %in% colnames( CBSA_df)) {  # parsing for non-Puerto-Rico CBSAs
    character_cols <- c( 'CBSA',
                         'MDIV',
                         'STCOU',
                         'NAME',
                         'LSAD')
    
    CBSA_df <- CBSA_df %>%
      mutate( 
        across( -all_of( character_cols), as.numeric)
      )
    
    Encoding(CBSA_df$NAME) <- "latin1"# Encoding() works here, but not for PR in the 'else' below
    
    return( CBSA_df)
    
  } else {                                # parsing for Puerto-Rico CBSAs
    character_cols <- c( 'CBSA',
                         'STCOU',
                         'NAME',
                         'LSAD')
    
    CBSA_df <- CBSA_df %>%
      mutate( 
        across( -all_of( character_cols), as.numeric)
      ) %>%
      mutate( MDIV = NA)
    
    return( CBSA_df)
    
  }
}  # End of Function .helper_download_PopEst_CBSA()

.helper_download_PopEst_COUNTY <- function( County_url, yr=NA) {
  
  # Setting maximum Timeouts for downloads  
  orig_timeout <- getOption("timeout")   # Store the orig. global timeout value
  on.exit(options(timeout = orig_timeout)) # On fun. exit, restore orig timeout
  options(timeout = 600)                   # Set temporary timeout
  # When the function ends, on.exit() runs and restores the original option; 
  #                                         (even when function exits on error).
  
  COUNTY_df <- read_csv( County_url, 
                         col_select = -8,  # skipping base year col.  Not needed by script
                         col_types = cols( .default = "c"),
                         locale = locale(encoding = "UTF-8")
  )                 
                                           
  if ( length( colnames( COUNTY_df)) == 1) {
    # Parsing error occurred on file transmission from www2.census.gov/
    # return single column dataframe as is and .helper_Server_Optimizer() will
    # fallback to ftp2 server to try download again.
    return( COUNTY_df)
  }
  

  character_cols <- c( 'STATE',
                       'COUNTY',
                       'STNAME',
                       'CTYNAME')
    
  COUNTY_df <- COUNTY_df %>%
    mutate( 
      across( -all_of( character_cols), as.numeric)
    )
  
  Encoding(COUNTY_df$CTYNAME) <- "latin1"
      
  return( COUNTY_df)                                         
                                           
}  # End of Function .helper_download_PopEst_COUNTY()


.helper_Server_Optimizer <- function( FUN,
                                      datafile_URL, 
                                      yr=NA,               # Year value is needed as pass 
                                      http_timeout = 60,   # through to FUN() input for 
                                      ftp_timeout = 300) { # .helper_download_tiger().
                       # all other helper_download_* inputs are padded with unused yr= input
                                               
  http2_URL <- NA  # Modifying URL prefix to chose www2 server (faster than ftp 
  if ( str_starts( datafile_URL, "ftp://ftp2")) {            # but also buggier)
    http2_URL <- str_replace( datafile_URL, "ftp://ftp2", "https://www2")
  } else if ( str_starts( datafile_URL, "ftp://ftp")) {
    http2_URL <- str_replace( datafile_URL, "ftp://ftp", "https://www2")
  } else if ( str_starts( datafile_URL, "https://www")) {
    http2_URL <- str_replace( datafile_URL, "ftp://www", "https://www2")
  } else if ( str_starts( datafile_URL, "https://www2")) {
    http2_URL <- datafile_URL
  } else {
    stop( paste( datafile_URL, "Is not a supported Census URL prefix"))
  }
  
  census_datafile <- try({
    R.utils::withTimeout( FUN( http2_URL, yr),     # Note added year (yr=) for 
                          timeout = http_timeout)  # compatibility for both 
  }, silent = TRUE)                                # Pop Est and Tiger downloads.
  
  
  if ( any( class( census_datafile) %in% c( "sf", "data.frame"))) {
    if ( length( colnames( census_datafile)) == 1) { # TODO: may consider changing this if()'s condition to: `if( length( colnames( census_datafile)) == 1` )   all( colnames( census_datafile) == "<html>")
      # Rare Episodic parsing bug detected that is not caught with 
      # .helper_Server_Optimizer()'s try() function. For these cases, download  
      # again using default census server ftp://ftp2.
      print( "http2 parsing issue detected, trying ftp2 as fallback...")
      census_datafile <- try({
        R.utils::withTimeout( 
          .helper_download_PopEst_CBSA( CBSA_url = datafile_URL),
          timeout = ftp_timeout)
      }, silent = TRUE)
      if ( any ( class( census_datafile) == "try-error")) {  
        stop( "http2 and ftp2 download failed. Ceasing Download Attempts.")
      } else {
        print( "ftp2 fallback successful. Parsing issue resolved.")
        return( census_datafile) # census file from ftp2 server
      }
    }
    return( census_datafile) # census file from www2 server
  }
  
  
  # If www2 is not working or is slow, modifying URL prefix to chose ftp2 server
  if ( class( census_datafile) == "try-error") {  
    print( "http2 download failed, trying ftp2 as fallback...")
    
    ftp2_URL <- NA
    if ( str_starts( datafile_URL, "ftp://ftp2")) {
      ftp2_URL <- datafile_URL
    } else if ( str_starts( datafile_URL, "ftp://ftp")) {
      ftp2_URL <- str_replace( datafile_URL, "ftp://ftp", "ftp://ftp2")
    } else if ( str_starts( datafile_URL, "https://www")) {
      ftp2_URL <- str_replace( datafile_URL, "https://www", "ftp://ftp2")
    } else if ( str_starts( datafile_URL, "https://www2")) {
      ftp2_URL <- str_replace( datafile_URL, "https://www2", "ftp://ftp2")
    } else {
      stop( paste( datafile_URL, "Is not a supported Census URL prefix"))
    }
    
    census_datafile <- try({
      R.utils::withTimeout( FUN( ftp2_URL, yr),     # Note added year (yr=) for 
                            timeout = ftp_timeout) # compatibility for both 
    }, silent = TRUE) 
    
    if ( any( class( census_datafile) %in% c( "sf", "data.frame"))) {
      return( census_datafile)  # census file from ftp2 server
    }
  }
  
  
  # If both www2 and ftp2 fail, modifying URL prefix to chose ftp server
  if ( class( census_datafile) == "try-error") {
    print( "http2 and ftp2 download failed, trying FTP as fallback...")
    
    ftp_URL <- NA
    if ( str_starts( datafile_URL, "ftp://ftp")) {
      ftp_URL <- datafile_URL
    } else if ( str_starts( datafile_URL, "ftp://ftp2")) {
      ftp_URL <- str_replace( datafile_URL, "ftp://ftp2", "ftp://ftp")
    } else if ( str_starts( datafile_URL, "https://www")) {
      ftp_URL <- str_replace( datafile_URL, "https://www", "ftp://ftp")
    } else if ( str_starts( datafile_URL, "https://www2")) {
      ftp_URL <- str_replace( datafile_URL, "https://www2", "ftp://ftp")
    } else {
      stop( paste( datafile_URL, "Is not a supported Census URL prefix"))
    }
    
    census_datafile <- try({
      R.utils::withTimeout( FUN( ftp_URL, yr),     # Note added year (yr=) for 
                            timeout = ftp_timeout) # compatibility for both 
    }, silent = TRUE)                             # Pop Est and Tiger downloads.
    
    if ( any( class( census_datafile) %in% c( "sf", "data.frame"))) {
      return( census_datafile) # census file from ftp server
    }
  
    if ( class( census_datafile) == "try-error") {
      stop( "Unable to download from Census servers. Download aborted.")
    }
  }
}  # End of Function .helper_Server_Optimizer() 



URL_Locator <- function( yr = NA,
                         all_years = FALSE, 
                         # No inputs for all arguments yields a single URL for most current CBSA Pop Est
                         file_type = c('cbsa_popest',      
                                       'st_cnty_popest',   # 'file_type' must be
                                       'cbsa_geo',         #  one of these
                                       'mdiv_geo',
                                       'county_geo',
                                       'state_geo'),
                         http_timeout = 60) {
  
  latest_year <- FALSE
  
  if ( any( is.na( yr)) | any( is.null( yr)) ) {  
    yr <- NA                 # evaluate vector, if any element of vector is "NA"
    # then assign as single NA value to `yr`
  }
  if ( !all_years & any( is.na( yr))) { # if `yr=` and `all_years=` inputs are not 
    latest_year <- TRUE # provided, only return most recent census CBSA pop data
  }
  if ( all_years ) {          # if all_years are requested, 
    latest_year <- FALSE      # roll latest_year back to FALSE so all URLs 
  }                           # will be returned
  if ( any( is.na( file_type)) | any( is.null( file_type)) | length( file_type) > 1 ) { 
    print("`file_type= NA`. Processing URLs as `file_type= 'cbsa_popest'`.")
    file_type = 'cbsa_popest'
  } 
  
  if ( file_type %in% c('cbsa_popest', 'st_cnty_popest')) {
    www2_url <- 'https://www2.census.gov/programs-surveys/popest/datasets/'
    www_url <- 'https://www.census.gov/programs-surveys/popest/datasets/' 
    ftp2_url <- 'ftp://ftp2.census.gov/programs-surveys/popest/datasets/'
    ftp_url <- 'ftp://ftp.census.gov/programs-surveys/popest/datasets/' 
  } else {
    www2_url <- 'https://www2.census.gov/geo/tiger/'
    www_url <- 'https://www.census.gov/geo/tiger/'
    ftp2_url <- 'ftp://ftp2.census.gov/geo/tiger/'
    ftp_url <- 'ftp://ftp.census.gov/geo/tiger/'
  }
  
  # Sanitizing Inputs.  Stop Function if validation fails
  if ( !is.logical( all_years) | length( all_years ) > 1 ) {
    stop ( "`latest_year=` must be LOGICAL and of length 1" )
  }
  if ( any( is.character( yr)) & !latest_year )  {
    stop ( "`yr=` must be type Integer or NA")
  }
  if ( all( !is.na( yr)) & !latest_year ) {
    if ( any( yr != ceiling( yr) | is.logical( yr)) )  {
      stop ( "`yr=` must be type Integer or NA" )
    }
  }
  if ( any( !(is.character( file_type))) | !(file_type %in% c('cbsa_popest',    
                                                              'st_cnty_popest',
                                                              'cbsa_geo',
                                                              'mdiv_geo',
                                                              'county_geo',
                                                              'state_geo')) # 'file_type' must be one of these
  ){
    stop ( "file_type must be one of 'cbsa_popest', 'st_cnty_popest', 
           'cbsa_geo', 'mdiv_geo', 'county_geo', 'state_geo'.")
  }
  
  # initialize connection testing to FALSE
  http_con_success <- FALSE
  ftp2_con_success <- FALSE
  ftp_con_success <- FALSE
  
  http_con_success <- # Validating that base http: URL connection is working; and if it is, then use it.
    try({ R.utils::withTimeout( RCurl::url.exists( www2_url),
                                timeout = http_timeout)
    }, silent = TRUE)
  
  if ( http_con_success == "try-error") {
    http_con_success <- FALSE
  }
  
  
  folders <- NA
  if ( http_con_success ) {  # if http: connection is working build the base URL using 'www2_url'
    
    webpage <- try({ R.utils::withTimeout( read_html( www2_url),
                                           timeout = http_timeout)
    }, silent = TRUE)
    
    if ( any(webpage == "try-error")) {
      print( paste( www2_url, 
                    "is operational but response wait time of",
                    http_timeout,
                    "exceeded."))
      http_con_success <- FALSE
      folders <- NA
      folders
    } else {
      
      folders <- webpage %>%
        html_nodes("a") %>%
        html_attr("href")
      folders
      
      if ( file_type %in% c('cbsa_popest', 'st_cnty_popest')) {
        index <- which( str_starts( folders, 
                                    "https:|/programs", 
                                    negate = TRUE)
        )
      } else { 
        index <- which( str_starts( folders,
                                    "TIGER2|TIGER3", 
                                    negate = FALSE)
        )
      }
      folders <- folders[ index]
      folders
    }   # END of `http_con_success` condition for building base URL using 'www2_url'
  } else if ( !http_con_success | is.na( folders) | length( folders) == 0) {
    # fall-back to ftp2 when www2 server cannot be used
    print( paste0( "Unable to connect to: ", www2_url))
    print("falling back to ftp server connection.")
    # Validating URL connection for Population Estimate downloads via FTP
    if ( RCurl::url.exists( ftp2_url) ) {
      folders <- getURL( ftp2_url, dirlistonly = TRUE)
      folders <- unlist( strsplit( folders, "\\r*\\n"))
      ftp2_con_success <- TRUE
    } else {
      print( paste0( "Unable to connect to: ", ftp2_url))
      ftp2_con_success <- FALSE
      print( paste0( "Switching to backup server: ",  ftp_url))
      if ( RCurl::url.exists( ftp_url) ) {
        folders <- getURL( ftp_url, dirlistonly = TRUE)
        folders <- unlist( strsplit( folders, "\\r*\\n"))
        ftp_con_success <- TRUE
      } else {
        ftp_con_success <- FALSE
        stop( "Error in building base URL in URL_Locator() using ftp2 & ftp")
      }
    }
  } else {
    stop( "Error in building base URL in URL_Locator() using www2, ftp2, and ftp.")
  }
  
  
  # This Section completes the building of the remainder of the paths.
  #  (This section does not require either http: or ftp: calls)
  #
  # Identifying folders that group the data into yearly/decennial ranges.
  for ( test_year in 
        seq( year( Sys.Date()),                     # year at moment of query
             trunc( year( Sys.Date())/10, 1) * 10,  # most recent decennial
             by = -1) ) {
    if ( any( str_detect( folders, as.character( test_year)))) {
      census_rev_yr <- test_year
      if ( file_type %in% c('cbsa_popest', 'st_cnty_popest')) {
        print( paste( 'Most recent Census Population Estimates:', census_rev_yr))
      }
      if ( file_type %in% c('cbsa_geo', 'mdiv_geo', 
                            'county_geo', 'state_geo')) {
        print( paste( 'Most recent Census Tiger Line Files:', census_rev_yr))
      }
      break
    }
  }
  rm( test_year)
  
  if ( all_years ) {
    if ( !(any( is.na( yr)) | any( is.null( yr))) ) {
      print("`all_years= TRUE`; `yr=` input will be ignored and URLs for all years from 2000 to present processed.")
    } else {
      if ( file_type %in% c('cbsa_popest', 'st_cnty_popest')) {
        print("URLs for all years of population estimates from 2000 to present processed.")
      } else {
        print("URLs for all decennial Tiger Shapefiles from 2000 to present processed.")
      }
    }
    yr <- 2000:census_rev_yr
  }
  
  
  if ( !latest_year) {
    if ( !(all( between( yr, 2000, census_rev_yr)))) {
      stop ( paste( "When `latest_year= FALSE`, `yr=` must be between 2000 and", 
                    census_rev_yr))
    }
    if ( any( !(between( yr, 2000, census_rev_yr)))) {
      stop ( paste( "`yr=` must be between 2000 and", census_rev_yr))
    }
  } else {
    yr <- census_rev_yr
    print( paste( "Processing URLs for single year:", yr))
  }
  
  
  decennial_begin <- seq( trunc( year( Sys.Date())/10, 1) * 10, 2000, by = -10)
  decennial_begin        
  
  decennial_end <- decennial_begin + 9
  decennial_end[1] <- census_rev_yr
  decennial_end
  
  decade_block <- paste0(decennial_begin, "-", decennial_end)
  decade_block 
  
  SelectingYearRanges <- tibble( decennial_begin, decennial_end, 
                                 decade_block, census_rev_yr)
  SelectingYearRanges
  
  if ( latest_year) {
    SelectingYearRanges <- SelectingYearRanges %>%
      filter( between( census_rev_yr, decennial_begin, decennial_end)) 
  } else {
    SelectingYearRanges <- SelectingYearRanges %>%
      mutate( query_decade = 'N')
    for (requested_years in yr) {
      SelectingYearRanges <- SelectingYearRanges %>%
        mutate( test_year = requested_years) %>%
        mutate( query_decade = if_else( between( test_year, 
                                                 decennial_begin, 
                                                 decennial_end),
                                        'Y',
                                        query_decade)
        ) %>%
        select( -test_year) 
    }
    SelectingYearRanges <- SelectingYearRanges %>%
      filter( query_decade == 'Y') %>%
      select( -query_decade)
  }
  
  if ( file_type == 'cbsa_popest') {
    if ( http_con_success) {
      Census_URLs <- SelectingYearRanges %>%
        mutate( census_paths = paste0( www2_url, 
                                       decade_block, '/',
                                       'metro/totals/',
                                       '')
        )
    } else if ( ftp2_con_success) {
      Census_URLs <- SelectingYearRanges %>%
        mutate( census_paths = paste0( ftp2_url, 
                                       decade_block, '/',
                                       'metro/totals/',
                                       '')
        )
    } else if ( ftp_con_success) {
      Census_URLs <- SelectingYearRanges %>%
        mutate( census_paths = paste0( ftp_url, 
                                       decade_block, '/',
                                       'metro/totals/',
                                       '')
        )
    } else {
      stop( "Error in building base cbsa_popest URL in URL_Locator()")
    }
    
  } else if ( file_type == 'st_cnty_popest') {
    if ( http_con_success) {
      Census_URLs <- SelectingYearRanges %>%
        mutate( census_paths = paste0( www2_url, 
                                       decade_block, '/',
                                       'counties/totals/',
                                       '')
        )
    } else if ( ftp2_con_success) {
      Census_URLs <- SelectingYearRanges %>%
        mutate( census_paths = paste0( ftp2_url, 
                                       decade_block, '/',
                                       'counties/totals/',
                                       '')
        )
    } else if ( ftp_con_success) {
      Census_URLs <- SelectingYearRanges %>%
        mutate( census_paths = paste0( ftp_url, 
                                       decade_block, '/',
                                       'counties/totals/',
                                       '')
        )
    } else {
      stop( "Error in building base st_cnty_popest URL in URL_Locator()")
    } 
    
  } else if ( file_type == 'cbsa_geo') {
    if ( http_con_success) {
      Census_URLs <- SelectingYearRanges %>%
        mutate( census_paths = if_else( decennial_end == 2009,
                                        paste0( www2_url, 
                                                'TIGER', decennial_end, '/'),
                                        paste0( www2_url, 
                                                'TIGER', decennial_end, '/',
                                                'CBSA/'))
        )
    } else if ( ftp2_con_success) {
      Census_URLs <- SelectingYearRanges %>%
        mutate( census_paths = if_else( decennial_end == 2009,
                                        paste0( ftp2_url, 
                                                'TIGER', decennial_end, '/'),
                                        paste0( ftp2_url, 
                                                'TIGER', decennial_end, '/',
                                                'CBSA/'))
        )
    } else if ( ftp_con_success) {
      Census_URLs <- SelectingYearRanges %>%
        mutate( census_paths = if_else( decennial_end == 2009,
                                        paste0( ftp_url, 
                                                'TIGER', decennial_end, '/'),
                                        paste0( ftp_url, 
                                                'TIGER', decennial_end, '/',
                                                'CBSA/'))
        )
    } else {
      stop( "Error in building base cbsa_geo URL in URL_Locator()")
    } 
    
  } else if ( file_type == 'mdiv_geo') {
    if ( http_con_success) {
      Census_URLs <- SelectingYearRanges %>%
        mutate( census_paths = if_else( decennial_end == 2009,
                                        paste0( www2_url, 
                                                'TIGER', decennial_end, '/'),
                                        paste0( www2_url, 
                                                'TIGER', decennial_end, '/',
                                                'METDIV/'))
        )
    } else if ( ftp2_con_success) {
      Census_URLs <- SelectingYearRanges %>%
        mutate( census_paths = if_else( decennial_end == 2009,
                                        paste0( ftp2_url, 
                                                'TIGER', decennial_end, '/'),
                                        paste0( ftp2_url, 
                                                'TIGER', decennial_end, '/',
                                                'METDIV/'))
        )
    } else if ( ftp_con_success) {
      Census_URLs <- SelectingYearRanges %>%
        mutate( census_paths = if_else( decennial_end == 2009,
                                        paste0( ftp_url, 
                                                'TIGER', decennial_end, '/'),
                                        paste0( ftp_url, 
                                                'TIGER', decennial_end, '/',
                                                'METDIV/'))
        )
    } else {
      stop( "Error in building base mdiv_geo URL in URL_Locator()")
    }
    
  } else if ( file_type == 'county_geo') {
    if ( http_con_success) {
      Census_URLs <- SelectingYearRanges %>%
        mutate( census_paths = if_else( decennial_end == 2009,
                                        paste0( www2_url, 
                                                'TIGER', decennial_end, '/'),
                                        paste0( www2_url, 
                                                'TIGER', decennial_end, '/',
                                                'COUNTY/'))
        )
    } else if ( ftp2_con_success) {
      Census_URLs <- SelectingYearRanges %>%
        mutate( census_paths = if_else( decennial_end == 2009,
                                        paste0( ftp2_url, 
                                                'TIGER', decennial_end, '/'),
                                        paste0( ftp2_url, 
                                                'TIGER', decennial_end, '/',
                                                'COUNTY/'))
        )
    } else if ( ftp_con_success) {
      Census_URLs <- SelectingYearRanges %>%
        mutate( census_paths = if_else( decennial_end == 2009,
                                        paste0( ftp_url, 
                                                'TIGER', decennial_end, '/'),
                                        paste0( ftp_url, 
                                                'TIGER', decennial_end, '/',
                                                'COUNTY/'))
        )
    } else {
      stop( "Error in building base county_geo URL in URL_Locator()")
    }
    
  } else if ( file_type == 'state_geo') {
    if ( http_con_success) {
      Census_URLs <- SelectingYearRanges %>%
        mutate( census_paths = if_else( decennial_end == 2009,
                                        paste0( www2_url, 
                                                'TIGER', decennial_end, '/'),
                                        paste0( www2_url, 
                                                'TIGER', decennial_end, '/',
                                                'STATE/'))
        )
    } else if ( ftp2_con_success) {
      Census_URLs <- SelectingYearRanges %>%
        mutate( census_paths = if_else( decennial_end == 2009,
                                        paste0( ftp2_url, 
                                                'TIGER', decennial_end, '/'),
                                        paste0( ftp2_url, 
                                                'TIGER', decennial_end, '/',
                                                'STATE/'))
        )
    } else if ( ftp_con_success) {
      Census_URLs <- SelectingYearRanges %>%
        mutate( census_paths = if_else( decennial_end == 2009,
                                        paste0( ftp_url, 
                                                'TIGER', decennial_end, '/'),
                                        paste0( ftp_url, 
                                                'TIGER', decennial_end, '/',
                                                'STATE/'))
        )
    } else {
      stop( "Error in building base state_geo URL in URL_Locator()")
    }
    
  } else {
    stop( paste0( "Error in URL_Locator(), `file_type= ", 
                  file_type,"`."))
  }
  
  
  
  for ( decennial_row in 1:nrow( Census_URLs)) {
    
    path <- Census_URLs$census_paths[ decennial_row]
    
    folder_files <- NA
    if ( http_con_success & str_starts( path, 'https:')) {  # if http: connection is working 
      # find files in www directory
      folder_files <- try({ R.utils::withTimeout( read_html( path),
                                                  timeout = http_timeout)
      }, silent = TRUE)
      
      if ( any(folder_files == "try-error")) {
        print( paste( path, 
                      "is operational but response wait time of",
                      http_timeout,
                      "exceeded."))
        http_con_success <- FALSE
        folders <- NA
        folders
      } else {  # http: connection was not successful, so obtain file paths using ftp
        
        folder_files <- folder_files %>%
          html_nodes("a") %>%
          html_attr("href")
        folder_files
      }
    } else {
      
      if ( str_starts( path, 'https:')) {  # ensuring path string is correctly formatted for ftp
        path <- str_replace( path, 'https', 'ftp')
        path <- str_replace( path, 'www2', 'ftp2')
      }
      folder_files <- getURL(path, dirlistonly = TRUE)
      folder_files <- unlist(strsplit(folder_files, "\\r*\\n"))
      
    }
    
    
    # Build index of relevant files based on 'file_type'
    if ( file_type == 'cbsa_popest' ) {
      index <- which( str_starts( folder_files, 'cbsa-est') & 
                        str_ends( folder_files, '.csv'))
      
      index_prc <- which( str_starts( folder_files, 'prc-cbsa-est') &  # include PR when available
                            str_ends( folder_files, '.csv'))
      
      index <- sort( unique( c( index, index_prc)))
      
    }
    if ( file_type == 'st_cnty_popest' ) {
      index <- which( str_starts( folder_files, 'co-est') & 
                        str_ends( folder_files, '.csv') &
                        str_detect( folder_files, 'popchg', negate = TRUE)) 
      # added last condition, str_detect(), to remove popchg files 
      # that US Census didn't clean from folder '/2000-2009/' when combining 
      # individual state files into '-alldata' file.
    }
    if ( file_type == 'cbsa_geo' ) {
      index <- which( str_starts( folder_files, 'tl_') & 
                        str_ends( folder_files, '_us_cbsa.zip'))
    }
    if ( file_type == 'mdiv_geo' ) {
      index <- which( str_starts( folder_files, 'tl_') & 
                        str_ends( folder_files, '_us_metdiv.zip'))
    }
    if ( file_type == 'county_geo' ) {
      index <- which( str_starts( folder_files, 'tl_') & 
                        str_ends( folder_files, '_us_county.zip'))
    }
    if ( file_type == 'state_geo' ) {
      index <- which( str_starts( folder_files, 'tl_') & 
                        str_ends( folder_files, '_us_state.zip'))
    }
    
    if ( decennial_row == 1) {
      census_files <- 
        data.frame( decennial_end = Census_URLs$decennial_end[ decennial_row],
                    filename = folder_files[ index])
    } else {
      census_files <- rbind( census_files, 
                             data.frame( decennial_end = Census_URLs$decennial_end[ decennial_row],
                                         filename = folder_files[ index])
      )
    }
  }  # End of for() loop to process directory tree
  
  # Test data processing above for census_files to check for missing URLs.  
  if ( any( is.na( census_files)) | any( is.null( census_files))) {
    stop( "Function Fault in URL_Locator().  NA or NULL census filenames detected.")
  }
  
  Census_URLs <- left_join( Census_URLs, 
                            census_files,
                            by = 'decennial_end') %>%
    mutate( URL = paste0( census_paths, filename)) %>%
    select( -census_paths, -filename)
  
  return( Census_URLs)
}  # End of Function URL_Locator()
  


Census_CbsaPop_minYear <- function( Export_path = FALSE ) {
  CY <- 2000  # Hardcoded to return CY-2000 and URL for 2000-2009 CBSA Pops 
  # but performs validation to test if the Census FTP server is available.
  cbsa_url <- URL_Locator( yr = CY, file_type = 'cbsa_popest')
  print( paste("Earliest Census Year for CBSAs is", CY))
  
  if ( !(Export_path) ) {
    return( CY)
  } else {
    return( cbsa_url)
  }
}  # End of Function Census_CbsaPop_minYear()



Census_CbsaPop_maxYear <- function( Export_path = FALSE ) {
  
  cbsa_url <- URL_Locator( file_type = 'cbsa_popest')
  
  if ( !(Export_path) ) {
    CY <- cbsa_url %>%
      distinct( census_rev_yr) %>%
      pull()
    return ( CY)
  } else {
    return ( cbsa_url)
  }
}  # End of Function Census_CbsaPop_maxYear()



Census_CbsaPop <- function( yr = NA, 
                            all_years = FALSE, 
                            incl_geo = FALSE ) {
  
  # Inputs for 'yr' and 'all_years' are Sanitized in URL_Locator()
  # Sanitizing 'incl_geo' input below.
  if ( !is.logical( incl_geo) | length( incl_geo ) > 1 ) {
    stop ( "option 'incl_geo=' must be LOGICAL and of length 1" )
  }
  
  cbsa_url_df <- URL_Locator( yr = yr, 
                              all_years = all_years, 
                              file_type = 'cbsa_popest')
  
  # obtain EPA Regions from AQS Code List page
  if ( RCurl::url.exists( 
    'https://aqs.epa.gov/aqsweb/documents/codetables/states_and_counties.csv')) {
    
    # If() URL is available, Obtain State to Region Lookup Table via the AQS Code List webpage
    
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
    
  } else {
    # when the AQS Code List page is offline, use this static copy built from tribble()
    print("AQS Code List tables appear to be offline. Using fallback static tribble() copy of State to EPA Region Lookup Table." )
    state_region <- .state_region
  }
  
  
  
  first_datafile <- TRUE
  for ( datafile in cbsa_url_df$URL ) {
    
    CBSA_tmp <- .helper_Server_Optimizer( FUN = .helper_download_PopEst_CBSA,
                                          datafile_URL = datafile,
                                          yr=yr,
                                          http_timeout = 60)
    
    CBSA_tmp <- CBSA_tmp %>%  # older Census Files sometimes are missing leading 0 on FIPs codes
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
              CBSA_NAME = str_split( NAME, " /", simplify = TRUE)[,1],  # resolves unknown trailing "/" in some state abbr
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
              COUNTY_NAME = str_split(NAME, " /", simplify = TRUE)[,1],   # resolves unknown trailing "/" in some state abbr
              COUNTY_NAME = str_split(COUNTY_NAME, ", ", simplify = TRUE)[,1],
              YEAR = as.numeric(YEAR)) %>%
      select( CBSA_CODE, FIPS, COUNTY_NAME, YEAR)
    
    if ( first_datafile ) {
      
      CBSA_Table <- CBSA_list %>%
        left_join( FIPS_list, by = c( "CBSA_CODE", "YEAR"))
      
      first_datafile <- FALSE
      
    } else {
      
      CBSA_Table <- rbind( CBSA_Table,
                           CBSA_list %>%
                             left_join( FIPS_list, 
                                        by = c( "CBSA_CODE", "YEAR")))
    }
  }
  
  CBSA_Table <- CBSA_Table %>%
    arrange( LSAD, CBSA_CODE, YEAR, FIPS)
  

  cbsa_names_by_decade <- CBSA_Table %>%               # CBSA Names can change slightly 
    filter( YEAR %in% cbsa_url_df$decennial_end) %>%   # from one decennial to the next. 
    distinct( CBSA_CODE, CBSA_NAME, YEAR)              # These two blocks and the for() 
                                             # loop below apply the most current 
  CBSA_Table <- CBSA_Table %>%               # CBSA Name to its corresponding 
    select( -CBSA_NAME)                      # CBSA Code.
  
  first_decade <- TRUE
  for ( decade_block in sort( cbsa_url_df$decennial_end, decreasing = TRUE)) {
    
    cbsa_names <- cbsa_names_by_decade %>%
      filter( YEAR == decade_block) %>%
      distinct( CBSA_CODE, CBSA_NAME)
    
    if ( first_decade) {
      CBSA_Table <- CBSA_Table %>%
        left_join( cbsa_names, by = 'CBSA_CODE')
      first_decade <- FALSE
    } else {
      CBSA_Table <- CBSA_Table %>%
        left_join( cbsa_names, by = 'CBSA_CODE') %>%
        mutate( CBSA_NAME = CBSA_NAME.x,
                CBSA_NAME = ifelse( is.na( CBSA_NAME),
                                    CBSA_NAME.y,
                                    CBSA_NAME)
        ) %>%
        select( -CBSA_NAME.x, -CBSA_NAME.y)
    }
  }
  CBSA_Table <- CBSA_Table %>%
    mutate( CBSA_STATES = str_split( CBSA_NAME, ", ", simplify = TRUE)[,2]) %>%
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
            cbsa_pop, year) %>%          # removing fips and counties so that
    distinct() %>%                       # table is a distinct list of CBSAs
    ungroup()
  
  
  if ( all_years ) {
    if ( !(any( is.na( yr)) | any( is.null( yr))) ) {
      print("all_years = TRUE.  yr= input will be ignored and all years returned.")
    } else {
      print("All years of population estimates returned.")
    }
    CBSA_Table <- CBSA_Table
  }
  if ( any( is.na( yr)) & !all_years ) {
    print( paste0("Only Census Population Estimates for CY-", 
                  unique( cbsa_url_df$census_rev_yr),
                  " returned."))
    CBSA_Table <- CBSA_Table %>%
      filter( year %in% unique( cbsa_url_df$census_rev_yr))
  }
  if ( all( !is.na( yr)) & !all_years ) {
    CBSA_Table <- CBSA_Table %>%
      filter( year %in% yr) 
  }
  
  if ( !incl_geo) {
    return( CBSA_Table)   # CBSA Pop. Est. Table without Geometry
  } else {
    tiger_url_df <- URL_Locator( file_type = "cbsa_geo",
                                 yr = yr, 
                                 all_years = all_years)
    
    for ( tiger_url_row in 1:nrow( tiger_url_df) ) {
      
      if ( tiger_url_row == 1) {
        first_datafile <- TRUE
      } else {
        first_datafile <- FALSE
      }
      
      tiger_url <- tiger_url_df$URL[ tiger_url_row]
      decennial_end <- tiger_url_df$decennial_end[ tiger_url_row]
      decennial_begin <- tiger_url_df$decennial_begin[ tiger_url_row]
      
      CBSA_geo_tmp <- .helper_Server_Optimizer( FUN = .helper_download_tiger,
                                                datafile_URL = tiger_url,
                                                yr = decennial_end,
                                                http_timeout = 60)
      
      colnames( CBSA_geo_tmp) <- tolower(colnames( CBSA_geo_tmp))
      
      CBSA_geo_tmp <- CBSA_geo_tmp %>%
        mutate( decennial = decennial_begin) %>%
        select( cbsa_code = cbsafp, geometry, decennial, geo_year)
      
      if ( first_datafile ) {
        
        CBSA_Table <- left_join( CBSA_Table, CBSA_geo_tmp, by='cbsa_code') %>%
          mutate( geometry = if_else( !(between( year, 
                                                 decennial, 
                                                 geo_year)),
                                      NA,
                                      geometry),
                  decennial = if_else( !(between( year, 
                                                  decennial, 
                                                  geo_year)),
                                       NA,
                                       decennial),
                  geo_year = if_else( !(between( year, 
                                                 decennial, 
                                                 geo_year)),
                                      NA,
                                      geo_year),
          )
      } else {
        CBSA_Table <- left_join( CBSA_Table, CBSA_geo_tmp, by='cbsa_code') %>%
          mutate( geometry = if_else( is.na( decennial.x) & 
                                        is.na( geo_year.x) &
                                        between( year, 
                                                 decennial.y, 
                                                 geo_year.y),
                                      geometry.y,
                                      geometry.x),
                  decennial = if_else( is.na( decennial.x) & 
                                         is.na( geo_year.x) &
                                         between( year, 
                                                  decennial.y, 
                                                  geo_year.y),
                                       decennial.y,
                                       decennial.x),
                  geo_year = if_else( is.na( decennial.x) & 
                                        is.na( geo_year.x) &
                                        between( year, 
                                                 decennial.y, 
                                                 geo_year.y),
                                      geo_year.y,
                                      geo_year.x)
          ) %>%
          select( -geometry.x, -geometry.y, 
                  -decennial.x, -decennial.y,
                  -geo_year.x, -geo_year.y)
      }
    } # end of for() loop that combines tiger geometry with Census Pop Est. 
    CBSA_Table <- sf::st_as_sf( CBSA_Table,    # convert to simple feature class for plotting in leaflet
                                sf_column_name = "geometry", 
                                remove = FALSE
    ) %>%
      sf::st_transform(4326)
    
    #st_transform( CBSA_Table, 4326)
    
    
    return( CBSA_Table)  # CBSA Pop. Est. Table with Geometry Included
  }
}  # End of Function Census_CbsaPop()



Census_CbsaPop_Fips <- function( yr = NA, 
                                 all_years = FALSE, 
                                 incl_geo = FALSE ) {
  
  # Inputs for 'yr' and 'all_years' are Sanitized in URL_Locator()
  # Sanitizing 'incl_geo' input below.
  if ( !is.logical( incl_geo) | length( incl_geo ) > 1 ) {
    stop ( "option 'incl_geo=' must be LOGICAL and of length 1" )
  }
  
  cbsa_url_df <- URL_Locator( yr = yr, 
                              all_years = all_years, 
                              file_type = 'cbsa_popest')
  
  # obtain EPA Regions from AQS Code List page
  if ( RCurl::url.exists( 
    'https://aqs.epa.gov/aqsweb/documents/codetables/states_and_counties.csv')) {
    
    # If() URL is available, Obtain State to Region Lookup Table via the AQS Code List webpage
    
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
    
  } else {
    # when the AQS Code List page is offline, use this static copy built from tribble()
    print("AQS Code List tables appear to be offline. Using fallback static tribble() copy of State to EPA Region Lookup Table." )
    state_region <- .state_region
  }
  

  first_datafile <- TRUE
  for ( datafile in cbsa_url_df$URL ) {

    CBSA_tmp <- .helper_Server_Optimizer( FUN = .helper_download_PopEst_CBSA,
                                          datafile_URL = datafile,
                                          yr=yr,
                                          http_timeout = 60)
    
    CBSA_tmp <- CBSA_tmp %>%  # older Census Files sometimes are missing leading 0 on FIPs codes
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
              CBSA_NAME = str_split( NAME, " /", simplify = TRUE)[,1],  # resolves unknown trailing "/" in some state abbr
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
              COUNTY_NAME = str_split(NAME, " /", simplify = TRUE)[,1],   # resolves unknown trailing "/" in some state abbr
              COUNTY_NAME = str_split(COUNTY_NAME, ", ", simplify = TRUE)[,1],
              YEAR = as.numeric(YEAR)) %>%
      select( CBSA_CODE, FIPS, COUNTY_NAME, YEAR)
    
    if ( first_datafile ) {
      
      CBSA_Table <- CBSA_list %>%
        left_join( FIPS_list, by = c( "CBSA_CODE", "YEAR"))
      
      first_datafile <- FALSE
      
    } else {
      
      CBSA_Table <- rbind( CBSA_Table,
                           CBSA_list %>%
                             left_join( FIPS_list, 
                                        by = c( "CBSA_CODE", "YEAR")))
    }
  }
  
  CBSA_Table <- CBSA_Table %>%
    arrange( LSAD, CBSA_CODE, YEAR, FIPS)
  

  cbsa_names_by_decade <- CBSA_Table %>%               # CBSA Names can change slightly 
    filter( YEAR %in% cbsa_url_df$decennial_end) %>%   # from one decennial to the next. 
    distinct( CBSA_CODE, CBSA_NAME, YEAR)              # These two blocks and the for() 
                                             # loop below apply the most current 
  CBSA_Table <- CBSA_Table %>%               # CBSA Name to its corresponding 
    select( -CBSA_NAME)                      # CBSA Code.
  
  first_decade <- TRUE
  for ( decade_block in sort( cbsa_url_df$decennial_end, decreasing = TRUE)) {
    
    cbsa_names <- cbsa_names_by_decade %>%
      filter( YEAR == decade_block) %>%
      distinct( CBSA_CODE, CBSA_NAME)
    
    if ( first_decade) {
      CBSA_Table <- CBSA_Table %>%
        left_join( cbsa_names, by = 'CBSA_CODE')
      first_decade <- FALSE
    } else {
      CBSA_Table <- CBSA_Table %>%
        left_join( cbsa_names, by = 'CBSA_CODE') %>%
        mutate( CBSA_NAME = CBSA_NAME.x,
                CBSA_NAME = ifelse( is.na( CBSA_NAME),
                                    CBSA_NAME.y,
                                    CBSA_NAME)
        ) %>%
        select( -CBSA_NAME.x, -CBSA_NAME.y)
    }
  }
  CBSA_Table <- CBSA_Table %>%
    mutate( CBSA_STATES = str_split( CBSA_NAME, ", ", simplify = TRUE)[,2]) %>%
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
            cbsa_pop, year, fips, county_name) %>%
    distinct() %>%
    ungroup()
    
  
  if ( all_years ) {
    if ( !(any( is.na( yr)) | any( is.null( yr))) ) {
      print("all_years = TRUE.  yr= input will be ignored and all years returned.")
    } else {
      print("All years of population estimates returned.")
    }
    CBSA_Table <- CBSA_Table
  }
  if ( any( is.na( yr)) & !all_years ) {
    print( paste0("Only Census Population Estimates for CY-", 
                  unique( cbsa_url_df$census_rev_yr),
                  " returned."))
    CBSA_Table <- CBSA_Table %>%
      filter( year %in% unique( cbsa_url_df$census_rev_yr))
  }
  if ( all( !is.na( yr)) & !all_years ) {
    CBSA_Table <- CBSA_Table %>%
      filter( year %in% yr) 
  }
  
  if ( !incl_geo) {
    return( CBSA_Table)   # CBSA Pop. Est. Table without Geometry
  } else {
    tiger_url_df <- URL_Locator( file_type = "cbsa_geo",
                                 yr = yr, 
                                 all_years = all_years)
    
    for ( tiger_url_row in 1:nrow( tiger_url_df) ) {
      
      if ( tiger_url_row == 1) {
        first_datafile <- TRUE
      } else {
        first_datafile <- FALSE
      }
      
      tiger_url <- tiger_url_df$URL[ tiger_url_row]
      decennial_end <- tiger_url_df$decennial_end[ tiger_url_row]
      decennial_begin <- tiger_url_df$decennial_begin[ tiger_url_row]
      
      CBSA_geo_tmp <- .helper_Server_Optimizer( FUN = .helper_download_tiger,
                                                datafile_URL = tiger_url,
                                                yr = decennial_end,
                                                http_timeout = 60)
      
      colnames( CBSA_geo_tmp) <- tolower(colnames( CBSA_geo_tmp))
      
      CBSA_geo_tmp <- CBSA_geo_tmp %>%
        mutate( decennial = decennial_begin) %>%
        select( cbsa_code = cbsafp, geometry, decennial, geo_year)
      
      if ( first_datafile ) {
        
        CBSA_Table <- left_join( CBSA_Table, CBSA_geo_tmp, by='cbsa_code') %>%
          mutate( geometry = if_else( !(between( year, 
                                                 decennial, 
                                                 geo_year)),
                                      NA,
                                      geometry),
                  decennial = if_else( !(between( year, 
                                                  decennial, 
                                                  geo_year)),
                                       NA,
                                       decennial),
                  geo_year = if_else( !(between( year, 
                                                   decennial, 
                                                   geo_year)),
                                        NA,
                                        geo_year),
          )
      } else {
        CBSA_Table <- left_join( CBSA_Table, CBSA_geo_tmp, by='cbsa_code') %>%
          mutate( geometry = if_else( is.na( decennial.x) & 
                                        is.na( geo_year.x) &
                                        between( year, 
                                                 decennial.y, 
                                                 geo_year.y),
                                      geometry.y,
                                      geometry.x),
                  decennial = if_else( is.na( decennial.x) & 
                                         is.na( geo_year.x) &
                                         between( year, 
                                                  decennial.y, 
                                                  geo_year.y),
                                       decennial.y,
                                       decennial.x),
                  geo_year = if_else( is.na( decennial.x) & 
                                          is.na( geo_year.x) &
                                          between( year, 
                                                   decennial.y, 
                                                   geo_year.y),
                                        geo_year.y,
                                        geo_year.x)
          ) %>%
          select( -geometry.x, -geometry.y, 
                  -decennial.x, -decennial.y,
                  -geo_year.x, -geo_year.y)
      }
    } # end of for() loop that combines tiger geometry with Census Pop Est. 
    CBSA_Table <- sf::st_as_sf( CBSA_Table,    # convert to simple feature class for plotting in leaflet
                                sf_column_name = "geometry", 
                                remove = FALSE
    ) %>%
      sf::st_transform(4326)
    return( CBSA_Table)  # CBSA Pop. Est. Table with Geometry Included
  }
}  # End of Function Census_CbsaPop_Fips()



Census_DivPop_Cbsa <- function( yr = NA,
                                all_years = FALSE,
                                incl_geo = FALSE ) {
    # Inputs for 'yr' and 'all_years' are Sanitized in URL_Locator()
    # Sanitizing 'incl_geo' input below.
    if ( !is.logical( incl_geo) | length( incl_geo ) > 1 ) {
      stop ( "option 'incl_geo=' must be LOGICAL and of length 1" )
    }
  
  cbsa_url_df <- URL_Locator( yr = yr, 
                                     all_years = all_years,
                                     file_type = 'cbsa_popest')
  
  # obtain EPA Regions from AQS Code List page
  if ( RCurl::url.exists( 
    'https://aqs.epa.gov/aqsweb/documents/codetables/states_and_counties.csv')) {
    
    # If() URL is available, Obtain State to Region Lookup Table via the AQS Code List webpage
    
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
    
  } else {
    # when the AQS Code List page is offline, use this static copy built from tribble()
    print("AQS Code List tables appear to be offline. Using fallback static tribble() copy of State to EPA Region Lookup Table." )
    state_region <- .state_region
  }
  
  
  first_datafile <- TRUE
  for ( datafile in cbsa_url_df$URL ) {
    
    CBSA_tmp <- .helper_Server_Optimizer( FUN = .helper_download_PopEst_CBSA,
                                          datafile_URL = datafile,
                                          yr=yr,
                                          http_timeout = 60)
    
    CBSA_tmp <- CBSA_tmp %>%  # older Census Files sometimes are missing leading 0 on FIPs codes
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
    
    
    ST_list <- CBSA_tmp %>%
      filter( !is.na( LSAD)) %>%
      filter( !is.na( STCOU)) %>%
      select( CBSA, STCOU, NAME, starts_with( "POPESTIMATE")) %>%
      pivot_longer( cols = starts_with( "POPESTIMATE"),
                    names_to = "YEAR",
                    names_prefix = "POPESTIMATE",
                    values_to = "COUNTY_POP") %>%
      mutate( CBSA_CODE = CBSA,
              STATE_CODE = str_sub( STCOU, 1, 2),
              YEAR = as.numeric( YEAR)) %>%
      select( CBSA_CODE, STATE_CODE, YEAR)
    
    
    Division_list <- CBSA_tmp %>%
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
    
 
    
    if ( first_datafile ) {
      
      Div_Table <- CBSA_list %>%
        left_join( Division_list, 
                   by = c( "CBSA_CODE", "YEAR")
        ) %>%
        left_join( ST_list, 
                   relationship = "many-to-many",
                   by = c( "CBSA_CODE", "YEAR")
        )
                   
      first_datafile <- FALSE
      
    } else {
      
      Div_Table <- rbind( Div_Table,
                           CBSA_list %>%
                             left_join( Division_list, 
                                        by = c( "CBSA_CODE", "YEAR")
                             ) %>%
                            left_join( ST_list, 
                                       relationship = "many-to-many",
                                       by = c( "CBSA_CODE", "YEAR")
                            )
      )
    }
  }
  
  Div_Table <- Div_Table %>%
    distinct() %>%  # removal of duplicate records from left_join() of FIPS_list
    arrange( LSAD, CBSA_CODE, YEAR, MDIV_CODE)
  

  cbsa_names_by_decade <- Div_Table %>%                # CBSA Names can change slightly 
    filter( YEAR %in% cbsa_url_df$decennial_end) %>%   # from one decennial to the next.
    distinct( CBSA_CODE, CBSA_NAME, YEAR)              # These two blocks and the 
                                                       # for() loop below apply 
  Div_Table <- Div_Table %>%                 # the most current CBSA Name to its 
    select( -CBSA_NAME)                      # corresponding CBSA Code.
  
  div_names_by_decade <- Div_Table %>%                  # These two blocks and the for() loop below applies the most current
    filter( YEAR %in% cbsa_url_df$decennial_end) %>%    # Division Name to its corresponding Division Code.
    distinct( MDIV_CODE, MDIV_NAME, YEAR)              
  
  Div_Table <- Div_Table %>% 
    select( -MDIV_NAME)
  
  
  first_decade <- TRUE
  for ( decade_block in sort( cbsa_url_df$decennial_end, decreasing = TRUE)) {
    
    cbsa_names <- cbsa_names_by_decade %>%
      filter( YEAR == decade_block) %>%
      distinct( CBSA_CODE, CBSA_NAME)
    
    div_names <- div_names_by_decade %>%
      filter( YEAR == decade_block) %>%
      distinct( MDIV_CODE, MDIV_NAME)
    
    if ( first_decade) {
      Div_Table <- Div_Table %>%
        left_join( cbsa_names, by = 'CBSA_CODE') %>%
        left_join( div_names, by = 'MDIV_CODE') 
      first_decade <- FALSE
    } else {
      Div_Table <- Div_Table %>%
        left_join( cbsa_names, by = 'CBSA_CODE') %>%
        mutate( CBSA_NAME = CBSA_NAME.x,
                CBSA_NAME = ifelse( is.na( CBSA_NAME),
                                    CBSA_NAME.y,
                                    CBSA_NAME)
        ) %>%
        left_join( div_names, by = 'MDIV_CODE') %>%
        mutate( MDIV_NAME = MDIV_NAME.x,
                MDIV_NAME = ifelse( is.na( MDIV_NAME),
                                    MDIV_NAME.y,
                                    MDIV_NAME)
        ) %>%
        select( -CBSA_NAME.x, -CBSA_NAME.y, -MDIV_NAME.x, -MDIV_NAME.y)
    }
  }
  
  Div_Table <- Div_Table %>%
    mutate( CBSA_STATES = str_split( CBSA_NAME, ", ", simplify = TRUE)[,2]) %>%
    select( CBSA_CODE, CBSA_NAME, CBSA_STATES, LSAD, 
            CBSA_POP, YEAR, MDIV_CODE, MDIV_NAME, MDIV_POP, 
            CBSA_STATES, STATE_CODE)
  
  
  colnames( Div_Table) <- tolower( colnames( Div_Table))
  
  
  # Joining in Region Codes:
  Div_Table <- Div_Table %>%
    filter( !(is.na( mdiv_code))) %>%
    left_join( state_region, by = 'state_code') %>%
    group_by(mdiv_code, year) %>%
    mutate( mdiv_states = paste( sort( unique( cbsa_states)),
                                  collapse = '-'),
            mdiv_regions = paste( sort( unique( region)),
                                  collapse = '-')
    ) %>%
    select( cbsa_code, cbsa_name, mdiv_code, mdiv_name, mdiv_states, 
            mdiv_pop, mdiv_regions, year) %>%
    distinct() %>%
    ungroup()
  
  
  if ( all_years ) {
    if ( !(any( is.na( yr)) | any( is.null( yr))) ) {
      print("all_years = TRUE.  yr= input will be ignored and all years returned.")
    } else {
      print("All years of population estimates returned.")
    }
    Div_Table <- Div_Table
  }
  if ( any( is.na( yr)) & !all_years ) {
    print( paste0("Only Census Population Estimates for CY-", 
                  unique( cbsa_url_df$census_rev_yr),
                  " returned."))
    Div_Table <- Div_Table %>%
      filter( year %in% unique( cbsa_url_df$census_rev_yr))
  }
  if ( all( !is.na( yr)) & !all_years ) {
    Div_Table <- Div_Table %>%
      filter( year %in% yr) 
  }
  
  
  if ( !incl_geo) {
    return( Div_Table)  # Metro Div. Pop. Est. Table without Geometry
  } else {
    tiger_url_df <- URL_Locator( file_type = "mdiv_geo",
                                 yr = yr, 
                                 all_years = all_years)
    
    for ( tiger_url_row in 1:nrow( tiger_url_df) ) {
      
      if ( tiger_url_row == 1) {
        first_datafile <- TRUE
      } else {
        first_datafile <- FALSE
      }
      
      tiger_url <- tiger_url_df$URL[ tiger_url_row]
      decennial_end <- tiger_url_df$decennial_end[ tiger_url_row]
      decennial_begin <- tiger_url_df$decennial_begin[ tiger_url_row]
      
      Mdiv_geo_tmp <- .helper_Server_Optimizer( FUN = .helper_download_tiger,
                                                datafile_URL = tiger_url,
                                                yr = decennial_end,
                                                http_timeout = 60)
      
      colnames( Mdiv_geo_tmp) <- tolower(colnames( Mdiv_geo_tmp))
      
      Mdiv_geo_tmp <- Mdiv_geo_tmp %>%
        mutate( decennial = decennial_begin) %>%
        select( mdiv_code = metdivfp, geometry, decennial, geo_year)
      
      if ( first_datafile ) {
        
        Div_Table <- left_join( Div_Table, Mdiv_geo_tmp, by='mdiv_code') %>%
          mutate( geometry = if_else( !(between( year, 
                                                 decennial, 
                                                 geo_year)),
                                      NA,
                                      geometry),
                  decennial = if_else( !(between( year, 
                                                  decennial, 
                                                  geo_year)),
                                       NA,
                                       decennial),
                  geo_year = if_else( !(between( year, 
                                                 decennial, 
                                                 geo_year)),
                                      NA,
                                      geo_year),
          )
      } else {
        Div_Table <- left_join( Div_Table, Mdiv_geo_tmp, by='mdiv_code') %>%
          mutate( geometry = if_else( is.na( decennial.x) & 
                                        is.na( geo_year.x) &
                                        between( year, 
                                                 decennial.y, 
                                                 geo_year.y),
                                      geometry.y,
                                      geometry.x),
                  decennial = if_else( is.na( decennial.x) & 
                                         is.na( geo_year.x) &
                                         between( year, 
                                                  decennial.y, 
                                                  geo_year.y),
                                       decennial.y,
                                       decennial.x),
                  geo_year = if_else( is.na( decennial.x) & 
                                        is.na( geo_year.x) &
                                        between( year, 
                                                 decennial.y, 
                                                 geo_year.y),
                                      geo_year.y,
                                      geo_year.x)
          ) %>%
          select( -geometry.x, -geometry.y, 
                  -decennial.x, -decennial.y,
                  -geo_year.x, -geo_year.y)
      }
    } # end of for() loop that combines tiger geometry with Census Pop Est. 
    Div_Table <- sf::st_as_sf( Div_Table,    # convert to simple feature class for plotting in leaflet
                               sf_column_name = "geometry", 
                               remove = FALSE
    ) %>%
      sf::st_transform(4326)
    return( Div_Table)  # Metro Div. Pop. Est. Table with Geometry Included
  }
}  # End of Function Census_DivPop_Cbsa()



Census_DivPop_Fips <- function( yr = NA, 
                                all_years = FALSE,
                                incl_geo = FALSE ) {
  # Inputs for 'yr' and 'all_years' are Sanitized in URL_Locator()
  # Sanitizing 'incl_geo' input below.
  if ( !is.logical( incl_geo) | length( incl_geo ) > 1 ) {
    stop ( "option 'incl_geo=' must be LOGICAL and of length 1" )
  }
  
  cbsa_url_df <- URL_Locator( yr = yr, 
                              all_years = all_years,
                              file_type = 'cbsa_popest')
  
  # obtain EPA Regions from AQS Code List page
  if ( RCurl::url.exists( 
    'https://aqs.epa.gov/aqsweb/documents/codetables/states_and_counties.csv')) {
    
    # If() URL is available, Obtain State to Region Lookup Table via the AQS Code List webpage
    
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
    
  } else {
    # when the AQS Code List page is offline, use this static copy built from tribble()
    print("AQS Code List tables appear to be offline. Using fallback static tribble() copy of State to EPA Region Lookup Table." )
    state_region <- .state_region
  }
  
  
  first_datafile <- TRUE
  for ( datafile in cbsa_url_df$URL ) {
    
    CBSA_tmp <- .helper_Server_Optimizer( FUN = .helper_download_PopEst_CBSA,
                                          datafile_URL = datafile,
                                          yr=yr,
                                          http_timeout = 60)

    CBSA_tmp <- CBSA_tmp %>%  # older Census Files sometimes are missing leading 0 on FIPs codes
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
    
    
    Division_list <- CBSA_tmp %>%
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
    
    
    if ( first_datafile ) {
      
      Div_Table <- CBSA_list %>%
        left_join( Division_list, by = c( "CBSA_CODE", "YEAR")) %>%
        left_join( FIPS_list, 
                   by = c("CBSA_CODE", "YEAR"),
                   relationship = "many-to-many")
      
      first_datafile <- FALSE
      
    } else {
      
      Div_Table <- rbind( Div_Table,
                          CBSA_list %>%
                            left_join( Division_list, 
                                       by = c( "CBSA_CODE", "YEAR")) %>%
                            left_join( FIPS_list, 
                                       by = c("CBSA_CODE", "YEAR"),
                                       relationship = "many-to-many")
      )
    }
  }
  
  Div_Table <- Div_Table %>%
    filter( !is.na( MDIV_CODE)) %>%
    select( CBSA_CODE, CBSA_NAME, MDIV_CODE, MDIV_NAME, 
            YEAR, MDIV_POP, FIPS, COUNTY_NAME) %>%
    distinct( CBSA_CODE, CBSA_NAME, MDIV_CODE, MDIV_NAME, YEAR, 
              MDIV_POP, FIPS, COUNTY_NAME) %>%
    arrange( MDIV_CODE, MDIV_NAME, YEAR, MDIV_POP, FIPS)
  

  mdiv_names_by_decade <- Div_Table %>%                # Division Names can change slightly 
    filter( YEAR %in% cbsa_url_df$decennial_end) %>%   # from one decennial to the next.
    distinct( MDIV_CODE, MDIV_NAME, YEAR)              # These two blocks and the for() 
                                             # loop below apply the most current 
  Div_Table <- Div_Table %>%                 # Division Name to its corresponding 
    select( -MDIV_NAME)                      # Division Code.
  
  
  first_decade <- TRUE
  for ( decade_block in sort( cbsa_url_df$decennial_end, decreasing = TRUE)) {
    
    div_names <- mdiv_names_by_decade %>%
      filter( YEAR == decade_block) %>%
      distinct( MDIV_CODE, MDIV_NAME)
    
    if ( first_decade) {
      Div_Table <- Div_Table %>%
        left_join( div_names, by = 'MDIV_CODE') 
      first_decade <- FALSE
    } else {
      Div_Table <- Div_Table %>%
        left_join( div_names, by = 'MDIV_CODE') %>%
        mutate( MDIV_NAME = MDIV_NAME.x,
                MDIV_NAME = ifelse( is.na( MDIV_NAME),
                                    MDIV_NAME.y,
                                    MDIV_NAME)
        ) %>%
        select( -MDIV_NAME.x, -MDIV_NAME.y)
    }
  }
  Div_Table <- Div_Table %>%
    mutate( MDIV_STATES = str_split( MDIV_NAME, ", ", simplify = TRUE)[,2]) %>%
    select( CBSA_CODE, CBSA_NAME, MDIV_CODE, MDIV_NAME, MDIV_STATES, MDIV_POP, 
            YEAR, FIPS, COUNTY_NAME)
  
  colnames( Div_Table) <- tolower( colnames( Div_Table))
  

  # Joining in Region Codes:
  Div_Table <- Div_Table %>%
    mutate( state_code = str_sub( fips, 1, 2)) %>%
    left_join( state_region, by = 'state_code') %>%
    group_by(mdiv_code, year) %>%
    mutate( mdiv_regions = paste( sort( unique( region)),
                                  collapse = '-')
    ) %>%
    select( cbsa_code, cbsa_name, mdiv_code, mdiv_name, mdiv_states, mdiv_pop, 
            year, fips, county_name) %>%
    ungroup()
  
  
  if ( !incl_geo) {
    return( Div_Table)  # Metro Div. Pop. Est. Table without Geometry
  } else {
    tiger_url_df <- URL_Locator( file_type = "mdiv_geo",
                                 yr = yr, 
                                 all_years = all_years)
    
    for ( tiger_url_row in 1:nrow( tiger_url_df) ) {
      
      if ( tiger_url_row == 1) {
        first_datafile <- TRUE
      } else {
        first_datafile <- FALSE
      }
      
      tiger_url <- tiger_url_df$URL[ tiger_url_row]
      decennial_end <- tiger_url_df$decennial_end[ tiger_url_row]
      decennial_begin <- tiger_url_df$decennial_begin[ tiger_url_row]
      
      Mdiv_geo_tmp <- .helper_Server_Optimizer( FUN = .helper_download_tiger,
                                                datafile_URL = tiger_url,
                                                yr = decennial_end,
                                                http_timeout = 60)
      
      colnames( Mdiv_geo_tmp) <- tolower(colnames( Mdiv_geo_tmp))
      
      Mdiv_geo_tmp <- Mdiv_geo_tmp %>%
        mutate( decennial = decennial_begin) %>%
        select( mdiv_code = metdivfp, geometry, decennial, geo_year)
      
      if ( first_datafile ) {
        
        Div_Table <- left_join( Div_Table, Mdiv_geo_tmp, by='mdiv_code') %>%
          mutate( geometry = if_else( !(between( year, 
                                                 decennial, 
                                                 geo_year)),
                                      NA,
                                      geometry),
                  decennial = if_else( !(between( year, 
                                                  decennial, 
                                                  geo_year)),
                                       NA,
                                       decennial),
                  geo_year = if_else( !(between( year, 
                                                 decennial, 
                                                 geo_year)),
                                      NA,
                                      geo_year),
          )
      } else {
        Div_Table <- left_join( Div_Table, Mdiv_geo_tmp, by='mdiv_code') %>%
          mutate( geometry = if_else( is.na( decennial.x) & 
                                        is.na( geo_year.x) &
                                        between( year, 
                                                 decennial.y, 
                                                 geo_year.y),
                                      geometry.y,
                                      geometry.x),
                  decennial = if_else( is.na( decennial.x) & 
                                         is.na( geo_year.x) &
                                         between( year, 
                                                  decennial.y, 
                                                  geo_year.y),
                                       decennial.y,
                                       decennial.x),
                  geo_year = if_else( is.na( decennial.x) & 
                                        is.na( geo_year.x) &
                                        between( year, 
                                                 decennial.y, 
                                                 geo_year.y),
                                      geo_year.y,
                                      geo_year.x)
          ) %>%
          select( -geometry.x, -geometry.y, 
                  -decennial.x, -decennial.y,
                  -geo_year.x, -geo_year.y)
      }
    } # end of for() loop that combines tiger geometry with Census Pop Est. 
    Div_Table <- sf::st_as_sf( Div_Table,    # convert to simple feature class for plotting in leaflet
                               sf_column_name = "geometry", 
                               remove = FALSE
    ) %>%
      sf::st_transform(4326)
    return( Div_Table)  # Metro Div. Pop. Est. Table with Geometry Included
  }
}  # End of Function Census_DivPop_Fips()
  
  

Census_CountyPop <- function( yr = NA, 
                              all_years = FALSE,
                              incl_geo = FALSE ) {
  # Inputs for 'yr' and 'all_years' are Sanitized in URL_Locator()
  # Sanitizing 'incl_geo' input below.
  if ( !is.logical( incl_geo) | length( incl_geo ) > 1 ) {
    stop ( "option 'incl_geo=' must be LOGICAL and of length 1" )
  }
  
  county_url_df <- URL_Locator( yr = yr, 
                                all_years = all_years,
                                file_type = 'st_cnty_popest')
  
  # obtain EPA Regions from AQS Code List page
  if ( RCurl::url.exists( 
    'https://aqs.epa.gov/aqsweb/documents/codetables/states_and_counties.csv')) {
    
    # If() URL is available, Obtain State to Region Lookup Table via the AQS Code List webpage
    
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
    
  } else {
    # when the AQS Code List page is offline, use this static copy built from tribble()
    print("AQS Code List tables appear to be offline. Using fallback static tribble() copy of State to EPA Region Lookup Table." )
    state_region <- .state_region
  }
  
  
  first_datafile <- TRUE
  for ( datafile in county_url_df$URL ) {
    
    Census_tmp <- .helper_Server_Optimizer( FUN = .helper_download_PopEst_COUNTY,
                                            datafile_URL = datafile,
                                            yr=yr,
                                            http_timeout = 300)
    
    Census_tmp <- Census_tmp %>%
      select( -SUMLEV, -REGION, -DIVISION)
    
    
    Census_tmp <- Census_tmp %>%
      filter( COUNTY != '000') %>%
      select( STATE, COUNTY, STNAME, CTYNAME, starts_with( "POPESTIMATE")) %>%
      pivot_longer( cols = starts_with("POPESTIMATE"),
                    names_to = "YEAR",
                    names_prefix = "POPESTIMATE",
                    values_to = "POPULATION") %>%
      mutate( FIPS = paste0( STATE, COUNTY),
              YEAR = as.numeric( YEAR)) %>%
      select( STATE, COUNTY, FIPS, STNAME, CTYNAME, YEAR, POPULATION)
    
    
    if ( first_datafile ) {
      County_Table <- Census_tmp
      first_datafile <- FALSE
    } else {
      County_Table <- rbind( County_Table, Census_tmp)
    }
  }
    

  County_Table <- County_Table %>%
    select( STATE_CODE = STATE, COUNTY_CODE = COUNTY, FIPS, 
            STATE_NAME = STNAME, COUNTY_NAME = CTYNAME,
            POPULATION, YEAR) %>%
    arrange( FIPS, YEAR)
  
  
  colnames( County_Table) <- tolower( colnames( County_Table))
  
  County_Table <- County_Table %>%
    left_join( state_region, by = 'state_code')
  
  
  if ( all_years ) {
    if ( !(any( is.na( yr)) | any( is.null( yr))) ) {
      print("all_years = TRUE.  yr= input will be ignored and all years returned.")
    } else {
      print("All years of population estimates returned.")
    }
    County_Table <- County_Table
  }
  if ( any( is.na( yr)) & !all_years ) {
    print( paste0("Only Census Population Estimates for CY-", 
                  unique( county_url_df$census_rev_yr),
                  " returned."))
    County_Table <- County_Table %>%
      filter( year %in% unique( county_url_df$census_rev_yr))
  }
  if ( all( !is.na( yr)) & !all_years ) {
    County_Table <- County_Table %>%
      filter( year %in% yr) 
  }
  
  
  if ( !incl_geo) {
    return( County_Table)   # County Pop. Est. Table without geometry
  } else {
    tiger_url_df <- URL_Locator( file_type = "county_geo",
                                 yr = yr, 
                                 all_years = all_years)
    
    for ( tiger_url_row in 1:nrow( tiger_url_df) ) {
      
      if ( tiger_url_row == 1) {
        first_datafile <- TRUE
      } else {
        first_datafile <- FALSE
      }
      
      tiger_url <- tiger_url_df$URL[ tiger_url_row]
      decennial_end <- tiger_url_df$decennial_end[ tiger_url_row]
      decennial_begin <- tiger_url_df$decennial_begin[ tiger_url_row]
      
      Cnty_geo_tmp <- .helper_Server_Optimizer( FUN = .helper_download_tiger,
                                                datafile_URL = tiger_url,
                                                yr = decennial_end,
                                                http_timeout = 300)
      
      colnames( Cnty_geo_tmp) <- tolower(colnames( Cnty_geo_tmp))
      
      Cnty_geo_tmp <- Cnty_geo_tmp %>%
        mutate( decennial = decennial_begin,
                fips = paste0( statefp, countyfp)
        ) %>%
        select( fips, geometry, decennial, geo_year)
      
      if ( first_datafile ) {
        
        County_Table <- left_join( County_Table, Cnty_geo_tmp, by='fips') %>%
          mutate( geometry = if_else( !(between( year, 
                                                 decennial, 
                                                 geo_year)),
                                      NA,
                                      geometry),
                  decennial = if_else( !(between( year, 
                                                  decennial, 
                                                  geo_year)),
                                       NA,
                                       decennial),
                  geo_year = if_else( !(between( year, 
                                                 decennial, 
                                                 geo_year)),
                                      NA,
                                      geo_year),
          )
      } else {
        County_Table <- left_join( County_Table, Cnty_geo_tmp, by='fips') %>%
          mutate( geometry = if_else( is.na( decennial.x) & 
                                        is.na( geo_year.x) &
                                        between( year, 
                                                 decennial.y, 
                                                 geo_year.y),
                                      geometry.y,
                                      geometry.x),
                  decennial = if_else( is.na( decennial.x) & 
                                         is.na( geo_year.x) &
                                         between( year, 
                                                  decennial.y, 
                                                  geo_year.y),
                                       decennial.y,
                                       decennial.x),
                  geo_year = if_else( is.na( decennial.x) & 
                                        is.na( geo_year.x) &
                                        between( year, 
                                                 decennial.y, 
                                                 geo_year.y),
                                      geo_year.y,
                                      geo_year.x)
          ) %>%
          select( -geometry.x, -geometry.y, 
                  -decennial.x, -decennial.y,
                  -geo_year.x, -geo_year.y)
      }
    } # end of for() loop that combines tiger geometry with Census Pop Est. 
    County_Table <- sf::st_as_sf( County_Table,    # convert to simple feature class for plotting in leaflet
                                  sf_column_name = "geometry", 
                                  remove = FALSE
    ) %>%
      sf::st_transform(4326)
    return( County_Table)  # County Pop. Est. Table with Geometry Included
  }
}  # End of Function Census_CountyPop()



Census_StatePop <- function( yr = NA, 
                             all_years = FALSE,
                             incl_geo = FALSE ) {
  # Inputs for 'yr' and 'all_years' are Sanitized in URL_Locator()
  # Sanitizing 'incl_geo' input below.
  if ( !is.logical( incl_geo) | length( incl_geo ) > 1 ) {
    stop ( "option 'incl_geo=' must be LOGICAL and of length 1" )
  }
  
  county_url_df <- URL_Locator( yr = yr, 
                                all_years = all_years,
                                file_type = 'st_cnty_popest')
  
  # obtain EPA Regions from AQS Code List page
  if ( RCurl::url.exists( 
    'https://aqs.epa.gov/aqsweb/documents/codetables/states_and_counties.csv')) {
    
    # If() URL is available, Obtain State to Region Lookup Table via the AQS Code List webpage
    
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
    
  } else {
    # when the AQS Code List page is offline, use this static copy built from tribble()
    print("AQS Code List tables appear to be offline. Using fallback static tribble() copy of State to EPA Region Lookup Table." )
    state_region <- .state_region
  }
  
  
  first_datafile <- TRUE
  for ( datafile in county_url_df$URL ) {
    
    Census_tmp <- .helper_Server_Optimizer( FUN = .helper_download_PopEst_COUNTY,
                                                  datafile_URL = datafile,
                                                  yr=yr,
                                                  http_timeout = 60)
    Census_tmp <- Census_tmp %>%
      select( -SUMLEV, -REGION, -DIVISION)
    
    
    Census_tmp <- Census_tmp %>%    
      filter( COUNTY == '000') %>%
      select( STATE, COUNTY, STNAME, CTYNAME, starts_with( "POPESTIMATE")) %>%
      pivot_longer( cols = starts_with("POPESTIMATE"),
                    names_to = "YEAR",
                    names_prefix = "POPESTIMATE",
                    values_to = "POPULATION") %>%
      mutate( FIPS = paste0( STATE, COUNTY),
              YEAR = as.numeric( YEAR)) %>%
      select( STATE, COUNTY, FIPS, STNAME, CTYNAME, YEAR, POPULATION)
    

    if ( first_datafile ) {
      State_Table <- Census_tmp
      first_datafile <- FALSE
    } else {
      State_Table <- rbind( State_Table, Census_tmp)
    }
  }
  
  
  State_Table <- State_Table %>%
    select( STATE_CODE = STATE, STATE_NAME = STNAME, POPULATION, YEAR) %>%
    arrange( STATE_CODE, YEAR)
  
  colnames( State_Table) <- tolower( colnames( State_Table))
  
  State_Table <- State_Table %>% 
    left_join( state_region, by = 'state_code')
  
  
  if ( all_years ) {
    if ( !(any( is.na( yr)) | any( is.null( yr))) ) {
      print("all_years = TRUE.  yr= input will be ignored and all years returned.")
    } else {
      print("All years of population estimates returned.")
    }
    State_Table <- State_Table
  }
  if ( any( is.na( yr)) & !all_years ) {
    print( paste0("Only Census Population Estimates for CY-", 
                  unique( county_url_df$census_rev_yr),
                  " returned."))
    State_Table <- State_Table %>%
      filter( year %in% unique( county_url_df$census_rev_yr))
  }
  if ( all( !is.na( yr)) & !all_years ) {
    State_Table <- State_Table %>%
      filter( year %in% yr) 
  }

  
  if ( !incl_geo) {
    return( State_Table)  # State Pop. Est. Table without geometry
  } else {
    tiger_url_df <- URL_Locator( file_type = "state_geo",
                                 yr = yr, 
                                 all_years = all_years)
    
    for ( tiger_url_row in 1:nrow( tiger_url_df) ) {
      
      if ( tiger_url_row == 1) {
        first_datafile <- TRUE
      } else {
        first_datafile <- FALSE
      }
      
      tiger_url <- tiger_url_df$URL[ tiger_url_row]
      decennial_end <- tiger_url_df$decennial_end[ tiger_url_row]
      decennial_begin <- tiger_url_df$decennial_begin[ tiger_url_row]
      
      ST_geo_tmp <- .helper_Server_Optimizer( FUN = .helper_download_tiger,
                                                datafile_URL = tiger_url,
                                                yr = decennial_end,
                                                http_timeout = 300)
      
      colnames( ST_geo_tmp) <- tolower(colnames( ST_geo_tmp))
      
      ST_geo_tmp <- ST_geo_tmp %>%
        mutate( decennial = decennial_begin) %>%
        select( state_code = statefp, geometry, decennial, geo_year)
      
      if ( first_datafile ) {
        
        State_Table <- left_join( State_Table, ST_geo_tmp, by='state_code') %>%
          mutate( geometry = if_else( !(between( year, 
                                                 decennial, 
                                                 geo_year)),
                                      NA,
                                      geometry),
                  decennial = if_else( !(between( year, 
                                                  decennial, 
                                                  geo_year)),
                                       NA,
                                       decennial),
                  geo_year = if_else( !(between( year, 
                                                 decennial, 
                                                 geo_year)),
                                      NA,
                                      geo_year),
          )
      } else {
        State_Table <- left_join( State_Table, ST_geo_tmp, by='state_code') %>%
          mutate( geometry = if_else( is.na( decennial.x) & 
                                        is.na( geo_year.x) &
                                        between( year, 
                                                 decennial.y, 
                                                 geo_year.y),
                                      geometry.y,
                                      geometry.x),
                  decennial = if_else( is.na( decennial.x) & 
                                         is.na( geo_year.x) &
                                         between( year, 
                                                  decennial.y, 
                                                  geo_year.y),
                                       decennial.y,
                                       decennial.x),
                  geo_year = if_else( is.na( decennial.x) & 
                                        is.na( geo_year.x) &
                                        between( year, 
                                                 decennial.y, 
                                                 geo_year.y),
                                      geo_year.y,
                                      geo_year.x)
          ) %>%
          select( -geometry.x, -geometry.y, 
                  -decennial.x, -decennial.y,
                  -geo_year.x, -geo_year.y)
      }
    } # end of for() loop that combines tiger geometry with Census Pop Est.
    State_Table <- sf::st_as_sf( State_Table,    # convert to simple feature class for plotting in leaflet
                                 sf_column_name = "geometry", 
                                 remove = FALSE
    ) %>%
      sf::st_transform(4326)
    return( State_Table)  # State Pop. Est. Table with Geometry Included
  }
}  # End of Function Census_StatePop()



# Fall-back State to Region Reference Table for when AQS Code List Page is offline
.state_region <- tibble::tribble(
  ~state_code, ~region,
  "01",    "04",
  "02",    "10",
  "04",    "09",
  "05",    "06",
  "06",    "09",
  "08",    "08",
  "09",    "01",
  "10",    "03",
  "11",    "03",
  "12",    "04",
  "13",    "04",
  "15",    "09",
  "16",    "10",
  "17",    "05",
  "18",    "05",
  "19",    "07",
  "20",    "07",
  "21",    "04",
  "22",    "06",
  "23",    "01",
  "24",    "03",
  "25",    "01",
  "26",    "05",
  "27",    "05",
  "28",    "04",
  "29",    "07",
  "30",    "08",
  "31",    "07",
  "32",    "09",
  "33",    "01",
  "34",    "02",
  "35",    "06",
  "36",    "02",
  "37",    "04",
  "38",    "08",
  "39",    "05",
  "40",    "06",
  "41",    "10",
  "42",    "03",
  "44",    "01",
  "45",    "04",
  "46",    "08",
  "47",    "04",
  "48",    "06",
  "49",    "08",
  "50",    "01",
  "51",    "03",
  "53",    "10",
  "54",    "03",
  "55",    "05",
  "56",    "08",
  "66",    "09",
  "72",    "02",
  "78",    "02",
  "80",    "25",
  "CC",    "25"
)


print("Census_*() functions loaded to the Global Environment.")   
print("Helper functions loaded as .helper_*() functions are not visible in Rstudio Environment Pane.")
print("`ls( all.names = TRUE)` displays all items in Global Environment.")

