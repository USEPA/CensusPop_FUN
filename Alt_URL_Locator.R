# ALT URL_Locator()   {in development}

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
  ###################
  ####
  #### TODO: Remove this block of function input arguments after developing !!!!!!!!!!!!!!!!!!!!!
  # yr = c(2015, 2023)
  # all_years = FALSE
  # http_timeout = 60
  # 
  # file_type = 'cbsa_popest'
  # 
  # file_type = 'st_cnty_popest'
  # file_type = 'cbsa_geo'
  # file_type = 'mdiv_geo'
  # file_type = 'county_geo'
  # file_type = 'state_geo'
  ####
  ###################
  
  
  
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
    www2_url <- 'https://www2.census.gov/programs-surveys/popest/datasets/'  # TODO: make malformed URL for testing fall back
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
        } else { # TODO: else() for file_type routine needed here for the Tiger file detection as well
          index <- which( str_starts( folders,             # TODO: change these conditions for tiger files
                                      "TIGER2|TIGER3", 
                                      negate = FALSE)
          )
        }
        folders <- folders[ index]
        folders
      }           # END of `http_con_success` condition for building base URL using 'www2_url'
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
      print("`all_years= TRUE`.  
            `yr=` input will be ignored and URLs for all years from 2000 to present processed.")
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
  
  
  