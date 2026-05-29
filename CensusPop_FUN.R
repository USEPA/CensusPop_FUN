# Census PopEst + TIGER Utilities (Public API + Helpers) ----
## Purpose: Locate Census URLs (FTP), download PopEst/TIGER products, and return tidy tables (optionally with geometry). ----
##     Version 3.1 ----
#
# Douglas Jager
# USEPA  OSAP  AQAD  AQAB
# jager.doug@epa.gov
# 919-541-4804

# Note:
# Census CBSA population estimates for Puerto Rico (PR) are only available for 
# the 2020 decennial. ( ftp://ftp2.census.gov/programs-surveys/popest/datasets/ )  



# Package bootstrap & library loading ----
# Helpers to ensure required packages are installed and attached.
.helper_check_and_install <- function( package_name) {  # Detect if Package is present and install it if it's not present
  if ( !requireNamespace (package_name, quietly = TRUE)) {
    message( paste0( "Package '", package_name, "' is not Installed."))
    message( "Installing Required Package.")
    install.packages( package_name, dependencies = TRUE)
  }
}

## Install required packages (if missing) ----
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

## Attach libraries ----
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
require('xml2')



# .helper_download_tiger() ----
# Download a TIGER/Line ZIP, unzip to temp dir, read shapefile into sf, tag with geo_year.
.helper_download_tiger <- function( tiger_url, yr) {
  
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
}  # End of .helper_download_tiger()


# .helper_download_PopEst_CBSA() ----
# Download & parse CBSA population estimates CSV (handles Puerto Rico variants; fixes encodings; numeric conversion).
.helper_download_PopEst_CBSA <- function( CBSA_url,
                                          yr=NA) { # year is unused variable input.
  # Two inputs needed to make .helper_Server_Optimizer() work for 
  # both Pop Est. and Tiger files.
  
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


# .helper_download_PopEst_COUNTY() ----
# Download & parse COUNTY population estimates CSV (drops base-year column; fixes encodings; numeric conversion).
.helper_download_PopEst_COUNTY <- function( County_url, yr=NA) {
  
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


# .helper_Server_Optimizer() ----
## Robust downloader: try https://www2 first, then ftp2, then ftp; includes timeout + parsing-fallback logic. ----
.helper_Server_Optimizer <- function( FUN,
                                      datafile_URL, 
                                      yr=NA,      # Year value is needed as pass through
                                      download_timeout = 300) {  #   URL normalization (choose www2 vs ftp/ftp2) ----
          # all other .helper_download_* inputs are padded with unused yr= input
                                               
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
  
  ##   Attempt 1: www2 (https) ----
  census_datafile <- try({  
    R.utils::withTimeout( FUN( http2_URL, yr),     # Note added year (yr=) for 
                          timeout = download_timeout)  # compatibility for both 
  }, silent = TRUE)                                # Pop Est and Tiger downloads.
  
  
  if ( any( class( census_datafile) %in% c( "sf", "data.frame"))) {
    if ( length( colnames( census_datafile)) == 1) { # TODO: may consider changing this if()'s condition to: `if( length( colnames( census_datafile)) == 1` )   all( colnames( census_datafile) == "<html>")
      # Rare Episodic parsing bug detected that is not caught with 
      # .helper_Server_Optimizer()'s try() function. For these cases, download  
      # again using default census server ftp://ftp2.
      message( "http2 parsing issue detected, trying ftp2 as fallback...")
      census_datafile <- try({
        R.utils::withTimeout( 
          .helper_download_PopEst_CBSA( CBSA_url = datafile_URL),
          timeout = download_timeout)
      }, silent = TRUE)
      if ( any ( class( census_datafile) == "try-error")) {  
        stop( "http2 and ftp2 download failed. Ceasing Download Attempts.")
      } else {
        message( "ftp2 fallback successful. Parsing issue resolved.")
        return( census_datafile) # census file from ftp2 server
      }
    }
    return( census_datafile) # census file from www2 server
  }
  
  
  ##   Attempt 2: ftp2 fallback (on failure or parsing anomalies) ----
  if ( class( census_datafile) == "try-error") {   
    message( "http2 download failed, trying ftp2 as fallback...")
    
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
                            timeout = download_timeout)
    }, silent = TRUE) 
    
    if ( any( class( census_datafile) %in% c( "sf", "data.frame"))) {
      return( census_datafile)  # census file from ftp2 server
    }
  }
  
  
  ##   Attempt 3: ftp fallback (last resort) ----
  if ( class( census_datafile) == "try-error") {  
    message( "http2 and ftp2 download failed, trying FTP as fallback...")
    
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
                            timeout = download_timeout)
    }, silent = TRUE)
    
    if ( any( class( census_datafile) %in% c( "sf", "data.frame"))) {
      return( census_datafile) # census file from ftp server
    }
  
    if ( class( census_datafile) == "try-error") {
      stop( "Unable to download from Census servers. Download aborted.")
    }
  }
}  # End of Function .helper_Server_Optimizer() 


# URL_Locator() ----
## Discover Census URL(s) for a requested year or year-range (PopEst or TIGER), using FTP directory discovery. ----
URL_Locator <- function( yr = NA,
                         all_years = FALSE,
                         file_type = c("cbsa", "county", "mdiv"),
                         data_type = c("pop", "geo"),
                         min_year = 2000,
                         path_discovery_timeout = 60,
                         url_only = TRUE,
                         quiet = FALSE) {
  
  # deps should be addressed during sourcing, provided here for redundancy
  if (!requireNamespace("RCurl", quietly = TRUE)) stop("Package 'RCurl' is required.")
  if (!requireNamespace("R.utils", quietly = TRUE)) stop("Package 'R.utils' is required.")
  if (!requireNamespace("lubridate", quietly = TRUE)) stop("Package 'lubridate' is required.")
  
  if ( min_year < 2000) {
    message( "arg `min_year` must be 2000 or greater. Defaulting min_year to 2000.")
    min_year <- 2000
  }
  
  file_type <- match.arg( file_type, 
                          c( "cbsa","county","mdiv"), 
                          several.ok = FALSE
  )
  data_type <- match.arg( data_type, 
                          c( "pop","geo"), 
                          several.ok = FALSE
  )
  
  ## ---- subpaths by product type ----
  if ( data_type == "pop") {
    subPath <- switch(
      file_type,
      cbsa   = "metro/totals/",
      county = "counties/totals/",
      mdiv   = "metro/totals/"
    )
  } else {
    subPath <- switch(
      file_type,
      cbsa   = "CBSA/",
      county = "COUNTY/",
      mdiv   = "METDIV/"
    )
  }
  
  ## ---- FTP base paths ----
  basePath <- switch(
    data_type,
    pop = "ftp://ftp2.census.gov/programs-surveys/popest/datasets/",
    geo = "ftp://ftp2.census.gov/geo/tiger/"
  )
  
  ## ---- input validation ----
  if (!is.logical(all_years) || length(all_years) != 1) {
    stop("all_years must be a single TRUE/FALSE.")
  }
  if (!all_years) {
    if (length(yr) == 0) yr <- NA
    if (!all(is.na(yr)) && (!is.numeric(yr) || any(yr != as.integer(yr)))) {
      stop("yr must be NA or integer year(s).")
    }
  }
  
  
  ## ---- helper: FTP directory listing ----
  #
  # Returns vector of names (files + folders). 
  # FTP listings usually do NOT include trailing "/".
  # Retries FTP listing when connection is flaky.
  
  #   FTP session cache ----
  #   Session cache (persists for the R session)
  if (!exists(".URL_LOCATOR_FTP_CACHE", envir = .GlobalEnv, inherits = FALSE)) {
    assign(".URL_LOCATOR_FTP_CACHE", new.env(parent = emptyenv()), envir = .GlobalEnv)
  }
  .ftp_cache <- get(".URL_LOCATOR_FTP_CACHE", envir = .GlobalEnv)
  
  
  ###   Helper: normalize directory URLs ----
  .normalize_dir_url <- function(u) if (grepl("/$", u)) u else paste0(u, "/")
  
  ###   Helper: parse FTP dir listing output ----
  .parse_listing <- function(out) {
    if (is.null(out) || !nzchar(out)) return(character(0))
    items <- unlist(strsplit(out, "\r*\n"))
    items <- items[nzchar(items)]
    setdiff(items, c(".", ".."))
  }
  
  ###   Helper: ftp_dir_listing() ----
  ###   Returns character vector of folder/file names; includes retries, EPSV toggling, and caching. ----
  ftp_dir_listing <- function(url,
                              retries = 6,
                              base_sleep = 0.25,
                              max_sleep = 2.0) {
    
    url <- .normalize_dir_url(url)
    
    # Cache hit?
    if (exists(url, envir = .ftp_cache, inherits = FALSE)) {
      return(get(url, envir = .ftp_cache, inherits = FALSE))
    }
    
    # Try EPSV on, then off (EPSV-off can help on some NAT/router paths)
    epsv_try <- c(TRUE, FALSE)
    last_items <- character(0)
    
    for (attempt in seq_len(retries)) {
      
      # jittered exponential backoff (attempt 1 = no sleep)
      if (attempt > 1) {
        Sys.sleep(runif(1, 0, min(max_sleep, base_sleep * 2^(attempt - 2))))
      }
      
      for (epsv in epsv_try) {
        
        # Fresh handle each try to avoid reusing a poisoned connection
        h <- RCurl::getCurlHandle(
          ftp.use.epsv   = epsv,
          ftp.use.eprt   = FALSE,     # FALSE sometimes helps with NAT
          fresh.connect  = TRUE,
          forbid.reuse   = TRUE,
          connecttimeout = 15L,
          timeout        = max(30L, as.integer(path_discovery_timeout)),
          nosignal       = TRUE,
          userpwd        = "anonymous:"
        )
        
        out <- try(
          R.utils::withTimeout(
            RCurl::getURL(url, dirlistonly = TRUE, curl = h),
            timeout = path_discovery_timeout,
            onTimeout = "error"
          ),
          silent = TRUE
        )
        
        if (!inherits(out, "try-error")) {
          items <- .parse_listing(out)
          if (length(items) > 0) {
            assign(url, items, envir = .ftp_cache)
            return(items)
          } else {
            # empty listing - treat like failure and retry
            last_items <- items
          }
        }
      }
    }
    
    # Cache negative result too (prevents repeated hammering if server/network is down)
    assign(url, last_items, envir = .ftp_cache)
    last_items
  }
  
  
  
  ###   Helper: http_dir_listing() ----
  ###   Parse HTTPS directory pages (www2.census.gov) into names. Caches results. ----
  http_dir_listing <- function(url,
                               retries = 3,
                               base_sleep = 0.25,
                               max_sleep = 2.0) {
    url <- .normalize_dir_url(url)
    
    # Cache hit?
    if (exists(url, envir = .ftp_cache, inherits = FALSE)) {
      return(get(url, envir = .ftp_cache, inherits = FALSE))
    }
    
    last_items <- character(0)
    for (attempt in seq_len(retries)) {
      if (attempt > 1) {
        Sys.sleep(runif(1, 0, min(max_sleep, base_sleep * 2^(attempt - 2))))
      }
      
      out <- try(
        R.utils::withTimeout({
          doc <- xml2::read_html(url)
          hrefs <- rvest::html_elements(doc, "a") |> rvest::html_attr("href")
          items <- hrefs[!is.na(hrefs)]
          # strip parent & trailing slash
          items <- items[items != "../"]
          items <- sub("/$", "", items)
          # remove query fragments if any
          items <- sub("\\?.*$", "", items)
          items
        }, timeout = path_discovery_timeout, onTimeout = "error"),
        silent = TRUE
      )
      
      if (!inherits(out, "try-error")) {
        items <- out
        if (length(items) > 0) {
          assign(url, items, envir = .ftp_cache)
          return(items)
        } else {
          last_items <- items
        }
      }
    }
    assign(url, last_items, envir = .ftp_cache)
    last_items
  }
  
  ###   Helper: dir_listing() ----
  ###   Unified directory listing: try FTP then HTTPS fallback. ----
  dir_listing <- function(url,
                          retries = 6,
                          base_sleep = 0.25,
                          max_sleep = 2.0) {
    url <- .normalize_dir_url(url)
    if (grepl("^ftp://", url)) {
      items <- ftp_dir_listing(url, retries = retries,
                               base_sleep = base_sleep,
                               max_sleep = max_sleep)
      if (length(items) == 0) {
        # Fallback to HTTPS mirror (www2)
        https_url <- sub("^ftp://ftp2", "https://www2", url)
        https_url <- sub("^ftp://ftp",  "https://www2", https_url)
        items <- http_dir_listing(https_url,
                                  retries = max(3, ceiling(retries/2)),
                                  base_sleep = base_sleep,
                                  max_sleep = max_sleep)
      }
      return(items)
    } else {
      return(http_dir_listing(url,
                              retries = retries,
                              base_sleep = base_sleep,
                              max_sleep = max_sleep))
    }
  }
  
  ###   Helper: dir_exists() ----
  dir_exists <- function(url) length(dir_listing(url)) > 0
  
  
  
  
  ###   Helper: ftp_dir_exists() ----
  ###   Directory existence check via listing length. ----
  ftp_dir_exists <- function(url) length(ftp_dir_listing(url)) > 0
  

  
  ###   Helper: pick_filename() ----
  ###   Choose expected filename(s) for a given year, product, and data_type (PopEst vs TIGER). ----
  pick_filename <- function( files, y) {
    if (!length(files)) return(NA_character_)
    
    if (file_type == "cbsa" && data_type == "pop") {

      final_release <- 
        grep( paste0("^cbsa-est", y, "-alldata\\.csv$|^prc-cbsa-est", y, "-alldata\\.csv$"),
              files, 
              value = TRUE
        )
        
      prelim_release <- 
        grep( paste0("^cbsa-est", y, "\\.csv$|^prc-cbsa-est", y, "\\.csv$"),
              files, 
              value = TRUE
        )

      releases <- c( final_release, prelim_release)
      if (length( releases)) return( releases)     # Note: if the Census places a cbsa-estYYYY-alldata.csv and cbsa-estYYYY.csv in the same vintage folder this logic is going to break.
    }
    
    if (file_type == "county" && data_type == "pop") {

      final_release <- grep(paste0("^co-est", y, "-alldata\\.csv$"), files, value = TRUE)
      if (length(final_release)) return(final_release[[1]])
      
      prelim_release <- grep(paste0("^co-est", y, "\\.csv$"), files, value = TRUE)
      if (length(prelim_release)) return(prelim_release[[1]])
    }
    
    if (data_type == "geo") {
      if (file_type == "cbsa") {
        # Prefer the US-wide CBSA zip
        f_us <- grep(paste0("^tl_", y, "_us_cbsa\\.zip$"), files, value = TRUE)
        if (length(f_us)) return(f_us[[1]])
        
        # Fallback: per-state CBSA zips (e.g., tl_YYYY_37_cbsa.zip)
        f_state <- grep(paste0("^tl_", y, "_[0-9]{2}_cbsa\\.zip$"), files, value = TRUE)
        if (length(f_state)) return(f_state)  # return vector (one per state)
      }
      
      if (file_type == "mdiv") {
        # Prefer the US-wide Metro Division zip
        f_us <- grep(paste0("^tl_", y, "_us_metdiv\\.zip$"), files, value = TRUE)
        if (length(f_us)) return(f_us[[1]])
        
        # Fallback: per-state Metro Division zips (e.g., tl_YYYY_37_metdiv.zip)
        f_state <- grep(paste0("^tl_", y, "_[0-9]{2}_metdiv\\.zip$"), files, value = TRUE)
        if (length(f_state)) return(f_state)  # return vector (one per state)
      }
      
      if (file_type == "county") {
        # Prefer the US-wide county zip
        f_us <- grep(paste0("^tl_", y, "_us_county\\.zip$"), files, value = TRUE)
        if (length(f_us)) return(f_us[[1]])
        
        # Fallback: per-state county zips (e.g., tl_YYYY_37_county.zip)
        f_state <- grep(paste0("^tl_", y, "_[0-9]{2}_county\\.zip$"), files, value = TRUE)
        if (length(f_state)) return(f_state)  # return vector (one per state)
      }
    }
    
    NA_character_
  }
  
  
  vintage_folders <- character(0)
  if (data_type == "pop") {
    vintage_folders <- dir_listing(basePath)
  }
  
  
  ##   Helper: resolve_one() ----
  ##   Resolve a single requested year to the closest available published vintage + concrete file URL. ----
  resolve_one <- function(req_y) {
    y <- req_y
    
    repeat {
      
      if (y < min_year) {
        if (!quiet) message("No published file found for requested_year=", req_y,
                            " down to min_year=", min_year)
        return(data.frame(
          requested_year = req_y,
          resolved_year  = NA_integer_,
          vintage_folder = NA_character_,
          dir_url        = NA_character_,
          filename       = NA_character_,
          url            = NA_character_,
          URL            = NA_character_,     # compatibility alias
          decennial_begin = NA_integer_,
          decennial_end   = NA_integer_,
          census_rev_yr   = NA_integer_,
          stringsAsFactors = FALSE
        ))
      }
      
      # Determine "vintage folder" and directory URL
      if (data_type == "pop") {
        # Find a folder like "2020-2024" that ends in "-YYYY"
        # FTP listing likely returns "2020-2024" (no slash).
        folders <- vintage_folders
        folders <- folders[grepl("^[0-9]{4}-[0-9]{4}$", folders)]
        if (!length(folders)) {
          stop("Could not read census vintage folders from FTP basePath: ", basePath)
        }
        
        pat <- paste0("^[0-9]{4}-", y, "$")
        hit <- grep(pat, folders, value = TRUE)
        if (!length(hit)) {
          if (!quiet) message("No vintage folder ending in `", y, "` found; decrementing...")
          y <- y - 1
          next
        }
        vintage_folder <- hit[[1]]
        dir_url <- paste0(basePath, vintage_folder, "/", subPath)
      
      } else {
        # TIGER folders are TIGERYYYY
        vintage_folder <- paste0("TIGER", y)
        dir_url <- paste0(basePath, vintage_folder, "/", subPath)
        
        if (!dir_exists(paste0(basePath, vintage_folder, "/"))) {
          if (!quiet) message("TIGER folder ", vintage_folder, " not present; decrementing...")
          y <- y - 1
          next
        }
      }
      
      # ---- Check directory exists and list files ----
      if (!dir_exists(dir_url)) {
        if (!quiet) message("Subdirectory not found (", dir_url, "); decrementing...")
        y <- y - 1
        next
      }
      
      files <- dir_listing(dir_url)
      # } else {
      #   # TIGER folders are TIGERYYYY
      #   vintage_folder <- paste0("TIGER", y)
      #   dir_url <- paste0(basePath, vintage_folder, "/", subPath)
      #   
      #   if (1) {  # if (!ftp_dir_exists(paste0(basePath, vintage_folder, "/"))) {
      #     if (!quiet) message("TIGER folder ", vintage_folder, " not present; decrementing...")
      #     y <- y - 1
      #     next
      #   }
      # }
      # 
      # # ---- Check directory exists and list files ----
      # if (!dir_exists(dir_url)) {
      #   if (!quiet) message("Subdirectory not found (", dir_url, "); decrementing...")
      #   y <- y - 1
      #   next
      # }
      # 
      # files <- dir_listing(dir_url)
      fns <- pick_filename(files, y)
      
      if ( all(is.na(fns))) {
        if (!quiet) message("No matching file in ", dir_url, " for year ", y, "; decrementing...")
        y <- y - 1
        next
      }
      
      if (!quiet && req_y != y) {
        message("Requested year ", req_y, " resolved to ", y, " (", file_type, ", ", data_type, ")")
      }
      
      # ---- decennial helpers ----
      dec_begin <- (y %/% 10) * 10
      dec_end   <- dec_begin + 9
      
      if ( dec_end > y) {   # redefining decennial end in the current decade
        dec_end <- y        # to be equal to the latest census revision year 
      }                     # (decennial is not complete at this point in the decade)
                                      
      u <- paste0(dir_url, fns)
      
      return(data.frame(
        requested_year = req_y,
        resolved_year  = y,
        vintage_folder = paste0(vintage_folder, ifelse(data_type == "pop", "/", "/")),
        dir_url        = dir_url,
        filename       = fns,
        url            = u,
        URL            = u,          # compatibility alias for downstream code expecting $URL
        decennial_begin = dec_begin,
        decennial_end   = dec_end,
        census_rev_yr   = y,
        stringsAsFactors = FALSE
      ))
    }
  }
  
  ## ---- year vector to resolve ----
  current_year <- lubridate::year(Sys.Date()) - 1 # current year - 1 year. 
                                                  # most recent census pop. est. is never the existing year.
  requested_years <- if (isTRUE(all_years)) {
    seq.int(min_year, current_year)
  } else if (all(is.na(yr))) {
    current_year
  } else {
    sort(unique(as.integer(yr)))
  }
  
  requested_years <- requested_years[!is.na(requested_years)]
  if (!length(requested_years)) stop("No valid years to resolve.")
  
  out <- do.call(rbind, lapply(requested_years, resolve_one))
  rownames(out) <- NULL
  
  #   Assemble output & return (url_only vs metadata frame) ----
  if (url_only) return(out$url)
  out
} # End of Function URL_Locator()



# Census_CbsaPop_minYear() ----
# Return earliest supported CBSA population estimate year (and optionally URL metadata for that vintage).
Census_CbsaPop_minYear <- function( year_only = TRUE ) {
  CY <- 2000  # Hardcoded to return CY-2000 and URL for 2000-2009 CBSA Pops 
  # but performs validation to test if the Census FTP server is available.
  cbsa_url <- URL_Locator( yr = CY+9, 
                           file_type = 'cbsa', 
                           data_type = 'pop',
                           url_only = FALSE,
                           path_discovery_timeout = 30)
  message( paste("Earliest Census Year for CBSAs is", CY))
  
  if ( year_only ) {
    return( CY)
  } else {
    return( cbsa_url)
  }
}  # End of Function Census_CbsaPop_minYear()



# Census_CbsaPop_maxYear() ----
# Return most recent supported CBSA population estimate year (and optionally URL metadata).
Census_CbsaPop_maxYear <- function( year_only = TRUE ) {
  
  cbsa_url <- URL_Locator( file_type = 'cbsa', 
                           data_type = 'pop', 
                           url_only = FALSE,
                           path_discovery_timeout = 30)
  
  if ( year_only) {
    return ( unique( cbsa_url$resolved_year))   # unique() needed for cases when 
  } else {         # both US CBSAs and PR CBSA are both present in census folder
    return ( cbsa_url)
  }
}  # End of Function Census_CbsaPop_maxYear()


# Census_CbsaPop() ----
## CBSA population estimates /w optional TIGER geometry; (No FIPS Crosswalk) ----
Census_CbsaPop <- function( yr = NA, 
                            all_years = FALSE, 
                            incl_geo = FALSE,
                            download_timeout = 60,
                            path_discovery_timeout = 30) {
  
  # Inputs for 'yr' and 'all_years' are Sanitized in URL_Locator()
  # Sanitizing 'incl_geo' input below.
  if ( !is.logical( incl_geo) | length( incl_geo ) > 1 ) {
    stop ( "option 'incl_geo=' must be LOGICAL and of length 1" )
  }
  
  cbsa_url_df <- URL_Locator( yr = yr, 
                              all_years = all_years, 
                              file_type = 'cbsa',
                              data_type = 'pop',
                              url_only = FALSE,
                              path_discovery_timeout = path_discovery_timeout)
  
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
    message("AQS Code List tables appear to be offline. Using fallback static tribble() copy of State to EPA Region Lookup Table." )
    state_region <- .state_region
  }
  
  
  
  first_datafile <- TRUE
  for ( datafile in cbsa_url_df$URL ) {
    
    CBSA_tmp <- .helper_Server_Optimizer( FUN = .helper_download_PopEst_CBSA,
                                         datafile_URL = datafile,
                                         yr=yr,
                                         download_timeout = download_timeout)
    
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
      message("all_years = TRUE.  yr= input will be ignored and all years returned.")
    } else {
      message("All years of population estimates returned.")
    }
    CBSA_Table <- CBSA_Table
  }
  if ( any( is.na( yr)) & !all_years ) {
    CBSA_Table <- CBSA_Table %>%
      filter( year %in% unique( cbsa_url_df$census_rev_yr))
  }
  if ( all( !is.na( yr)) & !all_years ) {
    CBSA_Table <- CBSA_Table %>%
      filter( year %in% yr) 
  }
  
  
  if ( !incl_geo) {
    message( paste0("Census Population Estimates for CY-", 
                    unique( cbsa_url_df$census_rev_yr),
                    " returned.  Geometry not included."))
    return( CBSA_Table)   # CBSA Pop. Est. Table without Geometry
  } else {  # ---- Optionally Include Tiger Geometry ----
    tiger_url_df <- URL_Locator( file_type = "cbsa",
                                 data_type = "geo",
                                 yr = yr, 
                                 all_years = all_years,
                                 url_only = FALSE,
                                 path_discovery_timeout = path_discovery_timeout)
    
    for ( tiger_url_row in 1:nrow( tiger_url_df) ) {
      
      first_datafile <- (tiger_url_row == 1)
      
      tiger_url <- tiger_url_df$URL[ tiger_url_row]
      decennial_end <- tiger_url_df$decennial_end[ tiger_url_row]
      decennial_begin <- tiger_url_df$decennial_begin[ tiger_url_row]
      
      CBSA_geo_tmp <- .helper_Server_Optimizer( FUN = .helper_download_tiger,
                                                datafile_URL = tiger_url,
                                                yr = decennial_end,
                                                download_timeout = download_timeout)
      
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
    message( paste0("Census Population Estimates for CY-", 
                    unique( cbsa_url_df$census_rev_yr),
                    " returned with geometry included."))

    return( CBSA_Table)  # CBSA Pop. Est. Table with Geometry Included
  }
}  # End of Function Census_CbsaPop()


# Census_CbsaPop_Fips() ----
## CBSA population estimates including FIPS Crosswalk /w optional TIGER geometry ----
Census_CbsaPop_Fips <- function( yr = NA, 
                                 all_years = FALSE, 
                                 incl_geo = FALSE,
                                 download_timeout = 300,
                                 path_discovery_timeout = 30) {
  
  # Inputs for 'yr' and 'all_years' are Sanitized in URL_Locator()
  # Sanitizing 'incl_geo' input below.
  if ( !is.logical( incl_geo) | length( incl_geo ) > 1 ) {
    stop ( "option 'incl_geo=' must be LOGICAL and of length 1" )
  }
  
  cbsa_url_df <- URL_Locator( yr = yr, 
                              all_years = all_years, 
                              file_type = 'cbsa',
                              data_type = 'pop',
                              url_only = FALSE,
                              path_discovery_timeout = path_discovery_timeout)
  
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
    message("AQS Code List tables appear to be offline. Using fallback static tribble() copy of State to EPA Region Lookup Table." )
    state_region <- .state_region
  }
  

  first_datafile <- TRUE
  for ( datafile in cbsa_url_df$URL ) {

    CBSA_tmp <- .helper_Server_Optimizer( FUN = .helper_download_PopEst_CBSA,
                                          datafile_URL = datafile,
                                          yr=yr,
                                          download_timeout = download_timeout)
    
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
      message("all_years = TRUE.  yr= input will be ignored and all years returned.")
    } else {
      message("All years of population estimates returned.")
    }
    CBSA_Table <- CBSA_Table
  }
  if ( any( is.na( yr)) & !all_years ) {
    CBSA_Table <- CBSA_Table %>%
      filter( year %in% unique( cbsa_url_df$census_rev_yr))
  }
  if ( all( !is.na( yr)) & !all_years ) {
    CBSA_Table <- CBSA_Table %>%
      filter( year %in% yr) 
  }
  
  if ( !incl_geo) {
    message( paste0("Census Population Estimates for CY-", 
                    unique( cbsa_url_df$census_rev_yr),
                    " returned. Geometry not included."))
    return( CBSA_Table)   # CBSA Pop. Est. Table without Geometry
  } else {  # ---- Optionally Include Tiger Geometry ----
    tiger_url_df <- URL_Locator( file_type = "cbsa",
                                 data_type = "geo",
                                 yr = yr, 
                                 all_years = all_years,
                                 url_only = FALSE,
                                 path_discovery_timeout = path_discovery_timeout)
                                 
    
    for ( tiger_url_row in 1:nrow( tiger_url_df) ) {
      
      first_datafile <- (tiger_url_row == 1)
      
      tiger_url <- tiger_url_df$URL[ tiger_url_row]
      decennial_end <- tiger_url_df$decennial_end[ tiger_url_row]
      decennial_begin <- tiger_url_df$decennial_begin[ tiger_url_row]
      
      CBSA_geo_tmp <- .helper_Server_Optimizer( FUN = .helper_download_tiger,
                                                datafile_URL = tiger_url,
                                                yr = decennial_end,
                                                download_timeout = download_timeout)
      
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
    message( paste0("Census Population Estimates for CY-", 
                    unique( cbsa_url_df$census_rev_yr),
                    " returned with geometry included."))
    return( CBSA_Table)  # CBSA Pop. Est. Table with Geometry Included
  }
}  # End of Function Census_CbsaPop_Fips()



# Census_DivPop_Cbsa() ----
## Metro Division pop estimates /w optional TIGER geometry; (No FIPS Crosswalk) ----
Census_DivPop_Cbsa <- function( yr = NA,
                                all_years = FALSE,
                                incl_geo = FALSE,
                                download_timeout = 300,
                                path_discovery_timeout = 30) {
    # Inputs for 'yr' and 'all_years' are Sanitized in URL_Locator()
    # Sanitizing 'incl_geo' input below.
    if ( !is.logical( incl_geo) | length( incl_geo ) > 1 ) {
      stop ( "option 'incl_geo=' must be LOGICAL and of length 1" )
    }
  
  cbsa_url_df <- URL_Locator( yr = yr, 
                              all_years = all_years,
                              file_type = 'cbsa',
                              data_type = 'pop',
                              url_only = FALSE,
                              path_discovery_timeout = path_discovery_timeout)
  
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
    message("AQS Code List tables appear to be offline. Using fallback static tribble() copy of State to EPA Region Lookup Table." )
    state_region <- .state_region
  }
  
  
  first_datafile <- TRUE
  for ( datafile in cbsa_url_df$URL ) {
    
    CBSA_tmp <- .helper_Server_Optimizer( FUN = .helper_download_PopEst_CBSA,
                                          datafile_URL = datafile,
                                          yr=yr,
                                          download_timeout = download_timeout)
    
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
      message("all_years = TRUE.  yr= input will be ignored and all years returned.")
    } else {
      message("All years of population estimates returned.")
    }
    Div_Table <- Div_Table
  }
  if ( any( is.na( yr)) & !all_years ) {
    Div_Table <- Div_Table %>%
      filter( year %in% unique( cbsa_url_df$census_rev_yr))
  }
  if ( all( !is.na( yr)) & !all_years ) {
    Div_Table <- Div_Table %>%
      filter( year %in% yr) 
  }
  
  
  if ( !incl_geo) {
    message( paste0("Census Population Estimates for CY-", 
                    unique( cbsa_url_df$census_rev_yr),
                    " returned. Geometry not included."))
    return( Div_Table)  # Metro Div. Pop. Est. Table without Geometry
  } else {   # ---- Optionally Include Tiger Geometry ----
    tiger_url_df <- URL_Locator( file_type = "mdiv",
                                 data_type = "geo",
                                 yr = yr, 
                                 all_years = all_years,
                                 url_only = FALSE,
                                 path_discovery_timeout = path_discovery_timeout)
    
    for ( tiger_url_row in 1:nrow( tiger_url_df) ) {
      
      first_datafile <- (tiger_url_row == 1)
    
      tiger_url <- tiger_url_df$URL[ tiger_url_row]
      decennial_end <- tiger_url_df$decennial_end[ tiger_url_row]
      decennial_begin <- tiger_url_df$decennial_begin[ tiger_url_row]
      
      Mdiv_geo_tmp <- .helper_Server_Optimizer( FUN = .helper_download_tiger,
                                                datafile_URL = tiger_url,
                                                yr = decennial_end,
                                                download_timeout = download_timeout)
      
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
    message( paste0("Census Population Estimates for CY-", 
                    unique( cbsa_url_df$census_rev_yr),
                    " returned with geometry included."))
    return( Div_Table)  # Metro Div. Pop. Est. Table with Geometry Included
  }
}  # End of Function Census_DivPop_Cbsa()



# Census_DivPop_Fips() ----
## Metro Division pop est including FIPS Crosswalk /w optional TIGER geometry ----
Census_DivPop_Fips <- function( yr = NA, 
                                all_years = FALSE,
                                incl_geo = FALSE,
                                download_timeout = 300,
                                path_discovery_timeout = 30) {
  # Inputs for 'yr' and 'all_years' are Sanitized in URL_Locator()
  # Sanitizing 'incl_geo' input below.
  if ( !is.logical( incl_geo) | length( incl_geo ) > 1 ) {
    stop ( "option 'incl_geo=' must be LOGICAL and of length 1" )
  }
  
  cbsa_url_df <- URL_Locator( yr = yr, 
                              all_years = all_years,
                              file_type = 'cbsa',
                              data_type = 'pop',
                              url_only = FALSE,
                              path_discovery_timeout = path_discovery_timeout)
  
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
    message("AQS Code List tables appear to be offline. Using fallback static tribble() copy of State to EPA Region Lookup Table." )
    state_region <- .state_region
  }
  
  
  first_datafile <- TRUE
  for ( datafile in cbsa_url_df$URL ) {
    
    CBSA_tmp <- .helper_Server_Optimizer( FUN = .helper_download_PopEst_CBSA,
                                          datafile_URL = datafile,
                                          yr=yr,
                                          download_timeout = download_timeout)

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
    message( paste0("Census Population Estimates for CY-", 
                    unique( cbsa_url_df$census_rev_yr),
                    " returned. Geometry not included."))
    return( Div_Table)  # Metro Div. Pop. Est. Table without Geometry
  } else {   # ---- Optionally Include Tiger Geometry ----
    tiger_url_df <- URL_Locator( file_type = "mdiv",
                                 data_type = "geo",
                                 yr = yr, 
                                 all_years = all_years,
                                 url_only = FALSE,
                                 path_discovery_timeout = path_discovery_timeout)
    
    for ( tiger_url_row in 1:nrow( tiger_url_df) ) {
      
      first_datafile <- (tiger_url_row == 1)
      
      tiger_url <- tiger_url_df$URL[ tiger_url_row]
      decennial_end <- tiger_url_df$decennial_end[ tiger_url_row]
      decennial_begin <- tiger_url_df$decennial_begin[ tiger_url_row]
      
      Mdiv_geo_tmp <- .helper_Server_Optimizer( FUN = .helper_download_tiger,
                                                datafile_URL = tiger_url,
                                                yr = decennial_end,
                                                download_timeout = download_timeout)
      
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
    message( paste0("Census Population Estimates for CY-", 
                    unique( cbsa_url_df$census_rev_yr),
                    " returned with geometry included."))
    return( Div_Table)  # Metro Div. Pop. Est. Table with Geometry Included
  }
}  # End of Function Census_DivPop_Fips()
  
  
# Census_CountyPop() ----
# County population estimates (optionally with county geometry)
Census_CountyPop <- function( yr = NA, 
                              all_years = FALSE,
                              incl_geo = FALSE,
                              download_timeout = 300,
                              path_discovery_timeout = 30) {
  # Inputs for 'yr' and 'all_years' are Sanitized in URL_Locator()
  # Sanitizing 'incl_geo' input below.
  if ( !is.logical( incl_geo) | length( incl_geo ) > 1 ) {
    stop ( "option 'incl_geo=' must be LOGICAL and of length 1" )
  }
  
  county_url_df <- URL_Locator( yr = yr, 
                                all_years = all_years,
                                file_type = 'county',
                                data_type = 'pop',
                                url_only = FALSE,
                                path_discovery_timeout = path_discovery_timeout)
  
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
    message("AQS Code List tables appear to be offline. Using fallback static tribble() copy of State to EPA Region Lookup Table." )
    state_region <- .state_region
  }
  
  
  first_datafile <- TRUE
  for ( datafile in county_url_df$URL ) {
    
    Census_tmp <- .helper_Server_Optimizer( FUN = .helper_download_PopEst_COUNTY,
                                            datafile_URL = datafile,
                                            yr=yr,
                                            download_timeout = download_timeout)
    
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
      message("all_years = TRUE.  yr= input will be ignored and all years returned.")
    } else {
      message("All years of population estimates returned.")
    }
    County_Table <- County_Table
  }
  if ( any( is.na( yr)) & !all_years ) {
    County_Table <- County_Table %>%
      filter( year %in% unique( county_url_df$census_rev_yr))
  }
  if ( all( !is.na( yr)) & !all_years ) {
    County_Table <- County_Table %>%
      filter( year %in% yr) 
  }
  
  
  if ( !incl_geo) {
    message( paste0("Census Population Estimates for CY-", 
                    unique( county_url_df$census_rev_yr),
                    " returned. Geometry not included."))
    return( County_Table)   # County Pop. Est. Table without geometry
  } else {   # ---- Optionally Include Tiger Geometry ----
    tiger_url_df <- URL_Locator( file_type = "county",
                                 data_type = "geo",
                                 yr = yr, 
                                 all_years = all_years,
                                 url_only = FALSE,
                                 path_discovery_timeout = path_discovery_timeout)
    
    for ( tiger_url_row in 1:nrow( tiger_url_df) ) {
      
      first_datafile <- (tiger_url_row == 1)
      
      tiger_url <- tiger_url_df$URL[ tiger_url_row]
      decennial_end <- tiger_url_df$decennial_end[ tiger_url_row]
      decennial_begin <- tiger_url_df$decennial_begin[ tiger_url_row]
      
      Cnty_geo_tmp <- .helper_Server_Optimizer( FUN = .helper_download_tiger,
                                                datafile_URL = tiger_url,
                                                yr = decennial_end,
                                                download_timeout = download_timeout)
      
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
    message( paste0("Census Population Estimates for CY-", 
                    unique( county_url_df$census_rev_yr),
                    " returned with geometry included."))
    return( County_Table)  # County Pop. Est. Table with Geometry Included
  }
}  # End of Function Census_CountyPop()



# Census_StatePop() ----
# State population estimates (optionally with state geometry)
Census_StatePop <- function( yr = NA, 
                             all_years = FALSE,
                             incl_geo = FALSE,
                             download_timeout = 300,
                             path_discovery_timeout = 30) {
  # Inputs for 'yr' and 'all_years' are Sanitized in URL_Locator()
  # Sanitizing 'incl_geo' input below.
  if ( !is.logical( incl_geo) | length( incl_geo ) > 1 ) {
    stop ( "option 'incl_geo=' must be LOGICAL and of length 1" )
  }
  
  county_url_df <- URL_Locator( yr = yr, 
                                all_years = all_years,
                                file_type = 'county',
                                data_type = 'pop',
                                url_only = FALSE,
                                path_discovery_timeout = path_discovery_timeout)
  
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
    message("AQS Code List tables appear to be offline. Using fallback static tribble() copy of State to EPA Region Lookup Table." )
    state_region <- .state_region
  }
  
  
  first_datafile <- TRUE
  for ( datafile in county_url_df$URL ) {
    
    Census_tmp <- .helper_Server_Optimizer( FUN = .helper_download_PopEst_COUNTY,
                                                  datafile_URL = datafile,
                                                  yr=yr,
                                                  download_timeout = download_timeout)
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
      message("all_years = TRUE.  yr= input will be ignored and all years returned.")
    } else {
      message("All years of population estimates returned.")
    }
    State_Table <- State_Table
  }
  if ( any( is.na( yr)) & !all_years ) {
    State_Table <- State_Table %>%
      filter( year %in% unique( county_url_df$census_rev_yr))
  }
  if ( all( !is.na( yr)) & !all_years ) {
    State_Table <- State_Table %>%
      filter( year %in% yr) 
  }

  if ( !incl_geo) {
    message( paste0("Census Population Estimates for CY-", 
                    unique( county_url_df$census_rev_yr),
                    " returned. Geometry not included."))
    return( State_Table)  # State Pop. Est. Table without geometry
  } else {   # ---- Optionally Include Tiger Geometry ----
    tiger_url_df <- URL_Locator( file_type = "county",
                                 data_type = "geo",
                                 yr = yr, 
                                 all_years = all_years,
                                 url_only = FALSE,
                                 path_discovery_timeout = path_discovery_timeout)
    
    for ( tiger_url_row in 1:nrow( tiger_url_df) ) {
      
      first_datafile <- (tiger_url_row == 1)
      
      tiger_url <- tiger_url_df$URL[ tiger_url_row]
      decennial_end <- tiger_url_df$decennial_end[ tiger_url_row]
      decennial_begin <- tiger_url_df$decennial_begin[ tiger_url_row]
      
      ST_geo_tmp <- .helper_Server_Optimizer( FUN = .helper_download_tiger,
                                             datafile_URL = tiger_url,
                                             yr = decennial_end,
                                             download_timeout = download_timeout)
      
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
    message( paste0("Census Population Estimates for CY-", 
                    unique( county_url_df$census_rev_yr),
                    " returned with geometry included."))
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


message("Census_*() functions loaded to the Global Environment.")   
message("Helper functions loaded as .helper_*().")
message("`ls( all.names = TRUE)` displays all items in Global Environment.")

