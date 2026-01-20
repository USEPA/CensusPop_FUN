library(tidyverse)
library(plumber)
library(leaflet)
library(htmlwidgets)
library(DBI)
library(ROracle)

options(timeout=3600) # sec

#* @apiTitle Nearest Ambient Quality Control Check 
#* @apiDescription Service for Selecting Nearest QC-check to specified Run-Day


#TODO: will need to comment-out source() for AQS_Credentials.R in 
#      "./R/nearest_qc_check_FUN.R" when Publishing
source("./R/nearest_qc_check_FUN.R")
source('./R/loadHelperFunctions.R')


# creating a user selection list of output formats.  see: plumber::registered_serializers()
serializers <- list(
  "csv" = serializer_csv(),
  "rds" = serializer_rds(),
  "json" = serializer_json(),
  "html" = serializer_htmlwidget()
)



#* Most Recent Quality Control Performed since Model Run-day
#* 
#* @tag 'Reference Lists for Query Parameter Inputs'
#* 
#* @param outputFormat one of "csv", "rds", "json", or "html"
#* @get /Daily_QC_data 
#* 
function( select_date, parameter_code, outputFormat = NA, res) {
  
  outputFormat <- if_else( is.na(outputFormat) | outputFormat == "",
                           "csv",
                           tolower(outputFormat))
  
  if ( valid_serializer(outputFormat, res)) {
    
    res$serializer <- serializers[[outputFormat]]
    
    # raw QC data export
    if ( outputFormat != 'html') {
      
      df <- nearest_QC_data( select_date, parameter_code)
      
      return( as.data.frame(df))
      
    } else { # Map export
      
      df <- nearest_QC_data( select_date, parameter_code) %>%
        filter( !is.na( percent_difference))
      
      pal <- colorNumeric(
        palette = c("blue", "salmon", "red"),
        domain = seq( 0, ceiling(max(abs(df$QC_diff_ppb))), 2)
      )
      
      # Example using select-able layers using leaflet-groups and addLayersControl()
      m <- leaflet() %>%
        addTiles() %>%
        setView( lng = mean( df$longitude), 
                 lat = mean( df$latitude), zoom = 4) %>%
        addCircleMarkers( data = df,
                          lng = ~longitude, 
                          lat = ~latitude,
                          # color = 'midnightblue',
                          color = ~pal( abs( QC_diff_ppb)),
                          radius = 6,
                          weight = 4,
                          opacity = 0.75,
                          label = ~paste(
                            "QC Diff: ", round( QC_diff_ppb, 2), "ppb"
                          ),
                          popup = ~paste0(
                            "<b>AQS Site-ID: ", paste( state_code,
                                                       county_code,
                                                       site_number,
                                                       sep = '-'), "</b> <br> <br>",
                            "Parameter Name: ", parameter_abbr, "<br>",
                            "Parameter & POC: ", paste(parameter_code,
                                                       poc,
                                                       sep = '-'), "<br>",
                            "Model_Run_Day: ", model_date, "<br>",
                            "Nearest QC: ", nearest_QC_date, "<br>",
                            "Days from QC: ", days_from_check, "<br>",
                            "QC Target Conc: ", target_level, "<br>",
                            "QC ppb diff: ", round( QC_diff_ppb, 2), "<br>",
                            "Measure Scale: ", ms_measurement_scale, "<br>"
                          ),
                          group = ~parameter_abbr # I don't think we need this 
                          # if not piping to addLayersControl()
        ) 

      return( m)
    }
    
  } else {
    res$status <- 400 # Bad Request. Apparent client error (e.g., malformed request)
    return( "Invalid output selected.  Output must be one of 'csv', 'rds', 'json', or 'html'")
  }
}


