# helper functions() for Census CBSA Population API Service
require(tidyverse)

# function to test that duration code is allowed and properly formatted
valid_serializer <- function( reqOutput, res) {
  
  if (!(reqOutput %in% c( 'csv', 'rds', 'json'))) {
    res$status <- 400 # Bad Request. Apparent client error (e.g., malformed request)
    warning( paste0( "outputFormat= '", reqOutput, 
                     "' request is not a valid selection. ",
                     "outputFormat must be one of 'csv', 'rds', or 'json'."))
  }
  return( reqOutput %in% c( 'csv', 'rds', 'json'))
}


# # function() to test for valid date request
# valid_date <- function( requestDate, res) {
#   
#     requestDate <- as.character( requestDate)
#     
#     int_test <- suppressWarnings( 
#       !is.na(
#         as.integer(requestDate)
#       )
#     )
#     nchar_test <- ( suppressWarnings(
#       nchar(requestDate) == 8)
#     )
#     
#     date_test <- suppressWarnings(
#       is.Date( as_date( requestDate)) & !is.na( as_date( requestDate))
#     )
#     
#     if ( !( int_test & nchar_test & date_test)) {
#       res$status <- 400 # Bad Request. Apparent client error (e.g., malformed request)
#       warning(paste0("Requested date parameter '", requestDate, 
#                      "' is not in 'YYYYMMDD' format."))
#     }
#     return(int_test & nchar_test & date_test)
# }





































































