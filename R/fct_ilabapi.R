#' ilabapi 
#'
#' @description Values and functions for setting up connection to the iLab API
#'
#' @noRd


## Header
Auth = paste("Bearer", system("cat /depot/apps/.svc/.ilabtoken", intern=TRUE))

## Helper function retrieves current service requests and parses json blob
queryIlab <- function(url){
  resp <- httr::GET(url, httr::add_headers(Authorization=Auth))
  
  parsed <- jsonlite::fromJSON(httr::content(resp, "text"), simplifyVector = FALSE)
}

## Url
consulting_url <- httr::modify_url("https://api.ilabsolutions.com/v1/cores/5058/service_requests?q=Consulting&states=completed")
core_url <- httr::modify_url("https://api.ilabsolutions.com/v1/cores/5058/services")




