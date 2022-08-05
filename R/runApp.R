#' @export
runExample <- function() {
  appDir <- system.file("application", package = "hpcbi")
  if (appDir == "") {
    stop("Could not find application. Try re-installing `hpcbi`.", call. = FALSE)
  }
  
  shiny::runApp(appDir, display.mode = "normal")
}