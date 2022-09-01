#' This is used by shiny server to launch the app
#' This should be placed in /gpfs/home/svc_rsc_hpc_log/ShinyApps/hpcbi/

dir <- system.file("application", package = "hpcbi")
setwd(dir)
shiny::shinyAppDir(".")
