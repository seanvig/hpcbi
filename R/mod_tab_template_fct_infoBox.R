#' Populate Info boxes on subtabs
#'
#' @description Helper function that parses the hpclogs for metadata related to
#'   the major components of the backend (i.e. users, projects, LANs, etc). Used
#'   to populate the info boxes on each sub tab of the interface.
#'
#' @param tabname A character vector specifying the subject of an individual
#'   tab, and thus dictating what information to parse and pass along.
#' @param usercode Parameter to be passed to underlying getUserInfo function.
#'   
#' @return An HTML string
#'   
#' @examples 
#' data <- parseInfo(tabname = "User")
#' 
parseInfo <- function(tabname, usercode=NULL, projectcode=NULL, picode=NULL, lancode=NULL) {
  stopifnot(tabname %in% c("User", "Project", "Investigator", "LAN", "Department", "Queue"))
  
  if(tabname == "User" & !is.null(usercode)){
    userInfo <- getUserInfo(usercode)
    
    str1 <- paste0("<h4>User ID:</h4> ", userInfo$username)
    str2 <- paste0("<h4>User email:</h4> ",userInfo$user_email)
    str3 <- paste0("<h4>Department:</h4> ",userInfo$department)
    str4 <- paste0("<h4>Title:</h4> ",userInfo$job_title)
    str5 <- paste0("<h4>User code:</h4> ",userInfo$user_code)
    
    return(HTML(paste(str1, str2, str3, str4, str5, sep='<br/>')))
  }
  
  if(tabname == "Project" & !is.null(projectcode)){
    projectInfo <- getProjectLanInfo(projectcode=projectcode, nolan=TRUE)
    
    str1 <- paste0("<h4>Project Name:</h4> ",projectInfo$project_name)
    str2 <- paste0("<h4>Project Code:</h4> ",projectInfo$project_code)
    str3 <- paste0("<h4>Date project created:</h4> ",projectInfo$project_created_datetm)
    str4 <- paste0("<h4>Date project modified:</h4> ",projectInfo$project_updated_datetm)
    
    return(HTML(paste(str1, str2, str3, str4, sep='<br/>')))
  }
  
  if(tabname == "Investigator" & !is.null(picode)){
    userInfo <- getUserInfo(usercode=picode)
    
    str1 <- paste0("<h4>User ID:</h4> ", userInfo$username)
    str2 <- paste0("<h4>User email:</h4> ",userInfo$user_email)
    str3 <- paste0("<h4>Department:</h4> ",userInfo$department)
    str4 <- paste0("<h4>Title:</h4> ",userInfo$job_title)
    str5 <- paste0("<h4>User code:</h4> ",userInfo$user_code)
    
    return(HTML(paste(str1, str2, str3, str4, str5, sep='<br/>')))
  }
  
  return (HTML("No data"))
}