#' etm UI Function
#'
#' @description Module function that contains logic and layout for the 
#'     etm tab
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd 
#'
#' @import dplyr
#' @importFrom shiny NS tagList 
#' @importFrom shinycssloaders withSpinner
#' @importFrom magrittr "%<>%" "%>%"
#' 

mod_etm_ui <- function(id, label="etm"){
  ns <- NS(id)
  fluidPage(
    fluidRow(
      column(width = 3,
             fluidRow(
               box(title = "Date selection",
                   solidHeader= TRUE, collapsible = FALSE,
                   background = 'light-blue',
                   dateInput(ns("startdate"), "Start date",
                             value='2019-06-01'),
                   width = 12
               )
             )
      ),
      
      column(width=9,
             fluidRow(
               box(title = 'Grants charged per month', 
                   status = 'primary',
                   solidHeader = TRUE, collapsible = FALSE,
                   width = 12,
                   # verbatimTextOutput(ns("text")),
                   # verbatimTextOutput(ns("date")),
                   # dataTableOutput(head(ns("table"))),
                   plotlyOutput(ns("grantsmonth"))
               )
               
             )
        
      )
    )
 
  )
}
    
#' etm Server Functions
#'
#' @noRd 
mod_etm_server <- function(id){
  moduleServer( 
    id, 
    function(input, output, session){
      ns <- session$ns
      
      etmdata <-loadETMData()
      
      grantsMonthly <- reactive({
        getGrantsMonth(start = input$startdate, df=etmdata)
      })
      

      # data <- reactive({
      #   if(is.null(grantsMonthly())) {
      #     validate("That didn't work")
      #   }
      # })
      
      
      
      data <- reactive({
        grantsMonthly() %>%
          group_by(YM) %>%
          distinct(ACTIVITY) %>%
          summarize(grants = n())
        })
      

      
      output$table <- renderDataTable({
        grantsMonthly()
      })
      
      # output$text <- renderText({class(input$startdate)})
      # output$date <- renderText({as.character(input$startdate)})
      
      output$grantsmonth <- renderPlotly({

        p <- ggplot(data()) +
          geom_line(aes(x=YM, y=grants), color = "blue") +
          scale_x_date(date_labels = "%Y %b",
                       date_breaks = "3 months") +
          scale_y_continuous(breaks=scales::pretty_breaks())+
          theme(axis.text.x = element_text(angle = 45, hjust=1)) +
          xlab("") +
          ylab("Grants charged")

        ggplotly(p)
        # return(p)
      })
      
    })
}

## To be copied in the UI
# mod_etm_ui("etm_1")
    
## To be copied in the server
# mod_etm_server("etm_1")
