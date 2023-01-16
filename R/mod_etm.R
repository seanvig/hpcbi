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
               tabBox(
                 tabPanel(title = 'Grants charged per month', withSpinner(plotlyOutput(ns("grantsmonth"))),
                          color = 'blue', solidHeader=TRUE),
                 tabPanel(title = 'FTE per grant', withSpinner(plotlyOutput(ns('ftegrant'))),
                          status = 'success', solidHeader=TRUE),
                 tabPanel(title = "FTE per employee", withSpinner(plotlyOutput(ns("fteemployee"))),
                          color = 'green', solidHeader=TRUE),
                 width=NULL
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
      
      ## Get data for # grants charged per month -----
      grantsmonthdata <- reactive({
        grantsMonthly() %>%
          group_by(YM) %>%
          distinct(ACTIVITY) %>%
          summarize(grants = n())
        })
      

      output$grantsmonth <- renderPlotly({

        p <- ggplot(grantsmonthdata()) +
          geom_line(aes(x=YM, y=grants), color = "#00A9FF") +
          scale_x_date(date_labels = "%Y %b",
                       date_breaks = "3 months") +
          scale_y_continuous(breaks=scales::pretty_breaks())+
          theme(axis.text.x = element_text(angle = 45, hjust=1)) +
          xlab("") +
          ylab("Grants charged")

        ggplotly(p)
      })
      
      ## Get data for FTE recovered per month per employee------
      fteemployeedata <- reactive({
        grantsMonthly() %>%
          group_by(YM, EMPLOYEENAME) %>%
          summarize(meanFTE=sum(meanFTE))
      })
      
      output$fteemployee <- renderPlotly({
        
        p <- ggplot(fteemployeedata(), aes(x=YM, y=meanFTE, fill = EMPLOYEENAME)) +
          geom_bar(stat="identity") +
          scale_x_date(date_labels = "%Y %b",
                       date_breaks = "3 months") +
          scale_fill_brewer(palette = "Paired") +
          theme(axis.text.x = element_text(angle = 45, hjust=1)) +
          xlab("") +
          ylab("FTE recovered")
        
        ggplotly(p)
      })
      
      ## Get data for average FTE charged per grant-----
      ftegrantdata <- reactive({
        grantsMonthly() %>%
          filter(!EMPLOYEENAME %in% c("Carlson, Marc Richard John", "Taylor, Sean David", "Morton, Glenn Ronald")) %>%
          group_by(YM) %>%
          summarize(FTEpergrant = sum(meanFTE)/sum(grants))
        })
      
      output$ftegrant <- renderPlotly({
        
        p <- ggplot(ftegrantdata()) +
          geom_line(aes(x=YM, y=FTEpergrant), color = "#C77CFF")+
          scale_x_date(date_labels = "%Y %b",
                       date_breaks = "3 months") +
          scale_y_continuous(breaks=scales::pretty_breaks())+
          theme(axis.text.x = element_text(angle = 45, hjust=1)) +
          xlab("") +
          ylab("mean FTE charged")
      })
  
  
      
    })
}

## To be copied in the UI
# mod_etm_ui("etm_1")
    
## To be copied in the server
# mod_etm_server("etm_1")
