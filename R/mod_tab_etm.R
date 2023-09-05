#' tab_etm UI Function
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

mod_tab_etm_ui <- function(id, label="etm"){
  ns <- NS(id)
  fluidPage(
    fluidRow(
      column(width = 3,
             fluidRow(
               box(title = "Date selection",
                   solidHeader= TRUE, collapsible = FALSE,
                   background = 'light-blue',
                   dateInput(ns("startdate"), "Start date",
                             value=core_date),
                   dateInput(ns("enddate"), "End date",
                             value=today()),
                   selectInput(ns("group"), "Group",
                               choices = c(Employee='EMPLOYEENAME', 
                                           Service='service_type', 
                                           Grant='DESCRIPTION',
                                           None = 'none'), 
                               selected = 'EMPLOYEENAME'),
                   
                   width = 12
               )
             )
      ),
      
      column(width=9,
             fluidRow(
               tabBox(
                 tabPanel(title = "FTE recovery", withSpinner(plotlyOutput(ns("fterecovery")))),
                 tabPanel(title = 'Grants charged per month', withSpinner(plotlyOutput(ns("grantsmonth")))),
                 tabPanel(title = 'FTE per grant', withSpinner(plotlyOutput(ns('ftegrant')))),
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
mod_tab_etm_server <- function(id){
  moduleServer( 
    id, 
    function(input, output, session){
      ns <- session$ns
      
      ## Load ETM and iLab data
      # etmdata <- loadETMData()
      
      grantsMonthly <- reactive({
        getGrantsMonth(start = input$startdate, end = input$enddate)
      })
      
      ## Get data for FTE recovered per month ------
      fterecoverydata <- reactive({
        if(is.null(input$group) | !input$group %in% colnames(grantsMonthly())){
          data <-  grantsMonthly() %>%
            group_by(YM) %>%
            summarize(meanFTE=sum(meanFTE))
          
          return(data)
        } else {
            data<- grantsMonthly() %>%
              group_by(YM, .data[[input$group]]) %>%
              summarize(meanFTE=sum(meanFTE))
        }
      })
      
      output$fterecovery <- renderPlotly({
        
        p <- ggplot(fterecoverydata())
        
        if(is.null(input$group) | !input$group %in% colnames(grantsMonthly())){
          p <- p + geom_bar(aes(x=YM, y=meanFTE), stat="identity")
        } else {
          p <- p + geom_bar(aes(x=YM, y=meanFTE, fill = .data[[input$group]]), stat="identity")
        }
        
        p <- p +
          scale_x_date(date_labels = "%Y %b",
                       date_breaks = "3 months") +
          theme(axis.text.x = element_text(angle = 45, hjust=1)) +
          xlab("") +
          ylab("FTE recovered")
        
        ggplotly(p)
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
      
      
      ## Get data for average FTE charged per grant-----
      ftegrantdata <- reactive({
        grantsMonthly() %>%
          filter(!EMPLOYEENAME %in% c("Carlson, Marc", "Taylor, Sean", "Morton, Glenn")) %>%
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

mod_tab_etm_app <- function() {
  ui <- dashboardPage(
    dashboardHeader(),
    dashboardSidebar(),
    dashboardBody(
      mod_tab_etm_ui('test')
    )
  )
  
  server <- function(input, output, session) {
    mod_tab_etm_server('test')
  }
  
  shinyApp(ui, server)
}

## To be copied in the UI
# mod_tab_etm_ui("etm_1")
    
## To be copied in the server
# mod_tab_etm_server("etm_1")
