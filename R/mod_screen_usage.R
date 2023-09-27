#' screen_usage UI Function
#'
#' @description Module function that contains logic and layout for the 
#' usage screen
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#' @param date The start date for processing HPC usage logs
#'
#' @noRd 
#'
#' @import dplyr
#' @importFrom shiny NS tagList 
#' @importFrom lubridate today "%m-%"
#' @importFrom magrittr "%<>%" "%>%"
#' @importFrom shinycssloaders withSpinner

mod_screen_usage_ui <- function(id, label = "Usage", date){
  # Namespace function
  ns <- NS(id)
  
  fluidPage(
    fluidRow(
      column(
        width = 3,
        fluidRow(   
          box(
            title = "Date selection", 
            solidHeader = TRUE, collapsible = TRUE,
            background = "light-blue",
            mod_sub_selector_inputDates(ns("selector"), min=date, start=today()%m-% months(12)),
            width = 12
          )
        ),
      ),
      
      column(
        width = 9,
        tabBox(
          width = NULL,
          ## Usage chart ------------
          tabPanel(
            title = 'Total Usage',
            fluidRow(
              column(
                width = 3,
                mod_sub_selector_inputGroups(ns("selector")),
              ),
              column(
                width = 3,
                mod_sub_selector_inputInterval(ns('selector')),
              ),
              column(
                width = 3,
                checkboxInput(ns("milestones"), 
                              label = paste('Show Milestones'), 
                              value = FALSE),
              )
            ),
            
            fluidRow(
              column(
                width=12,
                withSpinner(mod_plot_utilChart_output(ns("util"))),
                p(class = "text-muted",
                  "Tip: Hover over barchart to reveal labels. For milestone markers, hover over the top or bottom.",
                  style = "color:red"
                )
              )
            )
          ),
          
          ## Active Users
          tabPanel(
            title = 'Active Users', 
            numericInput(ns("threshold"), "Units Threshold", 
                         value=1000000,
                         step=500000,
                         width='25%'
            ),
            withSpinner(mod_plot_activeChart_ui(ns('activeuser'))),
          )
        )
      ),
      
      ## Top Chart selector
      fluidRow(
        column(
          width=8
        ),
        column(
          width = 4,
          mod_sub_selector_inputGroups(ns('topselector'), label="Top Chart", selected="PI"),
        )
      ),

      # Info cards -----------
      fluidRow(
        valueBoxOutput(ns("activeUsers"), width = 2),
        infoBoxOutput(ns("totalUsers"), width = 2),
        
        valueBoxOutput(ns("activeProjects"), width = 2),
        infoBoxOutput(ns("totalProjects"), width = 2),
        
        valueBoxOutput(ns("activeOther"), width = 2),
        infoBoxOutput(ns("totalOther"), width = 2),
      ),
      
      ## Top plots -----------
      fluidRow(
        box(
          title = "Top Users",
          background = topPlotColorPalette("User")$background,
          withSpinner(mod_plot_topChart_output(ns('users'))),
          width = 4
        ),
        box(
          title = "Top Projects",
          background = topPlotColorPalette("Project")$background,
          withSpinner(mod_plot_topChart_output(ns('projects'))),
          width = 4
        ),
        uiOutput(ns("otherTopchart")),
      )
    )
  )
}

  

#' usage Server Functions
#'
#' @noRd 
mod_screen_usage_server <- function(id, ...) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    ## Selector inputs ------------
    selector <- mod_sub_selector_server('selector', screenname = "Usage")
    topselector <- mod_sub_selector_server('topselector', screenname = "Usage")
    
    output$topgroup <- renderText({topselector$group})
    

    ## Total usage ---------------
    usage <- reactive({
      getUsage(start = selector$dates()[1],
               end = selector$dates()[2],
               interval = selector$interval(), 
               groups = selector$group())
    })
    
    markers <- reactive({
      filterMilestones(start = selector$dates()[1], end = selector$dates()[2])
    })
    
    ### plot overall usage
    mod_plot_utilChart_server('util', 
                              df = usage,
                              groups = selector$group,
                              markers = markers,
                              showMilestones = reactive(input$milestones)
    )

    ## Active users -------------------
    activeusers <- reactive({
      getActiveUsers(start = selector$dates()[1], end=selector$dates()[2], threshold=input$threshold)
    })
    
    ### plot active and power users
    mod_plot_activeChart_server('activeuser', df=activeusers, group=reactive('usertype'))
    
    ## Top Users ---------------
    ### Query to pull top users
    userUsage <- reactive({
      summarizeUsage(start = selector$dates()[1],
                     end = selector$dates()[2],
                     groups = "User")
    })
    
    mod_plot_topChart_server('users',
                             df=userUsage,
                             groups=reactive('User'),
                             line.color = reactive(topPlotColorPalette("User")$line.color), 
                             point.color = reactive(topPlotColorPalette("User")$point.color)
                             
    )
    
    ### Active users value box
    output$activeUsers <- renderValueBox({
      valueBox(
        subtitle = "Active Users",
        countRecords(userUsage()),
        icon=topPlotColorPalette("User")$icon,
        color=topPlotColorPalette("User")$background,
        width = NULL
      )
    })
    
    ### Total users value box
    output$totalUsers <- renderInfoBox({
      infoBox(
        getTotalUsers(),
        title = "Total Users",
        icon=topPlotColorPalette("User")$icon,
        color=topPlotColorPalette("User")$background, width =NULL
      )
    })
    

    ## Top Projects -----------------
    ### Query to pull top projects
    projUsage <- reactive({
      summarizeUsage(start = selector$dates()[1],
                     end = selector$dates()[2],
                     groups = "Project")
    })
    
    mod_plot_topChart_server('projects',
                             df=projUsage,
                             groups=reactive('Project'),
                             line.color = reactive(topPlotColorPalette("Project")$line.color), 
                             point.color = reactive(topPlotColorPalette("Project")$point.color)
    )
    
    ### Active projects value box
    output$activeProjects <- renderValueBox({
      valueBox(
        subtitle = "Active Projects",
        countRecords(projUsage()),
        icon=topPlotColorPalette("Project")$icon,
        color=topPlotColorPalette("Project")$background, width = NULL
      )
    })
    
    ### Total projects info box
    output$totalProjects <- renderInfoBox({
      infoBox(
        getTotalProjects(),
        title = "Total Projects",
        icon=topPlotColorPalette("Project")$icon,
        color=topPlotColorPalette("Project")$background, width=NULL
      )
    })

    ## Other top chart -----------
    ### Top plot color palatte
    colors <- reactive({topPlotColorPalette(topselector$group())})

    ### Query to pull top other
    otherUsage <- reactive({
      summarizeUsage(start = selector$dates()[1],
                     end = selector$dates()[2],
                     groups = topselector$group())
    })

    mod_plot_topChart_server('other',
                             df=otherUsage,
                             groups=topselector$group,
                             line.color = reactive(colors()$line.color), 
                             point.color = reactive(colors()$point.color)
    )


    ### Active other value box
    output$activeOther <- renderValueBox({
      valueBox(
        subtitle = paste0("Active ", topselector$group()),
        countRecords(otherUsage()),
        icon=colors()$icon,
        color=colors()$background,
        width = NULL
      )
    })

    ### Total other value box
    output$totalOther <- renderInfoBox({
      infoBox(
        title = paste0("Total ", topselector$group()),
        value = getTotals(topselector$group()),
        icon=colors()$icon,
        color=colors()$background,
        width=NULL
      )
    })

    ## Dynamic topchart box
    output$otherTopchart <- renderUI({
      box(
        title = paste0("Top ", topselector$group()),
        background = colors()$background,
        withSpinner(mod_plot_topChart_output(ns('other'))),
        width = 4
      )
    })
  })
}

mod_screen_usage_app <- function(date = service_date) {
  ui <- dashboardPage(
    dashboardHeader(),
    dashboardSidebar(),
    dashboardBody(
      mod_screen_usage_ui('test', date = date)
    )
  )
  
  server <- function(input, output, session) {
    mod_screen_usage_server('test')
  }
  
  shinyApp(ui, server)
}
    
## To be copied in the UI
# mod_screen_usage_ui("usage_1")
    
## To be copied in the server
# mod_screen_usage_server("usage_1")
