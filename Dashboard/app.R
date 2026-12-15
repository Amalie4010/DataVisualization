library(shiny)
library(shinydashboard)
library(plotly)

ui <- dashboardPage(
  dashboardHeader(title = "Grades"),
  dashboardSidebar(
    sidebarMenu(
      id = "tabs",
      menuItem("Grades", tabName = "grades", icon = icon("chart-bar"), selected = TRUE),
      menuItem("Gender", tabName = "gender", icon = icon("chart-bar"), selected = TRUE)
      
    ),
    checkboxGroupInput("education", "Choose education:",
                       choices = education_choices,
                       selected = education_choices),
    selectizeInput(
      "school", "Highlight school:",
      choices  = NULL,
      multiple = TRUE,
      options  = list(placeholder = "Type a school name...")
    )
  ),
  dashboardBody(
    tabItems(
      tabItem("grades",
        fluidRow(
          box(width = 6, plotlyOutput("plot_grades_by_school")),
          box(width = 6, plotlyOutput("plot_grades_by_education"))
        )
      ),
      tabItem("gender",
         fluidRow(
           box("hello")
         )   
      )
    )
  )
)

server <- function(input, output, session) {
  # The education selector
  selected_education <- debounce(reactive(input$education), 500)
  
  observeEvent(input$education, {
    ids <- grades_school |>
      filter(Education %in% input$education) |>
      pull(id) |>
      unique() |>
      sort()
    
    updateSelectizeInput(session, "school", choices = ids,
                         selected = intersect(input$school, ids),
                         server = TRUE)
  }, ignoreNULL = FALSE)
  
  # Grades over time
  output$plot_grades_by_school <- renderPlotly({
    req(input$education)
    plot_grades_by_school(grades_school, input$education, input$school)
  })
  
  output$plot_grades_by_education <- renderPlotly({
    req(input$education)
    plot_grades_by_education(grades_education, input$education)
  })
  
  # Study course
  
}

shinyApp(ui, server)