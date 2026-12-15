library(shiny)
library(shinydashboard)
library(plotly)

ui <- dashboardPage(
  dashboardHeader(title = "Grades"),
  dashboardSidebar(
    sidebarMenu(
      id = "tabs",
      menuItem("Grades", tabName = "grades", icon = icon("chart-bar"), selected = TRUE),
      menuItem("Gender", tabName = "gender", icon = icon("chart-bar"), selected = TRUE),
      menuItem("Study Course", tabName = "study_course", icon = icon("chart-bar"), selected = TRUE)
      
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
         ),   
      tabItem("study_course",
        fluidRow(
            box(width = 12,
               radioButtons("course_unit", NULL,
                  choices = c("Number of students" = "count",
                    "Percentage" = "percent"),
                     inline = TRUE),
                  plotlyOutput("plot_students_by_course", height = "600px"))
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
  output$plot_students_by_course <- renderPlotly({
    req(input$education)
    pattern <- paste(tolower(input$education), collapse = "|")
    students_course |>
      filter(str_detect(tolower(Education), pattern)) |>
      plot_students_by_course(year = 2026, percent = input$course_unit == "percent")
  })
}

shinyApp(ui, server)