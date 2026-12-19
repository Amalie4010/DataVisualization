library(shiny)
library(shinydashboard)
library(plotly)
library(shinyWidgets)
library(dplyr)

ui <- dashboardPage(
  dashboardHeader(title = "What High school?"),
  dashboardSidebar(
    tags$head(
      tags$link(rel = "stylesheet", type = "text/css", href = "custom.css")
    ),
    sidebarMenu(
      id = "tabs",
      menuItem("1. Grades & drive", icon = icon("graduation-cap"),
               menuSubItem("Grades",              tabName = "grades"),
               menuSubItem("Attendance & grades", tabName = "absence_grades"),
               menuSubItem("Dropout",             tabName = "dropout"),
               menuSubItem("Completion",          tabName = "completion")
      ),
      
      menuItem("2. Classmates", icon = icon("users"),
               menuSubItem("Gender split",       tabName = "gender"),
               menuSubItem("Course popularity",  tabName = "study_course")
      ),
      
      menuItem("3. Wellbeing", icon = icon("face-smile"),
               menuSubItem("Wellbeing by school",   tabName = "wellbeing"),
               menuSubItem("Wellbeing vs absence",  tabName = "Animation")
      )
    ),
    downloadButton("download_report", "Download PDF report", class = "btn-block"),
    selectizeInput(
      "school", "Highlight school:",
      choices  = NULL,
      multiple = TRUE,
      options  = list(placeholder = "Type a school name...")
    ),
    selectizeInput(
      "study_courses", "Choose study course:",
      choices  = NULL,
      multiple = TRUE,
      options  = list(placeholder = "Type a study course...")
    ),
    checkboxGroupInput("education", "Choose education:",
                       choices = education_choices,
                       selected = education_choices),
    checkboxGroupInput("region", "Choose region:",
                       choices  = region_choices,
                       selected = region_choices)
  ),
  dashboardBody(
    tabItems(
      tabItem("grades",
              fluidRow(
                box(width = 12, plotlyOutput("plot_grades_by_school"))
              ),
              fluidRow(
                box(width = 8, plotlyOutput("plot_grades_combined")),
                box(width = 4, plotlyOutput("plot_grades_by_education"))
              )
      ),
      tabItem("gender",
              fluidRow(
                box(width = 12,
                    column(width = 12,
                           sliderTextInput(
                             inputId  = "gender_year",
                             label    = "School year:",
                             choices  = sort(unique(gender_education$Year)),
                             selected = max(gender_education$Year),
                             animate  = animationOptions(interval = 1000, loop = FALSE),
                             width    = "100%",
                             grid     = TRUE
                           ))
                )
              ),
              fluidRow(
                box(width = 6, plotlyOutput("plot_gender_by_education")),
                box(width = 6, plotlyOutput("plot_gender_development"))
              )
      ),
      tabItem("study_course",
              fluidRow(
                box(width = 12,
                    radioButtons("course_unit", NULL,
                                 choices = c("Number of students" = "count",
                                             "Percentage" = "percent"),
                                 inline = TRUE),
                    plotlyOutput("plot_students_by_course"))
              )
      ),
      tabItem("dropout",
              fluidRow(
                box(width = 12,
                    column(width = 12,
                           sliderTextInput(
                             inputId  = "school_year",
                             label    = "School year:",
                             choices  = dropout_years,
                             selected = tail(dropout_years, 1),
                             animate  = animationOptions(interval = 1000, loop = FALSE),
                             width    = "100%",
                             grid     = TRUE
                           ))
                )
              ),
              
              fluidRow(
                
                box(
                  width = 6,
                  plotlyOutput("plot_dropout_development"),
                  column(width = 12,
                         radioButtons("dropout_unit", NULL,
                                      choices = c("Number of dropouts" = "count", "Percentage of students" = "percent"), 
                                      inline = TRUE
                         )
                  )
                ),
                box(width = 6, plotlyOutput("plot_dropout_heatmap")),
                box(width = 4, img(src = "Nautolus.png", width = "100%"))
              )
              
      ),
      tabItem("Animation",
              fluidRow(
                box(width = 12, plotlyOutput("plot_wellbeing_absence", height = "100%"))
              )
      ),
      tabItem("wellbeing",
              fluidRow(
                column(width = 12,
                       selectInput("wellbeing_year", "Year:",
                                   choices  = wellbeing_years,
                                   selected = tail(wellbeing_years, 1),
                                   width = "200px")
                )
              ),
              fluidRow(
                box(width = 12, plotlyOutput("plot_wellbeing_by_school", height = "600px"))
              ),
              fluidRow(
                box(width = 12, title = "About this graph",
                    tags$p("This graph was made with the help of AI. We used Claude (Opus 5.5) by Anthropic, through claude.ai,
            and gave it the well-being dataset together with the code for one of our other graphs."),
                    tags$p(tags$b("Prompts we used:")),
                    tags$ol(
                      tags$li("\"I have provided you a dataset. You have to choose the graph that represents it the best.
               The following is an example of how the currently implemented graphs have been created.\""),
                      tags$li("\"Are you happy with the graph?\""),
                      tags$li("\"You have to know: The graph is meant to help young people choose a gymnasium.
               Does this change your opinion?\"")
                    ),
                    tags$p("The other prompts only dealt with implementation, such as translating the labels to English and fixing errors."),
                    tags$p(tags$b("Question it answers: "),
                           "Is there a difference in the well-being of students that would make me choose one gymnasium over another?")
                )
              )
      ),
      tabItem(
        tabName = "absence_grades",
        fluidRow(
          box(
            width = 12,
            plotlyOutput("plot_absence_grades", height = "460px")
          )
        ),
        fluidRow(
          box(width = 6, plotlyOutput("plot_absence_grades_2022", height = "300px")),
          box(width = 6, plotlyOutput("plot_absence_grades_2023", height = "300px"))
        ),
        fluidRow(
          box(width = 6, plotlyOutput("plot_absence_grades_2024", height = "300px")),
          box(width = 6, plotlyOutput("plot_absence_grades_2025", height = "300px"))
        )
      ),
      tabItem(
        tabName = "completion",
        fluidRow(
          box(
            width = 12,
            plotlyOutput("plot_completion", height = "650px")
          )
        )
      )
    )
  )
)


server <- function(input, output, session) {
  # The region selector
  selected_region <- debounce(reactive(input$region), 500)
  
  observeEvent(input$region, {
    ids <- school_regions |>
      filter(Region %in% input$region) |>
      pull(id) |>
      unique() |>
      sort()
    
    updateSelectizeInput(session, "school", choices = ids,
                         selected = intersect(input$region, ids),
                         server = TRUE)
  }, ignoreNULL = FALSE)
  
  # Translates region to school ids
  region_ids <- reactive({
    school_regions |>
      filter(Region %in% input$region) |>
      pull(id)
  })
  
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
  
  # The course selector
  updateSelectizeInput(
    session, "study_courses",
    choices = study_courses,
    server  = TRUE
  )
  
  # Grades over time
  output$plot_grades_by_school <- renderPlotly({
    req(input$education)
    plot_grades_by_school(grades_school, input$education, input$school, region_ids = region_ids())
  })
  
  output$plot_grades_by_education <- renderPlotly({
    req(input$education)
    plot_grades_by_education(grades_education, input$education)
  })
  
  output$plot_grades_combined <- renderPlotly({
    req(input$education)
    plot_grades_combined(grades_school, grades_education, input$education, input$education, input$school, region_ids = region_ids())
  })
  
  # Study course
  output$plot_students_by_course <- renderPlotly({
    req(input$education)
    validate(need(any(input$education != "Hf"), "No data for Hf in this chart."))
    plot_students_by_course(students_course, input$education, input$study_courses,
                            input$course_unit == "percent")
  })
  
  # Gender
  output$plot_gender_by_education <- renderPlotly({
    req(input$education, input$gender_year)
    plot_gender_by_education(gender_education, input$education, input$gender_year)
  })
  
  output$plot_gender_development <- renderPlotly({
    req(input$education)
    plot_gender_development(gender_education, input$education, input$gender_year)
  })
  
  # Dropout
  output$plot_dropout_heatmap <- renderPlotly({
    req(input$education)
    plot_dropout_heatmap(dropout_education, input$school_year, input$education)
  })
  
  output$plot_dropout_development <- renderPlotly({
    req(input$education)
    plot_dropout_development(dropout_yearly, input$education, input$school_year,
                             input$dropout_unit == "percent")
  })
  
  
  # Animation
  output$plot_wellbeing_absence <- renderPlotly({
    req(input$education)
    plot_wellbeing_absence(bubble_data, input$education, input$school, region_ids = region_ids())
  })
  
  #Well being
  output$plot_wellbeing_by_school <- renderPlotly({
    req(input$education, input$wellbeing_year)
    plot_wellbeing_by_school(wellbeing_school, input$education, input$school,
                             year = as.integer(input$wellbeing_year))
  })
  
  # Absence Grades Scatterplot
  output$plot_absence_grades <- renderPlotly({
    req(input$education)
    plot_absence_vs_grades(absence_grades_df, input$education, input$school, region_ids = region_ids())
  })
  
  # Absence Grades Smaller Yearly Scatterplots
  output$plot_absence_grades_2022 <- renderPlotly({
    req(input$education)
    plot_absence_vs_grades(absence_grades_df, input$education, input$school, year = 2022, region_ids = region_ids())
  })
  
  output$plot_absence_grades_2023 <- renderPlotly({
    req(input$education)
    plot_absence_vs_grades(absence_grades_df, input$education, input$school, year = 2023, region_ids = region_ids())
  })
  
  output$plot_absence_grades_2024 <- renderPlotly({
    req(input$education)
    plot_absence_vs_grades(absence_grades_df, input$education, input$school, year = 2024, region_ids = region_ids())
  })
  
  output$plot_absence_grades_2025 <- renderPlotly({
    req(input$education)
    plot_absence_vs_grades(absence_grades_df, input$education, input$school, year = 2025, region_ids = region_ids())
  })
  
  #Completion
  output$plot_completion <- renderPlotly({
    req(input$education)
    plot_completion(completion_df, input$education)
  })
  
  #report button
  output$download_report <- downloadHandler(
    filename = function() {
      "group13_report.pdf"
    },
    content = function(file) {
      file.copy("www/report.pdf", file)
    },
    contentType = "application/pdf"
  )
}


shinyApp(ui, server)