library(shiny)
library(shinydashboard)

source("Graphs/GradesDividedByEducation.R")
source("Graphs/GradesDividedByEducationLine.R")
source("Graphs/GradesDividedBySchool.R")

ui <- dashboardPage(
  dashboardHeader(title = "The shit"),
  dashboardSidebar(
    sidebarMenu(
      id = "tabs",
      menuItem("Grades in 2026", tabName = "grades2026", icon = icon("chart-bar")),
      menuItem("Gender distribution", tabName = "gender", icon = icon("chart-bar")),
      menuItem("Something else", tabName = "other", icon = icon("table"))
    ),
    checkboxGroupInput(
      "education", "Choose education:",
      choices  = c("Stx", "Htx", "Hhx", "Hf"),
      selected = c("Stx", "Htx", "Hhx", "Hf")
    )
  ),
  dashboardBody(
    tabItems(
      # First tab
      tabItem(tabName = "grades2026",
        fluidRow(
          box(title = "Grades in school", width = 6, plotlyOutput("GradeDividedByScool_plot")),
          box(title = "Grades in educaiton", width = 6, "Put your next graph here."),
          box(title = "Grades in 2026", width = 12, plotOutput("chart2026"))
          
        )
      ),
      # Gender tab
      tabItem(tabName = "gender",
        fluidRow(
          box(title = "Coming soon", width = 12, "Put your next graph here.")
        )
      ),
      # Second tab
      tabItem(tabName = "other",
        fluidRow(
          box(title = "Coming soon", width = 12, "Put your next graph here.")
        )
      )
    )
  )
)

server <- function(input, output) {
  output$GradeDividedByScool_plot <- renderPlotly({
    req(input$education)
    
    GradeDividedByScool_long |>
      filter(Education %in% input$education) |>
      highlight_key(~id) |>
      plot_ly(x = ~Year, y = ~Grade, split = ~id,
              type = "scatter", mode = "lines",
              color = I("grey70"), line = list(width = 1),
              hoverinfo = "text", text = ~id) |>
      highlight(
        selectize  = TRUE,
        on         = "plotly_click",
        off        = "plotly_doubleclick",
        persistent = TRUE,
        color      = "red",
        opacityDim = 0.1
      ) |>
      layout(
        showlegend = FALSE,
        title = "Grade average by school type"
      )
  })
  
  output$chart2026 <- renderPlot({
    req(input$education)   # avoids an error if nothing is ticked
    
    data_2026 %>%
      filter(Education %in% input$education) %>%
      ggplot(aes(x = Education, y = Grade)) +
      geom_col(fill = "steelblue") +
      labs(title = "Grades in 2026 divided by education",
           x = "Education", y = "Grade") +
      theme_minimal()
  })
}

shinyApp(ui, server)