library(shiny)
library(bslib)
library(tidyverse)
library(DT)

# Load server logic and prepared dataset
source("server_plots.R")

# User Interface (UI)
ui <- page_sidebar(
  theme = bs_theme(version = 5, bootswatch = "cosmo"),
  
  title = h2("UTM STA304: Commute Time & Campus Engagement Explorer"),
  
  sidebar = sidebar(
    width = 320,
    conditionalPanel(
      condition = "input.activeTab !== 'Q-Q Plot'",
      
      h4("Subgroup Filters"),
      
      sliderInput("daysFilter", "Filter by Days on Campus (Per Week):",
                  min = min(df$days_on_campus),
                  max = max(df$days_on_campus),
                  value = range(df$days_on_campus),
                  step = 1),
      
      checkboxGroupInput("commuteGroupFilter", "Commute Length Subgroup:",
                         choices = c("Short Commute (<= 30 min)" = "Short Commute (<= 30 min)",
                                     "Long Commute (> 30 min)" = "Long Commute (> 30 min)"),
                         selected = c("Short Commute (<= 30 min)", "Long Commute (> 30 min)")),
      
      hr()
    ),
    conditionalPanel(
      condition = "input.activeTab !== 'Filtered Data Table' &&
             input.activeTab !== 'About This Study' &&
             input.activeTab !== 'Student Distributions'",
      
      h4("App Controls"),
      
      selectInput("plotColor", "Select Plot Color Theme:",
                  choices = c(
                    "Classic Blue" = "#0072B2",
                    "Forest Green" = "#009E73",
                    "Vermillion" = "#D55E00"
                  ),
                  selected = "#0072B2"),
      
      uiOutput("plotYAxisControl")
    )
  ),
  
  navset_card_tab(
    id = "activeTab",
    nav_panel(
      title = "Explore Relationships (RQ1–RQ3)",
      card(
        card_header("Commute Time and Campus Engagement Relationships"),
        
        fluidRow(
          column(
            width = 6,
            selectInput(
              "relationship_outcome", "Choose a relationship:",
              choices = c(
                "Lecture Attendance" = "lecture_attendance_frequency",
                "Campus Activities" = "campus_activity_time",
                "Clubs Joined" = "clubs_joined"
              ),
              selected = "lecture_attendance_frequency"
            )
          ),
          column(
            width = 6,
            selectInput(
              "relationship_outcome_2", "Compare with (optional):",
              choices = c(
                "None" = "none",
                "Lecture Attendance" = "lecture_attendance_frequency",
                "Campus Activities" = "campus_activity_time",
                "Clubs Joined" = "clubs_joined"
              ),
              selected = "none"
            )
          )
        ),
        
        fluidRow(uiOutput("relationship_plots_ui")),
        
        # Written interpretation for the plot(s) shown above
        hr(),
        h5("What the Plots Show"),
        uiOutput("relationship_interpretation")
      )
    ),
    nav_panel(
      title = "RQ4: Multiple Regression Predictions",
      card(
        card_header("Adjusted Predictions for Composite Engagement Score"),
        p("Showing the estimated relationship between each predictor and overall engagement while holding other predictors at their sample means."),
        plotOutput(outputId = "rq4PredictionPlot", height = "450px"),
        hr(),
        h5("Plain-Language Interpretation"),
        textOutput("rq4Interpretation")
      )
    ),
    nav_panel(
      title = "Q-Q Plot",
      card(
        card_header("Predicted vs. Observed Engagement Scores"),
        
        
        card_body(
          fillable = FALSE,
          style = "overflow-y: auto;",
          
          plotOutput(
            outputId = "engagementPlot",
            height = "450px",
            fill = FALSE
          ),
          
          hr(),
          h5("Statistical Takeaway"),
          uiOutput("qqInterpretation")
        )
      )
    ),
    nav_panel(
      title = "Filtered Data Table",
      card(
        card_header("Searchable Survey Responses"),
        DTOutput("filteredDataTable")
      )
    ),
    
    
    nav_panel(
      title = "Student Distributions",
      
      card(
        card_header("Explore Student Distributions"),
        
        selectInput(
          "distributionChoice",
          "Choose a graph:",
          choices = c(
            "Commute Time" = "commute",
            "Engagement Score" = "engagement",
            "Days on Campus" = "days",
            "Tutorial/Lab Time" = "tutorial"
          ),
          selected = "commute"
        ),
        
        plotOutput("distributionPlot", height = "450px")
      )
    ),
    
    
    
    
    nav_panel(
      title = "About This Study",
      
      card(
        card_header("About Our Project"),
        
        h4("Background"),
        p(
          "This project was developed for STA304H5F (Fall 2026) ",
          "at the University of Toronto Mississauga. We investigate ",
          "the relationship between student commute time and campus engagement."
        ),
        
        h4("Our Objectives"),
        p("Our study investigates four research questions:"),
        
        p("1. Does commute time have a relationship with lecture attendance?"),
        
        p("2. Can a student's participation in campus events and activities be predicted from commute time?"),
        
        p("3. Can the number of clubs a student is involved in be predicted from commute time?"),
        
        p("4. Can campus engagement be predicted from commute time, number of days spent on campus per week, and time spent on campus outside scheduled classes, tutorials, or labs?"),
        
        p(
          "We aim to explore whether commute time is related to ",
          "lecture attendance, campus activities, club participation, ",
          "and overall student engagement."
        ),
        
        h4("Data and Methods"),
        p(
          "We collected survey responses from 74 STA304H5 students. ",
          "We used descriptive statistics, graphs, correlation analysis, ",
          "simple linear regression, and multiple linear regression."
        ),
        
        h4("Limitations"),
        p(
          "Our results are based on self-reported survey data from a single ",
          "course. Therefore, they may not represent all UTM students. ",
          "Also, statistical relationships do not necessarily imply causation."
        )
      )
    )
  )
)

shinyApp(ui = ui, server = server)
