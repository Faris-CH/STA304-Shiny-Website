# ==========================================
# DATA PREP
# ==========================================

df <- read.csv("commute_data.csv")
df <- df %>%
  mutate(
    engagement_score = campus_activity_time + 
      socialization_time + 
      lecture_attendance_frequency + 
      study_session_frequency + 
      clubs_joined,
    commute_category = if_else(commute_time <= 30, "Short Commute (<= 30 min)", "Long Commute (> 30 min)")
  )



# ==========================================
# Server Logic
# ==========================================

server <- function(input, output, session) {
  filtered_data <- reactive({
    d <- df %>%
      filter(
        days_on_campus >= input$daysFilter[1],
        days_on_campus <= input$daysFilter[2],
        commute_category %in% input$commuteGroupFilter
      )
    if(nrow(d) < 5) return(df)
    d
  })
  
  
  # ==========================================
  # PLOT 1: EXPLORE RELATIONSHIPS (scatterplot)
  # ==========================================
  
  # Dynamic Y-axis slider for plots
  output$plotYAxisControl <- renderUI({
    req(input$activeTab)
    
    if (input$activeTab == "Explore Relationships (RQ1–RQ3)") {
      req(input$relationship_outcome, input$relationship_outcome_2)
      
      outcomes <- input$relationship_outcome
      
      if (input$relationship_outcome_2 != "none") {
        outcomes <- c(outcomes, input$relationship_outcome_2)
      }
      
      max_y <- max(1, ceiling(max(unlist(df[outcomes]), na.rm = TRUE)))
      
      sliderInput(
        "yLimits", "Y-Axis Limit (Relationship Plot Max):",
        min = 1, max = max_y, value = max_y, step = 1
      )
      
    } else if (input$activeTab == "RQ4: Multiple Regression Predictions") {
      sliderInput(
        "yLimits", "Y-Axis Limit (Engagement Score Max):",
        min = 30, max = 130, value = 120, step = 10
      )
    }
  })
  
  
  # First relationship plot
  output$relationship_plot <- renderPlot({
    
    req(input$relationship_outcome, input$yLimits)
    
    d <- filtered_data()
    validate(need(nrow(d) >= 2, "Not enough responses for this subgroup."))
    
    labels <- c(
      lecture_attendance_frequency = "Lecture Attendance (hours/week)",
      campus_activity_time = "Campus Activities (hours/week)",
      clubs_joined = "Number of Clubs Joined"
    )
    
    x <- d$commute_time
    y <- d[[input$relationship_outcome]]
    
    plot(x, y,
         main = paste("Commute Time", "vs.", labels[[input$relationship_outcome]]),
         xlab = "Commute Time (minutes)",
         ylab = labels[[input$relationship_outcome]],
         pch = 21,
         col = input$plotColor,
         ylim = c(0, input$yLimits)
    )
    
    abline(lm(y ~ x),
           col = "#EE4266", lwd = 2)
  })
  
  
  #Code for displaying the second graph
  output$relationship_plot2 <- renderPlot({
    
    req(input$relationship_outcome_2,
        input$relationship_outcome_2 != "none",
        input$yLimits)
    
    d <- filtered_data()
    validate(need(nrow(d) >= 2, "Not enough responses for this subgroup."))
    
    labels <- c(
      lecture_attendance_frequency = "Lecture Attendance (hours/week)",
      campus_activity_time = "Campus Activities (hours/week)",
      clubs_joined = "Number of Clubs Joined"
    )
    
    x <- d$commute_time
    y <- d[[input$relationship_outcome_2]]
    
    plot(x, y,
         main = paste("Commute Time", "vs.", labels[[input$relationship_outcome_2]]),
         xlab = "Commute Time (minutes)",
         ylab = labels[[input$relationship_outcome_2]],
         pch = 21,
         col = input$plotColor,
         ylim = c(0, input$yLimits)
    )
    
    abline(lm(y ~ x),
           col = "#EE4266", lwd = 2)
  })
  
  
  # Switch between one full-width plot and two side-by-side plots
  output$relationship_plots_ui <- renderUI({
    req(input$relationship_outcome_2)
    
    if (input$relationship_outcome_2 == "none") {
      column(
        width = 12,
        plotOutput("relationship_plot", height = "450px")
      )
    } else {
      tagList(
        column(
          width = 6,
          plotOutput("relationship_plot", height = "450px")
        ),
        column(
          width = 6,
          plotOutput("relationship_plot2", height = "450px")
        )
      )
    }
  })
  
  
  # ------------------------------------------
  # Written interpretations for the RQ1-RQ3 plots
  # (shown below the scatterplots)
  # ------------------------------------------
  
  relationship_text <- list(
    lecture_attendance_frequency = list(
      title = "Commute Time vs. Lecture Attendance",
      body = paste(
        "Each dot is one student, and the red line is the straight line that best fits the dots.",
        "Here that line is almost flat. Students with short commutes and students with long commutes",
        "both attend about 10 hours of lectures a week, and the whole range of attendance, from 0 up to",
        "about 30 hours, shows up at nearly every commute length. The line drops by only about 12 minutes",
        "of lectures per week for each extra hour of commuting, which is tiny compared with how much",
        "students differ from each other. In this sample, a longer commute does not go along with",
        "attending fewer lectures."
      )
    ),
    campus_activity_time = list(
      title = "Commute Time vs. Campus Activities",
      body = paste(
        "Most students sit near the bottom of this plot. 26 of the 74 report no time at all on campus",
        "activities, and the typical student reports about 1.5 hours a week. A few students report much",
        "more, up to 20 hours, and they appear at short and long commutes alike. The red line tilts",
        "slightly downward, about 20 fewer minutes of activities per week for each extra hour of commuting,",
        "but commute time explains less than 1% of the differences between students. The tilt also depends",
        "heavily on a few students with very long commutes. If you remove the one student who commutes",
        "182 minutes, the line goes flat. We don't see evidence that commute time predicts time spent on",
        "campus activities."
      )
    ),
    clubs_joined = list(
      title = "Commute Time vs. Number of Clubs Joined",
      body = paste(
        "Clubs come in whole numbers, so the dots line up in rows at 0, 1, 2 and so on, and many of them",
        "overlap. 43 of the 74 students haven't joined any clubs. Each row contains students with short and",
        "long commutes. The red line is nearly flat. It goes from about 0.8 clubs for a very short commute",
        "to about 0.6 clubs for a 100-minute commute, a difference of roughly a fifth of a club. As with",
        "campus activities, removing the 182-minute student flattens the line, so commute time doesn't",
        "seem to be related to how many clubs students join."
      )
    )
  )
  
  # Keys are the two outcome names sorted alphabetically and joined with "|"
  comparison_text <- list(
    "campus_activity_time|lecture_attendance_frequency" = list(
      title = "Comparing Lecture Attendance and Campus Activities",
      body = paste(
        "Neither plot shows a clear pattern, and both lines are close to flat. The main difference is how",
        "the dots are spread. Almost everyone attends some lectures, so those dots form a wide cloud at",
        "every commute length. Campus activity times are crowded near zero, with a few large values far",
        "above the rest. Commute time doesn't separate students well on either one."
      )
    ),
    "clubs_joined|lecture_attendance_frequency" = list(
      title = "Comparing Lecture Attendance and Clubs Joined",
      body = paste(
        "Both lines are close to flat, so commute time seems to matter about as little for one as for the",
        "other. The clubs plot may look squashed along the bottom, because clubs only go up to 5 while",
        "lecture hours go up to 30, and the two plots share the same y-axis limit. Part of that flat look",
        "comes from the scale, so lower the y-axis slider if you want a closer look at the clubs plot."
      )
    ),
    "campus_activity_time|clubs_joined" = list(
      title = "Comparing Campus Activities and Clubs Joined",
      body = paste(
        "These two plots look alike. Both have lots of students at zero, and in both the red line tilts",
        "down only slightly because of a few long-commute students. Seeing the same weak pattern twice",
        "doesn't make it stronger. Neither plot shows commute time explaining much about how involved",
        "students are outside of class."
      )
    )
  )
  
  output$relationship_interpretation <- renderUI({
    req(input$relationship_outcome)
    
    first  <- input$relationship_outcome
    second <- input$relationship_outcome_2
    
    chosen <- first
    if (!is.null(second) && second != "none" && second != first) {
      chosen <- c(first, second)
    }
    
    # One block of text per plot shown
    blocks <- lapply(chosen, function(o) {
      tagList(
        h6(relationship_text[[o]]$title),
        p(relationship_text[[o]]$body)
      )
    })
    
    # If two plots are shown, add the side-by-side comparison
    if (length(chosen) == 2) {
      key <- paste(sort(chosen), collapse = "|")
      blocks <- c(blocks, list(tagList(
        h6(comparison_text[[key]]$title),
        p(comparison_text[[key]]$body)
      )))
    }
    
    # The written text always describes all responses, so warn when filters are on
    note <- NULL
    if (nrow(filtered_data()) != nrow(df)) {
      note <- p(
        em(paste0(
          "Note: the plots above reflect your current filters, but the written ",
          "interpretation describes all ", nrow(df), " survey responses."
        )),
        class = "text-muted"
      )
    }
    
    tagList(note, blocks)
  })
  
  # ==========================================
  # PLOT 2: ENGAGEMENT MODEL (RQ)
  # ==========================================
  output$rq4PredictionPlot <- renderPlot({
    d <- filtered_data()
    
    mlr_model <- lm(engagement_score ~ commute_time + days_on_campus + tutorial_or_lab_time, data = d)
    
    pred_list <- list()
    obs_list <- list()
    
    vars <- c("commute_time", "days_on_campus", "tutorial_or_lab_time")
    pretty_labels <- c(
      "commute_time" = "Commute Time (Minutes)",
      "days_on_campus" = "Days on Campus (Per Week)",
      "tutorial_or_lab_time" = "Tutorial / Lab Time (Hours)"
    )
    
    for(v in vars) {
      new_x <- seq(min(d[[v]], na.rm = TRUE), max(d[[v]], na.rm = TRUE), length.out = 100)
      
      # Initialize newdata with 100 rows matching new_x length
      newdata <- data.frame(
        commute_time = rep(mean(d$commute_time, na.rm = TRUE), 100),
        days_on_campus = rep(mean(d$days_on_campus, na.rm = TRUE), 100),
        tutorial_or_lab_time = rep(mean(d$tutorial_or_lab_time, na.rm = TRUE), 100)
      )
      newdata[[v]] <- new_x
      
      preds <- predict(mlr_model, newdata = newdata, interval = "confidence")
      
      pred_df <- data.frame(
        predictor = pretty_labels[[v]],
        x = new_x,
        fitted = preds[, "fit"],
        lower = preds[, "lwr"],
        upper = preds[, "upr"]
      )
      pred_list[[v]] <- pred_df
      
      obs_df <- data.frame(
        predictor = pretty_labels[[v]],
        x = d[[v]],
        engagement_score = d$engagement_score
      )
      obs_list[[v]] <- obs_df
    }
    
    plot_pred <- bind_rows(pred_list)
    plot_obs <- bind_rows(obs_list)
    
    ggplot() +
      geom_point(data = plot_obs, aes(x = x, y = engagement_score), color = input$plotColor, size = 2.5, alpha = 0.7) +
      geom_ribbon(data = plot_pred, aes(x = x, ymin = lower, ymax = upper), fill = input$plotColor, alpha = 0.2) +
      geom_line(data = plot_pred, aes(x = x, y = fitted), color = "#111111", linewidth = 1) +
      facet_wrap(~ predictor, scales = "free_x") +
      coord_cartesian(ylim = c(0, input$yLimits)) +
      labs(
        title = "Multiple Regression Marginal Effects on Campus Engagement",
        x = "Predictor Value",
        y = "Composite Engagement Score"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        strip.text = element_text(face = "bold", size = 11),
        plot.title = element_text(face = "bold", size = 14)
      )
  })
  
  output$rq4Interpretation <- renderText({
    d <- filtered_data()
    paste0(
      "Currently analyzing ", nrow(d), " student responses based on your active demographic and subgroup filters. ",
      "The multiple linear regression model indicates that commute time, days on campus, and tutorial/lab hours ",
      "do not exhibit strong or statistically significant linear associations with overall campus engagement in the original, unfiltered dataset."
    )
  })
  
  output$filteredDataTable <- renderDT({
    filtered_data() %>%
      select(
        `Commute Time (min)` = commute_time,
        `Days on Campus` = days_on_campus,
        `Tutorial/Lab Time (hrs)` = tutorial_or_lab_time,
        `Engagement Score` = engagement_score
      ) %>%
      datatable(
        options = list(pageLength = 25, searching = TRUE, ordering = TRUE, order = list(list(0, "asc")), scrollX = TRUE),
        rownames = FALSE, filter = "top")
    
  })
  
  
  # ==========================================
  # STUDENT DISTRIBUTION GRAPHS
  # ==========================================
  
  output$distributionPlot <- renderPlot({
    
    req(input$distributionChoice)
    
    # Use currently filtered students
    d <- filtered_data()
    
    if (input$distributionChoice == "commute") {
      
      # 1. COMMUTE TIME DISTRIBUTION
      
      commute_distribution <- d %>%
        mutate(
          commute_interval = cut(
            commute_time,
            breaks = c(0, 10, 20, 30, 40, 50, 60, Inf),
            labels = c(
              "1-10", "11-20", "21-30",
              "31-40", "41-50", "51-60", "61+"
            ),
            right = TRUE
          )
        ) %>%
        count(commute_interval)
      
      ggplot(commute_distribution,
             aes(x = commute_interval, y = n)) +
        geom_col(fill = "#0072B2", width = 0.7) +
        scale_y_continuous(breaks = scales::pretty_breaks()) +
        labs(
          title = "Distribution of Student Commute Times",
          x = "Commute Time (minutes)",
          y = "Number of Students"
        ) +
        theme_minimal(base_size = 13) +
        theme(
          axis.title.x = element_text(
            margin = margin(t = 15)
          )
        )
      
      
    } else if (input$distributionChoice == "engagement") {
      
      # 2. ENGAGEMENT SCORE DISTRIBUTION
      
      engagement_distribution <- d %>%
        mutate(
          engagement_interval = cut(
            engagement_score,
            breaks = seq(
              floor(min(engagement_score, na.rm = TRUE) / 5) * 5,
              ceiling(max(engagement_score, na.rm = TRUE) / 5) * 5 + 5,
              by = 5
            ),
            right = FALSE
          )
        ) %>%
        count(engagement_interval)
      
      ggplot(engagement_distribution,
             aes(x = engagement_interval, y = n)) +
        geom_col(fill = "#009E73", width = 0.7) +
        scale_y_continuous(breaks = scales::pretty_breaks()) +
        labs(
          title = "Distribution of Student Engagement Scores",
          x = "Engagement Score",
          y = "Number of Students"
        ) +
        theme_minimal(base_size = 13) +
        theme(
          axis.title.x = element_text(
            margin = margin(t = 18)
          )
        )
      
    } else if (input$distributionChoice == "days") {
      
      # 3. DAYS ON CAMPUS DISTRIBUTION
      
      days_distribution <- d %>%
        count(days_on_campus)
      
      ggplot(days_distribution,
             aes(x = factor(days_on_campus), y = n)) +
        geom_col(fill = "#D55E00", width = 0.7) +
        scale_y_continuous(breaks = scales::pretty_breaks()) +
        labs(
          title = "Distribution of Days Spent on Campus",
          x = "Days on Campus per Week",
          y = "Number of Students"
        ) +
        theme_minimal(base_size = 13)
      
    } else if (input$distributionChoice == "tutorial") {
      
      # 4. TUTORIAL / LAB TIME DISTRIBUTION
      
      tutorial_distribution <- d %>%
        mutate(
          tutorial_interval = cut(
            tutorial_or_lab_time,
            breaks = seq(
              0,
              max(1, ceiling(max(tutorial_or_lab_time, na.rm = TRUE)) + 1),
              by = 1
            ),
            right = FALSE,
            include.lowest = TRUE
          )
        ) %>%
        count(tutorial_interval)
      
      ggplot(tutorial_distribution,
             aes(x = tutorial_interval, y = n)) +
        geom_col(fill = "#CC79A7", width = 0.7) +
        scale_y_continuous(breaks = scales::pretty_breaks()) +
        labs(
          title = "Distribution of Tutorial/Lab Time in hours",
          x = "Tutorial/Lab Time (hours) Per Week",
          y = "Number of Students"
        ) +
        theme_minimal(base_size = 13) +
        theme(
          axis.text.x = element_text(angle = 45, hjust = 1),
          axis.title.x = element_text(
            margin = margin(t = 17)
          )
        )
    }
    
  })
  
  
  # ==========================================
  # PLOT 3: Q-Q plot
  # ==========================================
  
  fitted_model <- lm(
    engagement_score ~ commute_time + days_on_campus + tutorial_or_lab_time,
    data = df
  )
  
  output$engagementPlot <- renderPlot({
    qq_data <- data.frame(
      predicted = sort(fitted(fitted_model)),
      observed = sort(df$engagement_score)
    )
    
    ggplot(qq_data, aes(x = predicted, y = observed)) +
      geom_point(color = input$plotColor, size = 2) +
      geom_abline(
        intercept = 0, slope = 1,
        color = "#c2410c",
        linewidth = 1,
        linetype = "dashed"
      ) +
      labs(
        title = "Q-Q Plot: Predicted vs Observed Engagement Scores",
        x = "Predicted engagement score quantiles",
        y = "Observed engagement score quantiles"
      ) +
      theme_minimal()
  }, execOnResize = TRUE)
  
  
  # ------------------------------------------
  # Written interpretation for the Q-Q plot
  # (shown below the plot; numbers update with the checkboxes and filters)
  # ------------------------------------------
  
    output$qqInterpretation <- renderUI({
    tagList(
      p(paste(
        "This plot checks whether the scores the model predicts are spread out like the scores students",
        "actually reported. If the model were accurate, the dots would fall along the dashed line. Each dot",
        "pairs up the predicted and observed scores at the same rank, from lowest to highest, so a dot",
        "isn't a single student."
      )),
      p(paste(
        "With the selected predictors (commute time, days on campus and tutorial/lab time), the model's predicted scores only run from about 18.8 to 35.0,",
        "but the observed scores run from 3 to 116. The dots stay fairly close to the line through the",
        "middle of the range and pull away at the ends: the lowest predictions are higher than the lowest",
        "observed scores, and the highest observed scores sit far above anything the model predicts. A few",
        "students with very large totals, often because they reported many study sessions, are mostly",
        "responsible for that upper tail."
      )),
      p(paste(
        "In short, the model gives almost everyone a score near the average and misses the students who",
        "are much more or much less engaged. The selected predictors explain only about 3.4% of the",
        "differences in engagement scores, so we treat this model as a rough, exploratory look rather than",
        "a dependable way to predict engagement."
      ))
    )
  })
  
}
