library(shiny)
library(randomForest) # Model Library
library(lubridate) # Date Library
library(caret) # Model Preformance Library
library(quantregForest) # Confidence Interval Model Library
library(slider)
library(dplyr)
library(plotly)

train_df <- read.csv("train_dataset.csv.gz")
test_df <- read.csv("test_dataset.csv.gz")

train_df$days_ahead <- as.numeric(difftime(ymd_hms(train_df$appt_time), ymd(train_df$appt_made), units = 'days'))
test_df$days_ahead <- as.numeric(difftime(ymd_hms(test_df$appt_time), ymd(test_df$appt_made), units = 'days'))

train_df$no_show <- as.factor(train_df$no_show)
test_df$no_show <- as.factor(test_df$no_show)
model <- randomForest(no_show ~ ., data = train_df, importance = TRUE, probability = TRUE)
probabilities <- predict(model, newdata = test_df, type = "prob")[,2]
test_df$predicted_prob <- probabilities
binary_preds <- round(probabilities)
test_df$predicted_binary <- binary_preds

ci_probs <- predict(model, newdata = test_df, type = "prob", predict.all = TRUE)$individual
ci_probs <- apply(ci_probs, 2, function(x) as.numeric(as.character(x)))
test_df$pred_lower <- apply(ci_probs, 1, function(x) quantile(x, 0.25))
test_df$pred_upper <- apply(ci_probs, 1, function(x) quantile(x, 0.75))

final_df <- test_df
final_df <- final_df %>% mutate(appt_time = ymd_hms(appt_time)) %>% arrange(appt_time)
final_df <- final_df %>% mutate(rolling_30 = slide_index_dbl(.x = predicted_prob, .i = appt_time, .f = sum, .before = 0, .after = dminutes(30))) # Gets rolling 30 minutes windows
final_df <- final_df %>% mutate(rolling_lower = slide_index_dbl(.x = pred_lower, .i = appt_time, .f = sum, .before = 0, .after = dminutes(30))) # Gets rolling 30 minutes lower confidence interval
final_df <- final_df %>% mutate(rolling_upper = slide_index_dbl(.x = pred_upper, .i = appt_time, .f = sum, .before = 0, .after = dminutes(30))) # Gets rolling 30 minutes upper confidence interval

final_df$rolling_30 <- final_df$rolling_30 / 3
final_df$rolling_lower <- final_df$rolling_lower / 3
final_df$rolling_upper <- final_df$rolling_upper / 3
final_df$date = as.Date(final_df$appt_time)
final_df$time <- format(final_df$appt_time, "%H:%M")
all_doctors_df <- final_df[!duplicated(final_df$appt_time), ]

# Select Input Options for Sidebar
doctor_choices <- c('Dr. Smith' = 1, 'Dr. George' = 2, 'Dr. Monte' = 3, 'Dr. James' = 4, 'Dr. Michael' = 5)
treatment_choices <- c('Sprains/Strains' = 1, 'Burns' = 2, 'Illness' = 3, 'All' = 4)

ui <- fluidPage(
  
  titlePanel(tags$div('St. Thomas Expected No-Shows', style = 'text-align: center;')),
  
  sidebarLayout(
    sidebarPanel(
      selectInput('doctor', "What doctor's individual availability would you like to look at?", choices = doctor_choices, selected = 1), # Doctor
      
      selectInput('treatment', 'Treatment Type:', choices = treatment_choices, selected = 4), # Treatment Type
      
      dateRangeInput('dates', 'Select dates', start = min(final_df$date, na.rm = TRUE), end = (min(final_df$date, na.rm = TRUE) + 6)) # Date Range
      
    ),
    
    mainPanel(
      plotlyOutput('office_plot'),
      br(),
      plotlyOutput('doctor_plot')
      
    )
  )
)

server <- function(input, output) {
  
  # Plot of all the doctors in the office
  output$office_plot <- renderPlotly({
    filtered <- all_doctors_df %>% filter(date >= input$dates[1] & date <= input$dates[2]) # Filters on dates
    
    if(nrow(filtered) == 0) return(NULL) # Prevents errors if the date range is outside of sample size
    
    if (input$treatment == 4) {} else {filtered <- filtered %>% filter(specialty == input$treatment)} # Filters on treatment if the selection is not 'all'
    
    filtered$appt_time <- as.POSIXct(filtered$appt_time, format = '%Y-%m-%d %H:%M:%S') # Cleans appointment time variable so plotly will correctly plot the x-axis in order
    plots <- lapply(sort(unique(filtered$date)), function(day) { # Makes a plot for each day
      day_df <- filtered %>% filter(date == day) %>% arrange(appt_time)
      day_df$appt_time <- update(day_df$appt_time, year = 2025, month = 1, day = 1) # Sets the time to the same date so the plots are on the same x-axis
      
      plot_ly(day_df, x = ~appt_time, y = ~rolling_30, type = 'bar', name = format(day, '%m/%d'),
        hovertemplate = ~paste( # Hover feature to see confidence interval
          'Appointment:', time,
          'No-Show Probability:', round(rolling_30, 2),
          'Lower Threshold:', round(rolling_lower, 2),
          'Upper Threshold:', round(rolling_upper, 2)),
        marker = list(color = 'darkblue')) %>%layout(
          title = paste('Expected No-Shows Across All Doctors for', format(names(treatment_choices)[treatment_choices == input$treatment]), 'Treatments'),
          xaxis = list(title = 'Appointment Time', tickformat = '%H:%M'),
          yaxis = list(title = format(day, '%m/%d'), tickvals = c(0, 1, 2)),
          showlegend = FALSE)
    })
    subplot(plots, nrows = length(plots), shareX = TRUE, shareY = TRUE, titleY = TRUE)
  })
    
  output$doctor_plot <- renderPlotly({
    filtered <- final_df %>% filter(date >= input$dates[1] & date <= input$dates[2] & provider_id == input$doctor) # Filters on dates and doctor selection, no need for an all option because the previous plot is all
    
    if(nrow(filtered) == 0) return(NULL) # Prevents errors if the date range is outside of sample size
    
    filtered$appt_time <- as.POSIXct(filtered$appt_time, format = '%Y-%m-%d %H:%M:%S') # Cleans appointment time variable so plotly will correctly plot the x-axis in order
    plots_doc <- lapply(sort(unique(filtered$date)), function(day) { # Makes a plot for each day
      day_df <- filtered %>% filter(date == day) %>% arrange(appt_time)
      day_df$appt_time <- update(day_df$appt_time, year = 2025, month = 1, day = 1) # Sets the time to the same date so the plots are on the same x-axis
      
      plot_ly(day_df, x = ~appt_time, y = ~rolling_30, type = 'bar', name = format(day, '%m/%d'),
        hovertemplate = ~paste( # Hover feature to see no-show probability
          'Appointment:', time, 
          'No-Show Probability:', round(rolling_30, 2)),
        marker = list(color = 'green')) %>% layout(
          title = paste('Expected No-Shows for', format(names(doctor_choices)[doctor_choices == input$doctor])),
          xaxis = list(title = 'Appointment Time', tickformat = '%H:%M'),
          yaxis = list(title = format(day, '%m/%d'), tickvals = c(0, 1, 2)),
          showlegend = FALSE
        )
    })
    
    subplot(plots_doc, nrows = length(plots_doc), shareX = TRUE, shareY = TRUE, titleY = TRUE)
    
  })
}

shinyApp(ui = ui, server = server)
