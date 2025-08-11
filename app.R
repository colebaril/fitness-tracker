library(shiny)
library(shinydashboard)
library(googlesheets4)
library(tidyverse)
library(DT)
library(shinyWidgets)
library(scales)

# The following only needs to be done once
# Set authentication token to be stored in a folder called `.secrets`
# options(gargle_oauth_cache = ".secrets")
# 
# # Authenticate manually
# gs4_auth()
# 
# # If successful, the previous step stores a token file.
# # Check that a file has been created with:
# list.files(".secrets/")
# 
# # Check that the non-interactive authentication works by first deauthorizing:
# gs4_deauth()

# Authenticate using token. If no browser opens, the authentication works.
gs4_auth(cache = ".secrets", email = "colewilliambaril95@gmail.com")

# Google Sheets setup
sheet_id <- "https://docs.google.com/spreadsheets/d/1KFQ6A3hOwA6F39mqKGoxZmXaVR8cEuuBOcsFH6i5rps/edit?usp=sharing"

# Placeholder goals
goals <- list(
  calories = 1800*7,  
  protein = 700,    
  workouts = 5,
  cardio = 3
)

# Function to get the start of the week for a given date (Sunday)
get_week_start <- function(date) {
  date - as.integer(format(date, "%w"))
}

# Function to get the start and end of the current week (Sunday to Saturday)
get_current_week <- function() {
  start <- get_week_start(Sys.Date())
  end <- start + 6
  c(start, end)
}

ui <- dashboardPage(
  dashboardHeader(title = "Fitness Tracker"),
  dashboardSidebar(
    sidebarMenu(
      menuItem("Dashboard", tabName = "dashboard", icon = icon("dashboard")),
      menuItem("Add Entry", tabName = "addentry", icon = icon("plus")),
      menuItem("Data Log", tabName = "datalog", icon = icon("table")),
      menuItem("Achievements", tabName = "achievements", icon = icon("award")),
      menuItem("Calendar", tabName = "calendar", icon = icon("calendar"))
      
      
      
    )
  ),
  dashboardBody(
    tabItems(
      tabItem(tabName = "dashboard",
              fluidRow(
                div(style = "padding-left: 30px; display: flex; align-items: center;",
                    actionButton("prevWeek", "◀", style = "margin-right: 10px;"),
                    selectInput("weekSelect", "Select Week",
                                choices = NULL, selected = NULL, width = "200px"),
                    actionButton("nextWeek", "▶", style = "margin-left: 10px;"),
                    div(style = "font-size: 24px; font-weight: bold; margin-left: 20px;",
                        textOutput("weekLabel"))
                )
              ),
              fluidRow(
                valueBoxOutput("caloriesBox"),
                valueBoxOutput("proteinBox"),
                valueBoxOutput("workoutBox"),
                valueBoxOutput("cardioBox")
              ),
              fluidRow(
                box(title = "Workouts Over Time", width = 6, status = "primary", color = "purple", solidHeader = TRUE, plotOutput("workoutPlot")),
                box(title = "Cardio Over Time", width = 6, status = "primary", solidHeader = TRUE, plotOutput("cardioPlot"))
              ),
              
              fluidRow(
                box(title = "Calories Over Time", width = 6, status = "primary", solidHeader = TRUE, plotOutput("caloriePlot")),
                box(title = "Protein Over Time", width = 6, status = "primary", solidHeader = TRUE, plotOutput("proteinPlot"))
              )
      ),
      
      tabItem(tabName = "addentry",
              div(style = "padding-left: 30px;",
                  fluidRow(
                    dateInput("date", "Date", value = Sys.Date()),
                    numericInput("calories", "Calories", 0),
                    numericInput("protein", "Protein (g)", 0),
                    
                    checkboxInput("workout", "Worked Out?", FALSE),
                    conditionalPanel(
                      condition = "input.workout == true",
                      selectInput("workout_type", "Workout Type", choices = c(NA, "Push", "Pull", "Legs"))
                    ),
                    
                    checkboxInput("cardio", "Cardio?", FALSE),
                    conditionalPanel(
                      condition = "input.cardio == true",
                      selectInput("cardio_type", "Cardio Type", choices = c(NA, "Bike", "Treadmill", "Rowing", "Stair Climber", "Misc"))
                    ),
                    
                    textInput("notes", "Notes"),
                    passwordInput("passcode", "Enter Passcode"),
                    
                    conditionalPanel(
                      condition = "input.passcode == 'ohbs2025'", 
                      actionButton("submit", "Submit")
                    )
                  )
              )
      ),
      

      tabItem(tabName = "datalog",
              DTOutput("dataTable"),
              downloadButton("downloadData", "Download Data")
      ),
      tabItem(tabName = "achievements",
              h2("Achievement Board"),
              fluidRow(
                valueBoxOutput("workouts10"), valueBoxOutput("workouts25"), valueBoxOutput("workouts50"),
                valueBoxOutput("cardio10"), valueBoxOutput("cardio25"), valueBoxOutput("cardio50"),
                valueBoxOutput("days7"), valueBoxOutput("days30"), valueBoxOutput("days100")
              ),
              h3("By Workout Type"),
              fluidRow(
                valueBoxOutput("push5"), valueBoxOutput("pull5"), valueBoxOutput("legs5")
              ),
              h3("By Cardio Type"),
              fluidRow(
                valueBoxOutput("treadmill5"), valueBoxOutput("rowing5"), valueBoxOutput("bike5")
              )
      )
    )
  )
)

server <- function(input, output, session) {
  refreshData <- reactiveVal(read_sheet(sheet_id))
  
  observeEvent(input$submit, {
  data <- read_sheet(sheet_id)
  print(data)
  
  # Check for duplicate date
  if (input$date %in% as.Date(data$date)) {
    showModal(modalDialog(
      title = "Error",
      "An entry for this date already exists. Please choose another date.",
      easyClose = TRUE,
      footer = modalButton("OK")
    ))
  } else {
    # Append the new entry
    sheet_append(sheet_id, data.frame(
      date = as.character(input$date),
      calories = input$calories,
      protein = input$protein,
      workout = as.integer(input$workout),
      workout_type = as_factor(input$workout_type),
      cardio = as.integer(input$cardio),
      cardio_type = as_factor(input$cardio_type),
      notes = input$notes
    ))
    
    refreshData(read_sheet(sheet_id))
    
    showModal(modalDialog(
      title = "Success",
      "Your entry has been logged successfully!",
      easyClose = TRUE,
      footer = modalButton("OK")
    ))
    
    # Clear form inputs using update functions
    updateDateInput(session, "date", value = Sys.Date())
    updateNumericInput(session, "calories", value = 0)
    updateNumericInput(session, "protein", value = 0)
    updateCheckboxInput(session, "workout", value = FALSE)
    updateSelectInput(session, "workout_type", selected = NA)
    updateCheckboxInput(session, "cardio", value = FALSE)
    updateSelectInput(session, "cardio_type", selected = NA)
    updateTextInput(session, "notes", value = "")
    updateTextInput(session, "passcode", value = "")
  }
})

  
  
  observe({
    data <- refreshData()
    data$date <- as.Date(data$date)
    weeks <- unique(get_week_start(data$date))
    week_choices <- format(weeks, "%Y-%m-%d")
    updateSelectInput(session, "weekSelect",
                      choices = week_choices,
                      selected = format(get_week_start(Sys.Date()), "%Y-%m-%d"))
  })
  
  observeEvent(input$prevWeek, {
    current <- as.Date(input$weekSelect)
    new_week <- current - 7
    updateSelectInput(session, "weekSelect", selected = format(new_week, "%Y-%m-%d"))
  })
  
  observeEvent(input$nextWeek, {
    current <- as.Date(input$weekSelect)
    new_week <- current + 7
    updateSelectInput(session, "weekSelect", selected = format(new_week, "%Y-%m-%d"))
  })
  
  filteredData <- reactive({
    req(input$weekSelect)
    start <- as.Date(input$weekSelect)
    end <- start + 6
    data <- refreshData()
    data$date <- as.Date(data$date)
    subset(data, date >= start & date <= end)
  })
  
  output$weekLabel <- renderText({
    req(input$weekSelect)
    start <- as.Date(input$weekSelect)
    end <- start + 6
    paste0(format(start, "%b %d"), " - ", format(end, "%b %d, %Y"))
  })
  
  output$caloriesBox <- renderValueBox({
    total <- sum(filteredData()$calories, na.rm = TRUE)
    valueBox(
      paste0(total, " / ", goals$calories), "Weekly Calories", icon = icon("fire"),
      color = ifelse(total > goals$calories, "red", "green")
    )
  })
  
  output$proteinBox <- renderValueBox({
    total <- sum(filteredData()$protein, na.rm = TRUE)
    valueBox(
      paste0(total, " / ", goals$protein, "g"), "Weekly Protein", icon = icon("drumstick-bite"),
      color = ifelse(total >= goals$protein, "green", "aqua")
    )
  })
  
  output$workoutBox <- renderValueBox({
    total <- sum(filteredData()$workout, na.rm = TRUE)
    valueBox(
      paste0(total, " / ", goals$workouts), "Workouts", icon = icon("dumbbell"),
      color = ifelse(total >= goals$workouts, "green", "aqua")
    )
  })
  
  output$cardioBox <- renderValueBox({
    total <- sum(filteredData()$cardio, na.rm = TRUE)
    valueBox(
      paste0(total, " / ", goals$cardio), "Cardio Sessions", icon = icon("heartbeat"),
      color = ifelse(total >= goals$cardio, "green", "aqua")
    )
  })
  
  output$workoutPlot <- renderPlot({
    data <- filteredData()
    ggplot(data |> drop_na(workout_type) |> filter(workout_type != "NA"), aes(x = wday(date, label = TRUE), y = workout, fill = workout_type)) +
      geom_col() +
      scale_fill_viridis_d("Type", option = "viridis") +
      theme_minimal(base_size = 12) +
      labs(x = "Date", y = "Number of Workouts")
  })
  
  output$cardioPlot <- renderPlot({
    data <- filteredData()
    ggplot(data |> drop_na(cardio_type) |> filter(cardio_type != "NA"), aes(x = wday(date, label = TRUE), y = cardio, fill = cardio_type)) +
      geom_col() +
      scale_fill_viridis_d("Type", option = "cividis") +
      theme_minimal(base_size = 12) +
      labs(x = "Date", y = "Number of Cardio Sessions")
  })
  
  output$caloriePlot <- renderPlot({
    data <- filteredData()
    ggplot(data, aes(x = wday(date, label = TRUE), y = calories)) +
      geom_col(fill = "#00aaff") +
      geom_hline(yintercept = 1800, colour = "firebrick3") +
      theme_minimal(base_size = 12) +
      labs(x = "Date", y = "Calories")
  })
  
  output$proteinPlot <- renderPlot({
    data <- filteredData()
    ggplot(data, aes(x = wday(date, label = TRUE), y = protein)) +
      geom_col(fill = "#ffaa00") +
      geom_hline(yintercept = 100, colour = "firebrick3") +
      theme_minimal(base_size = 12) +
      labs(x = "Date", y = "Protein (g)")
  })
  
  output$dataTable <- renderDT({
    datatable(refreshData(), options = list(pageLength = 10))
  })
  
  output$downloadData <- downloadHandler(
    filename = function() { paste0("fitness_data-", Sys.Date(), ".csv") },
    content = function(file) {
      write.csv(refreshData(), file, row.names = FALSE)
    }
  )
  
  # Achievements ----
  
  achievement_data <- reactive({
    data <- refreshData()
    list(
      workouts = sum(data$workout, na.rm = TRUE),
      cardio = sum(data$cardio, na.rm = TRUE),
      days_logged = length(unique(data$date)),
      push = sum(data$workout_type == "Push", na.rm = TRUE),
      pull = sum(data$workout_type == "Pull", na.rm = TRUE),
      legs = sum(data$workout_type == "Legs", na.rm = TRUE),
      treadmill = sum(data$cardio_type == "Treadmill", na.rm = TRUE),
      rowing = sum(data$cardio_type == "Rowing", na.rm = TRUE),
      bike = sum(data$cardio_type == "Bike", na.rm = TRUE)
    )
  })
  
  # Function to quickly generate valueBoxes
  createBox <- function(id, value, goal, label, icon_name) {
    renderValueBox({
      color <- ifelse(value >= goal, "green", "aqua")
      valueBox(
        paste0(value, " / ", goal),
        label,
        icon = icon(icon_name),
        color = color
      )
    })
  }
  
  # Register achievement boxes
  output$workouts10 <- createBox("workouts10", achievement_data()$workouts, 10, "10 Workouts", "dumbbell")
  output$workouts25 <- createBox("workouts25", achievement_data()$workouts, 25, "25 Workouts", "dumbbell")
  output$workouts50 <- createBox("workouts50", achievement_data()$workouts, 50, "50 Workouts", "dumbbell")
  
  output$cardio10 <- createBox("cardio10", achievement_data()$cardio, 10, "10 Cardio Sessions", "heartbeat")
  output$cardio25 <- createBox("cardio25", achievement_data()$cardio, 25, "25 Cardio Sessions", "heartbeat")
  output$cardio50 <- createBox("cardio50", achievement_data()$cardio, 50, "50 Cardio Sessions", "heartbeat")
  
  output$days7 <- createBox("days7", achievement_data()$days_logged, 7, "7 Days Logged", "calendar")
  output$days30 <- createBox("days30", achievement_data()$days_logged, 30, "30 Days Logged", "calendar")
  output$days100 <- createBox("days100", achievement_data()$days_logged, 100, "100 Days Logged", "calendar")
  
  output$push5 <- createBox("push5", achievement_data()$push, 5, "5 Push Workouts", "arrow-up")
  output$pull5 <- createBox("pull5", achievement_data()$pull, 5, "5 Pull Workouts", "arrow-down")
  output$legs5 <- createBox("legs5", achievement_data()$legs, 5, "5 Legs Workouts", "running")
  
  output$treadmill5 <- createBox("treadmill5", achievement_data()$treadmill, 5, "5 Treadmill Sessions", "road")
  output$rowing5 <- createBox("rowing5", achievement_data()$rowing, 5, "5 Rowing Sessions", "water")
  output$bike5 <- createBox("bike5", achievement_data()$bike, 5, "5 Bike Sessions", "bicycle")
  
  

  
  
}









shinyApp(ui, server)
