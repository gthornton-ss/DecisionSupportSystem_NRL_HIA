### Shiny App for HIA protocol DSS

# Load Packages
library(shiny)
library(tidyverse)

# Example data frame
concussion_data <- read_csv("/home/gthornton1999/VU/4. Decision Making/DecisionSupportSystem/Assignment_3_Eg_Data - Sheet1.csv")
# remove my calculation columns
concussion_data <- concussion_data %>% 
  subset(select = -c(...10,...11))
# rename columns
colnames(concussion_data) <- c(
  "Player",
  "Date",
  "SCAT_Score",
  "Symptom_Score",
  "LOC",
  "Previous_Concussions",
  "Balance_Error_Score",
  "Headache_Severity",
  "Outcome"
)

# load in logistic regression model
# from r script file
log_model <- readRDS("logistic_model.rds")


## Shiny App

# Define UI
ui <- fluidPage(
  titlePanel("HIA Decision Support System: Concussion Monitoring Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("player", "Select Player:", choices = unique(concussion_data$Player)),
      dateInput("new_date", "Date of Assessment:", value = Sys.Date()),
      numericInput("new_scat", "SCAT Score (0–30):", value = NA, min = 0, max = 30),
      numericInput("new_symptom", "Symptom Score (0–22):", value = NA, min = 0, max = 22),
      selectInput("new_loc", "Loss of Consciousness (LOC):", choices = c("Yes", "No")),
      numericInput("new_prev_conc", "Previous Concussions (0–5):", value = 0, min = 0, max = 5),
      numericInput("new_balance", "Balance Error Score (0–10):", value = NA, min = 0, max = 10),
      numericInput("new_headache", "Headache Severity (0–10):", value = NA, min = 0, max = 10),
      
      
      actionButton("add_entry", "Add Entry"),
      hr(),
      textInput("new_note", "Add medical note (optional):", ""),
      actionButton("add_note", "Add Note"),
      downloadButton("download_report", "Download Player Report")
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Player Info",
                 h3(textOutput("selected_player")),
                 tableOutput("player_data"),
                 verbatimTextOutput("risk_level"),
                 h4("Predicted Concussion Risk"),
                 verbatimTextOutput("model_prediction"),
                 p(em("*This prediction is for informational purposes only and should not replace professional medical evaluation*")),
                 h4("Medical History Notes"),
                 verbatimTextOutput("history_notes")
        ),
        tabPanel("About",
                 p("This dashboard supports concussion risk monitoring based on SCAT scores, symptom tracking and medical notes."),
                 p("Note: This is a statistical prediction and should not replace professional clinical judgment.")
        )
      )
    )
  )
)


# Define Server logic
server <- function(input, output, session) {
  
  updated_data <- reactiveVal(concussion_data)
  notes <- reactiveValues(data = list())
  
  observeEvent(input$add_entry, {
    req(input$player, input$new_scat, input$new_symptom, input$new_loc,
        input$new_prev_conc, input$new_balance, input$new_headache, input$new_outcome)
    
    new_row <- data.frame(
      Player = input$player,
      Date = as.character(input$new_date),
      SCAT_Score = input$new_scat,
      Symptom_Score = input$new_symptom,
      LOC = input$new_loc,
      Previous_Concussions = input$new_prev_conc,
      Balance_Error_Score = input$new_balance,
      Headache_Severity = input$new_headache,
      Outcome = input$new_outcome,
      stringsAsFactors = FALSE
    )
    
    current <- updated_data()
    updated_data(rbind(current, new_row))
  })
  
  output$selected_player <- renderText({
    paste("Player:", input$player)
  })
  
  output$player_data <- renderTable({
    req(input$player)
    updated_data()[updated_data()$Player == input$player, ]
  })
  
  output$risk_level <- renderText({
    latest_score <- input$new_scat
    if (is.na(latest_score)) {
      return("No recent SCAT score entered.")
    } else if (latest_score < 15) {
      return("High risk of concussion - Should not return to the field of play.")
    } else if (latest_score < 25) {
      return("Moderate risk of concussion - May return to the field of play but be monitored closely.")
    } else {
      return("Low risk of concussion - May return to the field of play.")
    }
  })
  
  output$model_prediction <- renderText({
    req(input$new_scat, input$new_symptom, input$new_loc, input$new_prev_conc, 
        input$new_balance, input$new_headache)
    
    loc_numeric <- ifelse(input$new_loc == "Yes", 1, 0)
    
    new_data <- data.frame(
      SCAT_Score = input$new_scat,
      Symptom_Score = input$new_symptom,
      LOC = factor(input$new_loc, levels = c("Yes", "No")),
      Previous_Concussions = input$new_prev_conc,
      Balance_Error_Score = input$new_balance,
      Headache_Severity = input$new_headache
    )
    
    prob <- predict(log_model, newdata = new_data, type = "response")
    
    if (prob > 0.5) {
      paste0("Prediction: Concussed (", round(prob * 100, 1), "% probability)")
    } else {
      paste0("Prediction: Not Concussed (", round((1 - prob) * 100, 1), "% probability)")
    }
  })
  
  observeEvent(input$add_note, {
    if (input$player != "" && input$new_note != "") {
      player_notes <- notes$data[[input$player]]
      notes$data[[input$player]] <- c(player_notes, input$new_note)
    }
  })
  
  #hisotry notes
  output$history_notes <- renderText({
    req(input$player)
    player_notes <- notes$data[[input$player]]
    if (is.null(player_notes)) {
      return("No notes available.")
    } else {
      paste("-", player_notes, collapse = "\n- ")
    }
  })
  
  #downlaod report
  output$download_report <- downloadHandler(
    filename = function() {
      paste0("Player_Report_", input$player, ".csv")
    },
    content = function(file) {
      player_data <- updated_data()[updated_data()$Player == input$player, ]
      write.csv(player_data, file, row.names = FALSE)
    }
  )
}


# Run the Shiny App
shinyApp(ui, server)


