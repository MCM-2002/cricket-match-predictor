library(shiny)
library(readxl)
library(shinyWidgets)

# Load your saved model and label encoders
load("final_model.RData")   # should contain objects: final_model, label_encoders

# Load dataset for dropdowns (teams & grounds)
data <- read_excel("C:\\Users\\M-C-S\\OneDrive\\Desktop\\final.xlsx")
teams <- unique(data$first_bat_team)
grounds <- unique(data$ground)

# Helper function to decode model predictions
decode_outcome <- function(pred) {
  if(is.numeric(pred) && (min(pred) >= 0 && max(pred) <= 1)) {
    return(list(
      text = ifelse(pred > 0.5, "Team Batting First Wins", "Team Batting First Loss"),
      prob = pred
    ))
  } else {
    return(list(text = as.character(pred), prob = NA))
  }
}

# ------------------ UI ------------------
ui <- fluidPage(
  
  # Custom CSS for dark theme and modern UI
  tags$head(
    tags$style(HTML("
      body { background-color: #121212; color: #FFFFFF; font-family: 'Segoe UI', sans-serif; }
      .well { background-color: #1E1E1E; border: none; border-radius:10px; padding:20px; }
      h3, h4 { color: #FFD700; }
      .btn-primary { background-color: #FF4500; border-color: #FF4500; }
      .progress-bar { background-color: #00FF7F !important; }
      .card { background-color: #1E1E1E; border: 2px solid #FFD700; border-radius: 10px; padding: 15px; margin-top: 10px; text-align:center; }
      .sidebar .form-group { margin-bottom: 20px; }
      select, input { background-color:#2C2C2C; color:#FFFFFF; border-radius:5px; border:1px solid #FFD700; }
    "))
  ),
  
  # Banner image + title
  div(
    style = "text-align:center; margin-bottom:20px;",
   
    h2("🏏 Cricket Match Outcome Predictor", style = "color:#FFD700; margin-top:10px;")
  ),
  
  sidebarLayout(
    
    # ------------------ Sidebar ------------------
    sidebarPanel(
      selectInput("team1", "Select First Batting Team:", choices = teams, selected = "Sri Lanka"),
      selectInput("team2", "Select Second Batting Team:", choices = setdiff(teams, "Sri Lanka")),
      numericInput("score", "Enter Total Score of First Batting Team:", 
                   value = 150, min = 10, max = 500),
      selectInput("ground", "Select Ground:", choices = grounds),
      actionButton("predict", "Predict Match Result", class = "btn-primary")
    ),
    
    # ------------------ Main Panel ------------------
    mainPanel(
      h3("Prediction Result"),
      uiOutput("result"),
      uiOutput("prediction_card"),
      tags$hr(),
      tags$p("Built by Group 5")
    )
  )
)

# ------------------ Server ------------------
server <- function(input, output, session) {
  
  # Update second team choices based on first team selection
  observe({
    valid_second_teams <- setdiff(teams, input$team1)
    updateSelectInput(session, "team2", choices = valid_second_teams)
  })
  
  observeEvent(input$predict, {
    
    # Validate team selection
    if(input$team1 == input$team2) {
      output$result <- renderUI({
        tags$span("❌ First and Second Batting Teams cannot be the same!",
                  style = "color:red; font-weight:bold; font-size:18px;")
      })
      output$prediction_card <- renderUI(NULL)
      return()
    }
    
    # Encode categorical inputs
    team_encoded <- match(input$team1, label_encoders[["first_bat_team"]]) - 1
    ground_encoded <- match(input$ground, label_encoders[["ground"]]) - 1
    
    # Create new data row for prediction
    new_data <- data.frame(
      first_bat_team = team_encoded,
      score = input$score,
      ground = ground_encoded
    )
    
    # Make prediction using your model
    prediction <- predict(step_model, new_data, type = "response")
    
    # Decode prediction
    outcome <- decode_outcome(prediction)
    
    # Determine color based on outcome
    color <- if(grepl("Wins", outcome$text)) "green" else "red"
    
    # Render styled prediction text
    output$result <- renderUI({
      tags$span(
        paste0("📊 Predicted Outcome: ", outcome$text),
        style = paste0("color:", color, "; font-weight:bold; font-size:24px;")
      )
    })
    
    # Render probability card
    output$prediction_card <- renderUI({
      if(!is.na(outcome$prob)) {
        div(class = "card",
            h4("Winning Probability of First Batting Team:"),
            progressBar(
              id = "winProb",
              value = round(outcome$prob * 100),
              display_pct = TRUE,
              status = "success"
            )
        )
      } else {
        NULL
      }
    })
    
  })
}

# ------------------ Run App ------------------
shinyApp(ui = ui, server = server)
