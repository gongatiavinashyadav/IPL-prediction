
library(shiny)
library(plotly)
library(ggplot2)
library(dplyr)
library(readr)
library(randomForest)


# Load Kaggle datasets (ensure they are in the same folder)
matches <- read_csv("C:/Users/Avinash yadav/OneDrive/Desktop/project1111/matches.csv")
deliveries <- read_csv("C:/Users/Avinash yadav/OneDrive/Desktop/project1111/deliveries.csv")

# Data Cleaning
matches_clean <- matches %>%
  select(season, city, date, team1, team2, toss_winner, toss_decision,
         result, winner, venue) %>%
  filter(!is.na(winner))

# Team Stats
team_stats <- matches_clean %>%
  group_by(season, winner) %>%
  summarise(Total_Wins = dplyr::n(), .groups = "drop")

# Save Cleaned Data
write_csv(matches_clean, "C:/Users/Avinash yadav/OneDrive/Desktop/project1111/ipl/IPL_Matches_Cleaned.csv")
write_csv(team_stats,  "C:/Users/Avinash yadav/OneDrive/Desktop/project1111/ipl/IPL_Team_Stats.csv")



match_data <- matches_clean %>%
  filter(result == "normal") %>%
  select(team1, team2, toss_winner, toss_decision, winner, venue)

# Convert to Factors
cols <- c("team1", "team2", "toss_winner", "toss_decision", "venue", "winner")
match_data[cols] <- lapply(match_data[cols], as.factor)

# Train Model
set.seed(100)
rf_model <- randomForest(
  winner ~ team1 + team2 + toss_winner + toss_decision + venue,
  data = match_data,
  ntree = 100
)

# Save model
saveRDS(rf_model, "C:/Users/Avinash yadav/OneDrive/Desktop/project1111/ipl/ipl_rf_model.rds")



ipl <- matches_clean

# Team performance summary
team_wins <- ipl %>%
  group_by(winner) %>%
  summarise(Total_Wins = dplyr::n(), .groups = "drop") %>%
  arrange(desc(Total_Wins))

# Toss decision impact
toss_effect <- ipl %>%
  mutate(toss_win_match_win = ifelse(toss_winner == winner, "Yes", "No")) %>%
  group_by(toss_decision, toss_win_match_win) %>%
  summarise(Count = dplyr::n(), .groups = "drop")



ui <- fluidPage(
  titlePanel("🏏 IPL Match Prediction Dashboard"),
  
  sidebarLayout(
    sidebarPanel(
      selectInput("team1", "Select Team 1:", unique(match_data$team1)),
      selectInput("team2", "Select Team 2:", unique(match_data$team2)),
      selectInput("toss_winner", "Who won the toss?", unique(match_data$toss_winner)),
      selectInput("toss_decision", "Toss Decision:", unique(match_data$toss_decision)),
      selectInput("venue", "Select Venue:", unique(match_data$venue)),
      actionButton("predict", "Predict Match Winner", class = "btn-success")
    ),
    
    mainPanel(
      h3(textOutput("prediction")),
      br(),
      plotlyOutput("teamPerformancePlot"),
      br(),
      plotlyOutput("tossImpactPlot")
    )
  )
)




server <- function(input, output) {
  model <- readRDS("C:/Users/Avinash yadav/OneDrive/Desktop/project1111/ipl/ipl_rf_model.rds")
  
 
  observeEvent(input$predict, {
    req(input$team1, input$team2, input$toss_winner, input$toss_decision, input$venue)
    
    new_data <- data.frame(
      team1 = factor(input$team1, levels = levels(match_data$team1)),
      team2 = factor(input$team2, levels = levels(match_data$team2)),
      toss_winner = factor(input$toss_winner, levels = levels(match_data$toss_winner)),
      toss_decision = factor(input$toss_decision, levels = levels(match_data$toss_decision)),
      venue = factor(input$venue, levels = levels(match_data$venue))
    )
    
    pred <- predict(model, new_data)
    
    output$prediction <- renderText({
      paste("🏆 Predicted Winner:", as.character(pred))
    })
  })
  
  # Plot 1: Team Performance
  output$teamPerformancePlot <- renderPlotly({
    p <- ggplot(team_wins, aes(x = reorder(winner, Total_Wins), y = Total_Wins)) +
      geom_col(fill = "darkgreen") +
      coord_flip() +
      labs(title = "Overall Team Performance", x = "Team", y = "Total Wins")
    ggplotly(p)
  })
  
  # Plot 2: Toss Impact
  output$tossImpactPlot <- renderPlotly({
    p <- ggplot(toss_effect, aes(x = toss_decision, y = Count, fill = toss_win_match_win)) +
      geom_bar(stat = "identity", position = "dodge") +
      labs(title = "Toss Decision Impact", x = "Toss Decision", y = "Matches")
    ggplotly(p)
  })
}



shinyApp(ui, server)

