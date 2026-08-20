library(shiny)

# Read the shelter data
shelter_data <- read.csv("kaggle_shelter_data.csv")

# Create status based on occupancy
shelter_data$Status <- ifelse(
  shelter_data$occupancy_rate >= 100, "Overcrowded",
  ifelse(shelter_data$occupancy_rate >= 80, "Nearly Full", "Available")
)

# Create risk level
shelter_data$RiskLevel <- ifelse(
  shelter_data$occupancy_rate >= 90, "High",
  ifelse(shelter_data$occupancy_rate >= 70, "Medium", "Low")
)

# AI recommendation
shelter_data$Recommendation <- ifelse(
  shelter_data$occupancy_rate >= 100,
  "Open additional shelter immediately",
  ifelse(
    shelter_data$occupancy_rate >= 80,
    "Redirect people to nearby shelters",
    "Capacity available"
  )
)

# AI status
shelter_data$AI_Status <- shelter_data$RiskLevel
# Calculate Utilization
shelter_data$Utilization <-
  (shelter_data$CurrentOccupancy /
     shelter_data$Capacity) * 100

# Risk Level
shelter_data$RiskLevel <- ifelse(
  shelter_data$Utilization >= 100,
  "High Risk",
  ifelse(
    shelter_data$Utilization >= 90,
    "Medium Risk",
    "Low Risk"
  )
)
# User Interface
ui <- fluidPage(

    titlePanel("🏠 AI Disaster Shelter Capacity Planner"),

    h3("Shelter Information"),

fluidRow(
  column(3,
         wellPanel(
           h4("Available"),
           textOutput("available")
         )
  ),

  column(3,
         wellPanel(
           h4("Nearly Full"),
           textOutput("nearlyfull")
         )
  ),

  column(3,
         wellPanel(
           h4("Overcrowded"),
           textOutput("overcrowded")
         )
  ),

  column(3,
         wellPanel(
           h4("Total Shelters"),
           textOutput("total")
         )
  )
),

br(),

tableOutput("shelterTable"),

br(),

plotOutput("bedsPlot", height = "400px"),

)

# Server
server <- function(input, output) {
  output$available <- renderText({
    sum(shelter_data$AI_Status == "Available")
  })

  output$nearlyfull <- renderText({
    sum(shelter_data$AI_Status == "Nearly Full")
  })

  output$overcrowded <- renderText({
    sum(shelter_data$AI_Status == "Overcrowded")
  })

  output$total <- renderText({
    nrow(shelter_data)
  })
  output$shelterTable <- renderTable({
    shelter_data
})
  output$bedsPlot <- renderPlot({

  barplot(
    shelter_data$AvailableBeds,
    names.arg = shelter_data$ShelterName,
    col = "skyblue",
    las = 2,
    main = "Available Beds in Each Shelter",
    ylab = "Beds Available"
  )

})



}

# Run App
shinyApp(ui = ui, server = server)
