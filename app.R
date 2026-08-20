library(shiny)
library(plotly)
library(DT)

# Read Data
shelter_data <- read.csv("kaggle_shelter_data.csv")

# Rename Kaggle columns
names(shelter_data)[names(shelter_data)=="shelter_name"] <- "ShelterName"
names(shelter_data)[names(shelter_data)=="city"] <- "Location"
names(shelter_data)[names(shelter_data)=="total_capacity"] <- "Capacity"
names(shelter_data)[names(shelter_data)=="occupied_beds"] <- "CurrentOccupancy"
names(shelter_data)[names(shelter_data)=="available_beds"] <- "BedsAvailable"
names(shelter_data)[names(shelter_data)=="occupancy_rate"] <- "Utilization"

# Create extra columns
shelter_data$Status <- ifelse(
  shelter_data$Utilization >= 100, "Overcrowded",
  ifelse(shelter_data$Utilization >= 80, "Nearly Full", "Available")
)

shelter_data$RiskLevel <- ifelse(
  shelter_data$Utilization >= 90, "High",
  ifelse(shelter_data$Utilization >= 70, "Medium", "Low")
)

shelter_data$AI_Status <- shelter_data$RiskLevel

shelter_data$Recommendation <- ifelse(
  shelter_data$Utilization >= 90,
  "Open additional shelter immediately",
  ifelse(
    shelter_data$Utilization >= 80,
    "Redirect people to nearby shelters",
    "Capacity available"
  )
)

ui <- fluidPage(

  tags$head(

  tags$link(
    rel = "stylesheet",
    type = "text/css",
    href = "style.css"
  ),

  tags$script(HTML("
    $(document).on('init.dt', function(e, settings) {

      var table = $(settings.nTable);

      var select = table
        .closest('.dataTables_wrapper')
        .find('.dataTables_length select');

      select.replaceWith(
        '<input type=\"number\" class=\"custom-page-length\" value=\"5\" min=\"1\" max=\"1000\" style=\"width:60px; margin:0 5px;\">'
      );

      table.closest('.dataTables_wrapper')
        .on('change', '.custom-page-length', function() {

          var value = parseInt($(this).val());

          if (value > 0) {
            table.DataTable().page.len(value).draw();
          }

        });

    });
  "))

),

  fluidRow(

    # ==========================
    # Sidebar
    # ==========================

    column(
      width = 2,

      div(
        class = "sidebar",

        h2("Shelter Planner"),

        br(),

        actionButton("dashboard", "Dashboard",
             class = "menu-btn"),

        br(),
        br(),

        actionButton("details", "Shelters",
             class = "menu-btn"),

        br(),
        br(),

        actionButton("analytics", "Analytics",
             class = "menu-btn"),

        br(),
        br(),

        actionButton("alerts", "Alerts",
             class = "menu-btn")
      )
    ),

    # ==========================
    # Main Dashboard
    # ==========================

    column(
      width = 10,

      h1(class="title",
         "AI Disaster Shelter Capacity Planner"),

      br(),

      fluidRow(

        column(
          3,

          div(
            class="card card-blue",

            h3("Available"),

            h1(textOutput("available"))
          )

        ),

        column(
          3,

          div(
            class="card card-green",

            h3("Nearly Full"),

            h1(textOutput("nearlyfull"))
          )

        ),

        column(
          3,

          div(
            class="card card-orange",

            h3("Overcrowded"),

            h1(textOutput("over"))
          )

        ),

        column(
          3,

          div(
            class="card card-purple",

            h3("Total Shelters"),

            h1(textOutput("total"))
          )

        )

      ),

      br(),

      fluidRow(

        column(
          8,

          div(
            class="panel",

            h3("Shelter Utilization"),

            plotlyOutput("utilizationPlot",
                         height="420px")
          )

        ),

        column(
          4,

          div(
            class="panel",

            h3("AI Recommendation"),

            htmlOutput("recommendation")
          )

        )

      ),

      br(),

      fluidRow(

        column(
          12,

          div(
            class="panel",

            h3("Shelter Details"),

            DTOutput("table")
          )

        )

      )

    )

  )

)
server <- function(input, output, session) {
  output$total <- renderText({
    nrow(shelter_data)
  })

  output$available <- renderText({
    sum(shelter_data$Status == "Available", na.rm = TRUE)
  })

  output$nearlyfull <- renderText({
    sum(shelter_data$Status == "Nearly Full", na.rm = TRUE)
  })

  output$over <- renderText({
    sum(shelter_data$Status == "Overcrowded", na.rm = TRUE)
  })


# Utilization Plot

output$utilizationPlot <- renderPlotly({

  shelter_sorted <- shelter_data[
    order(shelter_data$Utilization),
  ]

  plot_ly(
    shelter_sorted,
    x = ~ShelterName,
    y = ~Utilization,
    type = "bar",
    color = ~RiskLevel,

    colors = c(
      "High" = "#F7B7C3",
      "Medium" = "#FFE5A5",
      "Low" = "#BFE8C1"
    ),

    text = ~paste(
      "<b>", ShelterName, "</b>",
      "<br>Utilization:", Utilization, "%",
      "<br>Status:", AI_Status
    ),

    hoverinfo = "text"

  ) %>%

    layout(

      title = list(
        text = "Shelter Utilization",
        font = list(
          color = "#F3F4F6",
          size = 20
        )
      ),

      xaxis = list(
        title = "",
        color = "#D1D5DB",
        tickfont = list(
          color = "#D1D5DB"
        )
      ),

      yaxis = list(
        title = "Utilization (%)",
        color = "#D1D5DB",
        tickfont = list(
          color = "#D1D5DB"
        ),
        gridcolor = "#3A465A",
        zerolinecolor = "#3A465A"
      ),

      plot_bgcolor = "#243046",
      paper_bgcolor = "#243046",

      font = list(
        color = "#F3F4F6"
      ),

      legend = list(
        font = list(
          color = "#F3F4F6"
        )
      ),

      margin = list(
        l = 60,
        r = 30,
        t = 70,
        b = 100
      )

    )

})

# Recommendation
output$recommendation <- renderUI({

  avg_utilization <- mean(shelter_data$Utilization, na.rm = TRUE)

  if (avg_utilization >= 90) {

    HTML("<h4 style='color:red;'>🚨 Critical: Open additional shelters immediately.</h4>")

  } else if (avg_utilization >= 80) {

    HTML("<h4 style='color:orange;'>⚠️ Nearly Full: Redirect people to nearby shelters.</h4>")

  } else {

    HTML("<h4 style='color:green;'>✅ Capacity Available: Continue normal operations.</h4>")

  }

})
# Data Table
output$table <- renderDT({

  datatable(
    shelter_data[, c(
      "ShelterName",
      "Location",
      "Capacity",
      "CurrentOccupancy",
      "Utilization",
      "RiskLevel",
      "AI_Status",
      "Recommendation"
    )],

    options = list(
    pageLength = 5,
    scrollX = TRUE,
    autoWidth = TRUE
  )
  )

})

}
shinyApp(ui = ui, server = server)