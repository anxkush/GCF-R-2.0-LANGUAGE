library(shiny)

decision_model <- readRDS("decision_model.rds")

# UI
ui <- fluidPage(
  tags$head(
    tags$link(
      rel = "stylesheet",
      href = "style.css"
    )
  ),
  
  div(
    class = "page-container",
    
    div(
      class = "header-section",
      div(class = "brand", "FOODPREDICT"),
      h1("Food Delivery Delay Prediction"),
      p("Enter your delivery details and then predict your order")
    ),
    
    # Prediction Form
    div(
      class = "form-card",
      h2("Delivery Prediction"),
      p(
        class = "form-description",
        "Please provide the details below to predict"
      ),
      
      div(
        class = "form-grid",
        
        div(
          class = "form-group",
          numericInput(
            "distance",
            "Distance[Km]",
            value = 3,
            min = 0
          )
        ),
        
        div(
          class = "form-group",
          selectInput(
            "traffic",
            "Traffic Level",
            choices = c("Low", "Medium", "High")
          )
        ),
        
        div(
          class = "form-group",
          selectInput(
            "weather",
            "Weather",
            choices = c("Cloudy", "Rainy", "Sunny")
          )
        ),
        
        div(
          class = "form-group",
          selectInput(
            "vehicle",
            "Vehicle Type",
            choices = c("Bike", "Scooter", "Car")
          )
        ),
        
        div(
          class = "form-group",
          numericInput(
            "preparation",
            "Preparation Time",
            value = 20,
            min = 0
          )
        ),
        
        div(
          class = "form-group",
          numericInput(
            "experience",
            "Partner Experience (years)",
            value = 2,
            min = 0
          )
        ),
        
        div(
          class = "form-group full-width",
          selectInput(
            "priority",
            "Order Priority",
            choices = c("Normal", "Express")
          )
        ),
        
        actionButton(
          "predict",
          "Predict Delivery Status",
          class = "predict-button"
        ),
        
        uiOutput("prediction_result")
      )
    )
  )
)

# Server
server <- function(input, output) {
  prediction_result <- reactiveVal(NULL)
  
  observeEvent(input$predict, {
    new_order <- data.frame(
      Distance_km = input$distance,
      Traffic_Level = factor(
        input$traffic,
        levels = decision_model$xlevels$Traffic_Level
      ),
      Weather = factor(
        input$weather,
        levels = decision_model$xlevels$Weather
      ),
      Vehicle_Type = factor(
        input$vehicle,
        levels = decision_model$xlevels$Vehicle_Type
      ),
      Preparation_Time = input$preparation,
      Partner_Experience = input$experience,
      Order_Priority = factor(
        input$priority,
        levels = decision_model$xlevels$Order_Priority
      )
    )
    
    result <- predict(decision_model, newdata = new_order, type = "class")
    prediction_result(as.character(result))
  })
  
  output$prediction_result <- renderUI({
    result <- prediction_result()
    
    if (is.null(result)) {
      div(
        "Your Prediction will appear here"
      )
    } else if (result == "Delayed") {
      div(
        h3("Delivery maybe delayed")
      )
    } else if (result == "On_Time") {
      div(
        h3("Your Delivery will be on Time")
      )
    } else {
      div(
        h4("Enter valid data")
      )
    }
  })
}

# Run Application
shinyApp(ui = ui, server = server)
