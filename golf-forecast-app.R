## Import libraries
library(shiny)
library(shinythemes)
library(data.table)
library(RCurl)
library(randomForest)

## Read data and explicitly define variable types
weather <- read.csv(text = getURL("https://raw.githubusercontent.com/dataprofessor/data/master/weather-weka.csv"))

# Convert categorical and numeric variables to the correct R types
weather$outlook <- as.factor(weather$outlook)
weather$temperature <- as.numeric(weather$temperature)
weather$humidity <- as.numeric(weather$humidity)
weather$windy <- as.factor(weather$windy)
weather$play <- as.factor(weather$play) 

## Build machine learning model
model <- randomForest(play ~ ., data = weather, ntree = 500, mtry = 4, importance = TRUE)

# -------------------------------------------------------------------------------

## User interface
ui <- fluidPage(theme = shinytheme("united"),
                
                ## Page header
                headerPanel('Play Golf?'),
                
                ## Input values
                ## Side bar panel
                sidebarPanel(
                    HTML("<h3>Input parameters</h3>"),
                    
                    selectInput("outlook", label = "Outlook:",
                                choices = list("Sunny" = "sunny", "Overcast" = "overcast", "Rainy" = "rainy"),
                                selected = "Rainy"),
                    sliderInput("temperature", label = "Temperature:",
                                min = 64, max = 86,
                                value = 75),
                    sliderInput("humidity", label = "Humidity:",
                                min = 65, max = 96,
                                value = 80),
                    selectInput("windy", label = "Windy:",
                                choices = list("Yes" = "TRUE", "No" = "FALSE"),
                                selected = "TRUE"),
                    
                    actionButton("submitbutton", "Submit", class = "btn btn-primary")
                ),
                
                ## Main panel
                ## Show 2 outputs from server are contents and tabledata
                mainPanel(
                    tags$label(h2('Status and Output')), # Status/Output Text Box
                    verbatimTextOutput('contents'),
                    tableOutput('tabledata') # Prediction results table
                    
                )
)

# -------------------------------------------------------------------------------

# Server
server <- function(input, output, session) {
    
    ## Input Data
    datasetInput <- reactive({
        
        # Create data frame using 4 user input parameters from the web app
        df <- data.frame(
            outlook = input$outlook,
            temperature = input$temperature,
            humidity = input$humidity,
            windy = input$windy,
            play = "No"
        )
        

        test <- data.frame(
            outlook = factor(df$outlook, levels = c("overcast", "rainy", "sunny")),
            temperature = as.numeric(df$temperature),
            humidity = as.numeric(df$humidity),
            windy = factor(df$windy, levels = c("FALSE", "TRUE")),
            play = as.factor(df$play)
        )
        
        # Perform Prediction
        Output <- data.frame(
            Prediction = predict(model, test),
            round(predict(model, test, type = "prob"), 3)
        )
        return(Output)
        
    })
    
    ## Transfer prediction results to be displayed in the main panel of UI
    ## Generate 2 outputs contents and table
    output$contents <- renderPrint({
        if (input$submitbutton > 0) {
            isolate("Calculation completed.")
        } else {
            return("Server is ready for calculation.")
        }
    })
    
    ## Prediction results table
    output$tabledata <- renderTable({
        if (input$submitbutton > 0) {
            isolate(datasetInput())
        }
    })
    
}

# Create the shiny app
shinyApp(ui = ui, server = server)