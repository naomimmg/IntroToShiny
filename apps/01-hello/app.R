library(shiny)

# 1. The UI: what the user sees
ui <- fluidPage(
  titlePanel("My first app"),
  textInput(inputId = "name", label = "What's your name?"),
  textOutput(outputId = "greeting")
)

# 2. The server: what R does in the background
server <- function(input, output) {
  output$greeting <- renderText({
    paste0("Hello ", input$name, "!")
  })
}

# 3. Put the two together and run the app
shinyApp(ui = ui, server = server)
