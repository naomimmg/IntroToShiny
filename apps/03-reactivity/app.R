library(shiny)

ui <- fluidPage(
  titlePanel("One sample, two outputs"),

  sidebarLayout(
    sidebarPanel(
      sliderInput("n", "Sample size", min = 5, max = 200, value = 30),
      sliderInput("bins", "Number of bins", min = 5, max = 30, value = 10),
      actionButton("draw", "Draw a new sample")
    ),
    mainPanel(
      plotOutput("histogram"),
      textOutput("summary")
    )
  )
)

server <- function(input, output) {

  # The sample is drawn ONCE and shared by both outputs.
  # It is redrawn when the button is clicked, not when a slider moves.
  scores <- reactive({
    rnorm(n = input$n, mean = 100, sd = 15)
  }) |>
    bindEvent(input$draw, ignoreNULL = FALSE)

  output$histogram <- renderPlot({
    hist(scores(), breaks = input$bins, col = "steelblue", border = "white",
         main = "Simulated IQ scores", xlab = "IQ")
  })

  output$summary <- renderText({
    paste0("n = ", length(scores()),
           ", M = ", round(mean(scores()), 2),
           ", SD = ", round(sd(scores()), 2))
  })
}

shinyApp(ui = ui, server = server)
