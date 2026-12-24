library(shiny)
library(ggplot2)

# Put your data and any helper functions here, before the ui

ui <- fluidPage(
  titlePanel("Give your app a title"),
  sidebarLayout(
    sidebarPanel(
      # inputs go here, separated by commas
      sliderInput("n", "Sample size", min = 10, max = 500, value = 100)
    ),
    mainPanel(
      # outputs go here, separated by commas
      plotOutput("plot")
    )
  )
)

server <- function(input, output) {

  output$plot <- renderPlot({
    dat <- data.frame(score = rnorm(input$n))
    ggplot(dat, aes(x = score)) +
      geom_histogram(bins = 20, fill = "steelblue", colour = "white") +
      theme_minimal(base_size = 15)
  })
}

shinyApp(ui = ui, server = server)
