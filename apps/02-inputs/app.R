library(shiny)
library(ggplot2)

colour_name <- c("purple", "blue", "orange", "I have no favourite colour")

ui <- fluidPage(
  titlePanel("A tour of inputs and outputs"),

  sidebarLayout(
    sidebarPanel(
      # text
      textInput("name", "What's your name?"),
      # numbers
      numericInput("number", "Choose a number", value = 5, min = 0, max = 100),
      sliderInput("size", "Point size", min = 1, max = 8, value = 3),
      # choose from a list
      selectInput("colour", "What's your favourite colour?", choices = colour_name),
      # yes or no
      checkboxInput("line", "Add a regression line", value = FALSE)
    ),

    mainPanel(
      textOutput("sentence"),
      plotOutput("plot", brush = "plot_brush"),
      p("Click and drag over some points to see which cars they are:"),
      tableOutput("selected")
    )
  )
)

server <- function(input, output) {

  output$sentence <- renderText({
    paste0(input$name, " chose the number ", input$number,
           " and the colour: ", input$colour)
  })

  output$plot <- renderPlot({
    point_colour <- if (input$colour == "I have no favourite colour") "black" else input$colour

    p <- ggplot(mtcars, aes(x = wt, y = mpg)) +
      geom_point(size = input$size, colour = point_colour) +
      labs(x = "Weight (1000 lbs)", y = "Miles per gallon") +
      theme_minimal(base_size = 15)

    if (input$line) {
      p <- p + geom_smooth(method = "lm", formula = y ~ x, colour = "black")
    }
    p
  })

  output$selected <- renderTable({
    brushedPoints(mtcars, input$plot_brush)
  }, rownames = TRUE)
}

shinyApp(ui = ui, server = server)
