library(shiny)

ui <- fluidPage(
  titlePanel("What does an odds ratio look like?"),
  sidebarLayout(
    sidebarPanel(
      sliderInput("b0", "Intercept (log odds when X = 0)", min = -3, max = 3, value = 0, step = 0.1),
      sliderInput("or", "Odds ratio for X", min = 0.2, max = 5, value = 2, step = 0.1),
      sliderInput("x", "Compare X with X + 1, starting at X =", min = -4, max = 3, value = 0, step = 0.5)
    ),
    mainPanel(
      plotOutput("curve"),
      tableOutput("comparison"),
      textOutput("sentence")
    )
  )
)

server <- function(input, output) {

  b1 <- reactive(log(input$or))
  prob <- reactive(plogis(input$b0 + b1() * c(input$x, input$x + 1)))
  odds <- reactive(prob() / (1 - prob()))

  output$curve <- renderPlot({
    curve(plogis(input$b0 + b1() * x), from = -4, to = 4, ylim = c(0, 1), lwd = 3,
          col = "steelblue", xlab = "X", ylab = "Predicted probability")
    points(c(input$x, input$x + 1), prob(), pch = 19, cex = 1.8, col = "#D55E00")
  })

  output$comparison <- renderTable({
    data.frame(X = c(input$x, input$x + 1), Probability = prob(), Odds = odds())
  }, digits = 3)

  output$sentence <- renderText({
    paste0("The odds are multiplied by ", round(odds()[2] / odds()[1], 2),
           ", and the probability changes by ", round(prob()[2] - prob()[1], 3),
           ". Move the X slider: which of the two stays the same?")
  })
}

shinyApp(ui = ui, server = server)
