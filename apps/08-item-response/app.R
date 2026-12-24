library(shiny)

ui <- fluidPage(
  titlePanel("Item characteristic curves (2PL model)"),
  sidebarLayout(
    sidebarPanel(
      h4("Item 1 (blue)"),
      sliderInput("a1", "Discrimination (a)", min = 0.2, max = 3, value = 1, step = 0.1),
      sliderInput("b1", "Difficulty (b)", min = -3, max = 3, value = 0, step = 0.1),
      h4("Item 2 (orange)"),
      sliderInput("a2", "Discrimination (a)", min = 0.2, max = 3, value = 2, step = 0.1),
      sliderInput("b2", "Difficulty (b)", min = -3, max = 3, value = 1, step = 0.1)
    ),
    mainPanel(
      tabsetPanel(
        tabPanel("Item characteristic curves", plotOutput("icc")),
        tabPanel("Item information", plotOutput("information"))
      )
    )
  )
)

theta <- seq(-4, 4, by = 0.05)
p_2pl <- function(theta, a, b) plogis(a * (theta - b))

server <- function(input, output) {

  # Each column is one item
  p <- reactive({
    cbind(p_2pl(theta, input$a1, input$b1),
          p_2pl(theta, input$a2, input$b2))
  })

  output$icc <- renderPlot({
    matplot(theta, p(), type = "l", lty = 1, lwd = 3, col = c("#0072B2", "#D55E00"),
            ylim = c(0, 1), xlab = "Ability or trait level (theta)",
            ylab = "Probability of endorsing the item")
    abline(h = 0.5, lty = 2, col = "grey60")
  })

  output$information <- renderPlot({
    a <- c(input$a1, input$a2)
    info <- sweep(p() * (1 - p()), 2, a^2, "*")
    matplot(theta, info, type = "l", lty = 1, lwd = 3, col = c("#0072B2", "#D55E00"),
            xlab = "Ability or trait level (theta)", ylab = "Item information")
  })
}

shinyApp(ui = ui, server = server)
