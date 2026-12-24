library(shiny)

# Made-up scores ("logits") for the word that follows this sentence
sentence <- "Before the exam, the student felt very"
logits <- c(anxious = 3.0, nervous = 2.7, prepared = 1.8, tired = 1.5, happy = 0.6, purple = -2.0)

ui <- fluidPage(
  titlePanel("How does a language model choose the next word?"),
  sidebarLayout(
    sidebarPanel(
      sliderInput("temperature", "Temperature", min = 0.1, max = 3, value = 1, step = 0.1),
      actionButton("generate", "Generate a word", class = "btn-primary"),
      actionButton("reset", "Start over")
    ),
    mainPanel(
      h4(textOutput("completed")),
      plotOutput("probabilities"),
      strong("Words generated so far"),
      textOutput("history")
    )
  )
)

server <- function(input, output) {

  probs <- reactive({
    scaled <- exp(logits / input$temperature)
    scaled / sum(scaled)
  })

  # reactiveVal() stores something the app needs to remember
  words <- reactiveVal(character(0))

  observeEvent(input$generate, {
    new_word <- sample(names(logits), size = 1, prob = probs())
    words(c(words(), new_word))
  })

  observeEvent(input$reset, words(character(0)))

  output$completed <- renderText({
    paste(sentence, if (length(words()) > 0) tail(words(), 1) else "...")
  })

  output$probabilities <- renderPlot({
    bars <- barplot(probs(), ylim = c(0, 1.05), col = "steelblue", border = NA,
                    ylab = "Probability of being chosen")
    text(bars, probs() + 0.04, labels = sprintf("%.2f", probs()))
  })

  output$history <- renderText({
    if (length(words()) == 0) "None yet" else paste(words(), collapse = ", ")
  })
}

shinyApp(ui = ui, server = server)
