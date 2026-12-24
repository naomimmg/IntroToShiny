library(shiny)
library(ggplot2)

# Work that doesn't need Shiny goes in ordinary functions, so it can be tested in the console

# Percentile bootstrap CI for a difference between two independent means
boot_ci <- function(a, b, level, R) {
  means_a <- colMeans(matrix(sample(a, length(a) * R, replace = TRUE), ncol = R))
  means_b <- colMeans(matrix(sample(b, length(b) * R, replace = TRUE), ncol = R))
  alpha <- 1 - level
  unname(quantile(means_b - means_a, probs = c(alpha / 2, 1 - alpha / 2)))
}

# One simulated study: draw two samples and compute the interval
one_study <- function(n, true_diff, level, R) {
  a <- rnorm(n, mean = 0, sd = 1)
  b <- rnorm(n, mean = true_diff, sd = 1)
  ci <- boot_ci(a, b, level, R)
  data.frame(MeanDiff = mean(b) - mean(a), Lower = ci[1], Upper = ci[2])
}

ui <- fluidPage(
  titlePanel("Confidence Interval Coverage"),
  sidebarLayout(
    sidebarPanel(
      numericInput("true_diff", "Population mean difference", value = 0, step = 0.1),
      numericInput("level", "Confidence level (%)", value = 95, min = 50, max = 99),
      sliderInput("n", "Sample size per group", min = 5, max = 300, value = 30, step = 5),
      sliderInput("sims", "Number of simulated studies", min = 10, max = 100, value = 50, step = 10),
      numericInput("R", "Number of bootstrap samples", value = 1000, min = 10, max = 5000),
      actionButton("go", "Run simulation", class = "btn-primary")
    ),
    mainPanel(
      h4(textOutput("coverage")),
      plotOutput("coverage_plot", height = "550px")
    )
  )
)

server <- function(input, output) {

  results <- reactive({
    # Check the inputs before doing any work
    validate(
      need(input$true_diff, "Please enter a population mean difference."),
      need(input$level >= 50 && input$level <= 99, "The confidence level must be between 50 and 99."),
      need(input$R >= 10 && input$R <= 5000, "Please choose between 10 and 5000 bootstrap samples.")
    )

    studies <- lapply(seq_len(input$sims), function(i) {
      one_study(input$n, input$true_diff, input$level / 100, input$R)
    })
    dat <- do.call(rbind, studies)
    dat$Study <- seq_len(input$sims)
    dat$Covered <- dat$Lower <= input$true_diff & dat$Upper >= input$true_diff
    # Keep the true value with the results, so the plot always matches the simulation
    list(data = dat, true_diff = input$true_diff, level = input$level)
  }) |>
    bindEvent(input$go, ignoreNULL = FALSE)

  output$coverage <- renderText({
    covered <- results()$data$Covered
    paste0(sum(covered), " of ", length(covered), " intervals (",
           round(100 * mean(covered), 1), "%) contain the true difference. ",
           "The target is ", results()$level, "%.")
  })

  output$coverage_plot <- renderPlot({
    ggplot(results()$data, aes(y = Study, colour = Covered)) +
      geom_segment(aes(x = Lower, xend = Upper, yend = Study), linewidth = 1) +
      geom_point(aes(x = MeanDiff), size = 2) +
      geom_vline(xintercept = results()$true_diff, linetype = "dashed") +
      scale_colour_manual(values = c("TRUE" = "#0072B2", "FALSE" = "#D55E00"),
                          labels = c("TRUE" = "Yes", "FALSE" = "No")) +
      labs(x = "Mean difference", y = "Simulated study", colour = "Contains the true difference?") +
      theme_minimal(base_size = 15) +
      theme(legend.position = "top")
  })
}

shinyApp(ui = ui, server = server)
