#to generate any shiny app:
library(shiny)

#to generate visualization: 
library(ggplot2)

#to generate bootstrapped confidence intervals for any estimate:
library(nptest)

ui <- fluidPage( #creates a page with a fluid layout: content adjusts to the size of browser window 
  titlePanel("Confidence Interval Coverage"),
  sidebarLayout(
    sidebarPanel(
      numericInput(inputId = "population_mean_dif", label = "Population Mean Difference", value = 0),
      numericInput(inputId = "confidence_level", label = "Confidence Interval Level (%)", value = 95),
      sliderInput(inputId = "sample_size", label = "Sample Size for Both Distributions",
                  min = 1, max = 300, value = 10, step = 5, animate = T),
      sliderInput(inputId = "num_simulations", label = "Number of Simulations", min = 5, max = 100, value = 10, step = 1, animate = T),
      numericInput(inputId = "bootstrap", label = "Number of Bootstraps", value = 10),
      hr(),
      h4("Descriptive Statistics"),
      tableOutput(outputId = "descriptive_table")
      ),
    mainPanel(
      plotOutput(outputId = "coverage_plot", height = "800px")
    )
  )
)

server <- function(input, output) {
  
  simulation_data <- reactive({
    simulations <- lapply(1:input$num_simulations, function(i) {
     
       statfun <- function(x, data) {
        md <- mean(data[x,2])-mean(data[x,1])          
        return(md)
      }
      
       dat <- data.frame(A = c(rnorm(n = input$sample_size,
                                     mean = 0,
                                     sd = 1)),
                         B = c(rnorm(n = input$sample_size,
                                     mean = input$population_mean_dif,
                                     sd = 1)))
       
      sample_data <- dat
      npbs <- nptest::np.boot(x = 1:input$sample_size, statistic = statfun, data = sample_data, level = input$confidence_level / 100, method = c("perc"), R = input$bootstrap)
      lower_bound <- npbs$perc[1]
      upper_bound <- npbs$perc[2]
      mean_val <- npbs$t0
      coverage <- ifelse(lower_bound <= input$population_mean_dif & upper_bound >= input$population_mean_dif, "Covered", "Not Covered")
      data.frame(MeanDiff = mean_val, Lower = lower_bound, Upper = upper_bound, Coverage = coverage)
    })
    
    simulation_data <- do.call(rbind, simulations)
    simulation_data$Simulation <- rep(1:input$num_simulations, each = 1)
    
    simulation_data
  })
  
  output$coverage_plot <- renderPlot({
    
    simulation_data <- simulation_data()
    
    p <- ggplot2::ggplot(simulation_data, ggplot2::aes(x = MeanDiff, y = Simulation, colour = Coverage)) +
      ggplot2::geom_errorbarh(ggplot2::aes(xmin = Lower, xmax = Upper), height = 0.5) +
      ggplot2::scale_colour_manual(values = c("Covered" = "green", "Not Covered" = "red")) +
      ggplot2::geom_vline(ggplot2::aes(xintercept = input$population_mean_dif), color = "black", linetype = "dashed", linewidth = 1) +
      ggplot2::labs(x = "Mean Difference", y = "Simulation") +
      ggplot2::xlim(input$population_mean_dif - 1.8, input$population_mean_dif + 1.8) +
      ggplot2::theme_minimal()
    
    p + ggplot2::geom_text(ggplot2::aes(x = (Lower + Upper) / 2, label = paste("[", round(Lower, 2), ", ", round(Upper, 2), "]")), 
                  y = simulation_data$Simulation + 0.5, size = 3, color = "black", fontface = "bold")
  })
  
  output$descriptive_table <- renderTable({

    simulation_data <- simulation_data()
    
    coverage_summary <- table(simulation_data$Coverage)
    percentage_covered <- coverage_summary["Covered"] / sum(coverage_summary) * 100
    percentage_not_covered <- coverage_summary["Not Covered"] / sum(coverage_summary) * 100
    data.frame(`Coverage` = c("Covered", "Not Covered"),
               `Percentage` = c(percentage_covered, percentage_not_covered), row.names = NULL)
  })
}

#to initialize the app: 
shinyApp(ui = ui, server = server)
