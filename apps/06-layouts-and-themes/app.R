library(shiny)
library(bslib)

numeric_vars <- names(iris)[1:4]

ui <- page_sidebar(
  title = "Explore the iris data",
  theme = bs_theme(bootswatch = "flatly"),

  sidebar = sidebar(
    selectInput("x", "Variable on the x-axis", choices = numeric_vars),
    selectInput("y", "Variable on the y-axis", choices = numeric_vars, selected = numeric_vars[2]),
    checkboxGroupInput("species", "Species", choices = levels(iris$Species),
                       selected = levels(iris$Species)),
    downloadButton("download", "Download the data")
  ),

  navset_card_tab(
    nav_panel("Plot", plotOutput("plot")),
    nav_panel("Descriptives", tableOutput("descriptives")),
    nav_panel("About", p("The iris data come with R. Type ?iris in the console to read more."))
  )
)

server <- function(input, output) {

  chosen <- reactive({
    validate(need(input$species, "Please choose at least one species."))
    iris[iris$Species %in% input$species, ]
  })

  output$plot <- renderPlot({
    colours <- c(setosa = "#0072B2", versicolor = "#D55E00", virginica = "#009E73")
    plot(chosen()[[input$x]], chosen()[[input$y]],
         col = colours[as.character(chosen()$Species)], pch = 19,
         xlab = input$x, ylab = input$y)
    legend("topleft", legend = input$species, col = colours[input$species], pch = 19, bty = "n")
  })

  output$descriptives <- renderTable({
    data.frame(
      Variable = c(input$x, input$y),
      M  = c(mean(chosen()[[input$x]]), mean(chosen()[[input$y]])),
      SD = c(sd(chosen()[[input$x]]), sd(chosen()[[input$y]]))
    )
  })

  output$download <- downloadHandler(
    filename = "iris_subset.csv",
    content = function(file) write.csv(chosen(), file, row.names = FALSE)
  )
}

shinyApp(ui = ui, server = server)
