library(shiny)

z_from_conf <- function(conf) {
  qnorm(0.5 + conf/2)
}

required_m <- function(St, Mbar, B, d, conf) {
  z <- z_from_conf(conf)
  mse_target <- (d / z)^2
  var_target <- mse_target - B^2
  if (var_target <= 0) return(NA)
  ceiling((St^2) / (var_target * (Mbar^2)))
}

ui <- fluidPage(
  titlePanel("Sampling II - Cluster Sampling (Population Mean)"),
  
  sidebarLayout(
    sidebarPanel(
      numericInput("N", "Total number of clusters", 200),
      numericInput("Mbar", "Average cluster size", 20),
      numericInput("St", "SD of cluster totals", 300),
      numericInput("B", "Sampling bias", 0),
      numericInput("d", "Margin of error", 2),
      sliderInput("conf", "Confidence level", 0.90, 0.99, 0.95),
      numericInput("cost", "Cost per cluster", 500),
      numericInput("time", "Time per cluster", 2),
      actionButton("go", "Calculate")
    ),
    
    mainPanel(
      verbatimTextOutput("summary"),
      plotOutput("design")
    )
  )
)

server <- function(input, output) {
  
  observeEvent(input$go, {
    
    m <- required_m(
      input$St,
      input$Mbar,
      input$B,
      input$d,
      input$conf
    )
    
    if (!is.na(m) && m > input$N) m <- input$N
    
    total_units <- m * input$Mbar
    total_cost <- m * input$cost
    total_time <- m * input$time
    
    output$summary <- renderText({
      if (is.na(m)) {
        return("Not feasible: Bias too large for given precision.")
      }
      paste(
        "Required number of clusters:", m,
        "\nExpected total units:", total_units,
        "\nExpected total cost:", total_cost,
        "\nExpected total time:", total_time
      )
    })
    
    output$design <- renderPlot({
      barplot(
        c(m, total_units),
        names.arg = c("Clusters sampled", "Units surveyed"),
        col = c("steelblue", "darkgreen"),
        main = "Design of Experiment - Cluster Sampling",
        ylab = "Count"
      )
    })
    
  })
}

shinyApp(ui, server)
