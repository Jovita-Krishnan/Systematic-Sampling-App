library(shiny)
library(ggplot2)

ui <- fluidPage(
  titlePanel("Systematic Sampling – Population Mean Estimation"),
  
  sidebarLayout(
    sidebarPanel(
      numericInput("N", "Population Size (N)", 100),
      numericInput("B", "Allowable Error (B)", 2),
      selectInput("conf", "Confidence Level",
                  choices = c("90%" = 1.645, "95%" = 1.96, "99%" = 2.576)),
      actionButton("calc", "Calculate")
    ),
    
    mainPanel(
      verbatimTextOutput("result"),
      plotOutput("designPlot")
    )
  )
)

server <- function(input, output) {
  
  output$result <- renderText({
    Z <- as.numeric(input$conf)
    B <- input$B
    Sh <- c(10, 15, 20)   # subgroup SDs
    cost <- c(1, 2, 3)
    
    n <- ceiling((Z^2 * sum(Sh^2 * cost)) / B^2)
    k <- floor(input$N / n)
    
    paste("Required Sample Size:", n,
          "\nSampling Interval (k):", k)
  })
  
  output$designPlot <- renderPlot({
    Z <- as.numeric(input$conf)
    B <- input$B
    Sh <- c(10, 15, 20)
    cost <- c(1, 2, 3)
    
    n <- ceiling((Z^2 * sum(Sh^2 * cost)) / B^2)
    k <- floor(input$N / n)
    start <- sample(1:k, 1)
    
    population <- 1:input$N
    selected <- ifelse((population - start) %% k == 0, 1, 0)
    
    df <- data.frame(Unit = population, Selected = selected)
    
    ggplot(df, aes(Unit, Selected)) +
      geom_point() +
      labs(title = "Systematic Sampling Design",
           y = "Selected (1 = Yes, 0 = No)")
  })
}

shinyApp(ui, server)
