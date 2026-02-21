library(shiny)

ui <- fluidPage(

  # Put a titlePanel here
  titlePanel("k-means clustering"),


  sidebarLayout(
    # Sidebar. Put your inputs inside the sidebarPanel
    sidebarPanel(
      selectInput('xcol', 'X Variable', names(iris)),
      selectInput('ycol', 'Y Variable', names(iris),
                  selected=names(iris)[[2]]),
      numericInput('clusters', 'Cluster count', 3,
                   min = 1, max = 9)
    ),

    # Main panel. put your output plot here
    mainPanel(
      plotOutput('plot1')
    )
  )
)

server <- function(input, output, session) {
  selectedData <- reactive({
    iris[, c(input$xcol, input$ycol)]
  })

  clusters <- reactive({
    HW5KMeansPackage::perform_kmeans(selectedData(), input$clusters)
  })

  output$plot1 <- renderPlot({
    HW5KMeansPackage::plot_kmeans(
      selectedData(),
      clusters()
    )
  })
}

shinyApp(ui = ui, server = server)
