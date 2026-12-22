#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    http://shiny.rstudio.com/
#

library(shiny)

# Define UI for application that draws a histogram
ui <- fluidPage(
   
   # Application title
   titlePanel("Old Faithful Geyser Data"),
   
   # Sidebar with a slider input for number of bins 
   sidebarLayout(
      sidebarPanel(
         sliderInput("bins",
                     "Number of bins:",
                     min = 1,
                     max = 50,
                     value = 30)
      ),
      
      # Show a plot of the generated distribution
      mainPanel(
         plotOutput("distPlot")
      )
   )
)

# Define server logic required to draw a histogram
server <- function(input, output) {
   
   output$distPlot <- renderPlot({
      # generate bins based on input$bins from ui.R
      x    <- faithful[, 2] 
      bins <- seq(min(x), max(x), length.out = input$bins + 1)
      
      # draw the histogram with the specified number of bins
      hist(x, breaks = bins, col = 'darkgray', border = 'white')
   })
}

# Run the application 
shinyApp(ui = ui, server = server)

library(shiny)
ui <-type_page()
server <- function(input,output){WorldPhones}
shinyApp(ui=ui,server = server)

ui <-fluidPage()
sliderInput(inputId = 'number',
            label = 'Select a number',
            value = 500, min = 25, max = 1000)
plotOutput('hist')

ui <- fluidPage(
  sliderInput(inputId = 'number',
              label = 'Select a number',
              value = 500, min = 25, max = 1000)
  plotOutput('hist')
)
server <- function(input, ouput) {
  output$hist <- renderPlot({     hist(runif(input$number,min=0,max = 1),
                                       xlab = 'Value',main = paste(input$number,'random values between 0 and 1'))
    })
}
shinyApp(ui = ui, server = server)

runApp('shinydir1/UniformRandom')








