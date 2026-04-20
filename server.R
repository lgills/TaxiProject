# Define server logic required to draw a histogram ----
server <- function(input, output, session) {
  data = read.csv("nonconservative_taxi_data.csv")
  data2 = read.csv("conservative_taxi_data.csv")
  output$main<- renderPrint({ input$text })
  
  output$distPlot <- renderPlot({
    # generate bins based on input$bins from ui.R
    if(input$select == 1)
      plot_data = data
    else
      plot_data = data2
    x <- plot_data$tip_amount
    x = x[plot_data$trip_distance >= input$distance[1] & plot_data$trip_distance <= input$distance[2]]
    x = x[x >= input$max[1] & x <= input$max[2]]
    if(input$check == TRUE){
      x = x[x > 0]
    }
    bins <- seq(input$max[1], input$max[2], length.out = input$bins + 1)
    
    # draw the histogram with the specified number of bins
    hist(x, breaks = bins, col = 'green', border = 'black',
         xlab = 'Tip Amount in Dollars',
         main = 'Histogram of Tip Amounts')
  })
  output$Table <- renderTable({data1()})
  
  output$rag_answer <- renderUI({
    req(input$ask > 0) #Ask button press will run this script
    isolate({ #Needed because question was constantly be updated while typing was being inputted
      req(input$question != "") #Ensure's that text is inside the question box; if not will not run ask_rag
      answer <- ask_rag(input$question, store, chat) #Run rag script
      print(answer)#Prints answer for RAG script
    })
    
  })
  
}
