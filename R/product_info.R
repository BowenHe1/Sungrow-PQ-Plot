# UI function of the threshold line plot
library('shiny')

product_info_UI <- function(id) {
  ns <- NS(id)
  div(style="width:100%; background:lightgrey; border:solid; border-color:grey; padding: 20px;",
      selectInput(NS(id, "output_power"), "Nominal Output Power (kVA)", 
                  c(2500, 3150, 3600, 4400))
  )
}

product_info_Server <- function(input, output, session) {
  
  output_power <- reactive({
    as.numeric(input$output_power)
  })
  
  
  result <-  reactive({
    list(output_power = output_power())
  })

    return(result)
}