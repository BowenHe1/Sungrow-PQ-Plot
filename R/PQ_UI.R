PQ_UI <- function(id){
  ns <- NS(id)
  div(style = "width:100%;background:orange;border:solid;border-color:grey;padding: 20px;",
      sliderInput(NS(id,"temp"), "Ambient Temperature (Celsius Degree)",
                  min = 0 , max = 60, value = 45),
      #customSliderUI(ns('custom_slider')),
      selectInput(NS(id, "gridV_pu"), "Inverter AC Terminal Voltage (pu)",
                  choice = c(0.90, 0.95, 1.00, 1.05, 1.075, 1.10),
                  selected = 1.00),
      sliderInput(NS(id, "dc_voltage"), "The DC Voltage (V)", 
                  min = 915, max = 1500, value = 1500),
      sliderInput(NS(id, "ap_derate_pct"), "Customized Power Limitation Percentage (%)", 
                  min = 0, max = 1, value = 1)
      
  )
}

PQ_Server <- function(input, output, session){
  
  temp <- reactive({
    input$temp
  })
  
  pf <- customSliderServer("custom_slider")
  
  gridV_pu <- reactive({
    as.numeric(input$gridV_pu)
  })
  
  dc_voltage <- reactive({
    input$dc_voltage
  }) 
  
  ap_derate_pct <- reactive({
    input$ap_derate_pct
  })
  
  result <- reactive({
    list(temp = temp(),
         pf = pf(),
         ap_derate_pct = ap_derate_pct(),
         gridV_pu = gridV_pu(),
         dc_voltage = dc_voltage())
  })
  
  return(result)
}
