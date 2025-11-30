library(shiny)

customSliderUI <- function(id) {
  ns <- NS(id)
  tagList(
    radioButtons(ns("range_selector"), "Select Range:",
                 choices = list("(-1, -0.8)" = "range1", "(0.8, 1)" = "range2")),
    uiOutput(ns("dynamic_slider"))
  )
}

customSliderServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    output$dynamic_slider <- renderUI({
      if (input$range_selector == "range1") {
        sliderInput(ns("slider"), "Select a value:", min = -1, max = -0.8, value = -0.8, step = 0.01)
      } else {
        sliderInput(ns("slider"), "Select a value:", min = 0.8, max = 1, value = 0.8, step = 0.01)
      }
    })
    
    selected_value <- reactive({
      input$slider
    })
    
    return(selected_value)
  })
}