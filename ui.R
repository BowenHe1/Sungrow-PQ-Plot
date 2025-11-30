#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    http://shiny.rstudio.com/
#

library(shiny)
library(plotly)
library(DT)

PQ_SG4400UD_MV_US <- PQ_UI('pq_sg4400UD_MV_US')
PQ_SG3150UD_MV_US <- PQ_UI('pq_sg3150UD_MV_US')
PQ_SG3600UD_MV <- PQ_UI('pq_sg3600UD_MV')
PQ_SG3425UD_MV <- PQ_UI('pq_sg3425UD_MV')
source("R/customSlider.R")

# Define UI for application that draws a histogram
sidebar_width = 3
panel_sidebar_width = 3
main_panel_width = 12 - sidebar_width
panel_chart_tab_width = 12 - panel_sidebar_width


# Define UI for application that draws a histogram
ui <- fluidPage(
  
  # Application title
  titlePanel("SUNGROW P-Q Plot"),
  
  
  # Show a plot of the generated distribution
  mainPanel(
    width = main_panel_width,
    tabsetPanel(type = "tabs",
                tabPanel("P-Q Plot: SG4400UD-MV-US",
                         fluidRow(
                           column(panel_sidebar_width, 
                                  PQ_SG4400UD_MV_US),
                           column(panel_chart_tab_width, 
                                  div(style = 'font-weight: bold', "P-Q Graph"), 
                                  plotlyOutput('pq_plot_4400UD_MV_US'),
                                  #plotlyOutput('bp_plot_4400UD_MV_US'),
                                  verbatimTextOutput("pq_clickinfo_4400UD_MV_US")))
                ),
                tabPanel("P-Q Plot: SG3150UD-MV-US",
                         fluidRow(
                           column(panel_sidebar_width, 
                                  PQ_SG3150UD_MV_US),
                           column(panel_chart_tab_width,
                                  div(style = 'font-weight: bold', "P-Q Graph"),
                                  plotlyOutput('pq_plot_3150UD_MV_US')))
                                  #plotlyOutput('bp_plot_3150UD_MV_US'),
                                  #verbatimTextOutput("pq_clickinfo_3150UD_MV_US")))
                ),
                tabPanel("P-Q Plot: SG3600UD-MV",
                         fluidRow(
                           column(panel_sidebar_width,
                                  PQ_SG3600UD_MV),
                           column(panel_chart_tab_width, 
                                  div(style = 'font-weight: bold', "P-Q Graph"), 
                                  plotlyOutput('pq_plot_3600UD_MV')))
                ),
                tabPanel("P-Q Plot: SG3425UD-MV",
                         fluidRow(
                           column(panel_sidebar_width, 
                                  PQ_SG3425UD_MV),
                           column(panel_chart_tab_width, 
                                  div(style = 'font-weight: bold', "P-Q Graph"), 
                                  plotlyOutput('pq_plot_3425UD_MV')))
                         
                )
                
    )
  )
  
)


