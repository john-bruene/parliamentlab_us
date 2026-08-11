# ParliamentLab US - server.
#
# Thin assembly. The selected member is held here rather than inside a module,
# so clicking a point on one step carries the profile to the others.

library(shiny)
library(data.table)
library(ggplot2)
library(scales)
library(plotly)
library(DT)

function(input, output, session) {

  init_app_data()

  congress <- reactive(as.integer(input$congress))
  chamber <- reactive(input$chamber)

  selected <- reactiveVal(NULL)

  # A member selected in one Congress is not in another, so clear on switch
  # rather than leave a profile that no longer belongs to what is on screen.
  observeEvent(list(input$congress, input$chamber), {
    selected(NULL)
  }, ignoreInit = TRUE)

  explore_server("explore", congress, chamber, selected)
  cluster_server("cluster", congress, chamber, selected)
  results_server("results", congress, chamber, selected)
}
