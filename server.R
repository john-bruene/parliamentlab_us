# ParliamentLab US - server.
#
# Thin assembly only. The header controls are read once here and passed to each
# module as reactives, so no module reaches into another's inputs.

library(shiny)
library(data.table)
library(ggplot2)
library(scales)
library(DT)

function(input, output, session) {

  init_app_data()

  congress <- reactive(as.integer(input$congress))
  chamber <- reactive(input$chamber)

  # Debounced: dragging the slider would otherwise redraw on every step, and a
  # Shiny worker is single-threaded, so intermediate frames block real work.
  threshold <- reactive(input$threshold) |> debounce(250)

  # The Senate has no delegates and far fewer members, so some Congresses are
  # only available for one chamber if a build was partial. Keep the selector
  # honest rather than failing inside a module.
  observeEvent(list(input$congress, input$chamber), {
    available <- available_congresses()
    ok <- nrow(available[chamber == input$chamber &
                           congress == as.integer(input$congress)]) > 0
    if (!ok) {
      showNotification(
        sprintf("No data for the %s in the %s Congress.",
                input$chamber, ordinal_congress(as.integer(input$congress))),
        type = "warning", duration = 5
      )
    }
  }, ignoreInit = TRUE)

  exploration_server("explore", congress, chamber, threshold)
  clustering_server("cluster", congress, chamber, threshold)
  diagnostics_server("diag", congress, chamber, threshold)
  timeline_server("time", threshold)
}
