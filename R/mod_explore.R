# Exploration step.
#
# What one Congress looks like before any grouping. The seating chart is here
# only to show the balance of power; the histogram is where members can be
# picked out individually, since it places every member at their own position
# rather than in an arbitrary seat.

explore_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    callout(
      background = CALLOUT_LAVENDER,
      shiny::p(
        "Start here. The chamber below shows how the seats divide between the ",
        "parties. Underneath, every member is placed by how they actually ",
        "voted, from most liberal on the left to most conservative on the ",
        "right. ", shiny::tags$strong("Click any square"), " to see who it is."
      )
    ),

    shiny::fluidRow(
      shiny::column(
        5,
        shiny::h5(shiny::textOutput(ns("balance_title"))),
        shiny::plotOutput(ns("balance"), height = "230px"),
        shiny::div(style = "text-align:center; font-size:15px; font-weight:600;",
                   shiny::textOutput(ns("balance_counts")))
      ),
      shiny::column(
        7,
        shiny::h5("Where every member sits"),
        plotly::plotlyOutput(ns("histogram"), height = "300px")
      )
    ),

    shiny::hr(),

    shiny::fluidRow(
      shiny::column(
        4,
        shiny::h5("Politician"),
        shiny::uiOutput(ns("profile"))
      ),
      shiny::column(
        8,
        shiny::h5("All members"),
        DT::DTOutput(ns("members"))
      )
    )
  )
}


explore_server <- function(id, congress, chamber, selected) {
  shiny::moduleServer(id, function(input, output, session) {

    source_id <- session$ns("explore_hist")

    obj <- shiny::reactive({
      shiny::req(congress(), chamber())
      get_congress(congress(), chamber())
    })

    members <- shiny::reactive({
      m <- data.table::copy(obj()$members)
      m <- merge(m, obj()$participation, by = "icpsr", all.x = TRUE)
      m[, cluster_label := NA_character_]
      m
    })

    output$balance_title <- shiny::renderText({
      sprintf("%s, %s Congress (%s)", chamber(),
              ordinal_congress(congress()), congress_years(congress()))
    })

    output$balance <- shiny::renderPlot({
      balance_of_power(members(), chamber())
    })

    output$balance_counts <- shiny::renderText(balance_summary(members()))

    output$histogram <- plotly::renderPlotly({
      party_histogram(
        data.table::copy(members()), "nokken_poole_dim1", source_id,
        x_label = "More liberal  \U2190     voting position     \U2192  More conservative"
      )
    })

    shiny::observeEvent(plotly::event_data("plotly_click", source = source_id), {
      hit <- clicked_member(source_id, members())
      if (!is.null(hit)) selected(hit)
    })

    output$profile <- shiny::renderUI(member_profile(selected()))

    output$members <- DT::renderDT({
      m <- members()
      cols <- c("bioname", "party_name", "state_abbrev",
                "nokken_poole_dim1", "participation")
      out <- m[order(nokken_poole_dim1), ..cols]
      data.table::setnames(out, c("Member", "Party", "State",
                                  "Position", "Participation"))
      DT::datatable(out, rownames = FALSE, filter = "top", selection = "single",
                    options = list(pageLength = 8, scrollX = TRUE),
                    class = "compact stripe hover") |>
        DT::formatRound(columns = c("Position", "Participation"), digits = 3)
    })

    # Selecting a table row is the keyboard-accessible route to the same
    # profile the chart click opens.
    shiny::observeEvent(input$members_rows_selected, {
      row <- input$members_rows_selected
      if (length(row) == 0L) return()
      m <- members()[order(nokken_poole_dim1)]
      selected(m[row])
    })
  })
}
