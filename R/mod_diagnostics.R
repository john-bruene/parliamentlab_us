# Diagnostics module.
#
# What the choice of group count costs, shown rather than decided. Follows the
# EU version's pattern of offering the fit statistics as panels the user can
# turn on, instead of collapsing them into an automatic selection.
#
# The silhouette is included because it is the conventional statistic, and
# labelled with its known weakness: on data of this shape it falls steadily as
# groups increase, so maximising it would return the smallest number of groups
# in every Congress.

diagnostics_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 320,
      # Explicit: these layouts initialise inside hidden tab panes, where bslib
      # measures zero width and latches the sidebar collapsed, hiding the
      # controls this tab depends on.
      open = "open",
      shiny::radioButtons(
        ns("route"), "Route",
        choices = c("Within each party" = "within_party",
                    "Party axis removed" = "residualised"),
        selected = "within_party"
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'within_party'", ns("route")),
        shiny::radioButtons(ns("party"), "Party",
                            choices = c("Democrat", "Republican"),
                            selected = "Democrat")
      ),
      shiny::hr(),
      shiny::checkboxInput(ns("show_elbow"), "Elbow (dispersion)", TRUE),
      shiny::checkboxInput(ns("show_silhouette"), "Silhouette", TRUE),
      shiny::checkboxInput(ns("show_sizes"), "Smallest group size", TRUE),
      shiny::hr(),
      shiny::helpText(
        class = "small",
        "The recommendation comes from the elbow, not the silhouette. On ",
        "roll-call agreement the silhouette declines steadily with the ",
        "number of groups, so its maximum is almost always the smallest ",
        "number allowed."
      )
    ),

    bslib::layout_columns(
      col_widths = c(6, 6),
      shiny::conditionalPanel(
        condition = sprintf("input['%s']", ns("show_elbow")),
        bslib::card(
          bslib::card_header("Dispersion, and where the elbow falls"),
          shiny::plotOutput(ns("elbow"), height = "320px")
        )
      ),
      shiny::conditionalPanel(
        condition = sprintf("input['%s']", ns("show_silhouette")),
        bslib::card(
          bslib::card_header("Silhouette width"),
          shiny::plotOutput(ns("silhouette"), height = "320px")
        )
      )
    ),

    shiny::conditionalPanel(
      condition = sprintf("input['%s']", ns("show_sizes")),
      bslib::card(
        bslib::card_header("Smallest group at each number of groups"),
        shiny::plotOutput(ns("sizes"), height = "280px"),
        bslib::card_footer(
          class = "small text-muted",
          "Once the smallest group falls to one or two members, the method ",
          "is isolating outliers rather than finding factions."
        )
      )
    ),

    bslib::card(
      bslib::card_header("How the filter changes the recommendation"),
      shiny::plotOutput(ns("across_thresholds"), height = "300px"),
      bslib::card_footer(
        class = "small text-muted",
        "If the recommended number of groups is stable across the filter, ",
        "the structure is not an artefact of which votes were recorded."
      )
    )
  )
}


diagnostics_server <- function(id, congress, chamber, threshold) {
  shiny::moduleServer(id, function(input, output, session) {

    party_arg <- shiny::reactive({
      if (input$route == "within_party") input$party else NA_character_
    })

    diagnostics <- shiny::reactive({
      shiny::req(congress(), chamber(), input$route)
      get_diagnostics(chamber(), congress(), threshold(), input$route,
                      party_arg())
    })

    recommended <- shiny::reactive({
      entry <- get_tree(chamber(), congress(), threshold(), input$route,
                        party_arg())
      if (is.null(entry)) NA_integer_ else entry$recommended_k
    })

    output$elbow <- shiny::renderPlot({
      d <- diagnostics()
      if (nrow(d) == 0L) return(empty_plot("No diagnostics available"))
      rec <- recommended()

      p <- ggplot2::ggplot(d, ggplot2::aes(x = k, y = dispersion)) +
        ggplot2::geom_line(colour = "#1E4C7A", linewidth = 0.9) +
        ggplot2::geom_point(colour = "#1E4C7A", size = 2.2) +
        ggplot2::scale_x_continuous(breaks = scales::breaks_width(2)) +
        ggplot2::labs(x = "Number of groups", y = "Within-group dispersion") +
        theme_parliamentlab()

      if (!is.na(rec)) {
        p <- p +
          ggplot2::geom_vline(xintercept = rec, colour = "#CE2D26",
                              linetype = "dashed") +
          ggplot2::annotate("text", x = rec, y = max(d$dispersion),
                            label = sprintf(" recommended: %d", rec),
                            hjust = 0, colour = "#CE2D26", size = 4)
      }
      p
    })

    output$silhouette <- shiny::renderPlot({
      d <- diagnostics()
      if (nrow(d) == 0L) return(empty_plot("No diagnostics available"))

      ggplot2::ggplot(d, ggplot2::aes(x = k, y = silhouette)) +
        ggplot2::geom_line(colour = "#7A7A7A", linewidth = 0.9) +
        ggplot2::geom_point(colour = "#7A7A7A", size = 2.2) +
        ggplot2::scale_x_continuous(breaks = scales::breaks_width(2)) +
        ggplot2::labs(
          x = "Number of groups", y = "Average silhouette width",
          subtitle = "Declines with group count; its maximum is not a finding"
        ) +
        theme_parliamentlab()
    })

    output$sizes <- shiny::renderPlot({
      d <- diagnostics()
      if (nrow(d) == 0L) return(empty_plot("No diagnostics available"))

      ggplot2::ggplot(d, ggplot2::aes(x = k, y = min_cluster_size)) +
        ggplot2::geom_col(fill = "#1E4C7A", alpha = 0.85) +
        ggplot2::geom_hline(yintercept = 3, colour = "#CE2D26",
                            linetype = "dashed") +
        ggplot2::scale_x_continuous(breaks = scales::breaks_width(2)) +
        ggplot2::labs(x = "Number of groups", y = "Smallest group") +
        theme_parliamentlab()
    })

    output$across_thresholds <- shiny::renderPlot({
      shiny::req(congress(), chamber(), input$route)
      init_app_data()
      thresholds <- sort(unique(.measures$min_minority_share))

      rows <- lapply(thresholds, function(t) {
        entry <- get_tree(chamber(), congress(), t, input$route, party_arg())
        if (is.null(entry)) return(NULL)
        data.table::data.table(threshold = t, k = entry$recommended_k)
      })
      d <- data.table::rbindlist(Filter(Negate(is.null), rows))
      if (nrow(d) == 0L) return(empty_plot("No diagnostics available"))

      ggplot2::ggplot(d, ggplot2::aes(x = threshold, y = k)) +
        ggplot2::geom_step(colour = "#1E4C7A", linewidth = 0.9) +
        ggplot2::geom_vline(xintercept = threshold(), colour = "#CE2D26",
                            linetype = "dashed") +
        ggplot2::scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
        ggplot2::scale_y_continuous(breaks = scales::pretty_breaks()) +
        ggplot2::labs(x = "Vote inclusion filter",
                      y = "Recommended number of groups") +
        theme_parliamentlab()
    })
  })
}
