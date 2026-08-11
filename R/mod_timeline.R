# Timeline module.
#
# The time axis is the spine of this project, so this tab is where the argument
# is made. It carries two things the other tabs cannot:
#
#   The vote-based measures move with the filter, so a user can watch how much
#   of an apparent trend survives excluding lopsided votes. On the Senate the
#   share of near-unanimous votes collapses across the period, which is exactly
#   the mechanism that can manufacture a polarisation trend.
#
#   The two NOMINATE variants are plotted together. DW-NOMINATE is fixed per
#   member for their whole career, so its trend can only come from members being
#   replaced. Nokken-Poole re-estimates each Congress, so its trend carries
#   replacement and sitting members changing. The gap between them separates the
#   two mechanisms, which the conventional presentation does not show.

# The most recent Congress is still sitting, so its record is partial and not
# comparable with completed terms.
INCOMPLETE_CONGRESS <- 119L

timeline_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 340,
      # Explicit: these layouts initialise inside hidden tab panes, where bslib
      # measures zero width and latches the sidebar collapsed, hiding the
      # controls this tab depends on.
      open = "open",
      shiny::checkboxGroupInput(
        ns("chambers"), "Chambers",
        choices = c("House", "Senate"),
        selected = c("House", "Senate")
      ),
      shiny::checkboxInput(ns("drop_incomplete"),
                           "Hide the current, unfinished Congress", TRUE),
      shiny::helpText(
        class = "small",
        sprintf("The %s Congress is still sitting, so its record is partial.",
                ordinal_congress(INCOMPLETE_CONGRESS))
      ),
      shiny::hr(),
      shiny::selectInput(
        ns("measure"), "Vote-based measure",
        choices = c("Distance between the parties" = "party_difference",
                    "Democratic cohesion" = "rice_dem",
                    "Republican cohesion" = "rice_rep"),
        selected = "party_difference"
      ),
      shiny::helpText(
        class = "small",
        "These are computed from the votes themselves, so they respond to ",
        "the filter in the header."
      )
    ),

    bslib::card(
      bslib::card_header("Does the trend survive the filter?"),
      shiny::plotOutput(ns("survival"), height = "360px"),
      bslib::card_footer(
        class = "small text-muted",
        "Each line is the same measure computed at a different filter ",
        "setting. A trend present only in the unfiltered line is a trend in ",
        "the agenda, not in behaviour."
      )
    ),

    bslib::card(
      bslib::card_header("Replacement or conversion?"),
      shiny::plotOutput(ns("variants"), height = "360px"),
      bslib::card_footer(
        class = "small text-muted",
        shiny::HTML(paste(
          "<strong>DW-NOMINATE</strong> is fixed for a member's whole career,",
          "so its movement can only come from who was elected.",
          "<strong>Nokken-Poole</strong> re-estimates each Congress, so it",
          "also carries sitting members changing. Where the two diverge,",
          "sitting members are moving."
        ))
      )
    ),

    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(
        bslib::card_header("How much of the record is near-unanimous"),
        shiny::plotOutput(ns("composition"), height = "300px")
      ),
      bslib::card(
        bslib::card_header("Members closer to the other party's centre"),
        shiny::plotOutput(ns("crossover"), height = "300px")
      )
    )
  )
}


timeline_server <- function(id, threshold) {
  shiny::moduleServer(id, function(input, output, session) {

    filtered <- function(dt) {
      if (isTRUE(input$drop_incomplete)) dt[congress != INCOMPLETE_CONGRESS]
      else dt
    }

    base <- shiny::reactive({
      shiny::req(input$chambers)
      init_app_data()
      out <- .measures[chamber %in% input$chambers]
      filtered(out)
    })

    output$survival <- shiny::renderPlot({
      d <- base()[score == "nokken_poole_dim1" &
                    min_minority_share %in% c(0, 0.05, 0.10, 0.20)]
      shiny::req(nrow(d) > 0)
      # Ordered explicitly: the labels are strings, so the legend would
      # otherwise sort them 0%, 10%, 20%, 5%.
      d[, filter_label := factor(
        sprintf("%.0f%%", min_minority_share * 100),
        levels = c("0%", "5%", "10%", "20%")
      )]
      measure <- input$measure

      ggplot2::ggplot(d, ggplot2::aes(
        x = congress, y = get(measure),
        colour = filter_label, group = filter_label
      )) +
        ggplot2::geom_line(linewidth = 0.9) +
        ggplot2::geom_point(size = 1.6) +
        ggplot2::facet_wrap(~chamber, ncol = 2) +
        ggplot2::scale_colour_manual(
          values = c("0%" = "#B5C7D8", "5%" = "#6E9BC5",
                     "10%" = "#2F6DA8", "20%" = "#0B3C61"),
          name = "Vote filter"
        ) +
        ggplot2::labs(x = "Congress", y = names(which(
          c("Distance between the parties" = "party_difference",
            "Democratic cohesion" = "rice_dem",
            "Republican cohesion" = "rice_rep") == measure
        ))) +
        theme_parliamentlab()
    })

    output$variants <- shiny::renderPlot({
      d <- base()[min_minority_share == 0]
      shiny::req(nrow(d) > 0)
      d[, variant := data.table::fifelse(
        score == "nominate_dim1", "DW-NOMINATE (career constant)",
        "Nokken-Poole (per Congress)"
      )]

      ggplot2::ggplot(d, ggplot2::aes(
        x = congress, y = median_distance, colour = variant, group = variant
      )) +
        ggplot2::geom_line(linewidth = 1) +
        ggplot2::geom_point(size = 1.8) +
        ggplot2::facet_wrap(~chamber, ncol = 2) +
        ggplot2::scale_colour_manual(
          values = c("DW-NOMINATE (career constant)" = "#7A7A7A",
                     "Nokken-Poole (per Congress)" = "#1E4C7A"),
          name = NULL
        ) +
        ggplot2::labs(x = "Congress",
                      y = "Distance between party medians") +
        theme_parliamentlab()
    })

    output$composition <- shiny::renderPlot({
      shiny::req(input$chambers)
      init_app_data()
      d <- filtered(.measures[chamber %in% input$chambers &
                                score == "nokken_poole_dim1" &
                                min_minority_share == 0])
      shiny::req(nrow(d) > 0)

      # Share of the record excluded at a 3% filter, per Congress.
      rows <- lapply(seq_len(nrow(d)), function(i) {
        obj <- get_congress(d$congress[i], d$chamber[i])
        data.table::data.table(
          congress = d$congress[i], chamber = d$chamber[i],
          near_unanimous = mean(obj$margins$minority_share < 0.03, na.rm = TRUE)
        )
      })
      comp <- data.table::rbindlist(rows)

      ggplot2::ggplot(comp, ggplot2::aes(x = congress, y = near_unanimous,
                                         colour = chamber)) +
        ggplot2::geom_line(linewidth = 0.9) +
        ggplot2::geom_point(size = 1.6) +
        ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
        ggplot2::scale_colour_manual(
          values = c(House = "#1E4C7A", Senate = "#C97B1E"), name = NULL
        ) +
        ggplot2::labs(x = "Congress",
                      y = "Votes with under 3% dissenting") +
        theme_parliamentlab()
    })

    output$crossover <- shiny::renderPlot({
      d <- base()[score == "nokken_poole_dim1" & min_minority_share == 0]
      shiny::req(nrow(d) > 0)

      ggplot2::ggplot(d, ggplot2::aes(x = congress, y = crossover_share,
                                      colour = chamber)) +
        ggplot2::geom_line(linewidth = 0.9) +
        ggplot2::geom_point(size = 1.6) +
        ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
        ggplot2::scale_colour_manual(
          values = c(House = "#1E4C7A", Senate = "#C97B1E"), name = NULL
        ) +
        ggplot2::labs(x = "Congress", y = "Share of members") +
        theme_parliamentlab()
    })
  })
}
