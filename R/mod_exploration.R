# Exploration module.
#
# What one Congress looks like before any clustering: the chamber laid out by
# party, the two NOMINATE variants side by side, and the member list.
#
# This tab deliberately shows the composition of the recorded record alongside
# the chamber itself, so a user meets the roll-call artefact here rather than
# discovering it after forming a conclusion.

exploration_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 320,
      # Explicit: these layouts initialise inside hidden tab panes, where bslib
      # measures zero width and latches the sidebar collapsed, hiding the
      # controls this tab depends on.
      open = "open",
      shiny::h5("What this shows"),
      shiny::p(class = "text-muted small",
               "One Congress at a time. Seats are ordered left to right by ",
               "position on the first dimension, so the chart reads as a ",
               "spectrum rather than an arbitrary seating plan."),
      shiny::hr(),
      shiny::radioButtons(
        ns("score"), "Ideology score",
        choices = c("Nokken-Poole (per Congress)" = "nokken_poole_dim1",
                    "DW-NOMINATE (career constant)" = "nominate_dim1"),
        selected = "nokken_poole_dim1"
      ),
      shiny::helpText(
        class = "small",
        "DW-NOMINATE assigns each member a single score for their whole ",
        "career, so it cannot show a sitting member changing. Nokken-Poole ",
        "re-estimates every Congress."
      )
    ),

    bslib::layout_columns(
      col_widths = c(12),
      bslib::card(
        bslib::card_header(shiny::textOutput(ns("seating_title"))),
        shiny::plotOutput(ns("seating"), height = "380px"),
        bslib::card_footer(shiny::textOutput(ns("seating_caption")))
      )
    ),

    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header("Where members sit on the first dimension"),
        shiny::plotOutput(ns("distribution"), height = "300px")
      ),
      bslib::card(
        bslib::card_header("What kind of votes this Congress recorded"),
        shiny::plotOutput(ns("composition"), height = "300px"),
        bslib::card_footer(
          class = "small text-muted",
          "Votes where almost nobody dissented separate almost nobody. ",
          "Their share changes a great deal across Congresses."
        )
      )
    ),

    bslib::card(
      bslib::card_header("Members"),
      DT::DTOutput(ns("members"))
    )
  )
}


exploration_server <- function(id, congress, chamber, threshold) {
  shiny::moduleServer(id, function(input, output, session) {

    obj <- shiny::reactive({
      shiny::req(congress(), chamber())
      get_congress(congress(), chamber())
    })

    members <- shiny::reactive({
      m <- data.table::copy(obj()$members)
      merge(m, obj()$participation, by = "icpsr", all.x = TRUE)
    })

    output$seating_title <- shiny::renderText({
      sprintf("%s, %s Congress (%s)", chamber(),
              ordinal_congress(congress()), congress_years(congress()))
    })

    output$seating <- shiny::renderPlot({
      seating_plot(members(), "party_name", chamber(), PARTY_COLOURS)
    })

    output$seating_caption <- shiny::renderText({
      keep <- included_rollcalls(obj(), threshold())
      source_caption(threshold(), sum(keep), ncol(obj()$votes))
    })

    output$distribution <- shiny::renderPlot({
      m <- members()
      score_col <- input$score
      m <- m[!is.na(get(score_col)) & party_name %in% names(PARTY_COLOURS)]

      ggplot2::ggplot(m, ggplot2::aes(x = get(score_col), fill = party_name)) +
        ggplot2::geom_histogram(bins = 40, alpha = 0.85, position = "identity") +
        ggplot2::scale_fill_manual(values = PARTY_COLOURS, name = NULL) +
        ggplot2::labs(
          x = if (score_col == "nominate_dim1") "DW-NOMINATE, first dimension"
              else "Nokken-Poole, first dimension",
          y = "Members"
        ) +
        theme_parliamentlab()
    })

    output$composition <- shiny::renderPlot({
      margins <- obj()$margins[!is.na(minority_share)]

      ggplot2::ggplot(margins, ggplot2::aes(x = minority_share)) +
        ggplot2::geom_histogram(bins = 40, fill = "#1E4C7A", alpha = 0.85) +
        ggplot2::geom_vline(xintercept = threshold(), colour = "#CE2D26",
                            linetype = "dashed", linewidth = 0.8) +
        ggplot2::labs(
          x = "Share of those voting who were on the losing side",
          y = "Roll calls",
          subtitle = sprintf(
            "%d of %d votes fall below the current filter",
            sum(margins$minority_share < threshold()), nrow(margins)
          )
        ) +
        theme_parliamentlab()
    })

    output$members <- DT::renderDT({
      m <- members()
      cols <- c("bioname", "party_name", "state_abbrev", "district_code",
                "nokken_poole_dim1", "nominate_dim1", "participation")
      cols <- intersect(cols, names(m))
      out <- m[, ..cols]
      data.table::setnames(
        out,
        old = cols,
        new = c("Member", "Party", "State", "District",
                "Nokken-Poole", "DW-NOMINATE", "Participation")[seq_along(cols)]
      )
      DT::datatable(
        out,
        rownames = FALSE,
        options = list(pageLength = 10, scrollX = TRUE),
        class = "compact stripe hover"
      ) |>
        DT::formatRound(columns = intersect(
          c("Nokken-Poole", "DW-NOMINATE", "Participation"), names(out)
        ), digits = 3)
    })
  })
}
