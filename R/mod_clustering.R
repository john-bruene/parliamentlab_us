# Clustering module.
#
# The two routes, side by side with the controls that drive them. The number of
# groups is the user's to set, as in the EU version; the recommended value is
# offered as a starting point and named as a recommendation, not a result.

clustering_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      width = 340,
      # Explicit: these layouts initialise inside hidden tab panes, where bslib
      # measures zero width and latches the sidebar collapsed, hiding the
      # controls this tab depends on.
      open = "open",
      shiny::radioButtons(
        ns("route"), "How to look inside the parties",
        choices = c("Cluster within each party" = "within_party",
                    "Remove the party axis, then cluster" = "residualised"),
        selected = "within_party"
      ),
      shiny::helpText(
        class = "small",
        "Clustering within each party answers what types exist inside a ",
        "party, but cannot see a group spanning both. Removing the party ",
        "axis first allows cross-party groups to appear, at the cost of ",
        "groups being defined in a residual space."
      ),
      shiny::hr(),
      shiny::sliderInput(ns("k"), "Number of groups", min = 2, max = 12,
                         value = 5, step = 1),
      shiny::uiOutput(ns("recommendation")),
      shiny::hr(),
      shiny::checkboxInput(ns("show_names"), "Label the largest groups", TRUE)
    ),

    bslib::layout_columns(
      col_widths = c(12),
      bslib::card(
        bslib::card_header(shiny::textOutput(ns("title"))),
        shiny::plotOutput(ns("seating"), height = "380px"),
        bslib::card_footer(shiny::textOutput(ns("caption")))
      )
    ),

    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header("Groups against the left-right axis"),
        shiny::plotOutput(ns("scatter"), height = "360px"),
        bslib::card_footer(
          class = "small text-muted",
          "Vertical spread is the second NOMINATE dimension. Groups that ",
          "separate here but not horizontally differ on something other ",
          "than left-right position."
        )
      ),
      bslib::card(
        bslib::card_header("Group sizes"),
        shiny::plotOutput(ns("sizes"), height = "360px"),
        bslib::card_footer(shiny::uiOutput(ns("singleton_warning")))
      )
    ),

    bslib::card(
      bslib::card_header("Who is in each group"),
      DT::DTOutput(ns("table"))
    )
  )
}


clustering_server <- function(id, congress, chamber, threshold) {
  shiny::moduleServer(id, function(input, output, session) {

    members <- shiny::reactive({
      shiny::req(congress(), chamber(), input$route, input$k)
      member_table(congress(), chamber(), threshold(), input$route, input$k)
    })

    recommended <- shiny::reactive({
      parties <- if (input$route == "within_party") {
        c("Democrat", "Republican")
      } else NA_character_
      ks <- vapply(parties, function(p) {
        entry <- get_tree(chamber(), congress(), threshold(), input$route, p)
        if (is.null(entry) || is.na(entry$recommended_k)) NA_integer_
        else as.integer(entry$recommended_k)
      }, integer(1))
      ks[!is.na(ks)]
    })

    output$recommendation <- shiny::renderUI({
      ks <- recommended()
      if (length(ks) == 0L) return(NULL)
      shiny::div(
        class = "small text-muted",
        shiny::HTML(sprintf(
          "Recommended: <strong>%s</strong>, from the elbow of the ",
          paste(unique(ks), collapse = " and ")
        )),
        "dispersion curve. It is a starting point, not an answer; the ",
        "Diagnostics tab shows what the alternatives cost."
      )
    })

    output$title <- shiny::renderText({
      route_label <- if (input$route == "within_party") {
        "clustered within each party"
      } else {
        "clustered after removing the party axis"
      }
      sprintf("%s, %s Congress, %s", chamber(),
              ordinal_congress(congress()), route_label)
    })

    output$caption <- shiny::renderText({
      obj <- get_congress(congress(), chamber())
      keep <- included_rollcalls(obj, threshold())
      paste(source_caption(threshold(), sum(keep), ncol(obj$votes)),
            "Groups are defined within this Congress only and are not",
            "comparable with groups in another Congress.")
    })

    output$seating <- shiny::renderPlot({
      m <- members()
      if (all(is.na(m$cluster_label))) return(empty_plot("No groups available"))
      labels <- sort(unique(m$cluster_label[!is.na(m$cluster_label)]))
      palette <- rep(CLUSTER_COLOURS, length.out = length(labels))
      names(palette) <- labels
      seating_plot(m, "cluster_label", chamber(), palette)
    })

    output$scatter <- shiny::renderPlot({
      m <- members()[!is.na(cluster_label) & !is.na(nokken_poole_dim1)]
      if (nrow(m) == 0L) return(empty_plot("No groups available"))

      p <- ggplot2::ggplot(m, ggplot2::aes(
        x = nokken_poole_dim1, y = nokken_poole_dim2, colour = cluster_label
      )) +
        ggplot2::geom_point(size = 2.2, alpha = 0.85) +
        cluster_scale(m$cluster_label) +
        ggplot2::labs(x = "Nokken-Poole, first dimension",
                      y = "Nokken-Poole, second dimension") +
        theme_parliamentlab()

      if (isTRUE(input$show_names)) {
        centroids <- m[, .(x = median(nokken_poole_dim1),
                           y = median(nokken_poole_dim2), n = .N),
                       by = cluster_label][n >= 5]
        p <- p + ggplot2::geom_label(
          data = centroids,
          ggplot2::aes(x = x, y = y, label = cluster_label),
          inherit.aes = FALSE, size = 3.4, alpha = 0.8, label.size = 0
        )
      }
      p
    })

    output$sizes <- shiny::renderPlot({
      m <- members()[!is.na(cluster_label)]
      if (nrow(m) == 0L) return(empty_plot("No groups available"))
      sizes <- m[, .N, by = .(cluster_label)][order(-N)]

      ggplot2::ggplot(sizes, ggplot2::aes(
        x = stats::reorder(cluster_label, N), y = N, fill = cluster_label
      )) +
        ggplot2::geom_col(show.legend = FALSE) +
        ggplot2::geom_text(ggplot2::aes(label = N), hjust = -0.25, size = 3.6) +
        ggplot2::scale_fill_manual(
          values = rep(CLUSTER_COLOURS, length.out = nrow(sizes))
        ) +
        ggplot2::coord_flip() +
        ggplot2::expand_limits(y = max(sizes$N) * 1.12) +
        ggplot2::labs(x = NULL, y = "Members") +
        theme_parliamentlab()
    })

    output$singleton_warning <- shiny::renderUI({
      m <- members()[!is.na(cluster_label)]
      if (nrow(m) == 0L) return(NULL)
      smallest <- min(m[, .N, by = cluster_label]$N)
      if (smallest > 3L) {
        return(shiny::div(class = "small text-muted",
                          "All groups have more than three members."))
      }
      shiny::div(
        class = "small",
        style = "color:#9C3B1B;",
        shiny::icon("triangle-exclamation"),
        sprintf(" The smallest group has %d member(s). Past a certain number ",
                smallest),
        "of groups the method isolates individual outliers rather than ",
        "finding factions. Consider fewer groups."
      )
    })

    output$table <- DT::renderDT({
      m <- members()[!is.na(cluster_label)]
      if (nrow(m) == 0L) return(NULL)
      cols <- c("cluster_label", "bioname", "party_name", "state_abbrev",
                "nokken_poole_dim1", "participation")
      out <- m[order(cluster_label, -nokken_poole_dim1), ..cols]
      data.table::setnames(out, c("Group", "Member", "Party", "State",
                                  "Nokken-Poole", "Participation"))
      DT::datatable(out, rownames = FALSE, filter = "top",
                    options = list(pageLength = 12, scrollX = TRUE),
                    class = "compact stripe hover") |>
        DT::formatRound(columns = c("Nokken-Poole", "Participation"), digits = 3)
    })
  })
}
