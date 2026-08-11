# Clustering step.
#
# All technical settings live here, following the EU version, which keeps its
# dimensionality-reduction and threshold controls on the clustering step rather
# than in the global header. That includes which votes count: it is a real
# choice, but not one a general reader should have to make before seeing
# anything, so it sits beside the other expert settings with a stated default.

cluster_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    callout(
      background = CALLOUT_LAVENDER,
      shiny::p(
        "Members who vote together end up in the same group. The chart places ",
        "them left to right by voting position, and up and down by a second ",
        "dimension that usually separates members on procedure and regional ",
        "questions rather than left-right ideology. ",
        shiny::tags$strong("Click any point"), " to see who it is."
      )
    ),

    shiny::fluidRow(
      shiny::column(
        3,
        shiny::div(
          style = "background:#f4f6f8; border-radius:6px; padding:14px;",
          shiny::h6("Settings", style = "font-weight:700;"),

          shiny::radioButtons(
            ns("route"), "How to look inside the parties",
            choices = c("Within each party" = "within_party",
                        "Party axis removed" = "residualised"),
            selected = "within_party"
          ),

          shiny::sliderInput(ns("k"), "Number of groups",
                             min = 2, max = 12, value = 5, step = 1),
          shiny::uiOutput(ns("recommendation")),

          shiny::hr(),
          shiny::h6("Which votes count", style = "font-weight:700;"),
          shiny::sliderInput(
            ns("threshold"), NULL,
            min = 0, max = 0.20, value = 0, step = 0.01, ticks = FALSE
          ),
          shiny::helpText(
            class = "small",
            "Votes where almost everyone agreed separate almost nobody. ",
            "Drag right to drop them. The default keeps every vote; raise it ",
            "only to test whether a pattern depends on the lopsided ones."
          ),
          shiny::textOutput(ns("threshold_note")),

          shiny::hr(),
          shiny::checkboxInput(ns("show_diagnostics"),
                               "Show fit diagnostics", FALSE)
        )
      ),

      shiny::column(
        6,
        shiny::h5(shiny::textOutput(ns("title"))),
        plotly::plotlyOutput(ns("scatter"), height = "440px"),
        shiny::div(class = "small text-muted",
                   shiny::textOutput(ns("caption")))
      ),

      shiny::column(
        3,
        shiny::h5("Politician"),
        shiny::uiOutput(ns("profile")),
        shiny::hr(),
        shiny::h6("Group sizes"),
        shiny::plotOutput(ns("sizes"), height = "220px"),
        shiny::uiOutput(ns("singleton_warning"))
      )
    ),

    shiny::conditionalPanel(
      condition = sprintf("input['%s']", ns("show_diagnostics")),
      shiny::hr(),
      shiny::h5("Fit diagnostics"),
      callout(
        background = CALLOUT_BLUE,
        shiny::p(
          "The elbow chart is what the recommendation uses: it looks for the ",
          "point where adding another group stops tightening the groups much. ",
          "The silhouette is the more familiar statistic, shown for ",
          "completeness, but on this kind of data it always prefers the ",
          "fewest groups allowed, so it is not used to choose."
        )
      ),
      shiny::fluidRow(
        shiny::column(6, shiny::plotOutput(ns("elbow"), height = "280px")),
        shiny::column(6, shiny::plotOutput(ns("silhouette"), height = "280px"))
      )
    )
  )
}


cluster_server <- function(id, congress, chamber, selected) {
  shiny::moduleServer(id, function(input, output, session) {

    source_id <- session$ns("cluster_scatter")

    threshold <- shiny::reactive(input$threshold) |> shiny::debounce(300)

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
      shiny::div(class = "small text-muted",
                 sprintf("Suggested: %s", paste(unique(ks), collapse = " and ")))
    })

    output$threshold_note <- shiny::renderText({
      obj <- get_congress(congress(), chamber())
      keep <- included_rollcalls(obj, threshold())
      if (threshold() <= 0) "Using all recorded votes."
      else sprintf("Using %d of %d votes.", sum(keep), ncol(obj$votes))
    })

    output$title <- shiny::renderText({
      sprintf("%s, %s Congress", chamber(), ordinal_congress(congress()))
    })

    output$caption <- shiny::renderText({
      "Groups exist within this Congress only; the numbering is not carried across Congresses."
    })

    output$scatter <- plotly::renderPlotly({
      m <- data.table::copy(members())
      m <- m[!is.na(cluster_label)]
      member_scatter(
        m, "nokken_poole_dim1", "nokken_poole_dim2", "cluster_label",
        group_palette(m$cluster_label), source_id,
        x_label = "More liberal  \U2190     voting position     \U2192  More conservative",
        y_label = "Second dimension"
      )
    })

    shiny::observeEvent(plotly::event_data("plotly_click", source = source_id), {
      hit <- clicked_member(source_id, members())
      if (!is.null(hit)) selected(hit)
    })

    output$profile <- shiny::renderUI(member_profile(selected()))

    output$sizes <- shiny::renderPlot({
      m <- members()[!is.na(cluster_label)]
      if (nrow(m) == 0L) return(empty_plot("No groups"))
      sizes <- m[, .N, by = cluster_label][order(-N)]
      pal <- group_palette(sizes$cluster_label)

      ggplot2::ggplot(sizes, ggplot2::aes(
        x = stats::reorder(cluster_label, N), y = N, fill = cluster_label
      )) +
        ggplot2::geom_col(show.legend = FALSE) +
        ggplot2::geom_text(ggplot2::aes(label = N), hjust = -0.25, size = 3.4) +
        ggplot2::scale_fill_manual(values = pal) +
        ggplot2::coord_flip() +
        ggplot2::expand_limits(y = max(sizes$N) * 1.15) +
        ggplot2::labs(x = NULL, y = NULL) +
        theme_parliamentlab(11)
    })

    output$singleton_warning <- shiny::renderUI({
      m <- members()[!is.na(cluster_label)]
      if (nrow(m) == 0L) return(NULL)
      smallest <- min(m[, .N, by = cluster_label]$N)
      if (smallest > 3L) return(NULL)
      shiny::div(
        class = "small", style = "color:#9C3B1B;",
        sprintf("The smallest group has %d member(s): at this many groups the ",
                smallest),
        "method is separating individuals rather than factions."
      )
    })

    diagnostics <- shiny::reactive({
      party <- if (input$route == "within_party") "Democrat" else NA_character_
      get_diagnostics(chamber(), congress(), threshold(), input$route, party)
    })

    output$elbow <- shiny::renderPlot({
      d <- diagnostics()
      if (nrow(d) == 0L) return(empty_plot("No diagnostics"))
      rec <- recommended()

      p <- ggplot2::ggplot(d, ggplot2::aes(x = k, y = dispersion)) +
        ggplot2::geom_line(colour = "#1E4C7A", linewidth = 0.9) +
        ggplot2::geom_point(colour = "#1E4C7A", size = 2.2) +
        ggplot2::scale_x_continuous(breaks = scales::breaks_width(2)) +
        ggplot2::labs(x = "Number of groups", y = "Within-group spread",
                      title = "Elbow") +
        theme_parliamentlab(11)
      if (length(rec) > 0L) {
        p <- p + ggplot2::geom_vline(xintercept = rec[1], colour = "#CE2D26",
                                     linetype = "dashed")
      }
      p
    })

    output$silhouette <- shiny::renderPlot({
      d <- diagnostics()
      if (nrow(d) == 0L) return(empty_plot("No diagnostics"))
      ggplot2::ggplot(d, ggplot2::aes(x = k, y = silhouette)) +
        ggplot2::geom_line(colour = "#7A7A7A", linewidth = 0.9) +
        ggplot2::geom_point(colour = "#7A7A7A", size = 2.2) +
        ggplot2::scale_x_continuous(breaks = scales::breaks_width(2)) +
        ggplot2::labs(x = "Number of groups", y = "Silhouette width",
                      title = "Silhouette (not used to choose)") +
        theme_parliamentlab(11)
    })
  })
}
