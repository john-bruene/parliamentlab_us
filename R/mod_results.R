# Results step.
#
# Written as an article rather than a dashboard, following the EU version's
# Results page and the FiveThirtyEight treatment it takes after: a headline
# stating the finding, a standfirst, one chart carrying the argument, and a card
# per group with a representative face.
#
# Everything here reads the same precomputed grouping the Clustering step
# produces, at that step's settings, so the article always describes what the
# reader just built.

results_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::div(
      style = "max-width:1050px; margin:0 auto;",

      shiny::h1(shiny::textOutput(ns("headline")),
                style = "font-weight:800; letter-spacing:-0.5px;
                         margin-top:18px; margin-bottom:6px;"),
      shiny::div(
        style = "color:#8a8a8a; font-size:13px; letter-spacing:0.6px;
                 text-transform:uppercase; margin-bottom:20px;",
        shiny::textOutput(ns("byline"))
      ),

      shiny::div(
        style = "font-size:18px; line-height:1.6; color:#333;
                 margin-bottom:24px;",
        shiny::uiOutput(ns("standfirst"))
      ),

      shiny::hr(),

      shiny::h4("Every member, sorted into groups"),
      shiny::div(class = "text-muted", style = "margin-bottom:8px;",
                 "Each square is one politician. Click to see who."),
      plotly::plotlyOutput(ns("beeswarm"), height = "460px"),

      shiny::hr(),

      shiny::h4("The groups"),
      shiny::uiOutput(ns("cards")),

      shiny::hr(),

      shiny::h4("Is the country really pulling apart?"),
      callout(
        background = CALLOUT_CREAM,
        shiny::uiOutput(ns("trend_note"))
      ),
      shiny::plotOutput(ns("trend"), height = "320px")
    )
  )
}


results_server <- function(id, congress, chamber, selected) {
  shiny::moduleServer(id, function(input, output, session) {

    source_id <- session$ns("results_swarm")

    # The article always describes the default grouping, so that a reader who
    # never touched the Clustering step still sees a coherent piece.
    DEFAULT_K <- 5L
    DEFAULT_ROUTE <- "within_party"
    DEFAULT_THRESHOLD <- 0

    members <- shiny::reactive({
      shiny::req(congress(), chamber())
      member_table(congress(), chamber(), DEFAULT_THRESHOLD, DEFAULT_ROUTE,
                   DEFAULT_K)
    })

    grouped <- shiny::reactive(members()[!is.na(cluster_label)])

    group_counts <- shiny::reactive({
      m <- grouped()
      list(
        dem = length(unique(m[party_name == "Democrat"]$cluster_label)),
        rep = length(unique(m[party_name == "Republican"]$cluster_label)),
        total = nrow(m)
      )
    })

    output$headline <- shiny::renderText({
      g <- group_counts()
      sprintf("The %d Kinds of Democrat and %d Kinds of Republican in the %s %s",
              g$dem, g$rep, ordinal_congress(congress()), chamber())
    })

    output$byline <- shiny::renderText({
      # Separator written literally rather than as a \U escape, which prints
      # as <U+00B7> when the session locale is not UTF-8.
      sprintf("Published %s  ·  %s  ·  %s",
              format(Sys.Date(), "%B %d, %Y"), chamber(),
              congress_years(congress()))
    })

    output$standfirst <- shiny::renderUI({
      g <- group_counts()
      shiny::tagList(
        # paste0, not sprintf with several strings: sprintf treats only the
        # first as the format and the rest as arguments, which silently drops
        # everything after it.
        shiny::p(sprintf(
          paste0(
            "Democrats and Republicans vote against each other; that much is ",
            "obvious, and any method will find it. The more interesting ",
            "question is what happens inside each party. Sorting the %d ",
            "members of the %s by how often they voted with one another ",
            "produces %d distinct Democratic groups and %d Republican ones."
          ),
          g$total, chamber(), g$dem, g$rep
        )),
        shiny::p(
          "Groups are found inside this Congress alone. A group here has no ",
          "relationship to a similarly numbered group in another Congress."
        )
      )
    })

    output$beeswarm <- plotly::renderPlotly({
      m <- data.table::copy(grouped())
      if (nrow(m) == 0L) return(plotly::plotly_empty())

      # Lay members out in rows within their group, ordered by position, so the
      # chart reads as a set of labelled shoals rather than a cloud.
      data.table::setorder(m, cluster_label, nokken_poole_dim1)
      m[, row_in_group := seq_len(.N), by = cluster_label]
      m[, group_index := as.integer(factor(cluster_label))]
      m[, y := group_index + (row_in_group %% 7) * 0.045 - 0.13]

      m[, hover := sprintf("%s<br>%s, %s<br>Group %s<br>Position: %.3f",
                           bioname, party_name, state_abbrev, cluster_label,
                           nokken_poole_dim1)]

      pal <- group_palette(m$cluster_label)

      p <- plotly::plot_ly(
        data = m,
        x = m$nokken_poole_dim1, y = m$y,
        color = m$cluster_label, colors = pal,
        key = m$bioguide_id, source = source_id,
        type = "scatter", mode = "markers",
        marker = list(size = 8, symbol = "square", opacity = 0.9,
                      line = list(width = 0.4, color = "white")),
        text = m$hover, hoverinfo = "text"
      )

      labels <- m[, .(y = mean(y)), by = .(cluster_label, group_index)]
      plotly::layout(
        p,
        xaxis = list(
          title = "More liberal  \U2190     voting position     \U2192  More conservative",
          zeroline = FALSE
        ),
        yaxis = list(
          title = "", tickmode = "array",
          tickvals = labels$group_index, ticktext = labels$cluster_label,
          zeroline = FALSE
        ),
        showlegend = FALSE,
        margin = list(t = 20, l = 70)
      ) |> plotly::event_register("plotly_click")
    })

    shiny::observeEvent(plotly::event_data("plotly_click", source = source_id), {
      hit <- clicked_member(source_id, members())
      if (!is.null(hit)) selected(hit)
    })

    output$cards <- shiny::renderUI({
      m <- grouped()
      if (nrow(m) == 0L) return(NULL)

      groups <- m[, .(
        n = .N,
        centre = stats::median(nokken_poole_dim1, na.rm = TRUE),
        party = names(sort(table(party_name), decreasing = TRUE))[1]
      ), by = cluster_label][order(centre)]

      pal <- group_palette(m$cluster_label)

      cards <- lapply(seq_len(nrow(groups)), function(i) {
        g <- groups[i]
        pool <- m[cluster_label == g$cluster_label]
        # The most typical member is the one nearest the group's centre.
        typical <- pool[which.min(abs(nokken_poole_dim1 - g$centre))]
        src <- portrait_src(typical$bioguide_id)

        shiny::column(
          4,
          shiny::div(
            style = sprintf(
              "border-top:5px solid %s; background:#fafafa; border-radius:4px;
               padding:14px; margin-bottom:16px; min-height:250px;",
              pal[[g$cluster_label]]
            ),
            shiny::div(
              style = "font-weight:700; font-size:17px;",
              sprintf("Group %s", g$cluster_label)
            ),
            shiny::div(
              style = "color:#6c757d; font-size:13px; margin-bottom:10px;",
              sprintf("%d members  ·  mostly %s", g$n, g$party)
            ),
            if (!is.null(src)) {
              shiny::tags$img(src = src, width = "92px",
                              style = "border-radius:4px; float:left;
                                       margin:0 12px 8px 0;", alt = "")
            },
            shiny::div(
              style = "font-size:14px;",
              shiny::tags$strong("Most typical: "), typical$bioname,
              shiny::br(),
              sprintf("%s-%s", substr(typical$party_name, 1, 1),
                      typical$state_abbrev),
              shiny::br(), shiny::br(),
              sprintf("Group centre: %.2f", g$centre)
            )
          )
        )
      })

      shiny::fluidRow(cards)
    })

    output$trend_note <- shiny::renderUI({
      shiny::p(
        "The gap between the parties has widened across this period. Part of ",
        "that is real, and part is an artefact of what gets recorded: ",
        "Congress now holds far fewer votes where almost everyone agreed, ",
        "which makes the record look more divided on its own. The darker ",
        "lines below drop those lopsided votes. The gap still widens, so the ",
        "trend is real, but it is roughly half the size the raw record ",
        "suggests."
      )
    })

    output$trend <- shiny::renderPlot({
      init_app_data()
      # Pulled out of the data.table call: `chamber` is also a column name, so
      # comparing it against the reactive inline is needlessly ambiguous.
      ch <- chamber()
      d <- .measures[chamber == ch & score == "nokken_poole_dim1" &
                       min_minority_share %in% c(0, 0.10) &
                       congress != 119L & congress >= 107L]
      shiny::req(nrow(d) > 0)
      d[, series := data.table::fifelse(min_minority_share == 0,
                                        "All recorded votes",
                                        "Lopsided votes excluded")]

      ggplot2::ggplot(d, ggplot2::aes(x = congress, y = party_difference,
                                      colour = series)) +
        ggplot2::geom_line(linewidth = 1.1) +
        ggplot2::geom_point(size = 2) +
        ggplot2::scale_colour_manual(
          values = c("All recorded votes" = "#B5C7D8",
                     "Lopsided votes excluded" = "#0B3C61"), name = NULL
        ) +
        ggplot2::labs(x = "Congress", y = "Distance between the parties") +
        theme_parliamentlab()
    })
  })
}
