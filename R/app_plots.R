# Interactive plots.
#
# Every chart of members is clickable, because identifying who a point is turns
# out to be the thing people actually want from these charts. Points carry the
# member's bioguide id as their plotly key, and each module registers a click
# handler that opens the profile card.
#
# The seating chart is used only to show the balance of power. Clustering is
# read from the scatter plots, where position carries meaning; a seat in a
# semicircle does not.

#' Semicircle seating chart showing the balance of power.
#'
#' @param members data.table with party_name.
#' @param chamber "House" or "Senate".
balance_of_power <- function(members, chamber) {
  members <- members[!is.na(party_name)]
  if (nrow(members) == 0L) return(empty_plot("No members"))

  members <- members[order(
    factor(party_name, levels = c("Democrat", "Independent", "Republican")),
    nokken_poole_dim1
  )]

  seats <- data.frame(
    party_name = as.character(members$party_name),
    member = members$bioname,
    stringsAsFactors = FALSE
  )

  layout <- parliament_data_local(
    election_data = seats,
    parl_rows = CHAMBER_ROWS[[chamber]],
    type = "semicircle",
    party_seats = rep(1L, nrow(seats))
  )
  layout$party_name <- factor(layout$party_name,
                              levels = c("Democrat", "Independent", "Republican"))

  ggplot2::ggplot(layout, ggplot2::aes(x = x, y = y, colour = party_name)) +
    geom_parliament_seats_local(size = if (chamber == "House") 2.4 else 4.6) +
    ggplot2::scale_colour_manual(values = PARTY_COLOURS, na.value = "grey80",
                                 name = NULL, drop = FALSE) +
    ggplot2::coord_equal() +
    theme_ggparliament_local(legend = TRUE)
}


#' Counts per party, for the caption under the balance-of-power chart.
balance_summary <- function(members) {
  counts <- members[!is.na(party_name), .N, by = party_name]
  data.table::setorder(counts, -N)
  paste(sprintf("%s %d", counts$party_name, counts$N), collapse = "   ")
}


#' Interactive scatter of members, clickable.
#'
#' @param df data.table with the plotting columns plus bioguide_id and bioname.
#' @param x,y Column names.
#' @param colour_col Column to colour by.
#' @param palette Named colour vector.
#' @param source_id plotly source id, used to register the click handler.
#' @param x_label,y_label Axis titles.
member_scatter <- function(df, x, y, colour_col, palette, source_id,
                           x_label, y_label) {
  df <- df[!is.na(get(x)) & !is.na(get(y)) & !is.na(get(colour_col))]
  if (nrow(df) == 0L) return(plotly::plotly_empty())

  df[, hover := sprintf("%s<br>%s, %s<br>Group: %s",
                        bioname, party_name, state_abbrev,
                        as.character(get(colour_col)))]

  p <- plotly::plot_ly(
    data = df,
    x = df[[x]], y = df[[y]],
    color = as.character(df[[colour_col]]),
    colors = palette,
    key = df$bioguide_id,
    source = source_id,
    type = "scatter", mode = "markers",
    marker = list(size = 9, opacity = 0.85,
                  line = list(width = 0.5, color = "white")),
    text = df$hover, hoverinfo = "text"
  )

  p <- plotly::layout(
    p,
    xaxis = list(title = list(text = x_label, standoff = 12), zeroline = FALSE),
    yaxis = list(title = y_label, zeroline = FALSE),
    legend = list(orientation = "h", y = -0.30, x = 0.5, xanchor = "center"),
    margin = list(t = 20, b = 95)
  )
  plotly::event_register(p, "plotly_click")
}


#' Party distribution histogram, clickable.
#'
#' Members are drawn as stacked points rather than bars, so that every member
#' is an individually identifiable mark. This keeps the shape of a histogram
#' while making the chart answer "who is that?".
party_histogram <- function(df, score_col, source_id, x_label,
                            binwidth = 0.04) {
  df <- df[!is.na(get(score_col)) & party_name %in% names(PARTY_COLOURS)]
  if (nrow(df) == 0L) return(plotly::plotly_empty())

  df[, bin := floor(get(score_col) / binwidth) * binwidth + binwidth / 2]
  data.table::setorder(df, bin, party_name)
  df[, stack := seq_len(.N), by = bin]

  df[, hover := sprintf("%s<br>%s, %s<br>Position: %.3f",
                        bioname, party_name, state_abbrev, get(score_col))]

  p <- plotly::plot_ly(
    data = df,
    x = df$bin, y = df$stack,
    color = df$party_name,
    colors = PARTY_COLOURS,
    key = df$bioguide_id,
    source = source_id,
    type = "scatter", mode = "markers",
    marker = list(size = 7, symbol = "square",
                  line = list(width = 0.4, color = "white")),
    text = df$hover, hoverinfo = "text"
  )

  # Axis title and legend both sit below the plot, so the legend is pushed
  # clear of it and the bottom margin opened up to fit both.
  p <- plotly::layout(
    p,
    xaxis = list(title = list(text = x_label, standoff = 12), zeroline = FALSE),
    yaxis = list(title = "Members", zeroline = FALSE),
    legend = list(orientation = "h", y = -0.32, x = 0.5, xanchor = "center"),
    margin = list(t = 20, b = 95)
  )
  plotly::event_register(p, "plotly_click")
}


#' Resolve a plotly click into the clicked member's row.
#'
#' @param source_id plotly source id.
#' @param members data.table to look the member up in.
#' @return Single-row data.table, or NULL.
clicked_member <- function(source_id, members) {
  click <- plotly::event_data("plotly_click", source = source_id)
  if (is.null(click) || is.null(click$key)) return(NULL)
  hit <- members[bioguide_id == click$key[1]]
  if (nrow(hit) == 0L) return(NULL)
  hit
}


empty_plot <- function(message) {
  ggplot2::ggplot() +
    ggplot2::annotate("text", x = 0, y = 0, label = message,
                      colour = "grey40", size = 5) +
    ggplot2::theme_void()
}
